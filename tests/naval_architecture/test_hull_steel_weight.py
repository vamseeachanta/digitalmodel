"""Analytic take-offs and integration with the existing barge and register models."""

from math import pi
from xml.etree import ElementTree

import numpy as np
import pytest

from digitalmodel.naval_architecture.hull_fixtures import box_mesh, wigley_mesh
from digitalmodel.naval_architecture.hull_steel_weight import (
    Allowances,
    Scantling,
    hull_steel_weight,
)
from digitalmodel.naval_architecture.mesh_geometry import CANONICAL_AXES
from digitalmodel.naval_architecture.mesh_validation import TriMesh
from digitalmodel.naval_architecture.weight_control import (
    MarginPolicy,
    read_register_csv,
    rollup,
    write_register_csv,
)
from scripts.reusable.check_hull_steel import (
    B,
    BOX,
    DOCS,
    D,
    L,
    RHO,
    T,
    box_checks,
    coaster_spread,
    cylinder,
    report,
)

# Same test_barge_structure.base fixture as the calculation page.
PLATE = Scantling(6, 0)


def takeoff(arrays=None, **kw):
    v, f = box_mesh(L, B, D) if arrays is None else arrays
    mesh = TriMesh(v, f, units="m", axes=CANONICAL_AXES)
    options = dict(
        bottom=PLATE,
        side=PLATE,
        deck=PLATE,
        x_ap_m=-L / 2,
        frame_spacing_m=BOX.frame_spacing_m,
        density_t_m3=RHO,
        allowances=Allowances(0, 0, 0),
    )
    return hull_steel_weight(mesh, **{**options, **kw})


def test_box_hand_and_framed_barge():
    ref, shell, hand, full = box_checks()
    # 7.85 * (900 * .017 + 600 * .0085), independent rectangle moments.
    assert shell.total.weight_t == pytest.approx(160.14)
    assert shell.total.weight_t == pytest.approx(hand)
    assert shell.total.vcg_m == pytest.approx(
        (900 * 0.008 * 4 + 600 * 0.0085 * 2) / 20.4
    )
    assert (shell.total.lcg_m, shell.total.tcg_m) == pytest.approx((30, 0))
    assert full.total.area_m2 == pytest.approx(2400 + 5 * 60 + 2 * 240)
    assert full.total.weight_t == pytest.approx(ref.weights_t["structural"], abs=0.005)
    assert full.by_type["transverse_bulkhead"].weight_t == pytest.approx(
        sum(row.weight_t for row in full.elements["transverse_bulkhead"])
    )


def test_frame_area_and_allowance_basis():
    # Pure arithmetic probes. Area / pitch = one millimetre equivalent.
    a = Allowances(openings=0.1, brackets=0.05, welds=0.02)
    frame = Scantling(6, stiffener_area_mm2=BOX.frame_spacing_m * 1000)
    row = takeoff(deck=frame, allowances=a).by_type["deck"]
    unit = L * B * RHO / 1000
    assert row.plate_t == pytest.approx(unit * 5.4)
    assert row.stiffeners_t == pytest.approx(unit)
    assert row.brackets_t == pytest.approx(unit * 6.4 * 0.05)
    assert row.welds_t == pytest.approx(unit * 6.4 * 0.02)
    assert row.weight_t == pytest.approx(unit * 6.4 * 1.07)
    assert row == takeoff(deck=Scantling(6, 1), allowances=a).by_type["deck"]


def test_off_centre_register_and_layout(tmp_path):
    result = takeoff(
        decks=[(T, PLATE)],
        inner_bottom=(T / 2, PLATE),
        transverse_bulkheads=[(L / 4, PLATE)],
        longitudinal_bulkheads=[(B / 4, PLATE)],
    )
    # Uniform thickness means mass moments reduce to area moments.
    area = 2400 + 2 * 900 + 60 + 240
    assert result.total.area_m2 == pytest.approx(area)
    assert result.by_type["inner_bottom"].vcg_m == T / 2
    assert result.by_type["internal_deck"].vcg_m == T
    path = write_register_csv(result.to_register("B"), tmp_path / "weights.csv")
    register = read_register_csv(path, "SWBS")
    assert register.revisions == ("B",)
    total = rollup(register, MarginPolicy.none()).total
    assert total.mass_t == pytest.approx(area * 0.006 * RHO)
    assert total.lcg_m == pytest.approx(30 + 60 * 15 / area)
    assert total.tcg_m == pytest.approx(-240 * 3.75 / area)
    assert total.vcg_m == pytest.approx((2700 * 2 + 900 * (T + T / 2)) / area)
    svg = ElementTree.fromstring(result.svg)
    assert (
        len(svg.findall(".//{*}path")) == 7
    )  # two outlines, three section and two plan cuts
    assert "Midship section" in result.svg and "Deck plan" in result.svg


def test_wigley_real_section_and_centroid():
    # Integral of B(2z/T - z²/T²) below T, B above. At T plan area = 2LB/3.
    result = takeoff(
        wigley_mesh(L, B, T, depth=D, nx=64, nz=32),
        decks=[(T, PLATE)],
        transverse_bulkheads=[(0, PLATE)],
        longitudinal_bulkheads=[(0, PLATE)],
    )
    mid = result.by_type["transverse_bulkhead"]
    assert mid.area_m2 == pytest.approx(B * (D - T / 3), rel=0.0003)
    assert mid.vcg_m == pytest.approx((D**2 / 2 - T**2 / 12) / (D - T / 3), rel=0.0003)
    assert result.by_type["internal_deck"].area_m2 == pytest.approx(
        2 * L * B / 3, rel=0.0003
    )
    assert result.by_type["longitudinal_bulkhead"].area_m2 == pytest.approx(L * D)


def test_cylinder_converges_to_closed_form():
    errors = []
    for n in (16, 32, 64, 128, 256):
        result, exact = cylinder(n, dict(bottom=9, side=8.5, deck=8))
        assert exact == pytest.approx(pi * 7.5 * (7.5 * 0.017 + 8 * 0.0085) * RHO)
        errors.append(exact - result.total.weight_t)
        assert result.total.tcg_m == pytest.approx(0, abs=1e-12)
        assert result.total.lcg_m == pytest.approx(B / 2)
    assert 0 < errors[-1] < 0.003
    assert all(3.9 < a / b < 4.1 for a, b in zip(errors, errors[1:]))


def test_coaster_table_spread():
    # SAWE 3505, p. 11, formula 1 and table 3. E = 60*(17.5+.85*1.5).
    e, low, high = coaster_spread()
    assert e == 1126.5
    assert (low, high) == pytest.approx((438.95, 520.24), abs=0.005)


def test_explicit_strake_map_and_two_lobes():
    v, f = box_mesh(L, B, D)
    twin = (np.vstack((v - [0, B, 0], v + [0, B, 0])), np.vstack((f, f + len(v))))
    # Assign end plating to the bottom schedule, preserving actual geometry.
    result = takeoff(
        twin,
        face_zones=(["bottom"] * 2 + ["deck"] * 2 + ["side"] * 4 + ["bottom"] * 4) * 2,
        decks=[(T, PLATE)],
        transverse_bulkheads=[(0, PLATE)],
    )
    assert result.by_type["bottom"].area_m2 == pytest.approx(2 * (L * B + 2 * B * D))
    assert result.by_type["internal_deck"].area_m2 == pytest.approx(2 * L * B)
    assert result.by_type["transverse_bulkhead"].area_m2 == pytest.approx(2 * B * D)
    assert result.total.tcg_m == pytest.approx(0)


@pytest.mark.parametrize(
    "broken, message", [("open", "open"), ("inverted", "inward normals")]
)
def test_invalid_mesh(broken, message):
    v, f = box_mesh(L, B, D)
    with pytest.raises(ValueError, match=message):
        takeoff((v, f[:-1] if broken == "open" else f[:, ::-1]))


@pytest.mark.parametrize(
    "options, message",
    [
        (dict(decks=[(D, PLATE)]), "coincides"),
        (dict(transverse_bulkheads=[(L, PLATE)]), "no interior"),
        (dict(decks=[(T, PLATE)], inner_bottom=(T, PLATE)), "duplicate"),
        (dict(frame_spacing_m=0), "frame_spacing"),
        (dict(density_t_m3=float("nan")), "density"),
        (dict(deck=Scantling(6)), "exactly one"),
        (dict(side=Scantling(6, 0, 1)), "exactly one"),
        (dict(bottom=Scantling(-1, 0)), "plate_mm"),
        (dict(face_zones=["side"]), "face_zones"),
        (dict(face_zones=["side"] * 12), "no deck faces"),
    ],
)
def test_invalid_inputs(options, message):
    with pytest.raises(ValueError, match=message):
        takeoff(**options)


def test_opening_fraction():
    with pytest.raises(ValueError, match="openings"):
        Allowances(1, 0, 0)


def test_published_calculation_matches_script():
    page, svg = report()
    assert (DOCS / "hull-steel-weight.md").read_text(encoding="utf-8") == page
    assert len(ElementTree.fromstring(svg).findall(".//{*}path")) == 6


def _shells(*boxes):
    """Separate closed boxes (length, beam, depth, x, y), own vertex indices."""
    vs, fs, n = [], [], 0
    for length, beam, depth, x, y in boxes:
        v, f = box_mesh(length, beam, depth)
        vs.append(v + [x, y, 0])
        fs.append(f + n)
        n += len(v)
    return np.vstack(vs), np.vstack(fs)


@pytest.mark.parametrize(
    "cross_x, deck_area",
    [
        # 2 * 72 * 12 + 576, one 12 x 48 cross pontoon.
        ((0,), 2304),
        # 2 * 72 * 12 + 2 * 576 around a 48 x 48 m opening, not 72 * 72.
        ((-30, 30), 2880),
    ],
)
def test_touching_pontoons_keep_each_shell_and_opening(cross_x, deck_area):
    arrays = _shells(
        (72, 12, 8, 0, -30),
        (72, 12, 8, 0, 30),
        *[(12, 48, 8, x, 0) for x in cross_x],
    )
    result = takeoff(arrays, decks=[(4, PLATE)])
    deck = result.by_type["internal_deck"]
    assert deck.area_m2 == pytest.approx(deck_area)
    assert deck.weight_t == pytest.approx(deck_area * 0.006 * RHO)
    if cross_x == (0,):
        # Shell 2 * 3072 + 2112 = 8256 m², 388.8576 t.
        assert deck.weight_t == pytest.approx(108.5184)
        assert result.total.weight_t == pytest.approx(497.3760)


def test_separate_shells_without_midship_section_still_weigh():
    # Two 10 x 6 x 3 boxes at x = -6 and +6: 2 * 216 m², no hull at x = 0.
    result = takeoff(_shells((10, 6, 3, -6, 0), (10, 6, 3, 6, 0)))
    assert result.total.area_m2 == pytest.approx(432)
    assert result.total.weight_t == pytest.approx(20.3472)
    svg = ElementTree.fromstring(result.svg)
    assert "x = 0 m · no hull section" in result.svg
    assert len(svg.findall(".//{*}path")) == 1  # deck plan outline only
