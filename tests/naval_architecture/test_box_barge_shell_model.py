"""Box barge shell model writer for CalculiX (#9477 slice 2, first part).

The cloud has no CalculiX binary, so these checks stop before the solve:
load balance, bending moment carried by the nodal loads, and the plate
section against slice 1's ``section_properties``.
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.naval_architecture.box_barge_shell_model import (
    BoxBargeShellInput,
    build_box_barge_shell_model,
    write_box_barge_bdf,
    write_box_barge_inp,
)
from digitalmodel.naval_architecture.hull_girder_screening import (
    G_M_S2,
    LoadStrip,
    SectionElement,
    section_properties,
    still_water_from_strips,
)

# Barrass and Derrett, Ship Stability for Masters and Mates, 6th ed., ch. 51,
# Fig. 51.3 (the slice 1 golden case): 32 m, four 8 m strips.
STRIPS = tuple(
    LoadStrip(end, 352 / 32 + cargo / 8, 38)
    for end, cargo in zip((8, 16, 24, 32), (176, 272, 224, 192))
)
BARGE = BoxBargeShellInput(
    length_m=32.0,
    breadth_m=8.0,
    depth_m=3.0,
    deck_thickness_m=0.012,
    bottom_thickness_m=0.014,
    side_thickness_m=0.011,
    end_bulkhead_thickness_m=0.010,
    youngs_modulus_pa=2.06e11,
    poissons_ratio=0.3,
    strips=STRIPS,
)
MESHES = [(8, 4, 2), (16, 8, 4), (32, 16, 6)]  # n_x, n_y, n_z


@pytest.mark.parametrize("mesh", MESHES)
def test_nodal_loads_balance_in_force_and_moment(mesh):
    model = build_box_barge_shell_model(BARGE, *mesh)
    displacement_n = still_water_from_strips(STRIPS).displacement_t * 1000 * G_M_S2
    fz = model.nodal_force_z_n
    x = model.nodes[:, 0]
    assert abs(fz.sum()) < 1e-9 * displacement_n
    assert abs((fz * x).sum()) < 1e-9 * displacement_n * BARGE.length_m
    assert model.load_balance["force_fraction"] < 1e-9
    assert model.load_balance["moment_fraction"] < 1e-9


def _strip_moment(x: float) -> float:
    """Hand form: M = M0 + S0 (x - a) + q (x - a)^2 / 2 within each strip."""
    start = shear = moment = 0.0
    for strip in STRIPS:
        q = strip.weight_t_per_m - strip.buoyancy_t_per_m
        span = min(x, strip.x_end_m) - start
        if span <= 0:
            break
        moment += shear * span + q * span**2 / 2
        shear += q * span
        start = strip.x_end_m
    return moment


@pytest.mark.parametrize("mesh", MESHES)
def test_nodal_loads_carry_the_strip_bending_moment(mesh):
    """At every station the cut moment equals slice 1's moment, hogging positive."""
    model = build_box_barge_shell_model(BARGE, *mesh)
    sw = still_water_from_strips(STRIPS)
    expected = [_strip_moment(x) for x in model.station_x_m]
    np.testing.assert_allclose(model.station_moment_t_m, expected, atol=1e-9 * 900)
    # The hand form agrees with slice 1 at slice 1's own stations.
    np.testing.assert_allclose(
        [_strip_moment(x) for x in sw.x_m], sw.bending_moment_t_m, atol=1e-9 * 900
    )
    # Barrass and Derrett: largest sagging -1920/7 t m lies between stations,
    # so no station moment is below it.
    assert sw.max_sagging_t_m == pytest.approx(-1920 / 7, abs=1e-9)
    assert min(model.station_moment_t_m) >= sw.max_sagging_t_m - 1e-9


def test_strip_ends_are_stations_of_every_mesh():
    model = build_box_barge_shell_model(BARGE, 3, 2, 2)
    for strip in STRIPS:
        assert np.isclose(model.station_x_m, strip.x_end_m).any()


def test_mesh_section_equals_slice_one_section():
    model = build_box_barge_shell_model(BARGE, 16, 8, 4)
    b, d = BARGE.breadth_m, BARGE.depth_m
    hand = section_properties(
        [
            SectionElement.horizontal("deck", b, BARGE.deck_thickness_m, d),
            SectionElement.horizontal("bottom", b, BARGE.bottom_thickness_m, 0.0),
            SectionElement.vertical("sides", d, 2 * BARGE.side_thickness_m, d / 2),
        ],
        depth_m=d,
    )
    mesh = model.section
    for key in ("area_m2", "neutral_axis_m", "inertia_m4", "sm_deck_m3", "sm_keel_m3"):
        assert mesh[key] == pytest.approx(hand[key], rel=1e-12), key


def test_mesh_counts_for_a_closed_box_with_end_bulkheads():
    nx, ny, nz = 4, 2, 2
    model = build_box_barge_shell_model(BARGE, nx, ny, nz)
    ring = 2 * ny + 2 * nz
    stations = len(model.station_x_m)
    assert stations == 5  # 0, 8, 16, 24, 32
    shell = model.connectivity
    assert shell.shape == ((stations - 1) * ring + 2 * ny * nz, 4)
    assert len(model.nodes) == stations * ring + 2 * (ny - 1) * (nz - 1)
    # Every element is used by one plate set only.
    ids = np.concatenate([np.asarray(v) for v in model.element_sets.values()])
    assert sorted(ids) == list(range(len(shell)))


def test_supports_are_six_unloaded_dofs_on_the_deck():
    model = build_box_barge_shell_model(BARGE, 8, 4, 2)
    dofs = [(name, dof) for name, _, dofs_ in model.supports for dof in dofs_]
    assert len(dofs) == 6
    for _, node, _ in model.supports:
        assert model.nodes[node, 2] == pytest.approx(BARGE.depth_m)
        assert model.nodal_force_z_n[node] == 0.0


def test_inp_file_has_shells_sections_supports_and_loads(tmp_path):
    model = build_box_barge_shell_model(BARGE, 8, 4, 2)
    path = write_box_barge_inp(model, tmp_path / "box_barge.inp")
    text = path.read_text()
    assert "*ELEMENT, TYPE=S4" in text
    for plate in ("DECK", "BOTTOM", "SIDES", "ENDS"):
        assert f"*SHELL SECTION, ELSET={plate}, MATERIAL=STEEL" in text
    assert text.count("*BOUNDARY") == 1
    cload = [line for line in text.splitlines() if ", 3, " in line and line.startswith("N")]
    total = sum(float(line.split(",")[2]) for line in cload)
    assert abs(total) < 1e-6 * still_water_from_strips(STRIPS).displacement_t * 1000 * G_M_S2
    assert "*NODE PRINT, NSET=SUP_A, TOTALS=ONLY" in text


@pytest.mark.parametrize(
    "field, value",
    [("breadth_m", 0.0), ("deck_thickness_m", -0.01), ("poissons_ratio", 0.5)],
)
def test_bad_input_is_refused(field, value):
    data = {**BARGE.__dict__, field: value}
    with pytest.raises(ValueError):
        BoxBargeShellInput(**data)


def test_strips_must_end_at_the_barge_length():
    data = {**BARGE.__dict__, "length_m": 30.0}
    with pytest.raises(ValueError, match="length"):
        BoxBargeShellInput(**data)


def test_unbalanced_strips_are_refused():
    data = {**BARGE.__dict__, "strips": (LoadStrip(32.0, 40.0, 38.0),)}
    with pytest.raises(ValueError):
        build_box_barge_shell_model(BoxBargeShellInput(**data), 8, 4, 2)


def _bdf_cards(text: str, card: str) -> list[list[str]]:
    return [line.split(",") for line in text.splitlines() if line.startswith(card + ",")]


@pytest.mark.parametrize("mesh", MESHES)
def test_mystran_deck_is_the_calculix_model(mesh, tmp_path):
    """Same grids, shells, plate thicknesses, supports and loads as the .inp."""
    model = build_box_barge_shell_model(BARGE, *mesh)
    text = write_box_barge_bdf(model, tmp_path / "box_barge.bdf").read_text()

    grids = _bdf_cards(text, "GRID")
    assert len(grids) == len(model.nodes)
    xyz = np.array([[float(v) for v in g[3:6]] for g in grids])
    np.testing.assert_allclose(xyz, model.nodes, rtol=1e-7, atol=1e-9)

    quads = _bdf_cards(text, "CQUAD4")
    assert len(quads) == len(model.connectivity)
    by_id = {int(q[1]): q for q in quads}
    assert sorted(by_id) == list(range(1, len(model.connectivity) + 1))
    # Element i of the .inp is element i here, with the same node order (normal).
    for i, row in enumerate(model.connectivity):
        assert [int(g) for g in by_id[i + 1][3:7]] == [int(n) + 1 for n in row]

    pid_thickness = {int(p[1]): float(p[3]) for p in _bdf_cards(text, "PSHELL")}
    thickness = {"DECK": BARGE.deck_thickness_m, "BOTTOM": BARGE.bottom_thickness_m,
                 "SIDES": BARGE.side_thickness_m, "ENDS": BARGE.end_bulkhead_thickness_m}
    for plate, ids in model.element_sets.items():
        for e in ids:
            assert pid_thickness[int(by_id[e + 1][2])] == thickness[plate]

    assert _bdf_cards(text, "MAT1") == [["MAT1", "1", "2.06E+11", "", "0.3", "0.0"]]

    spc = {(int(s[3]), s[2]) for s in _bdf_cards(text, "SPC1")}
    expected = {(node + 1, "".join(str(d) for d in dofs)) for _, node, dofs in model.supports}
    assert spc == expected

    forces = _bdf_cards(text, "FORCE")
    fz = np.zeros(len(model.nodes))
    for f in forces:
        assert [float(v) for v in f[5:8]] == [0.0, 0.0, 1.0]
        fz[int(f[2]) - 1] += float(f[4])
    np.testing.assert_allclose(fz, model.nodal_force_z_n, rtol=1e-7, atol=1e-6)
    # Written to 8 significant figures, the loads still balance in force and moment.
    displacement_n = still_water_from_strips(STRIPS).displacement_t * 1000 * G_M_S2
    assert abs(fz.sum()) < 1e-7 * displacement_n
    assert abs((fz * model.nodes[:, 0]).sum()) < 1e-7 * displacement_n * BARGE.length_m


def test_mystran_deck_case_control_and_formulation(tmp_path):
    model = build_box_barge_shell_model(BARGE, 8, 4, 2)
    text = write_box_barge_bdf(model, tmp_path / "box_barge.bdf").read_text()
    lines = text.splitlines()
    assert lines[1:3] == ["SOL 101", "CEND"]
    for line in ("SPC = 1", "LOAD = 1", "DISP = ALL", "STRESS = ALL", "SPCFORCE = ALL",
                 "PARAM,QUAD4TYP,MITC4"):
        assert line in lines
    assert lines[-1] == "ENDDATA"


def test_mystran_deck_refuses_an_unknown_formulation(tmp_path):
    model = build_box_barge_shell_model(BARGE, 8, 4, 2)
    with pytest.raises(ValueError, match="quad4_type"):
        write_box_barge_bdf(model, tmp_path / "x.bdf", quad4_type="QUAD8")


# --- flat-bar longitudinals as beam members (#9477 slice 2) ---

from digitalmodel.naval_architecture.box_barge_shell_model import (  # noqa: E402
    FlatBarLongitudinal,
    flat_bar_stress_points,
    flat_bar_torsion_constant,
)

LONGS = (
    FlatBarLongitudinal("DECK", -2.0, 0.200, 0.012),
    FlatBarLongitudinal("DECK", 2.0, 0.200, 0.012),
    FlatBarLongitudinal("BOTTOM", 0.0, 0.250, 0.014),
)
STIFFENED = BoxBargeShellInput(**{**BARGE.__dict__, "longitudinals": LONGS})


def test_flat_bar_torsion_constant_matches_the_rectangle_series():
    """Roark rectangle: K = a b^3 [16/3 - 3.36 (b/a)(1 - b^4 / (12 a^4))], half sides."""
    a, b = 0.100, 0.006
    hand = a * b**3 * (16 / 3 - 3.36 * (b / a) * (1 - b**4 / (12 * a**4)))
    assert flat_bar_torsion_constant(0.200, 0.012) == pytest.approx(hand, rel=1e-12)
    assert flat_bar_torsion_constant(0.012, 0.200) == pytest.approx(hand, rel=1e-12)
    assert hand == pytest.approx(1.10845e-7, rel=1e-4)


def test_longitudinals_are_beams_along_their_ring_node():
    model = build_box_barge_shell_model(STIFFENED, 8, 4, 2)
    n_int = len(model.station_x_m) - 1
    assert model.beam_connectivity.shape == (len(LONGS) * n_int, 2)
    for k, bar in enumerate(LONGS):
        ids = model.beam_sets[f"LONG{k + 1}"]
        assert len(ids) == n_int
        rows = model.beam_connectivity[ids]
        z = BARGE.depth_m if bar.plate == "DECK" else 0.0
        for n0, n1 in rows:
            np.testing.assert_allclose(model.nodes[[n0, n1], 1], bar.y_m, atol=1e-12)
            np.testing.assert_allclose(model.nodes[[n0, n1], 2], z, atol=1e-12)
            assert model.nodes[n1, 0] > model.nodes[n0, 0]
        assert model.nodes[rows[0, 0], 0] == 0.0
        assert model.nodes[rows[-1, 1], 0] == BARGE.length_m


def test_section_adds_the_concentric_longitudinals():
    model = build_box_barge_shell_model(STIFFENED, 16, 8, 4)
    b, d = BARGE.breadth_m, BARGE.depth_m
    hand = section_properties(
        [
            SectionElement.horizontal("deck", b, BARGE.deck_thickness_m, d),
            SectionElement.horizontal("bottom", b, BARGE.bottom_thickness_m, 0.0),
            SectionElement.vertical("sides", d, 2 * BARGE.side_thickness_m, d / 2),
            SectionElement.vertical("deck longs", 0.200, 2 * 0.012, d),
            SectionElement.vertical("bottom long", 0.250, 0.014, 0.0),
        ],
        depth_m=d,
    )
    for key in ("area_m2", "neutral_axis_m", "inertia_m4", "sm_deck_m3", "sm_keel_m3"):
        assert model.section[key] == pytest.approx(hand[key], rel=1e-12), key
    assert model.section["area_m2"] == pytest.approx(
        build_box_barge_shell_model(BARGE, 16, 8, 4).section["area_m2"]
        + 2 * 0.200 * 0.012 + 0.250 * 0.014, rel=1e-12)


def test_a_longitudinal_off_the_mesh_is_refused():
    off = BoxBargeShellInput(**{**BARGE.__dict__,
                                "longitudinals": (FlatBarLongitudinal("DECK", 1.0, 0.2, 0.012),)})
    with pytest.raises(ValueError, match="node"):
        build_box_barge_shell_model(off, 8, 4, 2)  # deck nodes at y = -4, -2, 0, 2, 4
    build_box_barge_shell_model(off, 8, 8, 2)


@pytest.mark.parametrize(
    "bar",
    [("SIDES", 0.0, 0.2, 0.01), ("DECK", 4.0, 0.2, 0.01), ("DECK", 0.0, 0.0, 0.01),
     ("BOTTOM", 0.0, 0.2, float("nan"))],
)
def test_bad_longitudinals_are_refused(bar):
    with pytest.raises(ValueError):
        BoxBargeShellInput(**{**BARGE.__dict__, "longitudinals": (FlatBarLongitudinal(*bar),)})


def test_inp_file_has_b31_rect_sections_for_longitudinals(tmp_path):
    model = build_box_barge_shell_model(STIFFENED, 8, 4, 2)
    lines = write_box_barge_inp(model, tmp_path / "b.inp").read_text().splitlines()
    assert "*ELEMENT, TYPE=B31, ELSET=EBEAM_B31" in lines
    n_shell = len(model.connectivity)
    for k, bar in enumerate(LONGS):
        i = lines.index(f"*BEAM SECTION, ELSET=LONG{k + 1}, MATERIAL=STEEL, SECTION=RECT")
        assert lines[i + 1] == f"{bar.height_m}, {bar.thickness_m}"
        assert lines[i + 2] == "0.0, 0.0, 1.0"
        j = lines.index(f"*ELSET, ELSET=LONG{k + 1}")
        ids = [int(v) for v in lines[j + 1].split(", ")]
        assert ids == [n_shell + e + 1 for e in model.beam_sets[f"LONG{k + 1}"]]


def test_mystran_deck_has_cbar_and_pbar_for_longitudinals(tmp_path):
    model = build_box_barge_shell_model(STIFFENED, 8, 4, 2)
    text = write_box_barge_bdf(model, tmp_path / "b.bdf").read_text()
    n_shell = len(model.connectivity)
    bars = {int(c[1]): c for c in _bdf_cards(text, "CBAR")}
    assert sorted(bars) == list(range(n_shell + 1, n_shell + len(model.beam_connectivity) + 1))
    pbar = {int(p[1]): p for p in _bdf_cards(text, "PBAR")}
    for k, bar in enumerate(LONGS):
        h, t = bar.height_m, bar.thickness_m
        pids = {int(bars[n_shell + e + 1][2]) for e in model.beam_sets[f"LONG{k + 1}"]}
        assert len(pids) == 1
        p = pbar[pids.pop()]
        # I1 bends in the element x-y plane; y is global z (orientation 0, 0, 1).
        assert [float(v) for v in p[3:7]] == pytest.approx(
            [h * t, t * h**3 / 12, h * t**3 / 12, flat_bar_torsion_constant(h, t)], rel=1e-7)
        # Corner recovery points C, D, E, F on the PBAR continuation (element y, z).
        lines = text.splitlines()
        cont = lines[lines.index(",".join(p)) + 1].split(",")
        assert cont[0] == f"+P{p[1]}"
        assert [float(v) for v in cont[1:]] == pytest.approx(
            [h / 2, t / 2, h / 2, -t / 2, -h / 2, -t / 2, -h / 2, t / 2], rel=1e-7)
        assert flat_bar_stress_points(h, t)[0] == (h / 2, t / 2)
        for e in model.beam_sets[f"LONG{k + 1}"]:
            card = bars[n_shell + e + 1]
            assert [int(g) - 1 for g in card[3:5]] == list(model.beam_connectivity[e])
            assert [float(v) for v in card[5:8]] == [0.0, 0.0, 1.0]
    assert len(_bdf_cards(text, "CQUAD4")) == n_shell


def test_unstiffened_model_has_no_beams(tmp_path):
    model = build_box_barge_shell_model(BARGE, 8, 4, 2)
    assert model.beam_connectivity.shape == (0, 2)
    assert "B31" not in write_box_barge_inp(model, tmp_path / "a.inp").read_text()
    assert "CBAR" not in write_box_barge_bdf(model, tmp_path / "a.bdf").read_text()


# --- side flat-bar longitudinals (#9477 slice 2) ---

from digitalmodel.naval_architecture.box_barge_shell_model import (  # noqa: E402
    SideFlatBarLongitudinal,
)

SIDE_LONGS = (
    SideFlatBarLongitudinal("PORT", 1.5, 0.150, 0.010),
    SideFlatBarLongitudinal("STARBOARD", 1.5, 0.150, 0.010),
)
SIDE_STIFFENED = BoxBargeShellInput(**{**BARGE.__dict__, "longitudinals": LONGS + SIDE_LONGS})


def test_side_longitudinals_are_beams_along_their_side_ring_node():
    model = build_box_barge_shell_model(SIDE_STIFFENED, 8, 4, 2)
    n_int = len(model.station_x_m) - 1
    assert model.beam_connectivity.shape == (len(LONGS + SIDE_LONGS) * n_int, 2)
    for k, bar in enumerate(SIDE_LONGS, start=len(LONGS) + 1):
        rows = model.beam_connectivity[model.beam_sets[f"LONG{k}"]]
        y = BARGE.breadth_m / 2 * (1 if bar.side == "STARBOARD" else -1)
        for n0, n1 in rows:
            np.testing.assert_allclose(model.nodes[[n0, n1], 1], y, atol=1e-12)
            np.testing.assert_allclose(model.nodes[[n0, n1], 2], bar.z_m, atol=1e-12)
            assert model.nodes[n1, 0] > model.nodes[n0, 0]
        assert model.nodes[rows[0, 0], 0] == 0.0
        assert model.nodes[rows[-1, 1], 0] == BARGE.length_m


def test_section_adds_side_longitudinals_as_horizontal_webs():
    """A side flat bar's web is horizontal: own inertia h t^3 / 12 at its height z."""
    model = build_box_barge_shell_model(SIDE_STIFFENED, 16, 8, 4)
    b, d = BARGE.breadth_m, BARGE.depth_m
    hand = section_properties(
        [
            SectionElement.horizontal("deck", b, BARGE.deck_thickness_m, d),
            SectionElement.horizontal("bottom", b, BARGE.bottom_thickness_m, 0.0),
            SectionElement.vertical("sides", d, 2 * BARGE.side_thickness_m, d / 2),
            SectionElement.vertical("deck longs", 0.200, 2 * 0.012, d),
            SectionElement.vertical("bottom long", 0.250, 0.014, 0.0),
            SectionElement.horizontal("side longs", 2 * 0.150, 0.010, 1.5),
        ],
        depth_m=d,
    )
    for key in ("area_m2", "neutral_axis_m", "inertia_m4", "sm_deck_m3", "sm_keel_m3"):
        assert model.section[key] == pytest.approx(hand[key], rel=1e-12), key


def test_a_side_longitudinal_off_the_mesh_is_refused():
    off = BoxBargeShellInput(**{**BARGE.__dict__,
                                "longitudinals": (SideFlatBarLongitudinal("PORT", 1.0, 0.15, 0.01),)})
    with pytest.raises(ValueError, match="node"):
        build_box_barge_shell_model(off, 8, 4, 2)  # side nodes at z = 0, 1.5, 3
    build_box_barge_shell_model(off, 8, 4, 3)


@pytest.mark.parametrize(
    "bar",
    [("SIDES", 1.5, 0.15, 0.01), ("PORT", 0.0, 0.15, 0.01), ("PORT", 3.0, 0.15, 0.01),
     ("STARBOARD", 1.5, -0.15, 0.01), ("STARBOARD", float("inf"), 0.15, 0.01),
     ("PORT", 1.5, 4.5, 0.01)],
)
def test_bad_side_longitudinals_are_refused(bar):
    with pytest.raises(ValueError):
        BoxBargeShellInput(**{**BARGE.__dict__, "longitudinals": (SideFlatBarLongitudinal(*bar),)})


def test_side_longitudinal_sections_turn_the_web_horizontal(tmp_path):
    model = build_box_barge_shell_model(SIDE_STIFFENED, 8, 4, 2)
    lines = write_box_barge_inp(model, tmp_path / "s.inp").read_text().splitlines()
    for k, bar in enumerate(SIDE_STIFFENED.longitudinals, start=1):
        i = lines.index(f"*BEAM SECTION, ELSET=LONG{k}, MATERIAL=STEEL, SECTION=RECT")
        assert lines[i + 1] == f"{bar.height_m}, {bar.thickness_m}"
        side = isinstance(bar, SideFlatBarLongitudinal)
        assert lines[i + 2] == ("0.0, 1.0, 0.0" if side else "0.0, 0.0, 1.0")

    text = write_box_barge_bdf(model, tmp_path / "s.bdf").read_text()
    n_shell = len(model.connectivity)
    bars = {int(c[1]): c for c in _bdf_cards(text, "CBAR")}
    pbar = {int(p[1]): p for p in _bdf_cards(text, "PBAR")}
    for k, bar in enumerate(SIDE_LONGS, start=len(LONGS) + 1):
        h, t = bar.height_m, bar.thickness_m
        cards = [bars[n_shell + e + 1] for e in model.beam_sets[f"LONG{k}"]]
        assert all([float(v) for v in c[5:8]] == [0.0, 1.0, 0.0] for c in cards)
        p = pbar[int(cards[0][2])]
        # Orientation (0, 1, 0): element y is global y, so I2 = h t^3 / 12 bends vertically.
        assert [float(v) for v in p[3:7]] == pytest.approx(
            [h * t, t * h**3 / 12, h * t**3 / 12, flat_bar_torsion_constant(h, t)], rel=1e-7)


# --- flat-bar transverse frames (#9477 slice 2) ---

from digitalmodel.naval_architecture.box_barge_shell_model import (  # noqa: E402
    FlatBarTransverseFrame,
)

FRAMES = (
    FlatBarTransverseFrame(8.0, 0.300, 0.010),
    FlatBarTransverseFrame(16.0, 0.300, 0.010),
    FlatBarTransverseFrame(24.0, 0.300, 0.010),
)
FRAMED = BoxBargeShellInput(**{**SIDE_STIFFENED.__dict__, "frames": FRAMES})


def test_frames_are_closed_rings_of_beams_at_their_station():
    n_y, n_z = 4, 2
    model = build_box_barge_shell_model(FRAMED, 8, n_y, n_z)
    n_int = len(model.station_x_m) - 1
    n_ring = 2 * (n_y + n_z)
    n_long = len(SIDE_STIFFENED.longitudinals) * n_int
    assert model.beam_connectivity.shape == (n_long + len(FRAMES) * n_ring, 2)
    for k, frame in enumerate(FRAMES, start=1):
        flat = model.beam_connectivity[model.beam_sets[f"FRAME{k}_DB"]]
        side = model.beam_connectivity[model.beam_sets[f"FRAME{k}_SIDES"]]
        assert (len(flat), len(side)) == (2 * n_y, 2 * n_z)
        rows = np.vstack([flat, side])
        np.testing.assert_allclose(model.nodes[rows.ravel(), 0], frame.x_m, atol=1e-12)
        # Each ring node starts one beam and ends one: the ring is closed.
        assert sorted(rows[:, 0]) == sorted(rows[:, 1])
        assert len(set(rows[:, 0])) == n_ring
        # Deck and bottom beams run across (constant z); side beams run up (constant y).
        assert np.all(np.isclose(model.nodes[flat[:, 0], 2], model.nodes[flat[:, 1], 2]))
        assert np.all(np.isclose(model.nodes[side[:, 0], 1], model.nodes[side[:, 1], 1]))
        # Frame beams share the shell nodes; no node is added.
    assert len(model.nodes) == len(build_box_barge_shell_model(SIDE_STIFFENED, 8, n_y, n_z).nodes)


def test_frames_leave_the_hull_girder_section_and_loads_unchanged():
    """Frames are not continuous along the length, so the girder section excludes them."""
    framed = build_box_barge_shell_model(FRAMED, 16, 8, 4)
    plain = build_box_barge_shell_model(SIDE_STIFFENED, 16, 8, 4)
    for key in ("area_m2", "neutral_axis_m", "inertia_m4", "sm_deck_m3", "sm_keel_m3"):
        assert framed.section[key] == plain.section[key], key
    np.testing.assert_array_equal(framed.nodal_force_z_n, plain.nodal_force_z_n)
    np.testing.assert_array_equal(framed.station_x_m, plain.station_x_m)


def test_a_frame_off_a_station_is_refused():
    off = BoxBargeShellInput(**{**BARGE.__dict__, "frames": (FlatBarTransverseFrame(6.0, 0.3, 0.01),)})
    with pytest.raises(ValueError, match="station"):
        build_box_barge_shell_model(off, 8, 4, 2)  # stations every 4 m
    build_box_barge_shell_model(off, 16, 4, 2)  # stations every 2 m


@pytest.mark.parametrize(
    "frame",
    [(0.0, 0.3, 0.01), (32.0, 0.3, 0.01), (-1.0, 0.3, 0.01), (8.0, 0.0, 0.01),
     (8.0, 0.3, float("nan")), (8.0, 1.5, 0.01)],
)
def test_bad_frames_are_refused(frame):
    with pytest.raises(ValueError):
        BoxBargeShellInput(**{**BARGE.__dict__, "frames": (FlatBarTransverseFrame(*frame),)})


def test_frame_sections_in_both_decks(tmp_path):
    """Web normal to its plate: vertical on deck and bottom, horizontal on the sides."""
    model = build_box_barge_shell_model(FRAMED, 8, 4, 2)
    n_shell = len(model.connectivity)
    lines = write_box_barge_inp(model, tmp_path / "f.inp").read_text().splitlines()
    text = write_box_barge_bdf(model, tmp_path / "f.bdf").read_text()
    bars = {int(c[1]): c for c in _bdf_cards(text, "CBAR")}
    assert sorted(bars) == list(range(n_shell + 1, n_shell + len(model.beam_connectivity) + 1))
    pbar = {int(p[1]): p for p in _bdf_cards(text, "PBAR")}
    for k, frame in enumerate(FRAMES, start=1):
        h, t = frame.height_m, frame.thickness_m
        for part, orient in (("DB", "0.0, 0.0, 1.0"), ("SIDES", "0.0, 1.0, 0.0")):
            name = f"FRAME{k}_{part}"
            i = lines.index(f"*BEAM SECTION, ELSET={name}, MATERIAL=STEEL, SECTION=RECT")
            assert lines[i + 1] == f"{h}, {t}"
            assert lines[i + 2] == orient
            j = lines.index(f"*ELSET, ELSET={name}")
            assert [int(v) for v in lines[j + 1].split(", ")] == [
                n_shell + e + 1 for e in model.beam_sets[name]]
            cards = [bars[n_shell + e + 1] for e in model.beam_sets[name]]
            for c, e in zip(cards, model.beam_sets[name]):
                assert [int(g) - 1 for g in c[3:5]] == list(model.beam_connectivity[e])
                assert [float(v) for v in c[5:8]] == [float(v) for v in orient.split(", ")]
            p = pbar[int(cards[0][2])]
            assert [float(v) for v in p[3:7]] == pytest.approx(
                [h * t, t * h**3 / 12, h * t**3 / 12, flat_bar_torsion_constant(h, t)], rel=1e-7)


# --- plate-stiffener offset of the longitudinals (#9477 slice 2) ---

OFFSET = BoxBargeShellInput(**{**SIDE_STIFFENED.__dict__, "offset_longitudinals": True})


def _offset1(bar) -> float:
    """Reference line (plate midline) from the bar axis, in web heights, along the 1-direction.

    CalculiX 2.22 manual, 7.3 *BEAM SECTION: OFFSET 0.5 puts the reference line
    on the positive surface of the beam. The web starts at the plate face, half
    the plate thickness from the midline, and points away from the plate.
    """
    if isinstance(bar, SideFlatBarLongitudinal):
        t_plate, sign = BARGE.side_thickness_m, 1.0 if bar.side == "STARBOARD" else -1.0
    else:
        t_plate = BARGE.deck_thickness_m if bar.plate == "DECK" else BARGE.bottom_thickness_m
        sign = 1.0 if bar.plate == "DECK" else -1.0
    return sign * (0.5 + t_plate / (2 * bar.height_m))


def test_offset_longitudinals_sit_below_the_deck_and_above_the_bottom_in_the_section():
    model = build_box_barge_shell_model(OFFSET, 16, 8, 4)
    b, d = BARGE.breadth_m, BARGE.depth_m
    hand = section_properties(
        [
            SectionElement.horizontal("deck", b, BARGE.deck_thickness_m, d),
            SectionElement.horizontal("bottom", b, BARGE.bottom_thickness_m, 0.0),
            SectionElement.vertical("sides", d, 2 * BARGE.side_thickness_m, d / 2),
            # deck bar centroid: 3 - 0.006 - 0.100 = 2.894 m; bottom: 0.007 + 0.125 = 0.132 m
            SectionElement.vertical("deck longs", 0.200, 2 * 0.012, 2.894),
            SectionElement.vertical("bottom long", 0.250, 0.014, 0.132),
            # a side bar moves across, not up: its height stays z
            SectionElement.horizontal("side longs", 2 * 0.150, 0.010, 1.5),
        ],
        depth_m=d,
    )
    for key in ("area_m2", "neutral_axis_m", "inertia_m4", "sm_deck_m3", "sm_keel_m3"):
        assert model.section[key] == pytest.approx(hand[key], rel=1e-12), key
    concentric = build_box_barge_shell_model(SIDE_STIFFENED, 16, 8, 4).section
    assert model.section["area_m2"] == pytest.approx(concentric["area_m2"], rel=1e-12)
    assert model.section["inertia_m4"] < concentric["inertia_m4"]


def test_offset_longitudinals_write_offset1_in_web_heights(tmp_path):
    model = build_box_barge_shell_model(OFFSET, 8, 4, 2)
    lines = write_box_barge_inp(model, tmp_path / "o.inp").read_text().splitlines()
    hand = {1: 0.53, 2: 0.53, 3: -0.528, 4: -0.5 - 0.011 / 0.3, 5: 0.5 + 0.011 / 0.3}
    for k, bar in enumerate(OFFSET.longitudinals, start=1):
        assert _offset1(bar) == pytest.approx(hand[k], rel=1e-12)
        head = [line for line in lines if line.startswith(f"*BEAM SECTION, ELSET=LONG{k},")]
        assert len(head) == 1
        assert head[0].startswith(f"*BEAM SECTION, ELSET=LONG{k}, MATERIAL=STEEL, SECTION=RECT, OFFSET1=")
        assert float(head[0].rsplit("OFFSET1=", 1)[1]) == pytest.approx(hand[k], rel=1e-12)
    assert model.beam_offsets == {f"LONG{k}": pytest.approx(v) for k, v in hand.items()}


def test_concentric_longitudinals_write_no_offset(tmp_path):
    model = build_box_barge_shell_model(SIDE_STIFFENED, 8, 4, 2)
    assert model.beam_offsets == {}
    assert "OFFSET" not in write_box_barge_inp(model, tmp_path / "c.inp").read_text()


def test_mystran_deck_refuses_offset_longitudinals(tmp_path):
    model = build_box_barge_shell_model(OFFSET, 8, 4, 2)
    with pytest.raises(ValueError, match="offset"):
        write_box_barge_bdf(model, tmp_path / "o.bdf")
    assert not (tmp_path / "o.bdf").exists()


def test_offset_longitudinals_with_concentric_frames_are_refused():
    with pytest.raises(ValueError, match="frame"):
        BoxBargeShellInput(**{**FRAMED.__dict__, "offset_longitudinals": True})


# --- plate-stiffener offset of the transverse frames (#9477 slice 2) ---

OFFSET_FRAMED = BoxBargeShellInput(
    **{**FRAMED.__dict__, "offset_longitudinals": True, "offset_frames": True})
# frame web 0.300 m on deck 0.012, bottom 0.014 and sides 0.011 m (hand values)
FRAME_OFFSET1 = {"DECK": 0.5 + 0.006 / 0.3, "BOTTOM": -(0.5 + 0.007 / 0.3),
                 "STBD": 0.5 + 0.0055 / 0.3, "PORT": -(0.5 + 0.0055 / 0.3)}


def test_offset_frames_split_each_ring_into_four_plate_sets():
    n_y, n_z = 4, 2
    model = build_box_barge_shell_model(OFFSET_FRAMED, 8, n_y, n_z)
    concentric = build_box_barge_shell_model(FRAMED, 8, n_y, n_z)
    nodes = model.nodes
    for k in range(1, len(FRAMES) + 1):
        rows = {p: model.beam_connectivity[model.beam_sets[f"FRAME{k}_{p}"]]
                for p in FRAME_OFFSET1}
        assert {p: len(r) for p, r in rows.items()} == {
            "DECK": n_y, "BOTTOM": n_y, "STBD": n_z, "PORT": n_z}
        assert np.allclose(nodes[rows["DECK"].ravel(), 2], OFFSET_FRAMED.depth_m)
        assert np.allclose(nodes[rows["BOTTOM"].ravel(), 2], 0.0)
        assert np.allclose(nodes[rows["STBD"].ravel(), 1], OFFSET_FRAMED.breadth_m / 2)
        assert np.allclose(nodes[rows["PORT"].ravel(), 1], -OFFSET_FRAMED.breadth_m / 2)
        # the same ring beams as the concentric model, only regrouped
        same = np.vstack([concentric.beam_connectivity[concentric.beam_sets[f"FRAME{k}_{p}"]]
                          for p in ("DB", "SIDES")])
        assert sorted(map(tuple, np.vstack(list(rows.values())))) == sorted(map(tuple, same))
        assert f"FRAME{k}_DB" not in model.beam_sets
    assert len(model.beam_connectivity) == len(concentric.beam_connectivity)


def test_offset_frames_write_signed_offset1_in_web_heights(tmp_path):
    model = build_box_barge_shell_model(OFFSET_FRAMED, 8, 4, 2)
    lines = write_box_barge_inp(model, tmp_path / "f.inp").read_text().splitlines()
    orient = {"DECK": "0.0, 0.0, 1.0", "BOTTOM": "0.0, 0.0, 1.0",
              "STBD": "0.0, 1.0, 0.0", "PORT": "0.0, 1.0, 0.0"}
    for k in range(1, len(FRAMES) + 1):
        for part, hand in FRAME_OFFSET1.items():
            name = f"FRAME{k}_{part}"
            head = [i for i, line in enumerate(lines)
                    if line.startswith(f"*BEAM SECTION, ELSET={name},")]
            assert len(head) == 1
            assert float(lines[head[0]].rsplit("OFFSET1=", 1)[1]) == pytest.approx(hand, rel=1e-12)
            assert lines[head[0] + 2] == orient[part]
            assert model.beam_offsets[name] == pytest.approx(hand, rel=1e-12)


def test_offset_frames_leave_the_hull_girder_section_unchanged():
    offset = build_box_barge_shell_model(OFFSET_FRAMED, 16, 8, 4)
    plain = build_box_barge_shell_model(OFFSET, 16, 8, 4)
    for key in ("area_m2", "neutral_axis_m", "inertia_m4", "sm_deck_m3", "sm_keel_m3"):
        assert offset.section[key] == plain.section[key], key


def test_mystran_deck_refuses_offset_frames(tmp_path):
    unstiffened = BoxBargeShellInput(**{**BARGE.__dict__, "frames": FRAMES, "offset_frames": True})
    model = build_box_barge_shell_model(unstiffened, 8, 4, 2)
    assert set(model.beam_offsets) == {f"FRAME{k}_{p}" for k in (1, 2, 3) for p in FRAME_OFFSET1}
    with pytest.raises(ValueError, match="offset"):
        write_box_barge_bdf(model, tmp_path / "f.bdf")


@pytest.mark.parametrize(
    "change",
    [{"offset_frames": True},                                   # frames offset, longitudinals not
     {"offset_frames": "yes", "offset_longitudinals": True},
     ],
)
def test_mixed_or_bad_frame_offsets_are_refused(change):
    with pytest.raises(ValueError, match="offset"):
        BoxBargeShellInput(**{**FRAMED.__dict__, **change})


def test_offset_frames_without_frames_are_refused():
    with pytest.raises(ValueError, match="frame"):
        BoxBargeShellInput(**{**OFFSET.__dict__, "offset_frames": True})
