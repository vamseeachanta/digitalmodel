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
