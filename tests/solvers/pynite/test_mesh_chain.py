"""PyNite chain fed with the CalculiX chain's mesh input (#4180)."""

import math

import numpy as np
import pytest

from digitalmodel.solvers.pynite import portal_benchmark as pb

pytest.importorskip("Pynite")

from digitalmodel.solvers.pynite.mesh_chain import solve_frame_mesh  # noqa: E402

SECTION = dict(E=pb.YOUNG, G=pb.YOUNG / (2 * (1 + pb.POISSON)), A=pb.SIDE**2,
               Iy=pb.SIDE**4 / 12, Iz=pb.SIDE**4 / 12, J=0.1406 * pb.SIDE**4)
FIXED = (True,) * 6


def portal_mesh(per_member=2, order="calculix"):
    """The benchmark portal as ``write_calculix`` meshes it: Line 3 rows, zero-based sets."""
    corners = np.array(list(pb.KEY_NODES.values()))
    steps = np.arange(1, 2 * per_member + 1) / (2 * per_member)
    points = [corners[:1]] + [a + np.outer(steps, b - a) for a, b in zip(corners, corners[1:])]
    nodes = np.c_[np.vstack(points), np.zeros(8 * per_member + 1)]
    rows = np.array([[2 * i, 2 * i + 1, 2 * i + 2] for i in range(4 * per_member)])
    if order == "gmsh":
        rows = rows[:, [0, 2, 1]]
    sets = {k: [2 * per_member * i] for i, k in enumerate(pb.KEY_NODES)}
    sets["BASES"] = [0, 8 * per_member]
    return nodes, {"Line 3": {"connectivity": rows}}, sets


def solve(nodes, elements, sets, **kw):
    loads = kw.pop("loads", [("K1", "FX", pb.SWAY_LOAD), ("M", "FY", pb.MID_LOAD)])
    return solve_frame_mesh(nodes, elements, sets, {"BASES": FIXED}, loads,
                            **{**SECTION, **kw})


@pytest.mark.parametrize("order", ["calculix", "gmsh"])
def test_calculix_mesh_matches_frame_chain_and_recorded_calculix(order):
    nodes, elements, sets = portal_mesh(order=order)
    out = solve(nodes, elements, sets, beam_node_order=order)
    direct = pb.solve_pynite()
    disp = out["fields"]["displacements"]
    for name in pb.REPORTED:
        node = sets[name][0] + 1  # INP / FRD node number
        assert (disp[node]["dx"], disp[node]["dy"]) == pytest.approx(direct[name], rel=1e-9)
        for i, axis in enumerate(("dx", "dy")):
            ref = pb.CALCULIX_2_21[name][i]
            assert abs(disp[node][axis] - ref) / abs(ref) <= pb.TOLERANCE
    assert out["solver"] == "PyNiteFEA"
    assert set(disp) == set(range(1, len(nodes) + 1))
    assert out["max_displacement"] == max(v["magnitude"] for v in disp.values())


def test_reaction_total_balances_loads_in_parser_layout():
    out = solve(*portal_mesh())
    (total,) = out["reactions"]
    assert total["set"] == "BASES"
    assert total["fx"] == pytest.approx(-pb.SWAY_LOAD, rel=1e-9)
    assert total["fy"] == pytest.approx(-pb.MID_LOAD, rel=1e-9)
    assert abs(total["fz"]) <= 1e-9 * pb.SWAY_LOAD


def test_line2_cantilever_matches_closed_form_and_set_load_acts_per_node():
    """Tip v = P L^3 / (3 E I); a load on a two-node set acts at each node (2 P total)."""
    L, P, EI = 8.0, 16e3, SECTION["E"] * SECTION["Iz"]
    nodes = np.array([[0.0, 0, 0], [L / 2, 0, 0], [L, 0, 0]])
    rows = np.array([[0, 1], [1, 2]], dtype=np.int32)
    sets = {"ROOT": [np.int32(0)], "TIP": [2], "MIDTIP": [1, 2]}
    out = solve_frame_mesh(nodes, {"Line 2": {"connectivity": rows}}, sets,
                           {"ROOT": FIXED}, [("TIP", "FY", -P)], **SECTION)
    assert out["fields"]["displacements"][3]["dy"] == pytest.approx(-P * L**3 / (3 * EI), rel=1e-9)
    both = solve_frame_mesh(nodes, {"Line 2": {"connectivity": rows}}, sets,
                            {"ROOT": FIXED}, [("MIDTIP", "FY", -P)], **SECTION)
    assert both["reactions"][0]["fy"] == pytest.approx(2 * P, rel=1e-9)
    rot = both["fields"]["rotations"][3]
    assert set(rot) == {"rx", "ry", "rz"} and math.isfinite(rot["rz"])


@pytest.mark.parametrize("bad", [np.nan, np.inf, True, 1 + 2j, None, "1.0",
                                 np.timedelta64(1, "s"), np.datetime64("2026-01-01")])
def test_refuses_bad_coordinate(bad):
    nodes, elements, sets = portal_mesh()
    cells = nodes.astype(object)
    cells[1, 0] = bad
    with pytest.raises((TypeError, ValueError)):
        solve(cells, elements, sets)


def test_refuses_masked_or_misshaped_nodes():
    nodes, elements, sets = portal_mesh()
    masked = np.ma.masked_array(nodes, mask=np.zeros_like(nodes, dtype=bool))
    masked.mask[1, 0] = True
    for bad in (masked, nodes[:, :2], np.empty((0, 3))):
        with pytest.raises((TypeError, ValueError)):
            solve(bad, elements, sets)


@pytest.mark.parametrize("elements", [
    {}, {"Triangle 3": {"connectivity": np.array([[0, 1, 2]])}},
    {"Line 2": {"connectivity": np.array([[0, 1, 2]])}},
    {"Line 3": {"connectivity": np.array([[0.0, 1.0, 2.0]])}},
    {"Line 3": {"connectivity": np.array([[True, False, True]])}},
    {"Line 3": {"connectivity": np.array([[0, 1, 17]])}},
    {"Line 3": {"connectivity": np.array([[-1, 0, 1]])}},
    {"Line 3": {"connectivity": np.empty((0, 3), dtype=int)}},
    {"Line 3": [[0, 1, 2]]},
    {"Line 3": {"connectivity": np.array([[0, 2, 0]])}},
    {"Line 3": {}},
])
def test_refuses_bad_elements(elements):
    nodes, _, sets = portal_mesh()
    with pytest.raises((TypeError, ValueError)):
        solve(nodes, elements, sets)


@pytest.mark.parametrize("ids", [[True], [17], [-1], [1.0], [np.nan], [], [None]])
def test_refuses_bad_node_set(ids):
    nodes, elements, sets = portal_mesh()
    with pytest.raises((TypeError, ValueError)):
        solve(nodes, elements, {**sets, "K1": ids})


def test_refuses_absent_sets_and_double_support():
    nodes, elements, sets = portal_mesh()
    with pytest.raises(ValueError, match="absent node set"):
        solve(nodes, elements, sets, loads=[("NOPE", "FX", 1.0)])
    with pytest.raises(ValueError, match="absent node set"):
        solve_frame_mesh(nodes, elements, sets, {"NOPE": FIXED}, [], **SECTION)
    with pytest.raises(ValueError, match="support sets"):
        solve_frame_mesh(nodes, elements, {**sets, "B1": [0]},
                         {"BASES": FIXED, "B1": FIXED}, [], **SECTION)
    with pytest.raises(ValueError, match="beam_node_order"):
        solve(nodes, elements, sets, beam_node_order="abaqus")


@pytest.mark.parametrize("bad", [np.nan, True, np.bool_(True), None, 1j, "1", -1.0, 0.0])
def test_refuses_bad_load_and_section_values(bad):
    nodes, elements, sets = portal_mesh()
    with pytest.raises((TypeError, ValueError)):
        solve(nodes, elements, sets, A=bad)
    if not (isinstance(bad, float) and math.isfinite(bad)):
        with pytest.raises((TypeError, ValueError)):
            solve(nodes, elements, sets, loads=[("K1", "FX", bad)])


def test_free_midpoint_of_unused_node_is_a_mechanism():
    nodes, elements, sets = portal_mesh()
    extra = np.vstack([nodes, [[1.0, 1.0, 0.0]]])
    with pytest.raises(ValueError, match="mechanism"):
        solve(extra, elements, sets)


CANTILEVER = np.array([[0.0, 0, 0], [4.0, 0, 0], [8.0, 0, 0]])
TIP_LOAD = 16.0


def cantilever(rows, order="calculix"):
    return solve_frame_mesh(CANTILEVER, {"Line 3": {"connectivity": rows}},
                            {"ROOT": [0], "TIP": [2]}, {"ROOT": FIXED},
                            [("TIP", "FY", -TIP_LOAD)], beam_node_order=order, **SECTION)


@pytest.mark.parametrize("order, rows", [
    ("calculix", [[0, 2, 0], [0, 1, 2]]), ("calculix", [[0, 1, 2], [2, 2, 1]]),
    ("gmsh", [[0, 0, 2], [0, 2, 1]]), ("gmsh", [[0, 2, 1], [1, 2, 1]]),
])
def test_line3_row_needs_three_distinct_nodes_in_both_orders(order, rows):
    """ccx 2.21 refuses B32 ``1, 1, 3, 1`` (gen3dnor: beam tangent below 1e-10).

    Before the fix the calculix-order row ``[0, 2, 0]`` was solved as a doubled member
    (section E = 200e3, I = 1000 of the after-merge read):
    tip dy -4.551e-06 instead of P L^3 / (3 E I) = 16 * 512 / (3 * 2e8) = 1.3653e-05.
    """
    with pytest.raises(ValueError, match="three distinct node IDs"):
        cantilever(rows, order)


@pytest.mark.parametrize("order, rows", [("calculix", [[0, 1, 2]]), ("gmsh", [[0, 2, 1]])])
def test_line3_cantilever_matches_closed_form(order, rows):
    EI = SECTION["E"] * SECTION["Iz"]
    tip = cantilever(np.asarray(rows, dtype=np.uint64), order)["fields"]["displacements"][3]["dy"]
    assert tip == pytest.approx(-TIP_LOAD * 8.0**3 / (3 * EI), rel=1e-9)


@pytest.mark.parametrize("rows", [
    np.ma.array([[0, 1, 2]], mask=[[0, 1, 0]]),
    [np.ma.array([0, 1, 2], mask=[0, 1, 0])],
    np.array([[0, 1, 2]], dtype="m8[s]"),
    np.array([[0, 1, 2]], dtype=object),
    np.array([[0.0, 1.0, np.nan]]),
    np.array([[0, 1, 2]], dtype=np.bool_),
    [[0, 1, None]],
    [["0", "1", "2"]],
])
def test_refuses_masked_time_and_nonnumeric_line3_ids(rows):
    with pytest.raises((TypeError, ValueError)):
        cantilever(rows)


def test_group_without_connectivity_is_a_value_error():
    nodes, _, sets = portal_mesh()
    with pytest.raises(ValueError, match="connectivity"):
        solve(nodes, {"Line 3": {"rows": [[0, 1, 2]]}}, sets)
