"""J-tube and I-tube pull-in tension as lookup tables (P14 module 13).

Small grids run in a few seconds. The hand-calculated cells are worked in
docs/lookup/jtube/README.md. The Deckhand cells are outputs of the MCP tool
``jtube_pull_in`` recorded in data/jtube_deckhand_cells.json.
"""

from __future__ import annotations

import decimal
import json
import math
import random
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import check
from digitalmodel.lookup import jtube as jt
from digitalmodel.marine_ops.installation.jtube_pull_in import (
    Arc,
    Declared,
    LineSection,
    Straight,
    jtube_pull_in,
)

DATA = Path(__file__).parent / "data" / "jtube_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "jtube" / "summary.json"

SMALL = {
    "jtube": {
        "bend_angle_deg": [1.0, 30.0, 90.0],
        "bend_radius_m": [1.0, 10.0, 300.0],
        "mu": [0.0, 0.25, 2.0],
        "w_kn_m": [0.0, 1.0, 20.0],
        "tube_length_m": [1.0, 1000.0],
        "back_tension_kn": [0.0, 1.0, 10000.0],
    },
    "jtube_buoyant": {
        "bend_angle_deg": [5.0, 90.0],
        "bend_radius_m": [3.0, 30.0],
        "mu": [0.0, 0.5, 2.0],
        "w_kn_m": [-5.0, -0.01],
        "tube_length_m": [1.0, 200.0],
        "back_tension_kn": [0.0, 10.0, 1000.0],
    },
    "itube": {
        "inclination_deg": [0.0, 45.0, 90.0],
        "mu": [0.0, 0.25, 2.0],
        "w_kn_m": [0.0, 1.0, 20.0],
        "tube_length_m": [1.0, 1000.0],
        "back_tension_kn": [0.0, 100.0],
    },
}


@pytest.fixture(scope="module")
def small():
    return {n: jt.build_table(n, SMALL[n], refine=False) for n in jt.TABLES}


def _row(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


@pytest.mark.parametrize("name", jt.TABLES)
def test_small_grid_keeps_every_invariant(small, name):
    report = check(small[name], jt.invariants(name))
    assert report.ok, [(v.invariant, v.cells, v.detail) for v in report.violations[:5]]
    assert all(n > 0 for n in report.checked.values()), report.checked


def test_buoyant_small_grid_has_both_regimes(small):
    flags = {r["refused"] for r in small["jtube_buoyant"]}
    assert flags == {True, False}


# Hand calculations (README, section "Hand checks").
HAND = [
    ("jtube", dict(bend_angle_deg=90.0, bend_radius_m=10.0, mu=0.25, w_kn_m=0.0,
                   tube_length_m=50.0, back_tension_kn=100.0), 148.097267),
    ("jtube", dict(bend_angle_deg=45.0, bend_radius_m=10.0, mu=0.0, w_kn_m=1.0,
                   tube_length_m=50.0, back_tension_kn=10.0), 67.071068),
    ("jtube", dict(bend_angle_deg=90.0, bend_radius_m=3.0, mu=0.25, w_kn_m=1.0,
                   tube_length_m=50.0, back_tension_kn=100.0), 200.605724),
    ("jtube", dict(bend_angle_deg=90.0, bend_radius_m=10.0, mu=0.5, w_kn_m=5.0,
                   tube_length_m=50.0, back_tension_kn=1.0), 325.298790),
    ("itube", dict(inclination_deg=60.0, mu=0.25, w_kn_m=1.0, tube_length_m=200.0,
                   back_tension_kn=100.0), 298.205081),
    ("itube", dict(inclination_deg=0.0, mu=1.0, w_kn_m=20.0, tube_length_m=10.0,
                   back_tension_kn=0.0), 200.0),
]


@pytest.mark.parametrize("name,point,hand", HAND)
def test_hand_calculations(name, point, hand):
    table = jt.build_table(name, {a: [v] for a, v in point.items()}, refine=False)
    assert len(table) == 1
    assert table[0]["top_tension_kn"] == pytest.approx(hand, rel=1e-8, abs=0)


def test_hand_switch_point():
    # H4: extrados from the bellmouth, switch where T / R = w cos(phi), then intrados.
    row = jt.jtube_cell(90.0, 10.0, 0.5, 5.0, 50.0, 1.0)
    assert row["extrados_contact"] and row["contact_switch"]
    assert row["switch_inclination_deg"] == pytest.approx(50.551968, rel=1e-7, abs=0)
    assert row["bend_end_tension_kn"] == pytest.approx(75.298790, rel=1e-7, abs=0)


def test_hand_buoyant_refusal():
    row = jt.jtube_cell(90.0, 3.0, 0.1, -1.0, 200.0, 10.0, allow_refusal=True)
    assert row["refused"] and math.isnan(row["top_tension_kn"])
    with pytest.raises(ValueError, match="compression"):
        jt.jtube_cell(90.0, 3.0, 0.1, -1.0, 200.0, 10.0)


def test_closed_form_matches_independent_ode():
    rng = random.Random(194)
    for _ in range(25):
        p = dict(bend_angle_deg=rng.uniform(0.5, 90.0),
                 bend_radius_m=math.exp(rng.uniform(0.0, math.log(1000.0))),
                 mu=rng.uniform(0.0, 2.0), w_kn_m=rng.choice([0.0, rng.uniform(0.0, 20.0)]),
                 tube_length_m=rng.uniform(1.0, 1000.0),
                 back_tension_kn=rng.choice([0.0, rng.uniform(0.0, 1000.0)]))
        ode = jt.ode_top_tension(**p, steps=4000)["top_tension_kn"]
        assert jt.jtube_cell(**p)["top_tension_kn"] == pytest.approx(ode, rel=1e-6, abs=1e-9), p


def test_tension_scales_with_back_tension_and_weight_together():
    # The balance is homogeneous of degree 1 in (T, w): doubling both doubles T.
    a = jt.jtube_cell(70.0, 10.0, 0.4, 2.0, 30.0, 3.0)["top_tension_kn"]
    b = jt.jtube_cell(70.0, 10.0, 0.4, 4.0, 30.0, 6.0)["top_tension_kn"]
    assert b == pytest.approx(2 * a, rel=1e-12, abs=0)


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 12
    assert doc["server"]["commit"]
    for c in doc["cells"]:
        name, point = c["table"], c["inputs"]
        table = jt.build_table(name, {a: [v] for a, v in point.items()}, refine=False)
        row = table[0]
        if c["refused"]:
            assert row["refused"] and "compression" in c["refused"]
            continue
        scale = max(abs(c["top_tension_kn"]), 1.0)
        assert abs(row["top_tension_kn"] - c["top_tension_kn"]) <= 1e-12 * scale
        for col, key in (("weight_kn", "submerged_weight"),
                         ("straight_friction_kn", "straight_friction"),
                         ("bend_friction_kn", "bend_friction")):
            assert abs(row[col] - c["components_kn"][key]) <= 1e-12 * scale, (name, point, col)
        if c["bend_contact"]:
            assert row["extrados_contact"] == c["bend_contact"][0]["extrados_contact"]


def test_deckhand_arguments_reach_the_module_unchanged():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    for c in doc["cells"]:
        a = c["tool_args"]
        path = [Straight(s["length_m"], math.radians(s["inclination_deg"])) if s["kind"] == "straight"
                else Arc(s["radius_m"], math.radians(s["start_inclination_deg"]),
                         math.radians(s["end_inclination_deg"])) for s in a["path"]]
        line = [LineSection(s["name"], s["length_m"], s["submerged_weight_kn_m"]) for s in a["line"]]
        kw = dict(friction=Declared(a["friction_coefficient"], a["friction_basis"]),
                  back_tension_kn=Declared(a["back_tension_kn"], a["back_tension_basis"]),
                  radial_clearance_m=Declared(a["radial_clearance_m"], a["radial_clearance_basis"]))
        if c["refused"]:
            with pytest.raises(ValueError, match="compression"):
                jtube_pull_in(path, line, **kw)
            continue
        top = jtube_pull_in(path, line, **kw)["top_tension_kn"]
        assert top == pytest.approx(c["top_tension_kn"], rel=1e-12, abs=1e-12)


def test_refinement_adds_nodes_at_the_contact_switch():
    t = jt.build_table("jtube", {"bend_angle_deg": [90.0], "bend_radius_m": [10.0], "mu": [0.3],
                                 "w_kn_m": [5.0], "tube_length_m": [1.0],
                                 "back_tension_kn": [0.0, 1000.0]}, max_cells=50)
    assert t.meta["refine_passes"] >= 1 and len(t.axes["back_tension_kn"]) > 2
    # Extrados at the bellmouth while T0 / R < w, i.e. T0 < 50 kN; nodes close in on it.
    below = max(r["back_tension_kn"] for r in t if r["extrados_contact"])
    above = min(r["back_tension_kn"] for r in t if not r["extrados_contact"])
    assert below < 50.0 <= above and above - below < 1000.0 / 8


def test_numpy_scalars_give_the_float_result():
    a = jt.jtube_cell(np.int64(90), np.int32(10), np.float32(0.5), np.int64(5), np.int64(50),
                      np.int8(1))
    b = jt.jtube_cell(90.0, 10.0, 0.5, 5.0, 50.0, 1.0)
    assert a["top_tension_kn"] == b["top_tension_kn"]
    c = jt.itube_cell(np.uint8(60), np.float64(0.25), np.int16(1), np.uint16(200), np.int64(100))
    assert c["top_tension_kn"] == pytest.approx(298.2050807568877, rel=1e-12, abs=0)


_NOT_REAL = [np.True_, np.False_, np.array(True), "0.5", np.complex128(0.5 + 1j), 0.5 + 0j,
             np.timedelta64(1), decimal.Decimal("0.5"), None]


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, np.float64("nan"), True]
                         + _NOT_REAL)
def test_cells_refuse_non_finite_and_bool(bad):
    with pytest.raises(ValueError):
        jt.jtube_cell(90.0, 10.0, bad, 1.0, 10.0, 1.0)
    with pytest.raises(ValueError):
        jt.itube_cell(60.0, 0.25, 1.0, 10.0, bad)


def test_cells_accept_numpy_reals_with_the_plain_float_value():
    J = dict(bend_angle_deg=60.0, bend_radius_m=10.0, mu=0.25, w_kn_m=1.0, tube_length_m=50.0,
             back_tension_kn=100.0)
    half = jt.jtube_cell(**dict(J, mu=np.float32(0.5)))["top_tension_kn"]
    one = jt.jtube_cell(**dict(J, mu=np.int32(1)))["top_tension_kn"]
    assert half == jt.jtube_cell(**dict(J, mu=0.5))["top_tension_kn"]
    assert one == jt.jtube_cell(**dict(J, mu=1.0))["top_tension_kn"]
    assert half == pytest.approx(226.33312895, abs=1e-8)
    assert one == pytest.approx(339.21366036, abs=1e-8)


def test_zero_and_out_of_range_inputs():
    # Zero weight, friction and back tension: no tension anywhere.
    assert jt.jtube_cell(90.0, 10.0, 0.0, 0.0, 10.0, 0.0)["top_tension_kn"] == 0.0
    assert jt.itube_cell(0.0, 0.0, 0.0, 10.0, 0.0)["top_tension_kn"] == 0.0
    for bad_angle in (0.0, -10.0, 90.5):
        with pytest.raises(ValueError, match="bend_angle_deg"):
            jt.jtube_cell(bad_angle, 10.0, 0.3, 1.0, 10.0, 1.0)
    with pytest.raises(ValueError):  # the module refuses a zero radius
        jt.jtube_cell(90.0, 0.0, 0.3, 1.0, 10.0, 1.0)
    with pytest.raises(ValueError):  # and a zero-length straight
        jt.jtube_cell(90.0, 10.0, 0.3, 1.0, 0.0, 1.0)
    with pytest.raises(ValueError):  # and negative friction
        jt.itube_cell(45.0, -0.1, 1.0, 10.0, 1.0)
    with pytest.raises(ValueError, match="inclination_deg"):
        jt.itube_cell(181.0, 0.1, 1.0, 10.0, 1.0)


def test_lookup_tension_checks_its_point(small):
    t = small["itube"]
    node = jt.lookup_tension(t, inclination_deg=np.int64(45), mu=np.float32(0.25), w_kn_m=1,
                             tube_length_m=1000, back_tension_kn=100)
    assert node.trusted
    assert node.values["top_tension_kn"] == _row(
        t, dict(inclination_deg=45.0, mu=0.25, w_kn_m=1.0, tube_length_m=1000.0,
                back_tension_kn=100.0))["top_tension_kn"]
    for bad in (math.nan, math.inf, True, *_NOT_REAL):
        with pytest.raises(ValueError):
            jt.lookup_tension(t, inclination_deg=bad, mu=0.25, w_kn_m=1, tube_length_m=10,
                              back_tension_kn=1)
    with pytest.raises(KeyError):
        jt.lookup_tension(t, inclination_deg=45, mu=0.25, w_kn_m=1, tube_length_m=10)
    with pytest.raises(TypeError):
        jt.lookup_tension(t, inclination_deg=45, mu=0.25, w_kn_m=1, tube_length_m=10,
                          back_tension_kn=1, bend_radius_m=3)
    with pytest.raises(ValueError, match="not numeric outputs"):
        jt.lookup_tension(t, ["refused"], inclination_deg=45, mu=0.25, w_kn_m=1,
                          tube_length_m=10, back_tension_kn=1)
    out = jt.lookup_tension(t, inclination_deg=45, mu=3.0, w_kn_m=1, tube_length_m=10,
                            back_tension_kn=1)
    assert out.outside_grid == ["mu"] and not out.trusted


def test_build_table_refuses_unknown_names():
    with pytest.raises(ValueError, match="name must be one of"):
        jt.build_table("stube")
    with pytest.raises(ValueError, match="not axes"):
        jt.build_table("itube", {"bend_radius_m": [3.0]})


def test_summary_is_consistent_with_the_axes_and_spot_cells():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert doc["violations_total"] == 0
    assert doc["cells_base_total"] == sum(math.prod(len(v) for v in jt.AXES[n].values())
                                          for n in jt.TABLES)
    total = 0
    rng = random.Random(23)
    for name in jt.TABLES:
        tab = doc["tables"][name]
        values = tab["refined"]["axis_values"]
        assert tab["refined"]["cells"] == math.prod(len(v) for v in values.values())
        assert all(set(jt.AXES[name][a]) <= set(v) for a, v in values.items())
        assert all(n == 0 for n in tab["refined"]["violations"].values())
        total += tab["refined"]["cells"]
        # Re-evaluate a few refined nodes and their neighbours along mu and back tension.
        for _ in range(10):
            p = {a: rng.choice(v) for a, v in values.items()}
            func = jt.itube_cell if name == "itube" else jt.jtube_cell
            kw = {"allow_refusal": True} if name == "jtube_buoyant" else {}
            base = func(**p, **kw)["top_tension_kn"]
            for ax in ("mu", "back_tension_kn"):
                higher = [v for v in values[ax] if v > p[ax]]
                if higher and not math.isnan(base):
                    q = {**p, ax: higher[0]}
                    up = func(**q, **kw)["top_tension_kn"]
                    assert math.isnan(up) is False and up >= base * (1 - 1e-12)
    assert doc["cells_refined_total"] == total
    assert doc["deckhand"]["max_diff_over_top_tension"] < 1e-12
    assert doc["deckhand"]["refusals_match"] and doc["deckhand"]["contact_sides_match"]
    assert all(v == 0 for v in doc["probes"]["breaks"].values())
    assert doc["deckhand"]["all_finite"]
    for name in jt.TABLES:
        d = doc["tables"][name]["timing"]["refusal_disagreements"]
        assert d["trusted_finite_direct_refused"] == 0 and d["trusted_nan_direct_finite"] == 0


# Review round 2 regressions.
def _build_script():
    import importlib.util
    path = Path(__file__).resolve().parents[2] / "scripts" / "lookup" / "build_jtube_table.py"
    spec = importlib.util.spec_from_file_location("build_jtube_table", path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


BUOY = dict(bend_radius_m=30, mu=0.25, w_kn_m=-5, tube_length_m=1, back_tension_kn=100)


@pytest.fixture(scope="module")
def buoy_two():
    grid = {k: [v] for k, v in BUOY.items()}
    return jt.build_table("jtube_buoyant", dict(grid, bend_angle_deg=[60, 75]), refine=False)


@pytest.mark.parametrize("angle", [67.5, np.float32(67.5), np.int32(68), np.int64(70)])
def test_buoyant_refusal_inside_accepted_cell_is_not_trusted(buoy_two, angle):
    # Both corners accepted (0.735 and 1.623 kN), but at 67.5 deg the bend gives
    # 4.416 kN and the vertical straight loses 5 kN: the module refuses.
    assert not any(r["refused"] for r in buoy_two)
    q = dict(BUOY, bend_angle_deg=angle)
    assert jt.jtube_cell(**q, allow_refusal=True)["refused"]
    r = jt.lookup_tension(buoy_two, **q)
    assert not r.trusted and r.flags["refused"] and "refused" in r.flag_boundary
    assert all(math.isnan(v) for v in r.values.values())
    ode = jt.ode_top_tension(**dict(BUOY, bend_angle_deg=67.5))
    assert ode["top_tension_kn"] == pytest.approx(-0.584484255, rel=1e-8)


def test_buoyant_feasible_interpolation_and_nodes_stay_trusted(buoy_two):
    for angle in (60, 75):
        r = jt.lookup_tension(buoy_two, **dict(BUOY, bend_angle_deg=angle))
        assert r.trusted and not r.flags["refused"]
    t = jt.build_table("jtube_buoyant", {**{k: [v] for k, v in BUOY.items()},
                                         "back_tension_kn": [100.0],
                                         "bend_angle_deg": [5.0, 30.0]}, refine=False)
    q = dict(BUOY, bend_angle_deg=17.5)
    assert not jt.jtube_cell(**q, allow_refusal=True)["refused"]
    r = jt.lookup_tension(t, **q)
    assert r.trusted and math.isfinite(r.values["top_tension_kn"])
    with pytest.raises(ValueError):
        jt.lookup_tension(buoy_two, **dict(BUOY, bend_angle_deg=math.nan))


def test_lookup_refuses_repeated_outputs():
    p = dict(inclination_deg=0, mu=1, w_kn_m=20, tube_length_m=10, back_tension_kn=0)
    t = jt.build_table("itube", {k: [v] for k, v in p.items()})
    with pytest.raises(ValueError, match="repeated"):
        jt.lookup_tension(t, ["top_tension_kn"] * 2, **p)
    # H6: 1 x 20 x 10 = 200 kN, also with one name given as a string.
    assert jt.lookup_tension(t, "top_tension_kn", **p).values == {"top_tension_kn": 200.0}
    assert jt.lookup_tension(t, ["top_tension_kn"], **p).values["top_tension_kn"] == 200.0


def _fixture_rows():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    rows = {}
    for i, c in enumerate(doc["cells"]):
        t = jt.build_table(c["table"], {a: [v] for a, v in c["inputs"].items()}, refine=False)
        rows[i] = dict(t[0])
    return doc, rows


def test_deckhand_summary_compares_refusals_both_ways():
    bj = _build_script()
    doc, rows = _fixture_rows()
    key = {json.dumps(c["inputs"], sort_keys=True): i for i, c in enumerate(doc["cells"])}

    def row_of(rows):
        return lambda c: rows[key[json.dumps(c["inputs"], sort_keys=True)]]

    good = bj._deckhand(None, row_of(rows))
    assert good["refusals_match"] and good["contact_sides_match"] and good["all_finite"]
    assert good["max_diff_over_top_tension"] < 1e-12
    # The accepted buoyant fixture (Deckhand 11.128523005 kN), refused by a bad table.
    i = next(i for i, c in enumerate(doc["cells"])
             if c["table"] == "jtube_buoyant" and not c["refused"])
    assert doc["cells"][i]["top_tension_kn"] == pytest.approx(11.128523005, rel=1e-9)
    bad = dict(rows)
    bad[i] = {**rows[i], **jt._refused_row(True), "refused": True, "refused_i": 1.0}
    out = bj._deckhand(None, row_of(bad))
    assert not out["refusals_match"]
    # Accepted but NaN: not finite, no maximum reported.
    nan = dict(rows)
    nan[i] = {**rows[i], "top_tension_kn": math.nan}
    out = bj._deckhand(None, row_of(nan))
    assert not out["all_finite"] and math.isnan(out["max_diff_over_top_tension"])
    assert not out["contact_sides_match"]


def test_median_of_an_even_count_is_the_mean_of_the_middle_pair():
    bj = _build_script()
    assert bj._stats([4.0, 1.0, 3.0, 2.0])["median"] == 2.5
    assert bj._stats([3.0, 1.0, 2.0])["median"] == 2.0
    assert bj._stats([]) is None


def test_buoyant_tension_can_fall_below_back_tension_and_with_bend_angle():
    # Scope of the invariants: w = -1, mu = 0, R = 3, L = 1, T0 = 10 gives
    # T = 10 - (3 sin(theta) + 1): 7.5 kN at 30 deg and 6 kN at 90 deg.
    a = jt.jtube_cell(30.0, 3.0, 0.0, -1.0, 1.0, 10.0)["top_tension_kn"]
    b = jt.jtube_cell(90.0, 3.0, 0.0, -1.0, 1.0, 10.0)["top_tension_kn"]
    assert a == pytest.approx(7.5, rel=1e-12) and b == pytest.approx(6.0, rel=1e-12)


def test_interpolation_is_not_exact_across_a_moving_switch():
    # Both flags hold at T0 = 1 and 10 kN, but the switch moves from 50.552 to
    # 46.019 deg; the average of the ends is not the midpoint value.
    r1, r5, r10 = (jt.jtube_cell(90.0, 10.0, 0.5, 5.0, 1.0, t0) for t0 in (1.0, 5.5, 10.0))
    assert all(r["extrados_contact"] and r["contact_switch"] for r in (r1, r5, r10))
    assert r1["switch_inclination_deg"] == pytest.approx(50.551968, rel=1e-7)
    assert r10["switch_inclination_deg"] == pytest.approx(46.019491, rel=1e-7)
    avg = 0.5 * (r1["top_tension_kn"] + r10["top_tension_kn"])
    assert avg == pytest.approx(84.546014067, rel=1e-10)
    assert r5["top_tension_kn"] == pytest.approx(84.462075864, rel=1e-10)
    # Inner wall throughout (T0 / R > w at the bellmouth): affine in T0.
    s1, s5, s10 = (jt.jtube_cell(90.0, 10.0, 0.5, 1.0, 1.0, t0)["top_tension_kn"]
                   for t0 in (100.0, 150.0, 200.0))
    assert s5 == pytest.approx(0.5 * (s1 + s10), rel=1e-13)


def test_buoyant_lookup_withholds_trust_when_refused_corners_hide_a_feasible_point():
    grid = {k: [v] for k, v in BUOY.items()}
    t = jt.build_table("jtube_buoyant", dict(grid, bend_angle_deg=[5.0, 30.0]), refine=False)
    for row in t:  # doctor both corners to refused; the point between is feasible
        row.update(jt._refused_row(True), refused=True, refused_i=1.0)
    q = dict(BUOY, bend_angle_deg=np.int32(17))
    assert not jt.jtube_cell(**q, allow_refusal=True)["refused"]
    r = jt.lookup_tension(t, **q)
    assert not r.trusted and r.flags["refused"] is False and "refused" in r.flag_boundary
    assert math.isnan(r.values["top_tension_kn"])


README = SUMMARY.parent / "README.md"


def test_readme_buoyant_refusal_counts_match_the_summary():
    # NaN points = direct refusals + (lookup NaN, direct finite), because no
    # lookup is finite where the direct call refuses.
    import re

    timing = json.loads(SUMMARY.read_text(encoding="utf-8"))["tables"]["jtube_buoyant"]["timing"]
    d = timing["refusal_disagreements"]
    assert d["lookup_finite_direct_refused"] == 0
    refused = timing["points_with_nan"] - d["lookup_nan_direct_finite"]
    feasible = timing["points"] - refused
    text = " ".join(README.read_text(encoding="utf-8").split())
    m = re.search(r"the direct call refused ([\d,]+) and the lookup gave NaN for each; "
                  r"at ([\d,]+) others .*?\(([\d,]+) NaN in all\)\. So ([\d,]+) of the "
                  r"([\d,]+) feasible buoyant points \((\d+) %\)", text)
    assert m, "README buoyant refusal sentence not found"
    got = [int(g.replace(",", "")) for g in m.groups()]
    assert got == [refused, d["lookup_nan_direct_finite"], timing["points_with_nan"],
                   d["lookup_nan_direct_finite"], feasible,
                   round(100 * d["lookup_nan_direct_finite"] / feasible)]


def test_buoyant_lookup_outside_the_angle_grid():
    t = jt.build_table("jtube_buoyant", {**{k: [v] for k, v in BUOY.items()},
                                         "bend_angle_deg": [5.0, 30.0]}, refine=False)
    with pytest.raises(ValueError):
        jt.lookup_tension(t, **dict(BUOY, bend_angle_deg=95.0))
    r = jt.lookup_tension(t, **dict(BUOY, bend_angle_deg=np.int32(2)))
    assert r.outside_grid == ["bend_angle_deg"] and not r.trusted
    assert math.isfinite(r.values["top_tension_kn"])
