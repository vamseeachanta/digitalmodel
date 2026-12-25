"""Static kick tolerance as lookup tables (P14 module 26).

Small grids run in about a second. The hand-calculated cells are worked in
docs/lookup/kick_tolerance/README.md. The Deckhand cells are outputs of the MCP
tool ``casing_kick_tolerance`` recorded in data/kick_tolerance_deckhand_cells.json.
The tests assert that every fault has a known cause, not that the fault exists,
so they stay green when the module is fixed.
"""

from __future__ import annotations

import json
import math
import random
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import check
from digitalmodel.lookup import kick_tolerance as kt
from digitalmodel.well.drilling.casing_seats import CasingSection, kick_tolerance

DATA = Path(__file__).parent / "data" / "kick_tolerance_deckhand_cells.json"
SUMMARY = (Path(__file__).resolve().parents[2] / "docs" / "lookup" / "kick_tolerance"
           / "summary.json")

SMALL_KICK = {
    "mw_ppg": [9.0, 12.0, 15.0, 18.0],
    "rho_ppg": [0.2, 2.0, 8.3],
    "fg_ppg": [9.0, 12.0, 15.0, 16.0, 22.0],
    "ki_ppg": [0.0, 0.5, 2.0],
    "shoe_ft": [1000.0, 10000.0, 30000.0],
    "open_ft": [50.0, 2500.0, 10000.0],
}
SMALL_GEOMETRY = {
    "mw_ppg": [12.0, 15.0],
    "rho_ppg": [2.0, 6.0],
    "fg_ppg": [12.0, 15.0, 18.0],
    "ki_ppg": [0.0, 0.5],
    "shoe_ft": [5000.0, 10000.0],
    "td_ft": [6000.0, 12000.0],
    "hole_in": [6.0, 12.25, 17.5],
    "pipe_in": [2.875, 5.0],
}
B = {"influx_density_basis": "test", "kick_intensity_basis": "test",
     "minimum_volume_basis": "test"}


def _row(table, point):
    return table[table.index[tuple(float(point[a]) for a in table.inputs)]]


@pytest.fixture(scope="module")
def small_kick():
    return kt.build_table("kick", SMALL_KICK, refine=False)


@pytest.fixture(scope="module")
def small_geometry():
    return kt.build_table("geometry", SMALL_GEOMETRY)


def test_kick_table_keeps_every_invariant(small_kick):
    report = check(small_kick, kt.invariants("kick"))
    assert report.ok, [(v.invariant, v.cells, v.detail) for v in report.violations[:5]]
    assert all(n > 0 for n in report.checked.values()), report.checked
    statuses = {r["status"].split(":")[0] for r in small_kick}
    assert statuses == {"no tolerance", "meets minimum volume", "refused"}


def test_geometry_table_keeps_every_invariant(small_geometry):
    report = check(small_geometry, kt.invariants("geometry"))
    assert report.ok, [(v.invariant, v.cells, v.detail) for v in report.violations[:5]]
    assert all(n > 0 for n in report.checked.values()), report.checked
    assert any(r["invalid"] for r in small_geometry)  # shoe below TD cells are kept as NaN


def test_zero_margin_gives_zero_tolerance_at_every_shoe_and_depth():
    for shoe in (200.0, 10000.0, 30000.0):
        for open_ in (50.0, 10000.0):
            for mw in (9.0, 13.7, 20.0):
                r = kt.kick_cell(mw, 2.0, mw, 0.0, shoe, open_)
                assert r["volume_bbl"] == 0.0 and r["no_tolerance"] and not r["refused"]


# Hand calculations (README, section "Hand checks").
HAND = [
    ("kick", dict(mw_ppg=15.0, rho_ppg=2.0, fg_ppg=16.0, ki_ppg=0.5, shoe_ft=10000.0,
                  open_ft=2500.0), "volume_bbl", 13.24053593579531),
    ("kick", dict(mw_ppg=16.0, rho_ppg=0.2, fg_ppg=18.0, ki_ppg=1.0, shoe_ft=20000.0,
                  open_ft=5000.0), "volume_bbl", 43.576447383630125),
    ("kick", dict(mw_ppg=15.0, rho_ppg=2.0, fg_ppg=15.0, ki_ppg=0.0, shoe_ft=10000.0,
                  open_ft=2500.0), "volume_bbl", 0.0),
    ("kick", dict(mw_ppg=11.0, rho_ppg=2.0, fg_ppg=12.0, ki_ppg=0.5, shoe_ft=10000.0,
                  open_ft=10000.0), "volume_bbl", 0.0),
    ("kick", dict(mw_ppg=12.0, rho_ppg=2.0, fg_ppg=14.0, ki_ppg=0.0, shoe_ft=6000.0,
                  open_ft=250.0), "formula_height_ft", 1200.0),
    ("geometry", dict(mw_ppg=12.0, rho_ppg=2.0, fg_ppg=15.0, ki_ppg=0.5, shoe_ft=5000.0,
                      td_ft=12000.0, hole_in=17.5, pipe_in=5.0), "volume_bbl", 245.8956673790557),
    ("kick", dict(mw_ppg=15.0, rho_ppg=2.0, fg_ppg=16.0, ki_ppg=0.5, shoe_ft=10000.0,
                  open_ft=2500.0), "shoe_margin_psi", 520.0),
]


@pytest.mark.parametrize("name,point,col,hand", HAND)
def test_hand_calculations(name, point, col, hand):
    table = kt.build_table(name, {a: [v] for a, v in point.items()}, refine=False)
    assert len(table) == 1
    assert table[0][col] == pytest.approx(hand, rel=1e-12, abs=0)


def test_hand_values_from_the_written_arithmetic():
    cap = (8.5 ** 2 - 5.0 ** 2) / 1029.4
    assert 3750.0 / 13.0 * cap == pytest.approx(HAND[0][3], rel=1e-12, abs=0)
    assert 15000.0 / 15.8 * cap == pytest.approx(HAND[1][3], rel=1e-12, abs=0)
    assert 900.0 * (17.5 ** 2 - 5.0 ** 2) / 1029.4 == pytest.approx(HAND[5][3], rel=1e-12, abs=0)
    refused = kt.kick_cell(12.0, 2.0, 14.0, 0.0, 6000.0, 250.0)
    assert refused["refused"] and math.isnan(refused["volume_bbl"])


# Tool probes whose tool output differs from the module: the tool reports
# no_tolerance with a nonzero volume of 1.67e-9 bbl (aceengineer-website #516);
# the module gives 0. Since fa94a4f10 (#6387 fixed) the module's limit
# comparisons agree with the tool on P3b and P5.
KNOWN_TOOL_PROBE_DIFFERENCES = {
    "P1 KI 1e-10 below KI0",
    "P2 KI 1e-10 below KI0, min 10",
}


def _module(inputs, vmin):
    td = inputs.get("td_ft", inputs["shoe_ft"] + inputs.get("open_ft", 0.0))
    s = CasingSection(inputs["shoe_ft"], td, inputs["mw_ppg"], inputs["mw_ppg"],
                      inputs["fg_ppg"], "fracture_gradient")
    return kick_tolerance(s, influx_density_ppg=inputs["rho_ppg"],
                          hole_diameter_in=inputs.get("hole_in", 8.5),
                          pipe_diameter_in=inputs.get("pipe_in", 5.0),
                          design_kick_intensity_ppg=inputs["ki_ppg"], minimum_volume_bbl=vmin,
                          **B)


def _agrees(c) -> bool:
    try:
        m = _module(c["inputs"], c["tool_args"]["minimum_volume_bbl"])
    except ValueError:
        return c["refused"]
    if c["refused"]:
        return False
    res = c["result"]
    return (res["kick_tolerance_bbl"] == m.volume_bbl
            and res["influx_height_ft"] == m.influx_height_ft
            and res["shoe_margin_psi"] == m.shoe_margin_psi
            and res["no_tolerance"] == (m.status == "no tolerance")
            and (res["volume_pass_fail"] == "PASS") == m.passes)


def test_deckhand_tool_matches_the_table_exactly():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 18
    for c in doc["cells"]:
        a, i = c["tool_args"], c["inputs"]
        assert a["pore_emw_at_bottom_ppg"] == i["mw_ppg"] and a["trip_margin_ppg"] == 0.0
        cell = (kt.kick_cell(**i) if c["table"] == "kick" else kt.geometry_cell(**i))
        axes = kt.AXES if c["table"] == "kick" else kt.GEOMETRY_AXES
        # every input is a node of the published table (the mw 15.5 node is a midpoint)
        assert all(v in axes[k] for k, v in i.items() if k != "mw_ppg" or v != 15.5), i
        assert _agrees(c), c["label"]
        if c["refused"]:
            assert cell["refused"]
        else:
            assert c["result"]["kick_tolerance_bbl"] == cell["volume_bbl"]
            assert c["result"]["zero_volume_kick_intensity_ppg"] == cell["ki0_ppg"]
            assert c["result"]["annular_capacity_bbl_ft"] == cell["capacity_bbl_ft"]


def test_tool_probe_differences_have_known_causes():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    differ = {p["label"] for p in doc["probes"] if not _agrees(p)}
    assert differ <= KNOWN_TOOL_PROBE_DIFFERENCES, differ - KNOWN_TOOL_PROBE_DIFFERENCES
    # The minimum-volume equality and the exact refusal agree.
    assert {"P3 height 1e-9 relative below open hole",
            "P3b height 1e-10 relative below open hole", "P4 height equals open hole",
            "P5 influx 1e-12 below mud, no tolerance",
            "P6 minimum volume equals tolerance"}.isdisjoint(differ)


def test_unusual_inputs_have_known_causes():
    records = kt.run_probes()
    assert len(records) == 58
    bad = [r for r in records if not r["as_expected"]]
    assert all(r["cause"] in kt.KNOWN_CAUSES for r in bad), bad
    # every NaN, infinite or negative input is refused
    for r in records:
        if any(s in r["probe"] for s in ("nan", "inf", "=-1.0")):
            assert r["outcome"] == "refuse", r


def test_cells_convert_numpy_scalars():
    a = kt.kick_cell(np.float64(15), np.int64(2), np.int64(16), np.float32(0.5),
                     np.int64(10000), np.int32(2500))
    assert a == kt.kick_cell(15.0, 2.0, 16.0, 0.5, 10000.0, 2500.0)
    # an int64 hole that would wrap round in the module's square is a float here
    g = kt.geometry_cell(15.0, 2.0, 16.0, 0.5, 10000.0, 12500.0, np.int64(4_000_000_000),
                         np.int64(5))
    assert g["volume_bbl"] > 0 and math.isfinite(g["volume_bbl"])


def test_cells_never_give_a_finite_volume_for_a_non_finite_input():
    base = [15.0, 2.0, 16.0, 0.5, 10000.0, 2500.0]
    for i in range(len(base)):
        for bad in (math.nan, math.inf):
            args = list(base)
            args[i] = bad
            r = kt.kick_cell(*args)
            assert r["invalid"] or r["refused"] or not math.isfinite(r["volume_bbl"]), (i, bad, r)


def test_lookup_kick_refuses_bad_points(small_kick):
    for bad in (math.nan, math.inf):
        with pytest.raises(ValueError, match="must be finite"):
            kt.lookup_kick(small_kick, mw_ppg=bad, rho_ppg=2.0, fg_ppg=16.0, ki_ppg=0.5,
                           shoe_ft=10000.0, open_ft=2500.0)
    with pytest.raises(TypeError, match="boolean"):
        kt.lookup_kick(small_kick, mw_ppg=15.0, rho_ppg=True, fg_ppg=16.0, ki_ppg=0.5,
                       shoe_ft=10000.0, open_ft=2500.0)
    with pytest.raises(KeyError):
        kt.lookup_kick(small_kick, mw_ppg=15.0, rho_ppg=2.0, fg_ppg=16.0, ki_ppg=0.5,
                       shoe_ft=10000.0)
    with pytest.raises(ValueError, match="not both"):
        kt.lookup_kick(small_kick, mw_ppg=15.0, rho_ppg=2.0, fg_ppg=16.0, ki_ppg=0.5,
                       shoe_ft=10000.0, open_ft=2500.0, td_ft=12500.0)
    node = kt.lookup_kick(small_kick, mw_ppg=np.int64(15), rho_ppg=2.0, fg_ppg=16.0,
                          ki_ppg=0.5, shoe_ft=10000.0, td_ft=12500.0)
    assert node.trusted
    assert node.values["volume_bbl"] == pytest.approx(HAND[0][3], rel=1e-12, abs=0)


def test_kick_volume_matches_direct_calls_off_grid(small_kick):
    rng = random.Random(26)
    n_tol = 0
    for _ in range(300):
        p = {a: rng.uniform(v[0], v[-1]) for a, v in small_kick.axes.items()}
        p["td_ft"] = p["shoe_ft"] + p.pop("open_ft")
        hole = rng.uniform(6.0, 26.0)
        pipe = rng.uniform(2.875, min(9.5, hole - 1.0))
        r = kt.kick_volume(small_kick, hole_in=hole, pipe_in=pipe, **p)
        d = kt.geometry_cell(hole_in=hole, pipe_in=pipe, **p)
        if d["refused"]:
            assert r["status"].startswith("refused")
        elif d["no_tolerance"]:
            assert r["status"] == "no tolerance" and r["volume_bbl"] == 0.0
        else:
            n_tol += 1
            assert r["status"] == "tolerance"
            assert r["volume_bbl"] == pytest.approx(d["volume_bbl"], rel=1e-9, abs=0)
    assert n_tol > 10


def test_kick_volume_refuses_bad_geometry(small_kick):
    p = dict(mw_ppg=15.0, rho_ppg=2.0, fg_ppg=16.0, ki_ppg=0.5, shoe_ft=10000.0, td_ft=12500.0)
    for hole, pipe in ((5.0, 5.0), (5.0, 8.5), (8.5, 0.0)):
        with pytest.raises(ValueError):
            kt.kick_volume(small_kick, hole_in=hole, pipe_in=pipe, **p)
    with pytest.raises(ValueError, match="rho_ppg < mw_ppg"):
        kt.kick_volume(small_kick, hole_in=8.5, pipe_in=5.0, **{**p, "rho_ppg": 15.0})


def test_refinement_adds_nodes_where_a_flag_flips():
    fixed = {"rho_ppg": 2.0, "fg_ppg": 16.0, "ki_ppg": 0.5, "shoe_ft": 10000.0,
             "open_ft": 2500.0}
    grid = {"mw_ppg": [9.0, 20.0], **{k: [v] for k, v in fixed.items()}}
    t = kt.build_table("kick", grid, max_cells=50)
    assert t.meta["refine_passes"] >= 1 and len(t.axes["mw_ppg"]) > 2
    none = {m: _row(t, {**fixed, "mw_ppg": m})["no_tolerance"] for m in t.axes["mw_ppg"]}
    lo = max(m for m, flag in none.items() if not flag)
    hi = min(m for m, flag in none.items() if flag)
    # The no-tolerance boundary is at MW = 16 - 0.5 x 12500 / 10000 = 15.375 ppg.
    assert lo < 15.375 <= hi and hi - lo < 1.0


def test_build_table_refuses_unknown_names_and_axes():
    with pytest.raises(ValueError, match="name must be one of"):
        kt.build_table("deviated")
    with pytest.raises(KeyError, match="unknown axes"):
        kt.build_table("kick", {"td_ft": [1000.0]})


@pytest.mark.slow
def test_summary_matches_a_rebuild():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    tables = kt.build_all()
    assert doc["cells_refined_total"] == sum(len(t) for t in tables.values())
    total = 0
    for name, t in tables.items():
        assert doc["tables"][name]["refined"]["cells"] == len(t)
        assert doc["tables"][name]["refined"]["axes"] == {k: len(v) for k, v in t.axes.items()}
        total += len(check(t, kt.invariants(name)).violations)
    assert doc["violations_total"] == total


# Round-2 review points (each test failed before its fix).
P = dict(rho_ppg=2.0, shoe_ft=7000.0, hole_in=8.5, pipe_in=5.0)
THRESHOLDS = [
    # point 1: zero margin (FG = MW) off the grid (the review's case, and one that
    # leaves a rounding residue on this test grid)
    dict(P, mw_ppg=13.7, fg_ppg=13.7, ki_ppg=0.0, td_ft=9000.0),
    dict(P, mw_ppg=11.1, fg_ppg=11.1, ki_ppg=0.0, shoe_ft=25000.0, td_ft=27000.0),
    # point 2: KI 1e-10 below KI0 = 7000 x 1 / 9000
    dict(P, mw_ppg=12.0, fg_ppg=13.0, ki_ppg=7000.0 / 9000.0 - 1e-10, td_ft=9000.0),
    # point 2: open hole 1e-10 relative above H = 7000 x 1 / 10 = 700 ft
    dict(P, mw_ppg=12.0, fg_ppg=13.0, ki_ppg=0.0, td_ft=7000.0 + 700.0 * (1.0 + 1e-10)),
    # height exactly the open hole, and KI exactly KI0
    dict(P, mw_ppg=12.0, fg_ppg=13.0, ki_ppg=0.0, td_ft=7700.0),
    dict(P, mw_ppg=11.5, fg_ppg=12.5, ki_ppg=0.5, td_ft=14000.0),
]


@pytest.mark.parametrize("p", THRESHOLDS)
def test_kick_volume_regime_matches_the_module_at_thresholds(small_kick, p):
    r = kt.kick_volume(small_kick, **p)
    d = kt.geometry_cell(**p)
    if d["refused"]:
        assert r["status"].startswith("refused") and math.isnan(r["volume_bbl"]), r
    elif d["no_tolerance"]:
        assert r["status"] == "no tolerance" and r["volume_bbl"] == 0.0, r
    else:
        assert r["status"] == "tolerance"
        assert r["volume_bbl"] == pytest.approx(d["volume_bbl"], rel=1e-9, abs=0)


def test_kick_volume_refuses_a_non_finite_capacity(small_kick):
    p = dict(mw_ppg=15.0, rho_ppg=2.0, fg_ppg=16.0, ki_ppg=0.5, shoe_ft=10000.0, td_ft=12500.0)
    for hole in (1e160, 1e200, np.float64(1e200)):
        with pytest.raises(ValueError, match="not finite"):
            kt.kick_volume(small_kick, hole_in=hole, pipe_in=5.0, **p)
    # a large finite NumPy integer hole stays finite (no wrap-around)
    r = kt.kick_volume(small_kick, hole_in=np.int64(4_000_000_000), pipe_in=np.int32(5), **p)
    assert r["status"] == "tolerance" and math.isfinite(r["volume_bbl"]) and r["volume_bbl"] > 0


def test_lookup_kick_default_outputs_are_trusted_at_a_node(small_kick):
    node = kt.lookup_kick(small_kick, mw_ppg=15.0, rho_ppg=2.0, fg_ppg=16.0, ki_ppg=0.5,
                          shoe_ft=10000.0, td_ft=12500.0)
    assert node.trusted, node.nan_outputs
    assert "margin_filled_psi" not in node.values
    asked = kt.lookup_kick(small_kick, ["margin_filled_psi"], mw_ppg=15.0, rho_ppg=2.0,
                           fg_ppg=16.0, ki_ppg=0.5, shoe_ft=10000.0, td_ft=12500.0)
    assert not asked.trusted  # NaN outside refused cells, so asked for, it is flagged


def test_lookup_kick_forwards_fixed_inputs(small_kick):
    p = dict(mw_ppg=15.0, rho_ppg=2.0, fg_ppg=16.0, ki_ppg=0.5, shoe_ft=10000.0, open_ft=2500.0)
    with pytest.raises(ValueError, match="differs from the table's fixed value"):
        kt.lookup_kick(small_kick, ["volume_bbl"], hole_in=12.0, **p)
    with pytest.raises(ValueError, match="neither swept nor fixed"):
        kt.lookup_kick(small_kick, ["volume_bbl"], casing_in=9.625, **p)
    with pytest.raises(TypeError, match="boolean"):
        kt.lookup_kick(small_kick, ["volume_bbl"], pipe_in=True, **p)
    ok = kt.lookup_kick(small_kick, ["volume_bbl"], hole_in=np.float64(8.5), pipe_in=5, **p)
    assert ok.values["volume_bbl"] == pytest.approx(HAND[0][3], rel=1e-12, abs=0)


def test_cells_refuse_booleans():
    base = [15.0, 2.0, 16.0, 0.5, 10000.0, 2500.0]
    for i in range(len(base)):
        for b in (True, False, np.True_):
            args = list(base)
            args[i] = b
            with pytest.raises(TypeError, match="boolean"):
                kt.kick_cell(*args)
    for kw in ({"hole_in": True}, {"pipe_in": np.True_}):
        with pytest.raises(TypeError, match="boolean"):
            kt.kick_cell(*base, **kw)
    with pytest.raises(TypeError, match="boolean"):
        kt.geometry_cell(15.0, 2.0, 16.0, 0.5, 10000.0, 12500.0, 8.5, True)


def test_cells_refuse_time_values_text_and_arrays():
    # float() turns these into 15.0; the module refuses them (validate.real), so must we
    odd = (np.timedelta64(15), np.timedelta64(15, "ns"), np.datetime64(15, "ns"),
           "15", np.array([15.0]))
    base = [15.0, 2.0, 16.0, 0.5, 10000.0, 2500.0]
    names = ["mw_ppg", "rho_ppg", "fg_ppg", "ki_ppg", "shoe_ft"]
    kick = kt.build_table("kick", {"mw_ppg": [14.0, 16.0], "rho_ppg": [1.0, 3.0],
                                   "fg_ppg": [15.0, 17.0], "ki_ppg": [0.0, 1.0],
                                   "shoe_ft": [9000.0, 11000.0],
                                   "open_ft": [2000.0, 3000.0]}, refine=False)
    point = {"mw_ppg": 15.0, "rho_ppg": 2.0, "fg_ppg": 16.0, "ki_ppg": 0.5,
             "shoe_ft": 10000.0, "td_ft": 12500.0}
    for v in odd:
        for i in range(len(base)):
            args = list(base)
            args[i] = v
            with pytest.raises(TypeError, match="real scalar"):
                kt.kick_cell(*args)
        with pytest.raises(TypeError, match="real scalar"):
            kt.geometry_cell(15.0, 2.0, 16.0, 0.5, 10000.0, 12500.0, 8.5, v)
        for name in names + ["td_ft"]:
            with pytest.raises(TypeError, match="real scalar"):
                kt.kick_volume(kick, **{**point, name: v}, hole_in=8.5, pipe_in=5.0)
            with pytest.raises(TypeError, match="real scalar"):
                kt.lookup_kick(kick, ["volume_bbl"], **{**point, name: v})
        with pytest.raises(TypeError, match="real scalar"):
            kt.kick_volume(kick, **point, hole_in=v, pipe_in=5.0)
    # a 0-d numeric array and int32 are still numbers; NaN still gives an invalid row
    assert kt.kick_cell(np.array(15.0), np.int32(2), *base[2:])["volume_bbl"] == \
        kt.kick_cell(*base)["volume_bbl"]
    assert math.isnan(kt.kick_cell(math.nan, *base[1:])["volume_bbl"])


def test_invariants_use_the_module_limit_tolerance():
    # H = 200 x 11 / 8.8 = 250 ft = the open hole; in floats 249.99999999999997.
    # The module refuses it (within_limit); the invariants must agree.
    t = kt.build_table("kick", {"mw_ppg": [9.0], "rho_ppg": [0.2], "fg_ppg": [20.0],
                                "ki_ppg": [0.0], "shoe_ft": [200.0], "open_ft": [250.0]},
                       refine=False)
    assert t[0]["refused"]
    report = check(t, kt.invariants("kick"))
    assert report.ok, [(v.invariant, v.detail) for v in report.violations]
    # KI 1e-10 below KI0: the module gives no tolerance; invariants 8 and 13 agree
    g = kt.build_table("kick", {"mw_ppg": [12.0], "rho_ppg": [2.0], "fg_ppg": [13.0],
                                "ki_ppg": [7000.0 / 9000.0 - 1e-10], "shoe_ft": [7000.0],
                                "open_ft": [2000.0]}, refine=False)
    assert g[0]["no_tolerance"]
    report = check(g, kt.invariants("kick"))
    assert report.ok, [(v.invariant, v.detail) for v in report.violations]


def test_probes_count_a_type_error_as_a_refusal():
    records = {r["probe"]: r for r in kt.run_probes()}
    for label in ("hole_in=True", "ki_ppg=False", "hole_in=numpy.True_"):
        assert records[label]["outcome"] == "refuse", records[label]
        assert records[label]["as_expected"]
    assert all(r["as_expected"] for r in records.values()), [
        r for r in records.values() if not r["as_expected"]]
