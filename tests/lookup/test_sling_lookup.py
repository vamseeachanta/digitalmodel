"""Sling and lifting load lookup tables (P14 module 14): invariants, hand cells, Deckhand tool."""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import check
from digitalmodel.lookup import sling as sl

DATA = Path(__file__).parent / "data" / "sling_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "sling" / "summary.json"

SMALL = {
    "two_leg": {"load_kn": [1.0, 100.0, 10_000.0], "angle_from_vertical_deg": [0.0, 30.0, 60.0, 89.0]},
    "sling": {"weight_kn": [10.0, 1_000.0], "daf": [1.0, 1.3], "sling_angle_deg": [10.0, 45.0, 60.0, 80.0],
              "skew_load_factor": [1.0, 1.1, 1.33, 1.5]},
    "rsl_271": {"rsl_weight_kn": [1.0, 100.0], "rsl_angle_deg": [0.0, 30.0, 45.0]},
    "dnv273": {"gross_mass_t": [1.0, 20.0, 50.0, 500.0], "dnv273_angle_deg": [0.0, 30.0, 60.0],
               "dnv273_skl": [1.0, 1.1, 1.25, 1.5]},
    "n001": {"static_hook_load_t": [1.0, 3.0, 50.0, 100.0, 100.0 * (1 + 1e-9), 1_000.0, 5_000.0],
             "n001_skl": [1.0, 1.25]},
}


def _small(name):
    return sl.build_table(name, SMALL[name], refine=False)


@pytest.mark.parametrize("name", sl.TABLES)
def test_every_invariant_break_has_a_known_cause(name):
    table = _small(name)
    rep = check(table, sl.invariants(name))
    unknown = [v for v in rep.violations if v.invariant not in sl.KNOWN_BREAKS]
    assert not unknown, unknown[:3]
    assert all(n > 0 for n in rep.checked.values()), rep.checked


def test_sling_tension_within_its_rounding_is_proportional_to_weight():
    table = _small("sling")
    names = [f"tension_n{n}_kn proportional to weight within its 0.1 kN rounding" for n in sl.SLING_COUNTS]
    rep = check(table, [i for i in sl.invariants("sling") if i.name in names])
    assert rep.ok, rep.violations[:3]


def test_linear_invariant_catches_a_planted_break():
    table = _small("two_leg")
    table[5]["tension_kn"] *= 1.001
    rep = check(table, [sl.Linear("tension_kn", "load_kn")])
    assert not rep.ok


def test_more_slings_invariant_catches_a_planted_break():
    table = _small("sling")
    table[3]["tension_n4_kn"] = table[3]["tension_n3_kn"] + 1.0
    rule = next(i for i in sl.invariants("sling") if i.name.startswith("T(4 slings)"))
    assert not check(table, [rule]).ok


@pytest.mark.parametrize("point, output, hand, rel", [
    (dict(load_kn=100.0, angle_from_vertical_deg=30.0), "tension_kn", 57.735026918962575, 1e-15),
    (dict(load_kn=1_000.0, angle_from_vertical_deg=60.0), "tension_kn", 1_000.0, 1e-15),
])
def test_hand_cells_two_leg(point, output, hand, rel):
    assert sl.two_leg_cell(**point)[output] == pytest.approx(hand, rel=rel, abs=0)


def test_hand_cells_sling():
    # 1000 x 0.25 / sin 60 = 288.675; x 1.33 (four-sling minimum) x 1.05 = 403.135
    row = sl.sling_cell(1_000.0, 1.0, 60.0, 1.0)
    assert row["tension_n4_kn"] == 403.1 and row["skl_n4"] == 1.33 and row["share_n4"] == 0.25
    assert row["passes_n4"] is False  # SKL input below the minimum never passes
    # 130 x 0.5 / sin 45 = 91.924; x 1.2 x 1.05 = 115.824
    row = sl.sling_cell(100.0, 1.3, 45.0, 1.2)
    assert row["hook_load_kn"] == pytest.approx(130.0, rel=1e-15)
    assert row["tension_n2_kn"] == 115.8 and row["passes_n2"] is True


def test_hand_cells_rsl_dnv273_n001():
    assert sl.rsl_cell(100.0, 30.0)["rsl_n3_kn"] == pytest.approx(173.20508075688772, rel=1e-15, abs=0)
    # (1.4 + 0.8 sqrt 2.5) x 1.2 x 1.25 x 0.25 / cos 30
    assert sl.dnv273_cell(20.0, 30.0, 1.25)["rsf_over_weight_R60_n4"] == pytest.approx(1.1539403, rel=1e-7, abs=0)
    row = sl.n001_cell(50.0, 1.0)
    assert row["daf_offshore"] == pytest.approx(1.0 + 0.25 * math.sqrt(2.0), rel=1e-15, abs=0)
    assert row["daf_inshore"] == pytest.approx(1.07 + 0.05 * math.sqrt(2.0), rel=1e-15, abs=0)
    assert row["daf_onshore"] == 1.10
    assert row["factor_offshore"] == pytest.approx(2.2875052, rel=1e-7, abs=0)


@pytest.mark.parametrize("load, onshore, inshore, offshore", [
    (100.0 * (1 + 1e-9), 1.05, 1.12, 1.25),
    (300.0 * (1 + 1e-9), 1.05, 1.10, 1.20),
    (1_000.0 * (1 + 1e-9), 1.03, 1.08, 1.15),
    (2_500.0 * (1 + 1e-9), 1.03, 1.05, 1.10),
])
def test_n001_table_rows(load, onshore, inshore, offshore):
    row = sl.n001_cell(load, 1.0)
    assert (row["daf_onshore"], row["daf_inshore"], row["daf_offshore"]) == (onshore, inshore, offshore)


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 24
    for c in doc["cells"]:
        row = sl.two_leg_cell(**c["inputs"])
        assert c["tension_per_leg_kn"] == pytest.approx(row["tension_kn"], rel=1e-15, abs=0)
        assert c["vertical_force_per_leg_kn"] == row["vertical_kn"]
        assert c["right_horizontal_force_kn"] == pytest.approx(row["right_horizontal_kn"], rel=1e-15, abs=1e-300)


def test_every_unexpected_probe_has_a_known_cause():
    for p in sl.range_probes():
        if not p["as_expected"]:
            assert p["known_cause_issue"] is not None, p


def test_numpy_inputs_equal_floats():
    assert sl.two_leg_cell(np.int64(100), np.float32(30)) == sl.two_leg_cell(100.0, 30.0)
    assert sl.sling_cell(np.int64(1_000), np.float64(1.3), np.int64(60), 1) == sl.sling_cell(1_000.0, 1.3, 60.0, 1.0)
    assert sl.rsl_cell(np.int64(100), np.int64(30)) == sl.rsl_cell(100.0, 30.0)
    a = sl.dnv273_cell(np.int64(20), np.int64(30), np.float64(1.25))
    b = sl.dnv273_cell(20.0, 30.0, 1.25)
    assert a.keys() == b.keys()
    assert all(a[k] == b[k] or (a[k] != a[k] and b[k] != b[k]) for k in a)
    assert sl.n001_cell(np.int64(50), np.int64(1)) == sl.n001_cell(50.0, 1.0)


@pytest.fixture(scope="module")
def two_leg_table():
    return _small("two_leg")


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, 0.0, -1.0, True, np.float64("nan")])
def test_lookup_refuses_bad_inputs(two_leg_table, bad):
    with pytest.raises(ValueError):
        sl.lookup_sling(two_leg_table, load_kn=bad, angle_from_vertical_deg=30.0)


def test_lookup_accepts_numpy_and_zero_angle(two_leg_table):
    res = sl.lookup_sling(two_leg_table, ["tension_over_load"], load_kn=np.int64(100),
                          angle_from_vertical_deg=0)
    assert res.trusted and res.values["tension_over_load"] == 0.5
    with pytest.raises(ValueError):
        sl.lookup_sling(two_leg_table, load_kn=100.0, angle_from_vertical_deg=-1.0)


def test_published_summary():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert s["total_cells"] == sum(t["cells"] for t in s["tables"].values())
    assert all(t["breaks_without_known_cause"] == 0 for t in s["tables"].values())
    assert s["deckhand"]["exact_matches"] == s["deckhand"]["cells"] == 24
    assert s["range_probes_unexpected_without_issue"] == 0
    assert all(h["table_node"] for h in s["hand_cells"])
