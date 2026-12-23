"""Propagating buckle and buckle arrestor lookup table (pilot P14).

The small grids below run in well under a second. On main, the only
invariants that break are "propagation below collapse" for the DNV formula
and for the API RP 1111 formula. Both break only below D/t 15, outside the
range DNV states for its formula (see docs/lookup/f101_propagation/README.md).
The tests check that every break has that cause, not that the break exists,
so they stay green when the modules gain a range check that warns.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import f101_propagation as fp
from digitalmodel.lookup.invariants import check
from digitalmodel.lookup.table import lookup, spread

DOCS = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "f101_propagation"
KNOWN = {fp.PPR_BELOW_PC, fp.API_PP_BELOW_PC}

# Hand calculation in docs/lookup/f101_propagation/README.md (Table 4), written
# without the repository: f_y = 0.96 SMYS, p_pr = 35 f_y alpha_fab (t/D)^2.5,
# p_pr / (1.15 x 1.14), p_e = 1025 x 9.81 x h, p_c the root of the collapse cubic
# with f0 = 0.005, API p_p = 24 SMYS (t/D)^2.4 and 0.80 p_p.
HAND = [
    # D/t, SMYS, alpha_fab, depth: p_pr, DNV util, DNV arrestor depth, p_c, API p_p,
    # API util, API arrestor depth
    ((20.0, 450.0, 1.0, 1000.0),
     (8.452336955, 1.559619880, 641.1818755, 37.35988733, 8.146138054, 1.542947396, 648.1102353)),
    ((30.0, 360.0, 0.93, 150.0),
     (2.282031264, 0.866493349, 173.1115422, 13.97903574, 2.462763629, 0.765546215, 195.9385299)),
    ((45.0, 555.0, 0.85, 500.0),
     (1.166863088, 5.648663020, 88.5165212, 4.714176087, 1.434809329, 4.380046270, 114.1540452)),
    ((15.0, 245.0, 1.0, 2000.0),
     (9.446636713, 2.790926157, 716.6079958, 29.88538695, 8.846231581, 2.841676116, 703.8099763)),
    ((12.0, 450.0, 0.85, 4000.0),
     (25.76425576, 2.046623488, 1954.438627, 58.88077907, 27.75803794, 1.811232124, 2208.441396)),
    ((6.0, 450.0, 1.0, 0.0),
     (171.4642820, 0.0, 13007.02877, 141.7028175, 146.5078026, 0.0, 11656.22357)),
]
HAND_COLS = ("p_pr_mpa", "util", "dnv_arrestor_depth_m", "p_c_mpa", "api_p_p_mpa", "api_util",
             "api_arrestor_depth_m")


@pytest.fixture(scope="module")
def table():
    return fp.build_table([5.0, 6.0, 8.0, 15.0, 30.0, 45.0, 80.0], [245.0, 555.0],
                          [0.85, 1.0], [0.0, 500.0, 2000.0, 4000.0], refine=False)


def _broken(report):
    return {name for name, n in report.counts().items() if n}


def test_only_known_invariants_break(table):
    report = check(table, fp.invariants())
    assert _broken(report) <= KNOWN


def test_every_break_is_below_the_dnv_range_and_has_ratio_above_one(table):
    report = check(table, fp.invariants())
    for v in report.violations:
        (c,) = v.cells
        assert c["D_t"] < fp.DT_RANGE[0]
        row = table[table.index[table.key(c)]]
        ratio = row["ppr_over_pc"] if v.invariant == fp.PPR_BELOW_PC else row["api_pp_over_pc"]
        assert ratio > 1.0


def test_no_break_inside_the_dnv_range(table):
    inside = [r for r in table if r["in_dnv_dt_range"]]
    assert inside
    assert all(r["ppr_over_pc"] < 1.0 and r["api_pp_over_pc"] < 1.0 for r in inside)


@pytest.mark.parametrize("inputs, expected", HAND)
def test_hand_cells(inputs, expected):
    row = fp.cell(*inputs)
    for col, want in zip(HAND_COLS, expected):
        assert row[col] == pytest.approx(want, rel=2e-9, abs=0), col


def test_flags_follow_the_hand_utilisations():
    assert fp.cell(30.0, 360.0, 0.93, 150.0)["dnv_arrestor_needed"] is False
    assert fp.cell(30.0, 360.0, 0.93, 150.0)["api_arrestor_needed"] is False
    assert fp.cell(20.0, 450.0, 1.0, 1000.0)["dnv_arrestor_needed"] is True
    assert fp.cell(20.0, 450.0, 1.0, 1000.0)["api_arrestor_needed"] is True


def test_modules_agree_where_both_apply():
    r = fp.cell(27.0, 413.0, 1.0, 733.0)
    assert r["p_pr_st_mpa"] == pytest.approx(r["p_pr_mpa"], rel=1e-12)
    assert r["util_sub"] == pytest.approx(r["util"], rel=1e-12)
    # pipeline_pressure_dnv takes no fabrication factor: seamless p_pr for a UOE pipe.
    uoe = fp.cell(27.0, 413.0, 0.85, 733.0)
    assert uoe["p_pr_sub_mpa"] == pytest.approx(uoe["p_pr_mpa"] / 0.85, rel=1e-12)


def test_crossings_are_below_the_dnv_range():
    dnv = fp.dt_below_crossing(lambda x: fp.cell(x, 450.0, 1.0, 0.0)["ppr_over_pc"])
    api = fp.dt_below_crossing(lambda x: fp.cell(x, 450.0, 1.0, 0.0)["api_pp_over_pc"])
    assert 6.8 < dnv < 6.85
    assert 5.88 < api < 5.93
    assert fp.cell(dnv * 1.001, 450.0, 1.0, 0.0)["ppr_over_pc"] < 1.0
    assert fp.cell(dnv * 0.999, 450.0, 1.0, 0.0)["ppr_over_pc"] > 1.0


def test_crossing_refuses_a_bracket_without_a_sign_change():
    with pytest.raises(ValueError):
        fp.dt_below_crossing(lambda x: 0.5)


def test_deckhand_capture_matches_cells_except_at_the_limit():
    doc = json.loads((DOCS / "deckhand_capture.json").read_text(encoding="utf-8"))
    res = fp.tool_check(doc["cases"])
    assert res["cases"] == 37
    assert res["max_rel_difference"] <= 1e-12
    for m in res["mismatches"]:
        # Only the arrestor verdict at a ratio of exactly 1 differs.
        assert m["field"] == "depth_exceeds_arrestor_limit"
        assert m["case"]["result"]["external_to_arrestor_limit_ratio"] == pytest.approx(1.0)


def test_numpy_integer_inputs_match_floats():
    a = fp.cell(np.int64(20), np.int64(450), np.int64(1), np.int64(1000))
    b = fp.cell(20.0, 450.0, 1.0, 1000.0)
    for col in HAND_COLS:
        assert a[col] == b[col]


@pytest.mark.parametrize("args", [
    (math.nan, 450.0, 1.0, 100.0),
    (0.0, 450.0, 1.0, 100.0),
    (-20.0, 450.0, 1.0, 100.0),
    (2.0, 450.0, 1.0, 100.0),
    (20.0, math.nan, 1.0, 100.0),
    (20.0, 0.0, 1.0, 100.0),
    (20.0, 450.0, 0.0, 100.0),
    (20.0, 450.0, 1.0, math.nan),
    (20.0, 450.0, 1.0, -1.0),
    (20.0, 450.0, 1.0, math.inf),
])
def test_unusual_inputs_are_refused(args):
    with pytest.raises(ValueError):
        fp.cell(*args)


def test_zero_depth_gives_zero_utilisation():
    r = fp.cell(20.0, 450.0, 1.0, 0.0)
    assert r["util"] == 0.0 and r["api_util"] == 0.0
    assert not r["dnv_arrestor_needed"] and not r["api_arrestor_needed"]


def test_lookup_on_a_node_and_nan_point(table):
    pt = {"D_t": 30.0, "smys_mpa": 555.0, "alpha_fab": 1.0, "depth_m": 500.0}
    lr = lookup(table, pt, ["util"])
    assert lr.values["util"] == pytest.approx(fp.cell(**pt)["util"], rel=1e-12)
    with pytest.raises(ValueError):
        lookup(table, dict(pt, depth_m=math.nan), ["util"])
    s = spread(table, pt, "util", hold=("smys_mpa", "alpha_fab"))
    assert s["min"] <= s["value"] <= s["max"]


def test_summary_hand_cells_and_crossings_match_the_code():
    doc = json.loads((DOCS / "summary.json").read_text(encoding="utf-8"))
    for row in doc["hand_cells"]:
        inputs = {k: row[k] for k in ("D_t", "smys_mpa", "alpha_fab", "depth_m")}
        direct = fp.cell(**inputs)
        for col in HAND_COLS:
            assert row[col] == pytest.approx(direct[col], rel=1e-12, abs=0), col
    first = doc["crossings"][0]
    got = fp.dt_below_crossing(
        lambda x: fp.cell(x, first["smys_mpa"], first["alpha_fab"], 0.0)["ppr_over_pc"])
    assert got == pytest.approx(first["dnv_D_t"], rel=1e-9)
