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


def test_sling_tension_is_proportional_to_weight_and_daf():
    # #6545 on main: SlingConfig returns unrounded tension, so both hold exactly.
    table = _small("sling")
    names = [f"tension_n{n}_kn proportional to {x}" for n in sl.SLING_COUNTS for x in ("weight", "DAF")]
    rules = [i for i in sl.invariants("sling") if i.name in names]
    assert len(rules) == 12
    rep = check(table, rules)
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
    # 1000 x 0.25 / sin 60 = 288.675135; x 1.33 (four-sling minimum) x 1.05 = 403.134825
    h3 = 1_000.0 * 0.25 / math.sin(math.radians(60.0)) * 1.33 * 1.05
    assert h3 == pytest.approx(403.13482546, rel=1e-10)
    row = sl.sling_cell(1_000.0, 1.0, 60.0, 1.0)
    assert row["tension_n4_kn"] == pytest.approx(h3, rel=1e-12, abs=0)
    assert row["skl_n4"] == 1.33 and row["share_n4"] == 0.25
    assert row["passes_n4"] is False  # SKL input below the minimum never passes
    # 130 x 0.5 / sin 45 = 91.923882; x 1.2 x 1.05 = 115.824091
    h4 = 130.0 * 0.5 / math.sin(math.radians(45.0)) * 1.2 * 1.05
    assert h4 == pytest.approx(115.82409076, rel=1e-10)
    row = sl.sling_cell(100.0, 1.3, 45.0, 1.2)
    assert row["hook_load_kn"] == pytest.approx(130.0, rel=1e-15)
    assert row["tension_n2_kn"] == pytest.approx(h4, rel=1e-12, abs=0) and row["passes_n2"] is True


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


def test_every_listed_known_cause_still_occurs():
    # A fixed cause must leave KNOWN_CAUSES, so the published list stays true.
    unexpected = {(p["function"], p["input"], p["value"]) for p in sl.range_probes() if not p["as_expected"]}
    assert set(sl.KNOWN_CAUSES) <= unexpected, set(sl.KNOWN_CAUSES) - unexpected


@pytest.mark.parametrize("name", sl.TABLES)
def test_every_listed_known_break_still_occurs(name):
    rep = check(_small(name), sl.invariants(name))
    listed = [i.name for i in sl.invariants(name) if i.name in sl.KNOWN_BREAKS]
    stale = [k for k in listed if rep.counts().get(k, 0) == 0]
    assert not stale, stale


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


# --- Review round 1 (second reader) -----------------------------------------

@pytest.fixture(scope="module")
def n001_table():
    return sl.build_table("n001")


# Table 16-1 row limits: 100 t (formula to rows; onshore 1.10 to 1.05), 300, 1,000, 2,500 t.
N001_STEPS = (100.0, 300.0, 1_000.0, 2_500.0)


def test_declared_steps_are_the_table_16_1_row_limits():
    assert sl.STEPS["n001"]["static_hook_load_t"] == N001_STEPS


@pytest.mark.parametrize("step", N001_STEPS)
def test_lookup_untrusted_across_a_table_16_1_row_step(n001_table, step):
    # The cell from the step to the probe one part in 1e9 above it mixes two rows.
    x = step * (1.0 + 0.5e-9)
    res = sl.lookup_sling(n001_table, ["daf_onshore", "daf_offshore", "factor_offshore"],
                          static_hook_load_t=x, n001_skl=1.0)
    assert not res.trusted and res.steps_crossed == [("static_hook_load_t", step)]


def test_lookup_default_grid_300_t_step(n001_table):
    # Reviewer's point: interpolated 1.225 / 2.07025 against 1.20 / 2.028 directly.
    p = dict(static_hook_load_t=300.00000015, n001_skl=1.0)
    res = sl.lookup_sling(n001_table, ["daf_offshore", "factor_offshore"], **p)
    assert not res.trusted
    assert sl.n001_cell(**p)["daf_offshore"] == 1.20
    assert sl.n001_cell(**p)["factor_offshore"] == pytest.approx(1.20 * 1.69, rel=1e-15)


def test_lookup_trusted_between_the_edge_probes(n001_table):
    # Every interval that holds no step stays trusted and equals the direct call
    # wherever the DAF is a constant row (above 100 t).
    axis = n001_table.axes["static_hook_load_t"]
    steps = N001_STEPS
    for lo, hi in zip(axis, axis[1:]):
        x = math.sqrt(lo * hi)
        res = sl.lookup_sling(n001_table, ["daf_onshore", "daf_inshore", "daf_offshore"],
                              static_hook_load_t=x, n001_skl=1.25)
        crossed = any(lo <= s < hi for s in steps)
        assert res.trusted is (not crossed), (lo, hi)
        if not crossed and lo > 100.0:
            direct = sl.n001_cell(x, 1.25)
            for loc in sl.LOCATIONS:
                assert res.values[f"daf_{loc}"] == pytest.approx(direct[f"daf_{loc}"], rel=1e-12)


def test_lookup_custom_two_node_grid_across_steps():
    t = sl.build_table("n001", {"static_hook_load_t": [300.0, 1_000.0]}, refine=False)
    res = sl.lookup_sling(t, ["daf_offshore"], static_hook_load_t=650.0, n001_skl=1.0)
    assert not res.trusted and ("static_hook_load_t", 300.0) in res.steps_crossed
    # On a node the value is the module's own, so the node is trusted.
    for x in (300.0, 1_000.0):
        assert sl.lookup_sling(t, ["daf_offshore"], static_hook_load_t=x, n001_skl=1.0).trusted


def test_lookup_refused_output_is_untrusted():
    t = sl.build_table("dnv273", {"gross_mass_t": [10.0, 50.0], "dnv273_angle_deg": [0.0, 60.0],
                                  "dnv273_skl": [1.1, 1.2, 1.25]}, refine=False)
    p = dict(gross_mass_t=20, dnv273_angle_deg=30, dnv273_skl=1.20)
    res = sl.lookup_sling(t, ["rsf_over_weight_R60_n4"], **p)
    assert res.flags["skl_accepted_n4"] is False
    assert not res.trusted and res.non_finite == ["rsf_over_weight_R60_n4"]
    # Two and three legs accept SKL 1.20 at the same point.
    res = sl.lookup_sling(t, ["rsf_over_weight_R60_n2", "rsf_over_weight_R60_n3"], **p)
    assert res.trusted and all(math.isfinite(v) for v in res.values.values())


def test_lookup_refuses_an_unknown_output(two_leg_table):
    with pytest.raises(KeyError):
        sl.lookup_sling(two_leg_table, ["no_such_column"], load_kn=100.0, angle_from_vertical_deg=30.0)


def _dnv273_pair():
    return sl.build_table("dnv273", dict(gross_mass_t=[50, 100], dnv273_angle_deg=[30],
                                         dnv273_skl=[1.25]), refine=False)


def test_dnv273_pair_is_clean_and_the_ratio_is_constant_from_50_t():
    t = _dnv273_pair()
    assert check(t, sl.invariants("dnv273")).ok
    # 2.2 x 1.2 x 1.25 / (4 cos 30)
    want = 2.2 * 1.2 * 1.25 / (4.0 * math.cos(math.radians(30.0)))
    assert want == pytest.approx(0.9526279442, rel=1e-10)
    assert t[0]["rsf_over_weight_R60_n4"] == pytest.approx(want, rel=1e-15)
    assert t[1]["rsf_over_weight_R60_n4"] == t[0]["rsf_over_weight_R60_n4"]


@pytest.mark.parametrize("key, multiplier", [
    ("rsf_over_weight_R60_n4", 0.99),
    ("rsf_over_weight_R45_n4", math.nan),
    ("rsf_over_weight_R30_n2", 1.0 + 1e-9),
    ("rsf_over_weight_R60_n1", 0.99),
])
def test_dnv273_weight_proportionality_catches_a_wrong_load(key, multiplier):
    t = _dnv273_pair()
    t[1][key] *= multiplier
    assert not check(t, sl.invariants("dnv273")).ok


def test_dnv273_accepted_class_needs_a_finite_load():
    t = _dnv273_pair()
    t[0]["rsf_over_weight_R45_n3"] = math.nan  # SKL 1.25 is accepted for 3 legs
    rule = "R45, 3 legs: finite exactly where the SKL is accepted"
    rep = check(t, [i for i in sl.invariants("dnv273") if i.name == rule])
    assert rep.checked == {rule: 2} and len(rep.violations) == 1


@pytest.mark.parametrize("flag", [True, False, np.bool_(True), np.bool_(False), np.array(True),
                                  np.array([True]), np.array(True, dtype=object)])
def test_lookup_refuses_python_and_numpy_booleans(two_leg_table, flag):
    with pytest.raises(ValueError, match="boolean"):
        sl.lookup_sling(two_leg_table, ["tension_kn"], load_kn=flag, angle_from_vertical_deg=30)
    with pytest.raises(ValueError, match="boolean"):
        sl.lookup_sling(two_leg_table, ["tension_kn"], load_kn=100.0, angle_from_vertical_deg=flag)


@pytest.mark.parametrize("kind", [np.int32, np.int64, np.float32, np.uint16])
def test_lookup_accepts_numpy_numbers(two_leg_table, kind):
    res = sl.lookup_sling(two_leg_table, ["tension_kn"], load_kn=kind(100), angle_from_vertical_deg=kind(30))
    assert res.trusted and res.values["tension_kn"] == pytest.approx(100.0 / math.sqrt(3.0), rel=1e-15)


def test_lookup_refuses_a_missing_input(two_leg_table):
    with pytest.raises(KeyError):
        sl.lookup_sling(two_leg_table, ["tension_kn"], load_kn=100.0)


def test_cells_accept_numpy_int32():
    assert sl.n001_cell(np.int32(500), np.int32(1)) == sl.n001_cell(500.0, 1.0)
    assert sl.two_leg_cell(np.int32(100), np.int32(30)) == sl.two_leg_cell(100.0, 30.0)


# --- Review round 3 (second reader, r2) -------------------------------------

@pytest.mark.parametrize("step", (300.0, 1_000.0))
def test_lookup_result_keeps_every_field_of_the_core_result(n001_table, step):
    # The core LookupResult gained nan_outputs (#6527); fields map by name, not position.
    res = sl.lookup_sling(n001_table, ["daf_offshore"], static_hook_load_t=step * (1 + 0.5e-9), n001_skl=1.0)
    assert res.nan_outputs == [] and res.non_finite == []
    assert res.steps_crossed == [("static_hook_load_t", step)] and not res.trusted


def test_nan_outputs_alone_make_the_result_untrusted():
    res = sl.SlingLookupResult({"x": 1.0}, nan_outputs=["x"])
    assert not res.trusted
    assert sl.SlingLookupResult({"x": 1.0}).trusted


def test_lookup_passes_extra_keys_to_the_core_lookup(two_leg_table):
    # The table does not cover location; the core lookup refuses it (#6527).
    with pytest.raises(ValueError, match="location"):
        sl.lookup_sling(two_leg_table, ["tension_kn"], load_kn=100.0, angle_from_vertical_deg=30.0,
                        location="onshore")


@pytest.mark.parametrize("bad", [
    np.complex128(100 + 3j), np.complex128(complex(100, math.nan)), complex(100, 0), np.timedelta64(100),
    np.datetime64("2026-12-24"), np.array([100.0]), np.array([]), np.ma.masked, np.ma.masked_array(100.0, mask=True),
    None, "100", pytest.param(10 ** 400, id="10**400"), np.str_("100"),
])
def test_lookup_refuses_non_real_inputs(two_leg_table, bad):
    with pytest.raises(ValueError):
        sl.lookup_sling(two_leg_table, ["tension_kn"], load_kn=bad, angle_from_vertical_deg=30)
    with pytest.raises(ValueError):
        sl.lookup_sling(two_leg_table, ["tension_kn"], load_kn=100.0, angle_from_vertical_deg=bad)


def test_lookup_refuses_dates_and_pandas_na(two_leg_table):
    import datetime

    pd = pytest.importorskip("pandas")
    for bad in (datetime.date(2026, 12, 24), datetime.timedelta(seconds=100), pd.NA, pd.NaT):
        with pytest.raises(ValueError):
            sl.lookup_sling(two_leg_table, ["tension_kn"], load_kn=bad, angle_from_vertical_deg=30)


@pytest.mark.parametrize("good", [
    100, 100.0, np.int32(100), np.uint8(100), np.float16(100), np.array(100.0), np.array(100, dtype=object),
    __import__("decimal").Decimal("100"), __import__("fractions").Fraction(100),
])
def test_lookup_accepts_real_numbers(two_leg_table, good):
    res = sl.lookup_sling(two_leg_table, ["tension_kn"], load_kn=good, angle_from_vertical_deg=30)
    assert res.trusted and res.values["tension_kn"] == pytest.approx(100.0 / math.sqrt(3.0), rel=1e-15)


def test_dnv273_only_the_skl_refusal_is_nan():
    row = sl.dnv273_cell(20.0, 30.0, 1.20)
    assert not row["skl_accepted_n4"] and math.isnan(row["rsf_over_weight_R60_n4"])
    assert row["skl_accepted_n2"] and row["skl_accepted_n3"]
    for angle in (60.0000001, math.nan):  # outside 0-60 deg: a refusal, not an SKL label
        with pytest.raises(ValueError):
            sl.dnv273_cell(20.0, angle, 1.25)


def test_build_table_refuses_a_misspelled_grid_key():
    with pytest.raises(ValueError, match="static_hook_lod_t"):
        sl.build_table("n001", {"static_hook_lod_t": [1.0, 10.0]}, refine=False)
