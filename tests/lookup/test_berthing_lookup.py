"""Berthing energy lookup tables (P14 module 11): invariants, hand cells, Deckhand tool."""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics import fender_design as fd
from digitalmodel.lookup import check
from digitalmodel.lookup import berthing as bl

DATA = Path(__file__).parent / "data" / "berthing_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "berthing" / "summary.json"

SMALL = {
    "energy": {"displacement_t": [1_000.0, 50_000.0, 1_000_000.0], "velocity_m_s": [0.02, 0.15, 0.9],
               "ce": [0.3, 0.7, 1.0], "cm": [1.1, 1.8], "cs": [0.9, 1.0], "cc": [0.8, 1.0]},
    "pianc2002": {"cb": [0.40, 0.80, 0.95], "x_over_lbp": [0.0, 0.25, 0.45, 0.5],
                  "berthing_angle_deg": [0.0, 5.0, 20.0], "kc_over_d": [0.02, 0.1, 0.3, 0.5, 1.5]},
}


def _small(name):
    return bl.build_table(name, SMALL.get(name), refine=False)


@pytest.mark.parametrize("name", bl.TABLES)
def test_no_invariant_breaks(name):
    table = _small(name)
    rep = check(table, bl.invariants(name))
    assert rep.ok, rep.violations[:3]
    assert all(n > 0 for n in rep.checked.values()), rep.checked


def test_scaling_invariant_catches_a_planted_break():
    table = _small("energy")
    table[5]["energy_knm"] *= 1.001
    rep = check(table, [bl.Scaling("energy_knm", "velocity_m_s", 2.0)])
    assert not rep.ok


def test_ce_peak_invariant_catches_a_planted_break():
    table = _small("pianc2002")
    row = next(r for r in table if r["x_over_lbp"] == 0.25 and r["berthing_angle_deg"] == 0.0)
    row["ce"] = 1e-3  # below Ce at the bow on the same line
    rep = check(table, [bl.CeTowardsPeak()])
    assert not rep.ok


def test_ce_peaks_forward_of_midships_at_20_deg():
    """At 20 deg Ce is higher at x/LBP 0.45 than at 0.5 (peak at 0.472): physics, not a break."""
    a = bl.pianc_cell(10_000, 0.1, 0.8, 0.45, 20.0, 0.3)["ce"]
    b = bl.pianc_cell(10_000, 0.1, 0.8, 0.50, 20.0, 0.3)["ce"]
    assert a > b


@pytest.mark.parametrize("point, output, hand", [
    (dict(displacement_t=50_000, velocity_m_s=0.15, ce=0.5, cm=1.65, cs=0.9, cc=1.0), "energy_knm", 417.65625),
    (dict(displacement_t=200_000, velocity_m_s=0.10, ce=0.7, cm=1.8, cs=1.0, cc=0.9), "energy_knm", 1134.0),
])
def test_hand_cells_energy(point, output, hand):
    assert bl.energy_cell(**point)[output] == pytest.approx(hand, rel=1e-12)


def test_hand_cell_pianc2002():
    row = bl.pianc_cell(100_000, 0.10, 0.80, 0.25, 0.0, 0.30)
    assert row["ce"] == pytest.approx(0.543999, rel=2e-6)
    assert row["cm"] == pytest.approx(1.65, rel=1e-12)
    assert row["cs"] == 1.0 and row["cc"] == 1.0
    assert row["energy_knm"] == pytest.approx(448.799, rel=2e-6)
    assert row["design_energy_knm"] == pytest.approx(785.399, rel=2e-6)
    assert row["lbp_m"] == pytest.approx(234.414, rel=1e-5)


def test_hand_cell_manual_worked_example_ce():
    """ShibataFenderTeam (2026) p. 19: Ce = 0.761, with K printed as 61.7 m."""
    ship = fd.Ship(displacement_t=125_000, lbp_m=236.0, beam_m=43.0, draft_m=15.1)
    berth = fd.Berth(water_depth_m=20.0, contact_x_from_bow_m=236.0 / 3, berthing_angle_deg=5.0)
    geo = fd.eccentricity(ship, berth)
    assert geo["r_m"] == pytest.approx(44.8, abs=0.05)
    assert geo["phi_deg"] == pytest.approx(56.3, abs=0.05)
    assert fd.eccentricity_factor(61.7, geo["r_m"], geo["phi_deg"]) == pytest.approx(0.761, abs=5e-4)
    assert geo["ce"] == pytest.approx(0.7604, abs=5e-5)  # unrounded K = 61.65 m


def test_hand_cells_velocity_and_factors():
    assert bl.velocity_cell(75_000)["v_a"] == pytest.approx(0.0439460, rel=2e-6)
    assert bl.velocity_cell(10_000)["v_b"] == 0.192
    assert bl.cc_cell(0.30, 2.5)["cc_closed_sft-2026_ueda"] == 0.8
    assert bl.cc_cell(0.10, 2.5)["cc_closed_pianc2002_ueda"] == 0.9
    assert bl.cc_cell(0.30, 2.5)["cc_closed_pianc2002_ueda"] == 1.0
    assert bl.cs_cell(0.15)["cs_tfadm-2024"] == 0.9
    assert bl.cs_cell(0.15 * (1 + 1e-9))["cs_tfadm-2024"] == 1.0


@pytest.mark.parametrize("size, printed", [
    (1_000, (0.179, 0.343, 0.517, 0.669, 0.865)),
    (10_000, (0.094, 0.192, 0.287, 0.377, 0.448)),
    (100_000, (None, 0.083, 0.126, 0.171, 0.201)),
    (500_000, (None, None, None, 0.090, 0.115)),
])
def test_brolsma_printed_rows(size, printed):
    row = bl.velocity_cell(size)
    for c, v in zip(bl.CONDITIONS, printed):
        if v is not None:
            assert row[f"v_{c}"] == pytest.approx(v, abs=1e-12)


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 24
    for c in doc["cells"]:
        row = bl.energy_cell(**c["inputs"], rated_energy_knm=doc["rated_energy_kj"])
        assert c["inputs"]["cc"] == 1.0
        assert c["berthing_energy_kj"] == pytest.approx(row["energy_knm"], rel=1e-15, abs=0)
        assert c["berthing_energy_kj"] == pytest.approx(row["energy_tug_kj"], rel=1e-15, abs=0)
        assert c["adequate"] == row["passes"] == row["passes_tool"]


def test_every_accepted_probe_has_a_known_cause():
    for p in bl.range_probes():
        if not p["refused"]:
            assert (p["function"], p["input"]) in bl.KNOWN_CAUSES, p


def test_numpy_inputs_equal_floats():
    a = bl.energy_cell(np.int64(50_000), np.float64(0.15), np.float64(0.5), 1.65, np.int32(1), 1)
    b = bl.energy_cell(50_000.0, 0.15, 0.5, 1.65, 1.0, 1.0)
    assert a == b
    assert bl.pianc_cell(np.int64(100_000), 0.1, 0.8, np.float32(0.25), np.int64(0), 0.3) == \
        bl.pianc_cell(100_000.0, 0.1, 0.8, 0.25, 0.0, 0.3)


@pytest.fixture(scope="module")
def energy_table():
    return _small("energy")


@pytest.fixture(scope="module")
def cc_table_small():
    return _small("cc")


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, 0.0, -1.0, True, np.float64("nan")])
def test_lookup_refuses_bad_inputs(energy_table, bad):
    point = {"displacement_t": 50_000.0, "velocity_m_s": 0.15, "ce": 0.5, "cm": 1.5, "cs": 1.0, "cc": 1.0}
    point["velocity_m_s"] = bad
    with pytest.raises(ValueError):
        bl.lookup_energy(energy_table, **point)


def test_lookup_accepts_numpy_and_zero_angle():
    t = _small("energy")
    res = bl.lookup_energy(t, displacement_t=np.int64(50_000), velocity_m_s=np.float32(0.15),
                           ce=0.7, cm=1.8, cs=1, cc=1)
    assert not res.outside_grid and math.isfinite(res.values["energy_knm"])
    p = _small("pianc2002")
    res = bl.lookup_energy(p, ["ce"], displacement_t=10_000, velocity_m_s=0.1, cb=0.8,
                           x_over_lbp=0.5, berthing_angle_deg=0, kc_over_d=0.3)
    assert res.values["ce"] == pytest.approx(1.0, rel=1e-12)


def test_ship_dimensions_round_trip():
    d = bl.ship_dimensions(100_000, 0.8)
    assert fd.block_coefficient(100_000, d["lbp_m"], d["beam_m"], d["draft_m"]) == pytest.approx(0.8, rel=1e-12)
    assert d["lbp_m"] / d["beam_m"] == pytest.approx(bl.LBP_OVER_BEAM)


def test_published_summary():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert s["total_cells"] == sum(t["cells"] for t in s["tables"].values())
    assert all(t["breaks_total"] == 0 for t in s["tables"].values())
    assert s["deckhand"]["verdicts_equal"] == s["deckhand"]["cells"] == 24
    for p in s["range_probes"]:
        assert p["refused"] or p["known_cause_issue"] is not None


# --- Review round 1 (the second reader) --------------------------------------------------------
@pytest.mark.parametrize("name, out, point", [
    ("cs", "cs_tfadm-2024", {"fender_deflection_m": 0.150000000075}),  # inside (0.15, 0.15 (1 + 1e-9))
    ("cc", "cc_closed_sft-2026_ueda", {"cc_kc_over_d": 0.3, "cc_angle_deg": 5.0000000025}),
    ("cc", "cc_closed_pianc2002_ueda", {"cc_kc_over_d": 0.15 * (1 - 0.5e-9), "cc_angle_deg": 2.5}),
])
def test_step_lookup_across_an_edge_is_not_trusted(name, out, point):
    res = bl.lookup_energy(bl.build_table(name), [out], **point)
    direct = (bl.cs_cell(**point) if name == "cs" else bl.cc_cell(**point))[out]
    assert res.values[out] != direct  # the interpolated value mixes the two steps
    assert not res.trusted
    assert any(out in f for f in res.flag_boundary)


@pytest.mark.parametrize("name, out, point", [
    ("cs", "cs_tfadm-2024", {"fender_deflection_m": 0.15 * (1 - 0.5e-9)}),  # both corners 0.9
    ("cs", "cs_tfadm-2024", {"fender_deflection_m": 0.15}),  # on the node
    ("cc", "cc_closed_sft-2026_ueda", {"cc_kc_over_d": 0.3, "cc_angle_deg": 2.5}),
])
def test_step_lookup_inside_one_step_is_trusted_and_exact(name, out, point):
    res = bl.lookup_energy(bl.build_table(name), [out], **point)
    direct = (bl.cs_cell(**point) if name == "cs" else bl.cc_cell(**point))[out]
    assert res.trusted and res.values[out] == direct


@pytest.mark.parametrize("flag", [True, False, np.bool_(True), np.bool_(False)])
def test_cells_refuse_booleans(flag):
    with pytest.raises(ValueError, match="boolean"):
        bl.energy_cell(flag, 0.2, 0.5, 1.5, 1, 1)
    with pytest.raises(ValueError, match="boolean"):
        bl.energy_cell(10_000, 0.2, 0.5, 1.5, flag, 1)
    with pytest.raises(ValueError, match="boolean"):
        bl.pianc_cell(10_000, 0.1, 0.8, flag, 0.0, 0.3)
    with pytest.raises(ValueError, match="boolean"):
        bl.cs_cell(flag)
    with pytest.raises(ValueError, match="boolean"):
        bl.cc_cell(0.3, flag)
    with pytest.raises(ValueError, match="boolean"):
        bl.velocity_cell(flag)


@pytest.mark.parametrize("flag", [True, np.bool_(True), np.bool_(False)])
def test_lookup_refuses_numpy_booleans(energy_table, flag):
    point = dict(displacement_t=50_000, velocity_m_s=0.15, ce=0.5, cm=1.65, cs=flag, cc=1)
    with pytest.raises(ValueError, match="boolean"):
        bl.lookup_energy(energy_table, **point)


def test_lookup_names_a_missing_input(energy_table):
    with pytest.raises(KeyError, match="cc"):
        bl.lookup_energy(energy_table, displacement_t=50_000, velocity_m_s=0.15, ce=0.5, cm=1.65, cs=1)


@pytest.mark.parametrize("m", [10_000, 100_000])
def test_cb_flag_judged_on_the_requested_cb(m):
    """Cb 0.90 is inside the range; the rebuilt Cb 0.90000000000000x must not flag it."""
    row = bl.pianc_cell(m, 0.1, 0.90, 0.25, 0.0, 0.3)
    assert row["cb_ship"] != 0.90  # roundoff of M / (rho L B T)
    assert not row["cb_flagged"]
    assert row["cb_flag_module"]  # what the module itself says, kept for the record
    assert bl.pianc_cell(m, 0.1, 0.90 * (1 + 1e-9), 0.25, 0.0, 0.3)["cb_flagged"]  # the deliberate probe
    assert bl.pianc_cell(m, 0.1, 0.45 * (1 - 1e-9), 0.25, 0.0, 0.3)["cb_flagged"]
    assert not bl.pianc_cell(m, 0.1, 0.45, 0.25, 0.0, 0.3)["cb_flagged"]


def test_cb_flag_invariant_uses_the_requested_cb():
    g = dict(cb=[0.80, 0.90], x_over_lbp=[0.25], berthing_angle_deg=[0.0], kc_over_d=[0.3])
    t = bl.build_table("pianc2002", g, refine=False)
    assert check(t, bl.invariants("pianc2002")).ok
    row = next(r for r in t if r["cb"] == 0.90)
    row["cb_flagged"] = True  # the old behaviour: flagged from the rebuilt 0.9000000000000006
    assert not check(t, bl.invariants("pianc2002")).ok


def _one_pianc_cell():
    g = dict(cb=[0.8], x_over_lbp=[0.25], berthing_angle_deg=[0.0], kc_over_d=[0.3])
    return bl.build_table("pianc2002", g, refine=False)


@pytest.mark.parametrize("bad", [math.nan, math.inf, 1.001])
def test_factor_product_is_checked(bad):
    t = _one_pianc_cell()
    t[0]["factor_product"] = t[0]["factor_product"] * bad if bad == 1.001 else bad
    assert not check(t, bl.invariants("pianc2002")).ok


def test_factor_product_recovers_the_energy():
    for r in _one_pianc_cell():
        assert 0.5 * r["displacement_t"] * r["velocity_m_s"] ** 2 * r["factor_product"] == \
            pytest.approx(r["energy_knm"], rel=1e-12)


def test_lookup_refuses_a_nonfinite_result():
    t = _one_pianc_cell()
    t[0]["factor_product"] = math.nan
    with pytest.raises(ValueError, match="factor_product"):
        bl.lookup_energy(t, ["factor_product"], **t.inputs_of(t[0]))


def test_partly_closed_pianc_cc_is_labelled_assumed():
    assert bl.cc_cell(0.3, 2.5)["cc_semi_closed_pianc2002_ueda"] == 1.0
    assert bl.cc_cell(0.3, 2.5)["cc_semi_closed_sft-2026_ueda"] == 0.9
    assert "cc_semi_closed_pianc2002_ueda" in bl.ASSUMED_COLUMNS
    assert "cc_semi_closed_sft-2026_ueda" not in bl.ASSUMED_COLUMNS


def test_a_fully_missing_column_is_a_break_and_a_refused_lookup():
    t = _one_pianc_cell()
    for r in t:
        del r["factor_product"]
    assert not check(t, bl.invariants("pianc2002")).ok
    with pytest.raises(ValueError, match="factor_product"):
        bl.lookup_energy(t, ["factor_product"], **t.inputs_of(t[0]))


def test_lookup_names_an_unknown_output(energy_table):
    point = dict(displacement_t=50_000, velocity_m_s=0.15, ce=0.5, cm=1.65, cs=1, cc=1)
    with pytest.raises(KeyError, match="nope"):
        bl.lookup_energy(energy_table, ["nope"], **point)


def test_infinite_factor_product_breaks_the_energy_identity():
    t = _one_pianc_cell()
    t[0]["factor_product"] = math.inf
    rep = check(t, [r for r in bl.invariants("pianc2002") if "factor_product" in r.name])
    assert not rep.ok


@pytest.mark.parametrize("bad", [math.nan, math.inf])
def test_cells_name_a_nonfinite_input(bad):
    with pytest.raises(ValueError, match="cb must be finite"):
        bl.pianc_cell(10_000, 0.1, bad, 0.25, 0.0, 0.3)
    with pytest.raises(ValueError, match="cc_angle_deg must be finite"):
        bl.cc_cell(0.3, bad)


def test_numpy_int32_inputs_equal_floats():
    assert bl.cc_cell(np.int32(0), np.int32(3)) == bl.cc_cell(0.0, 3.0)
    assert bl.cs_cell(np.int32(1)) == bl.cs_cell(1.0)
    assert bl.velocity_cell(np.int32(75_000)) == bl.velocity_cell(75_000.0)
    res = bl.lookup_energy(bl.build_table("cs"), ["cs_tfadm-2024"], fender_deflection_m=np.int32(1))
    assert res.trusted and res.values["cs_tfadm-2024"] == 1.0


# --- Review round 2 (the second reader) --------------------------------------------------------
_WRAPPED_BOOLS = [np.array(True), np.array(False), np.array(True, dtype=object)]
_NOT_REAL = [np.array([1.0]), np.array([True]), np.complex128(1 + 3j), 1 + 0j, np.timedelta64(5),
             "1", None,
             # masked (missing) values: .item() would give 0.0 or the hidden value
             np.ma.masked, np.ma.array(1.0, mask=True), np.ma.array(0.0, mask=False),
             # 0-d time arrays: .item() of ns or generic units is a plain int tick count
             np.array(np.timedelta64(5, "ns")), np.array(np.timedelta64(5)),
             np.array(np.datetime64("2026-01-01", "ns")), np.array(np.timedelta64(5, "s"))]


@pytest.mark.parametrize("flag", _WRAPPED_BOOLS)
def test_cells_refuse_wrapped_booleans(flag):
    with pytest.raises(ValueError, match="boolean"):
        bl.energy_cell(flag, 0.2, 0.5, 1.5, 1, 1)
    with pytest.raises(ValueError, match="boolean"):
        bl.energy_cell(10_000, 0.2, 0.5, 1.5, flag, 1)
    with pytest.raises(ValueError, match="boolean"):
        bl.pianc_cell(10_000, 0.1, flag, 0.25, 0.0, 0.3)
    with pytest.raises(ValueError, match="boolean"):
        bl.cs_cell(flag)
    with pytest.raises(ValueError, match="boolean"):
        bl.velocity_cell(flag)


@pytest.mark.parametrize("bad", _NOT_REAL)
def test_cells_refuse_arrays_complex_timedelta_and_text(bad):
    for call in (lambda: bl.energy_cell(10_000, 0.2, 0.5, 1.5, bad, 1),
                 lambda: bl.cc_cell(0.3, bad),
                 lambda: bl.cs_cell(bad),
                 lambda: bl.pianc_cell(10_000, 0.1, bad, 0.25, 0.0, 0.3)):
        with pytest.raises(TypeError):
            call()


@pytest.mark.parametrize("bad", _WRAPPED_BOOLS + _NOT_REAL)
def test_lookup_refuses_wrapped_booleans_and_non_reals(energy_table, bad):
    point = dict(displacement_t=50_000, velocity_m_s=0.15, ce=0.5, cm=1.65, cs=bad, cc=1)
    with pytest.raises((ValueError, TypeError)):
        bl.lookup_energy(energy_table, ["energy_knm"], **point)


def test_zero_d_numeric_arrays_equal_floats():
    a = bl.energy_cell(np.array(50_000), np.array(0.15), 0.5, 1.65, np.array(1, dtype=np.int32), 1)
    assert a == bl.energy_cell(50_000.0, 0.15, 0.5, 1.65, 1.0, 1.0)


@pytest.mark.parametrize("m, cb, lb, bt", [
    (-10_000, 0.8, 6.5, 2.5), (0, 0.8, 6.5, 2.5), (10_000, 0, 6.5, 2.5), (10_000, -0.8, 6.5, 2.5),
    (10_000, 0.8, 0, 2.5), (10_000, 0.8, 6.5, -2.5),
])
def test_ship_dimensions_refuses_non_positive_inputs(m, cb, lb, bt):
    with pytest.raises(ValueError, match="must be positive"):
        bl.ship_dimensions(m, cb, lb, bt)


@pytest.mark.parametrize("extra", [{"rated_energy_knm": 500.0}, {"structure": "closed"},
                                   {"cc_typo": 1.0}])
def test_lookup_refuses_keys_the_table_does_not_cover(energy_table, extra):
    """A key the table does not sweep must not be dropped: 708.75 kNm > 500 would pass."""
    p = dict(displacement_t=50_000, velocity_m_s=0.15, ce=0.7, cm=1.8, cs=1.0, cc=1.0)
    assert not bl.energy_cell(**p, rated_energy_knm=500.0)["passes"]
    with pytest.raises(ValueError, match="neither swept nor fixed"):
        bl.lookup_energy(energy_table, ["energy_knm"], **p, **extra)


def test_module_cb_flag_does_not_untrust_a_lookup():
    """Cb 0.875 lies between 0.85 and 0.90, where the module's roundoff flag flips."""
    g = dict(cb=[0.85, 0.90], x_over_lbp=[0.25], berthing_angle_deg=[0.0], kc_over_d=[0.3])
    t = bl.build_table("pianc2002", g, refine=False)
    assert "cb_flag_module" not in t.flags
    res = bl.lookup_energy(t, ["factor_product"], displacement_t=10_000, velocity_m_s=0.1, cb=0.875,
                           x_over_lbp=0.25, berthing_angle_deg=0, kc_over_d=0.3)
    assert res.trusted, res.flag_boundary


def test_every_probe_is_refused_now():
    """#6288 (fixed by #6501) and #6289 (fixed by #6510): main refuses all ten probes."""
    assert all(p["refused"] for p in bl.range_probes())
    assert set(bl.KNOWN_CAUSES.values()) == set(bl.FIXED_BY)


def test_published_probes_match_the_live_probes():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))
    live = bl.range_probes()
    assert len(s["range_probes"]) == len(live)
    for pub, now in zip(s["range_probes"], live):
        assert (pub["function"], pub["input"]) == (now["function"], now["input"])
        assert pub["refused"] == now["refused"], pub
        assert pub["energy_knm"] == now["energy_knm"], pub


@pytest.mark.parametrize("bad", [np.ma.masked, np.ma.array(20.0, mask=True)])
def test_masked_angle_is_refused_not_read_as_zero(cc_table_small, bad):
    """A missing 20 deg angle must not give the trusted 0 deg Cc of 0.8 (right value 1.0)."""
    with pytest.raises(TypeError, match="masked"):
        bl.cc_cell(0.3, bad)
    with pytest.raises(TypeError, match="masked"):
        bl.pianc_cell(10_000, 0.1, 0.8, 0.25, bad, 0.3)
    with pytest.raises(TypeError, match="masked"):
        bl.lookup_energy(cc_table_small, ["cc_closed_sft-2026_ueda"], cc_kc_over_d=0.3, cc_angle_deg=bad)


@pytest.mark.parametrize("bad", [np.array(np.timedelta64(5, "ns")), np.array(np.timedelta64(5)),
                                 np.array(np.datetime64("2026-01-01T00:00", "ns"))])
def test_zero_d_time_arrays_are_refused(bad):
    """A 5 ns timedelta read as its tick count gave a 5 t displacement (0.075 kNm, LBP 8.64 m)."""
    with pytest.raises(TypeError, match="real number"):
        bl.energy_cell(bad, 0.2, 0.5, 1.5, 1, 1)
    with pytest.raises(TypeError, match="real number"):
        bl.ship_dimensions(bad, 0.8)


def test_huge_integer_is_a_value_error():
    with pytest.raises(ValueError, match="finite"):
        bl.cs_cell(10**400)


@pytest.mark.parametrize("v", [np.int32(5), np.uint8(5), np.float16(5), np.array(5, dtype=np.int64),
                               np.array(5, dtype=object)])
def test_numpy_integer_and_float_types_are_accepted(v):
    assert bl._f(v) == 5.0


def test_build_table_refuses_unknown_grid_axis():
    with pytest.raises(ValueError, match="unknown grid axis"):
        bl.build_table("cs", {"fender_deflection": [0.1, 0.2]}, refine=False)


@pytest.mark.parametrize("bad", [True, np.array(True), "0.15", np.array(np.timedelta64(1, "ns")), 10**400])
def test_grid_checks_values_before_sweep_converts_them(bad):
    with pytest.raises((TypeError, ValueError), match="fender_deflection_m"):
        bl.build_table("cs", {"fender_deflection_m": [bad]})


@pytest.mark.parametrize("options", [
    {"grid": {"velocty_m_s": [0.2]}}, {"max_cells": {"enrgy": 20}},
])
def test_build_all_refuses_unknown_overrides(options):
    grid = {bl._RENAME.get(k, k): [v[0]] for k, v in bl.AXES.items()}
    options["grid"] = grid | options.get("grid", {})
    with pytest.raises(ValueError, match="unknown"):
        bl.build_all(refine=False, **options)


@pytest.mark.parametrize("options", [
    {"max_cells": True}, {"max_cells": math.nan}, {"refine": "False"}, {"grid": False},
])
def test_build_refuses_invalid_controls(options):
    with pytest.raises((ValueError, TypeError)):
        bl.build_table("cs", **({"grid": {"fender_deflection_m": [0.15]}} | options))


@pytest.mark.parametrize("speed", [0.0, 1e-308, 1e308])
def test_energy_refuses_zero_or_unrepresentable_energy(speed):
    with pytest.raises(ValueError):
        bl.energy_cell(50_000, speed, 0.7, 1.8, 1, 1)


@pytest.mark.parametrize("mass,rated", [(1e308, 1000), (50_000, 1e-308)])
def test_energy_checks_tug_energy_and_utilisation(mass, rated):
    with pytest.raises(ValueError):
        bl.energy_cell(mass, 0.15, 0.7, 1.8, 1, 1, rated_energy_knm=rated)


@pytest.mark.parametrize("speed", [1e-308, 1.6e152, 1e308])
def test_pianc_requires_representable_normal_and_design_energy(speed):
    with pytest.raises(ValueError):
        bl.pianc_cell(10_000, speed, 0.8, 0.25, 0, 0.3)


@pytest.mark.parametrize("args", [(10_000, 1.01), (1e308, 0.8), (1, 1, 1e-250)])
def test_ship_requires_physical_cb_and_representable_dimensions(args):
    with pytest.raises(ValueError):
        bl.ship_dimensions(*args)


@pytest.mark.parametrize("x,angle", [(0.51, 0), (0.5, -1)])
def test_pianc_uses_forward_half_and_nonnegative_angle(x, angle):
    with pytest.raises(ValueError):
        bl.pianc_cell(10_000, 0.1, 0.8, x, angle, 0.3)


@pytest.mark.parametrize("angle", [-1, 90, 1e308])
def test_cc_requires_approach_angle_below_ninety(angle):
    with pytest.raises(ValueError, match="cc_angle_deg"):
        bl.cc_cell(0.3, angle)


def test_nonfinite_log_energy_is_a_break():
    t = _small("energy")
    t[0]["log10_energy"] = -math.inf
    assert not check(t, bl.invariants("energy")).ok


@pytest.mark.parametrize("power,tol", [(math.nan, 0), (2, math.nan), (2, -1), (True, 0)])
def test_scaling_refuses_invalid_check_parameters(power, tol):
    with pytest.raises(ValueError):
        bl.Scaling("energy_knm", "velocity_m_s", power, rel_tol=tol)


def test_scaling_cannot_skip_zero_energy():
    t = _small("energy")
    t[0]["energy_knm"] = 0
    assert not check(t, [bl.Scaling("energy_knm", "velocity_m_s", 2)]).ok


@pytest.mark.parametrize("points", ["0", "-1", str(10**400)])
def test_build_script_requires_positive_sample_size(points, monkeypatch):
    from scripts.lookup import build_berthing_table as build

    monkeypatch.setattr(bl, "build_all", lambda: pytest.fail("invalid sample count reached build"))
    with pytest.raises(SystemExit, match="2"):
        build.main(["--points", points])


def test_cb_advisory_across_both_limits_is_not_trusted():
    t = bl.build_table("pianc2002", dict(cb=[0.4, 0.95], x_over_lbp=[0.25],
                                        berthing_angle_deg=[0], kc_over_d=[0.3]), refine=False)
    p = t.inputs_of(t[0]) | {"cb": 0.8}
    assert not bl.pianc_cell(**p)["cb_flagged"]
    assert not bl.lookup_energy(t, **p).trusted


@pytest.mark.parametrize("outputs", [False, 0, "", {}])
def test_invalid_output_selector_cannot_request_every_column(outputs):
    with pytest.raises(TypeError):
        bl.lookup_energy(bl.build_table("cs"), outputs, fender_deflection_m=0.15)


def test_build_script_refuses_unknown_table():
    from scripts.lookup import build_berthing_table as build

    with pytest.raises(ValueError, match="unknown"):
        build._direct("typo", {"fender_deflection_m": 0.15})


def test_time_interval_is_not_a_cell_count():
    with pytest.raises(ValueError, match="max_cells"):
        bl.build_table("cs", max_cells=np.timedelta64(20, "ns"))


@pytest.mark.parametrize("axis", [b"0.1", bytearray(b"0.1"), memoryview(b"0.1")])
def test_encoded_deflection_is_not_a_grid(axis):
    with pytest.raises(TypeError, match="fender_deflection_m"):
        bl.build_table("cs", {"fender_deflection_m": axis})


def test_lookup_keeps_velocity_squared_between_nodes():
    t = bl.build_table("energy", dict(displacement_t=[10000], velocity_m_s=[0.2, 0.3],
                                      ce=[1], cm=[1.5], cs=[1], cc=[1]), refine=False)
    r = bl.lookup_energy(t, **(t.inputs_of(t[0]) | {"velocity_m_s": 0.25}))
    # 0.5 * 10000 * 0.25² * 1.5 = 468.75 kNm, rated energy 1000 kNm.
    assert r.trusted and r.flags["passes"] and r.flags["passes_tool"]
    assert r.values == pytest.approx(dict(energy_knm=468.75, energy_tug_kj=468.75,
                                         log10_energy=math.log10(468.75), utilisation=0.46875))


def test_pianc_lookup_preserves_displacement_and_energy():
    t = bl.build_table("pianc2002", dict(cb=[0.8], x_over_lbp=[0.5], berthing_angle_deg=[0],
                                         kc_over_d=[0.3]), refine=False)
    p = t.inputs_of(t[0]) | {"displacement_t": 55000, "velocity_m_s": 0.2}
    r = bl.lookup_energy(t, **p)
    # M = rho Cb L B T, L/B = 6.5, B/T = 2.5. Midships Ce = 1, Cm = 1.65.
    draft = (55000 / (1.025 * 0.8 * 6.5 * 2.5**2)) ** (1 / 3)
    assert r.trusted
    assert r.values["draft_m"] == pytest.approx(draft)
    assert r.values["lbp_m"] == pytest.approx(6.5 * 2.5 * draft)
    assert r.values["energy_knm"] == pytest.approx(0.5 * 55000 * 0.2**2 * 1.65)
    assert r.values["design_energy_knm"] == pytest.approx(1815 * 1.75)


def test_pianc_lookup_near_midships_keeps_eccentricity():
    t = bl.build_table("pianc2002", dict(cb=[0.8], x_over_lbp=[0.4, 0.5], berthing_angle_deg=[0],
                                         kc_over_d=[0.3]), refine=False)
    p = t.inputs_of(t[0]) | {"velocity_m_s": 0.3, "x_over_lbp": 0.45}
    # Zero angle, lengths divided by LBP. K/L = 0.19 Cb + 0.11 and B/(2L) = 1/13.
    q = (0.19 * 0.8 + 0.11)**2 + (1 / 13)**2
    ce = q / (q + 0.05**2)
    r = bl.lookup_energy(t, ["energy_knm"], **p)
    assert r.trusted
    assert r.values == pytest.approx({"energy_knm": 0.5 * 10000 * 0.3**2 * 1.65 * ce})


def test_velocity_lookup_uses_log_log_curve_between_printed_rows():
    t = bl.build_table("velocity", refine=False)
    r = bl.lookup_energy(t, ["v_e"], size_t=1500)
    # Condition e, 1000 and 2000 t rows. Linear in log(size) and log(velocity).
    assert r.trusted
    assert r.values["v_e"] == pytest.approx(0.865 * (0.726 / 0.865)**math.log2(1.5))
