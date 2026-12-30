"""Thermal expansion lookup tables (P14 module 15): invariants, hand cells, Deckhand tool."""

from __future__ import annotations

import json
import math
import random
import sys
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.lookup import Monotone, check
from digitalmodel.lookup import thermal_expansion as te
from digitalmodel.subsea.pipeline.thermal_expansion import free_thermal_expansion

DATA = Path(__file__).parent / "data" / "thermal_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "thermal_expansion" / "summary.json"

SMALL_MAIN = {
    "delta_t_k": [0.0, 50.0, 200.0],
    "delta_p_mpa": [0.0, 20.0, 50.0],
    "od_m": [0.1143, 0.6096],
    "d_over_t": [10.0, 20.0, 60.0],
    "smys_mpa": [245.0, 450.0, 555.0],
    "axial_friction": [0.1, 1.0],
    "submerged_weight_n_m": [100.0, 10_000.0],
}
SMALL_SCALED = {"delta_t_k": [0.0, 25.0, 200.0], "delta_p_mpa": [0.0, 10.0, 50.0],
                "d_over_t": [10.0, 20.0, 60.0]}
SMALL_LAY = {"delta_t_k": [0.0, 10.0, 100.0], "delta_p_mpa": [0.0, 25.0],
             "lay_tension_mn": [0.0, 5.0, 20.0]}

H = {"delta_t_k": 100.0, "delta_p_mpa": 0.0, "od_m": 0.6096, "d_over_t": 20.0,
     "smys_mpa": 450.0, "axial_friction": 0.3, "submerged_weight_n_m": 1_000.0}
HP = {**H, "delta_p_mpa": 20.0}


@pytest.fixture(scope="module")
def main_small():
    return te.build_main_table(SMALL_MAIN, refine=False)


def test_main_small_has_no_invariant_breaks(main_small):
    rep = check(main_small, te.main_invariants())
    assert rep.ok, rep.violations[:3]
    assert all(n > 0 for n in rep.checked.values()), rep.checked


def test_scaled_and_lay_small_have_no_invariant_breaks():
    for table, invs in ((te.build_scaled_table(SMALL_SCALED, refine=False), te.scaled_invariants()),
                        (te.build_lay_table(SMALL_LAY, refine=False), te.lay_invariants())):
        rep = check(table, invs)
        assert rep.ok, rep.violations[:3]
        assert all(n > 0 for n in rep.checked.values()), rep.checked


def test_monotone_invariant_catches_a_planted_break(main_small):
    row = next(r for r in main_small if r["delta_t_k"] == 50.0 and r["delta_p_mpa"] == 0.0)
    saved = row["end_expansion_m"]
    row["end_expansion_m"] = -1.0  # below the 0 K cell on the same line
    try:
        rep = check(main_small, [Monotone("end_expansion_m", "delta_t_k", "non_decreasing")])
        assert not rep.ok
    finally:
        row["end_expansion_m"] = saved


def test_identity_invariant_catches_a_planted_break(main_small):
    row = next(r for r in main_small if r["delta_t_k"] == 200.0 and r["delta_p_mpa"] == 0.0)
    saved = row["end_expansion_m"]
    row["end_expansion_m"] = saved * (1 + 1e-9)
    try:
        rep = check(main_small, te.main_invariants()[-3:])
        assert [v.invariant for v in rep.violations] == [
            "end expansion is half the free growth over L_a when dp = 0 and H = 0"]
    finally:
        row["end_expansion_m"] = saved


@pytest.mark.parametrize("point, output, hand", [
    (H, "restrained_force_mn", 13.4304204),        # 207e9 x 0.0554541 x 1.17e-5 x 100
    (HP, "restrained_force_mn", 15.3216959),       # + 20e6 x 0.236409 x 0.4
    (H, "anchor_length_m", 44768.0679),            # 13.4304e6 / (0.3 x 1000)
    (H, "end_expansion_m", 26.1893197),            # 1.17e-5 x 100 x 44768.07 / 2
    (HP, "hoop_stress_mpa", 170.526316),           # 2 x 20 x 0.81 / 0.19
    (HP, "longitudinal_stress_mpa", -191.032105),
    (HP, "von_mises_outer_mpa", 313.286595),
    (HP, "hoop_stress_bore_mpa", 190.526316),      # 20 x (1 + 0.81) / 0.19
    (HP, "von_mises_mpa", 331.028805),             # bore governs: sqrt(0.5 x 219,159.7)
])
def test_hand_cells_main(point, output, hand):
    assert te.thermal_cell(**point)[output] == pytest.approx(hand, rel=1e-7, abs=0)


def test_hand_cells_lay_tension():
    clipped = te.lay_cell(10.0, 0.0, 5.0)  # E A alpha dT = 0.93 MN < 5 MN
    assert clipped["restrained_force_mn"] == 0.0
    assert clipped["anchor_length_m"] == 0.0 and clipped["end_expansion_m"] == 0.0
    assert clipped["in_compression"] is False
    row = te.lay_cell(100.0, 25.0, 5.0)
    assert row["restrained_force_mn"] == pytest.approx(5.96841304, rel=1e-7, abs=0)
    assert row["anchor_length_m"] == pytest.approx(5968.41304, rel=1e-7, abs=0)
    assert row["end_expansion_m"] == pytest.approx(2.23432577, rel=1e-7, abs=0)


def test_elastic_flag_edges():
    assert te.thermal_cell(**HP)["elastic"] is True  # von Mises 331 MPa < 450 MPa
    thin_hot = {**HP, "delta_p_mpa": 50.0, "d_over_t": 60.0, "delta_t_k": 200.0}
    out = te.thermal_cell(**thin_hot)
    assert out["elastic"] is False and out["von_mises_ratio"] > 1.0


def test_end_expansion_is_one_side_of_the_module_feed_in():
    out = te.thermal_cell(**H)
    from digitalmodel.subsea.pipeline.global_buckling import feed_in_per_buckle
    both = feed_in_per_buckle(out["restrained_force_mn"] * 1e6, 0.0, out["friction_n_m"],
                              te.E_PA, out["steel_area_m2"])
    assert out["end_expansion_m"] == 0.5 * both


def test_deckhand_thermal_growth_matches_the_table_cells():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert doc["tool"] == "thermal_growth" and len(doc["cells"]) == 24
    for c in doc["cells"]:
        row = te.thermal_cell(**c["inputs"])
        assert c["tool_arguments"]["length_m"] == row["anchor_length_m"]
        assert c["free_growth_m"] == row["free_growth_anchor_m"]
        assert c["free_growth_m"] == free_thermal_expansion(
            row["anchor_length_m"], te.ALPHA_PER_K, c["inputs"]["delta_t_k"])
        if c["inputs"]["delta_p_mpa"] == 0.0:
            assert 0.5 * c["free_growth_m"] == pytest.approx(row["end_expansion_m"], rel=1e-15, abs=0)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, True, "1"])
def test_lookup_refuses_bad_coordinates(main_small, bad):
    point = {**H, "od_m": 0.3, "delta_t_k": bad}
    with pytest.raises((TypeError, ValueError)):
        te.lookup_thermal(main_small, ["restrained_force_mn"], **point)


def test_lookup_refuses_missing_and_extra_inputs(main_small):
    point = {k: v for k, v in H.items() if k != "od_m"}
    with pytest.raises(KeyError):
        te.lookup_thermal(main_small, None, **point)
    with pytest.raises(KeyError):
        te.lookup_thermal(main_small, None, **H, wall_m=0.02)


def test_lookup_accepts_numpy_scalars_and_flags_outside_grid():
    table = te.build_scaled_table(SMALL_SCALED, refine=False)
    res = te.lookup_thermal(table, ["restrained_force_per_od2_mn_m2"], delta_t_k=np.int64(25),
                            delta_p_mpa=np.float32(10.0), d_over_t=np.int32(20))
    want = te.scaled_cell(25.0, 10.0, 20.0)["restrained_force_per_od2_mn_m2"]
    assert res.trusted and res.values["restrained_force_per_od2_mn_m2"] == pytest.approx(want, rel=1e-12)
    out = te.lookup_thermal(table, None, delta_t_k=300.0, delta_p_mpa=10.0, d_over_t=20.0)
    assert out.outside_grid == ["delta_t_k"] and not out.trusted


@pytest.mark.parametrize("field, bad", [
    ("delta_t_k", math.nan), ("delta_t_k", -1.0), ("delta_t_k", True),
    ("delta_p_mpa", math.inf), ("delta_p_mpa", -0.1), ("od_m", 0.0), ("d_over_t", 2.0),
    ("d_over_t", np.bool_(True)), ("axial_friction", 0.0), ("submerged_weight_n_m", math.nan),
    ("smys_mpa", 0),
])
def test_cell_refuses_bad_inputs(field, bad):
    with pytest.raises((TypeError, ValueError)):
        te.thermal_cell(**{**H, field: bad})


def test_cell_accepts_numpy_integers_and_zero_load():
    point = {k: np.int64(v) if float(v).is_integer() else np.float64(v) for k, v in H.items()}
    assert te.thermal_cell(**point) == te.thermal_cell(**H)
    zero = te.thermal_cell(**{**H, "delta_t_k": 0})
    assert zero["restrained_force_mn"] == 0.0 and zero["end_expansion_m"] == 0.0
    assert zero["free_growth_anchor_m"] == 0.0


def test_every_probe_that_returns_has_a_known_cause():
    """Keep the issue reference for the inferred bore area."""
    for probe in te.range_probes():
        if "returns" in probe:
            assert (probe["function"], probe["input"]) in te.KNOWN_CAUSES, probe


def test_summary_matches_the_committed_build():
    s = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert s["total_cells"] == sum(t["cells"] for t in s["tables"].values())
    assert all(t["breaks_total"] == 0 for t in s["tables"].values())
    assert all(h["agrees"] and h["table_node"] for h in s["hand_cells"])
    assert s["deckhand"]["exact_matches"] == s["deckhand"]["cells"] == 24
    assert s["grades_smys_mpa"] == {"B": 245.0, "X42": 290.0, "X52": 360.0, "X60": 415.0,
                                    "X65": 450.0, "X70": 485.0, "X80": 555.0}


def test_lay_tension_above_the_clip_still_stresses_the_wall():
    """Review point 1: the clip of S_fr must not hide the wall tension of a large H."""
    row = te.lay_cell(0.0, 0.0, 20.0)
    assert row["restrained_force_mn"] == 0.0 and row["in_compression"] is False
    assert row["effective_force_signed_mn"] == -20.0
    # 20e6 / (pi x 0.0254 x 0.4826 = 0.0385097684 m^2) = 519.348748 MPa > 450 MPa
    assert row["longitudinal_stress_mpa"] == pytest.approx(519.348748, rel=1e-8, abs=0)
    assert row["von_mises_mpa"] == pytest.approx(519.348748, rel=1e-8, abs=0)
    assert row["elastic"] is False


def test_signed_force_equals_s_fr_without_lay_tension():
    for point in (H, HP, {**HP, "delta_t_k": 0.0}):
        row = te.thermal_cell(**point)
        assert row["effective_force_signed_mn"] == row["restrained_force_mn"]


def test_bore_von_mises_governs_the_elastic_flag():
    """Review point 2: an outer-surface pass can hide a bore exceedance."""
    row = te.thermal_cell(0.0, 50.0, 0.3239, 20.0, 415.0, 0.3, 1_000.0)
    # d/D = 0.9: hoop at the bore 50 x 1.81 / 0.19, axial 50 x 0.6 x 0.81 / 0.19
    assert row["hoop_stress_bore_mpa"] == pytest.approx(476.315789, rel=1e-8, abs=0)
    assert row["longitudinal_stress_mpa"] == pytest.approx(127.894737, rel=1e-8, abs=0)
    assert row["von_mises_outer_mpa"] == pytest.approx(378.917762, rel=1e-8, abs=0)
    assert row["von_mises_bore_mpa"] == pytest.approx(463.709002, rel=1e-8, abs=0)
    assert row["von_mises_mpa"] == row["von_mises_bore_mpa"]
    assert row["elastic"] is False  # 463.7 MPa > 415 MPa


@pytest.mark.parametrize("outputs, error", [
    (["restrained_force_per_od2_mn_m2", "restrained_force_per_od2_mn_m2"], ValueError),
    (["typo"], KeyError),
    (["restrained_force_per_od2_mn_m2", "typo"], KeyError),
    ("restrained_force_per_od2_mn_m2", TypeError),
    ([], ValueError),
])
def test_lookup_refuses_unknown_and_repeated_outputs(outputs, error):
    """Review point 3: a repeat was added twice and a typo gave NaN, both trusted."""
    table = te.build_scaled_table(SMALL_SCALED, refine=False)
    with pytest.raises(error):
        te.lookup_thermal(table, outputs, delta_t_k=25.0, delta_p_mpa=10.0, d_over_t=20.0)


def test_lookup_single_output_is_not_doubled():
    table = te.build_scaled_table(SMALL_SCALED, refine=False)
    res = te.lookup_thermal(table, ["restrained_force_per_od2_mn_m2"],
                            delta_t_k=np.int32(25), delta_p_mpa=np.int32(10), d_over_t=np.int32(20))
    assert res.values == {"restrained_force_per_od2_mn_m2": pytest.approx(
        te.scaled_cell(25.0, 10.0, 20.0)["restrained_force_per_od2_mn_m2"], rel=1e-12)}


def test_lookup_refuses_a_point_with_every_axis_missing():
    table = te.build_scaled_table(SMALL_SCALED, refine=False)
    with pytest.raises(KeyError):
        te.lookup_thermal(table, None)


@pytest.mark.parametrize("bad", [math.nan, -1.0, np.bool_(True)])
def test_lay_cell_refuses_bad_lay_tension(bad):
    with pytest.raises((TypeError, ValueError)):
        te.lay_cell(50.0, 10.0, bad)


def test_lay_cell_accepts_int32():
    assert te.lay_cell(np.int32(0), np.int32(0), np.int32(20)) == te.lay_cell(0.0, 0.0, 20.0)



@pytest.mark.parametrize("build, axes", [
    (te.build_main_table, te.MAIN_AXES),
    (te.build_scaled_table, te.SCALED_AXES),
    (te.build_lay_table, te.LAY_AXES),
])
@pytest.mark.parametrize("bad", [True, np.bool_(False), "1"])
def test_grid_validates_before_float_conversion(build, axes, bad):
    grid = {k: [v[0]] for k, v in axes.items()}
    with pytest.raises((TypeError, ValueError), match="delta_t_k"):
        build({**grid, "delta_t_k": [bad]}, refine=False)


@pytest.mark.parametrize("build", [te.build_main_table, te.build_scaled_table, te.build_lay_table])
def test_empty_grid_does_not_request_default_sweep(build):
    with pytest.raises(ValueError, match="grid"):
        build({}, refine=False)


@pytest.mark.parametrize("build, grid, extra", [
    (te.build_lay_table, SMALL_LAY, {"od_m": [1.0]}),
    (te.build_main_table, SMALL_MAIN, {"lay_tension_mn": [5.0]}),
])
def test_grid_cannot_change_fixed_assumptions(build, grid, extra):
    with pytest.raises(ValueError, match="grid"):
        build({**grid, **extra}, refine=False)


@pytest.mark.parametrize("kwargs", [
    {"max_cells": True}, {"max_cells": math.nan}, {"max_cells": 1.5},
    {"refine": "False"}, {"refine": 0}, {"refine": None},
])
def test_invalid_sweep_controls(kwargs):
    grid = {k: [v[0]] for k, v in SMALL_SCALED.items()}
    with pytest.raises((TypeError, ValueError)):
        te.build_scaled_table(grid, **kwargs)


@pytest.mark.parametrize("tension", [1e-200, 1e200])
def test_pure_tension_mises_does_not_square_extreme_loads(tension):
    # H8, uniaxial stress in MPa = H (MN) / steel area (m²).
    stress = tension / (math.pi * 0.0254 * 0.4826)
    row = te.lay_cell(0, 0, tension)
    for key in ("von_mises_outer_mpa", "von_mises_bore_mpa", "von_mises_mpa"):
        assert row[key] == pytest.approx(stress, rel=1e-12, abs=0)


@pytest.mark.parametrize("field, value", [("smys_mpa", 1e-308), ("od_m", 1e300)])
def test_unrepresentable_geometry_or_ratio_is_refused(field, value):
    with pytest.raises(ValueError, match=field):
        te.thermal_cell(**{**H, field: value})


def test_summary_probes_match_current_solver():
    probes = te.range_probes()
    stored = json.loads(SUMMARY.read_text(encoding="utf-8"))["range_probes"]
    assert [{k: v for k, v in p.items() if k != "known_cause_issue"} for p in stored] == probes
    # #6397 infers bore area for the omitted argument. All other probes are invalid.
    valid, = [p for p in probes if "returns" in p]
    assert "omitted" in valid["input"]
    steel = math.pi * 0.0159 * (0.3239 - 0.0159)
    bore = math.pi * (0.3239 / 2 - 0.0159) ** 2
    assert valid["returns"] == pytest.approx(207e9 * steel * 1.17e-5 * 50 + 1e7 * bore * 0.4)
    assert all(p.get("raises") in ("TypeError", "ValueError") for p in probes if p != valid)


@pytest.mark.parametrize("n", [True, 0, -1])
def test_accuracy_requires_positive_sample_count(n):
    from scripts.lookup.build_thermal_expansion_table import accuracy

    table = te.build_scaled_table(SMALL_SCALED, refine=False)
    with pytest.raises(ValueError, match="points"):
        accuracy(table, "scaled", "von_mises_mpa", n, random.Random(0))


def test_accuracy_counts_trusted_zero_without_relative_error():
    from scripts.lookup.build_thermal_expansion_table import accuracy

    table = te.build_scaled_table({k: [v[0]] for k, v in SMALL_SCALED.items()}, refine=False)
    result = accuracy(table, "scaled", "von_mises_mpa", 1, random.Random(0))
    assert result["trusted"] == result["direct_zero"] == 1
    assert result["rel_error_median"] is None


def test_exact_lay_balance_is_not_compression():
    # Compare on the public MN scale. The return trip through N loses one ulp.
    force = te.lay_cell(75, 20, 0)["restrained_force_mn"]
    assert force == pytest.approx(8.30839639449)
    balanced = te.lay_cell(75, 20, force)
    assert balanced["in_compression"] is False
    assert balanced["effective_force_signed_mn"] == balanced["anchor_length_m"] == 0
    assert te.lay_cell(75, 20, math.nextafter(force, 0))["in_compression"] is True
    assert te.lay_cell(75, 20, math.nextafter(force, math.inf))["effective_force_signed_mn"] < 0


def test_anchor_identity_rejects_overflow(main_small):
    row = main_small[0]
    saved = row["anchor_length_m"]
    try:
        row["anchor_length_m"] = 1e308  # L_a f_a overflows even for 10 N/m
        assert not check(main_small, [te.main_invariants()[-3]]).ok
    finally:
        row["anchor_length_m"] = saved


def test_sample_count_must_fit_in_a_list():
    from scripts.lookup.build_thermal_expansion_table import _check_points

    with pytest.raises(ValueError, match="points"):
        _check_points(sys.maxsize + 1)


@pytest.mark.parametrize("axis", [b"0", bytearray(b"0")])
def test_grid_does_not_read_encoded_zero_as_48_kelvin(axis):
    grid = {"delta_t_k": axis, "delta_p_mpa": [0], "lay_tension_mn": [0]}
    with pytest.raises(ValueError, match="delta_t_k"):
        te.build_lay_table(grid, refine=False)
    # E A alpha dT = 0 at zero temperature rise.
    assert te.build_lay_table({**grid, "delta_t_k": [0]}, refine=False)[0]["thermal_force_mn"] == 0
