"""API 570 piping screen from dated readings (#5910, slices 2 to 4).

Synthetic numbers only. The allowable stresses below are made-up round values,
not values from ASME B31.3 Table A-1. Outside diameters and schedule 40 walls
are the public ASME B36.10M dimensions (NPS 2: 60.3 mm, 3.91 mm; NPS 3:
88.9 mm, 5.49 mm).
"""

from __future__ import annotations

import datetime as dt
import math

import numpy as np
import pytest

from digitalmodel.asset_integrity import api570_piping as ap

# Synthetic candidate materials for an unrecorded stainless line.
CAND_A = {"name": "candidate A (synthetic)", "allowable_stress_mpa": 115.0, "quality_factor": 1.0}
CAND_B = {"name": "candidate B (synthetic)", "allowable_stress_mpa": 138.0, "quality_factor": 0.85}

NPS2_READINGS = [
    {"date": "2014-06-01", "thickness_mm": 3.91},
    {"date": "2020-06-01", "thickness_mm": 3.70},
    {"date": "2024-06-01", "thickness_mm": 3.30},
]
NPS3_READINGS = [
    {"date": "2016-03-01", "thickness_mm": 5.49},
    {"date": "2021-03-01", "thickness_mm": 5.10},
    {"date": "2024-03-01", "thickness_mm": 4.95},
]


def nps2_args(**over):
    args = dict(
        readings=NPS2_READINGS, design_pressure_mpa=2.0, outside_diameter_mm=60.3,
        design_temperature_c=38.0, candidate_materials=[CAND_A, CAND_B],
        material_known=False, piping_class="2", structural_minimum_mm=1.80,
    )
    args.update(over)
    return args


def nps3_args(**over):
    args = dict(
        readings=NPS3_READINGS, design_pressure_mpa=10.0, outside_diameter_mm=88.9,
        design_temperature_c=38.0, candidate_materials=[CAND_A, CAND_B],
        material_known=False, piping_class="2", structural_minimum_mm=2.00,
    )
    args.update(over)
    return args


# --- Worked example 1: NPS 2, short-term spike, structural minimum governs ---

def test_nps2_worked_example():
    # Days: 2014-06-01 -> 2024-06-01 = 3653 (leap days 2016, 2020, 2024)
    #       2020-06-01 -> 2024-06-01 = 1461 = 4.000 yr exactly
    # LT = (3.91 - 3.30) / (3653 / 365.25) = 0.61 / 10.001369 = 0.060992 mm/yr
    # ST = (3.70 - 3.30) / 4.0 = 0.100 mm/yr  -> ST governs
    # Unknown material: S x E  A = 115.0, B = 138 x 0.85 = 117.3 -> A governs
    # t = 2.0 x 60.3 / (2 (115 x 1 x 1 + 2.0 x 0.4)) = 120.6 / 231.6 = 0.520725 mm
    # structural 1.800 > 0.521 -> t_min = 1.800 mm
    # RL = (3.30 - 1.80) / 0.10 = 15.0 yr; half 7.5 < class 2 max 10 -> 7.5 yr
    # next date = 2024-06-01 + floor(7.5 x 365.25 = 2739.375) = 2739 d = 2031-12-01
    r = ap.assess_piping(**nps2_args())
    assert r["long_term_rate_mm_yr"] == pytest.approx(0.61 / (3653 / 365.25))
    assert r["short_term_rate_mm_yr"] == pytest.approx(0.10)
    assert r["governing_rate_basis"] == "short-term"
    assert r["governing_rate_mm_yr"] == pytest.approx(0.10)
    assert r["t_min"]["governing_material"] == "candidate A (synthetic)"
    assert r["t_min"]["pressure_design_thickness_mm"] == pytest.approx(120.6 / 231.6)
    assert r["t_min"]["governs"] == "structural"
    assert r["t_min_mm"] == pytest.approx(1.80)
    assert r["remaining_life_years"] == pytest.approx(15.0)
    assert r["next_inspection_interval_years"] == pytest.approx(7.5)
    assert r["interval_basis"] == "half remaining life"
    assert r["next_inspection_date"] == "2031-12-01"
    assert r["screening_status"] == "pass"
    assert any("material unknown" in w for w in r["warnings"])


# --- Worked example 2: NPS 3, long-term governs, pressure thickness governs ---

def test_nps3_worked_example():
    # Days: 2016-03-01 -> 2024-03-01 = 2922 = 8.000 yr exactly
    #       2021-03-01 -> 2024-03-01 = 1096 (leap day 2024) = 3.000684 yr
    # LT = 0.54 / 8 = 0.0675 mm/yr; ST = 0.15 / 3.000684 = 0.049989 -> LT governs
    # t = 10 x 88.9 / (2 (115 + 10 x 0.4)) = 889 / 238 = 3.735294 mm > 2.000 structural
    # RL = (4.95 - 889/238) / 0.0675 = (289.1/238) / 0.0675 = 17.995643 yr
    # interval = 8.997821 yr (< 10); 8.997821 x 365.25 = 3286.45 -> 3286 d = 2033-02-28
    r = ap.assess_piping(**nps3_args())
    assert r["long_term_rate_mm_yr"] == pytest.approx(0.0675)
    assert r["short_term_rate_mm_yr"] == pytest.approx(0.15 / (1096 / 365.25))
    assert r["governing_rate_basis"] == "long-term"
    assert r["t_min"]["governs"] == "pressure"
    assert r["t_min_mm"] == pytest.approx(889.0 / 238.0)
    assert r["remaining_life_years"] == pytest.approx((4.95 - 889.0 / 238.0) / 0.0675)
    assert r["next_inspection_interval_years"] == pytest.approx(8.997821, abs=1e-6)
    assert r["next_inspection_date"] == "2033-02-28"


def test_class_1_maximum_caps_interval():
    # NPS 2 case with class 1: half-life 7.5 > 5.0 max -> 5.0 yr
    # 2024-06-01 + floor(5 x 365.25 = 1826.25) = 1826 d; 2024-06-01 -> 2029-06-01
    # is 5 x 365 + 1 (2028-02-29) = 1826 d, so the date is 2029-06-01
    r = ap.assess_piping(**nps2_args(piping_class="1"))
    assert r["next_inspection_interval_years"] == pytest.approx(5.0)
    assert r["interval_basis"] == "class maximum"
    assert r["next_inspection_date"] == "2029-06-01"


# --- t-min ---

def test_unknown_material_lowest_s_times_e_not_lowest_s():
    # C: S 120, E 0.80 -> SE 96; D: S 110, E 1.00 -> SE 110. Lowest S is D,
    # lowest SE is C, and C gives the thicker wall:
    # t_C = 2 x 60.3 / (2 (96 + 0.8)) = 120.6 / 193.6 = 0.622934 mm
    # t_D = 120.6 / (2 (110 + 0.8)) = 120.6 / 221.6 = 0.544224 mm
    c = {"name": "C", "allowable_stress_mpa": 120.0, "quality_factor": 0.80}
    d = {"name": "D", "allowable_stress_mpa": 110.0, "quality_factor": 1.00}
    r = ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                       design_temperature_c=20.0, candidate_materials=[d, c],
                       material_known=False)
    assert r.governing_material == "C"
    assert r.t_min_mm == pytest.approx(120.6 / 193.6)
    assert {row["name"]: row["pressure_design_thickness_mm"] for row in r.candidates}["D"] \
        == pytest.approx(120.6 / 221.6)
    assert r.governs == "pressure"
    assert any("no structural minimum" in n for n in r.notes)


def test_known_material_needs_one_candidate():
    with pytest.raises(ValueError, match="exactly one"):
        ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                       design_temperature_c=20.0, candidate_materials=[CAND_A, CAND_B],
                       material_known=True)
    r = ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                       design_temperature_c=20.0, candidate_materials=[CAND_A],
                       material_known=True)
    assert not any("material unknown" in n for n in r.notes)


def test_allowances_add_to_t():
    # t = 0.520725; c = 0.5 mechanical + 1.0 corrosion -> t_m = 2.020725 mm
    r = ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                       design_temperature_c=20.0, candidate_materials=[CAND_A],
                       material_known=True, mechanical_allowance_mm=0.5,
                       corrosion_allowance_mm=1.0)
    assert r.t_min_mm == pytest.approx(120.6 / 231.6 + 1.5)


def test_candidate_without_stress_is_refused():
    with pytest.raises(ValueError, match="allowable_stress_mpa"):
        ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                       design_temperature_c=20.0, candidate_materials=[{"name": "TP304"}],
                       material_known=False)


def test_default_y_refused_above_482_c():
    with pytest.raises(ValueError, match="state y"):
        ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                       design_temperature_c=500.0, candidate_materials=[CAND_A],
                       material_known=True, weld_strength_factor=1.0)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), -2.0, 0.0])
def test_tmin_rejects_bad_pressure(bad):
    with pytest.raises(ValueError):
        ap.piping_tmin(design_pressure_mpa=bad, outside_diameter_mm=60.3,
                       design_temperature_c=20.0, candidate_materials=[CAND_A],
                       material_known=True)


def test_tmin_nan_stress_refused():
    # E is stated, so the refusal comes from the NaN stress, not from a missing E.
    with pytest.raises(ValueError, match="allowable_stress_mpa"):
        ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                       design_temperature_c=20.0,
                       candidate_materials=[{"name": "x", "allowable_stress_mpa": float("nan"),
                                            "quality_factor": 1.0}],
                       material_known=True)


def test_tmin_numpy_inputs_match_float():
    # Same 0.520725 mm with NumPy scalars throughout.
    cand = {"name": "A", "allowable_stress_mpa": np.float32(115.0), "quality_factor": np.int64(1)}
    r = ap.piping_tmin(design_pressure_mpa=np.float64(2.0), outside_diameter_mm=np.float32(60.3),
                       design_temperature_c=np.int16(20), candidate_materials=[cand],
                       material_known=True)
    assert r.t_min_mm == pytest.approx(120.6 / 231.6, rel=1e-6)


def test_material_known_must_be_bool():
    with pytest.raises(TypeError):
        ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                       design_temperature_c=20.0, candidate_materials=[CAND_A],
                       material_known="no")


# --- Readings and rates ---

def test_readings_in_wrong_order_are_sorted_and_noted():
    shuffled = [NPS2_READINGS[2], NPS2_READINGS[0], NPS2_READINGS[1]]
    r = ap.corrosion_rates(shuffled)
    assert r.short_term_mm_yr == pytest.approx(0.10)
    assert r.initial.thickness_mm == 3.91
    assert any("not in date order" in n for n in r.notes)


def test_duplicate_date_refused():
    with pytest.raises(ValueError, match="two readings on"):
        ap.corrosion_rates([("2020-01-01", 5.0), ("2020-01-01", 4.9)])


def test_two_readings_single_interval():
    # 2020-01-01 -> 2024-01-01 = 1461 d = 4.000 yr; (5.0 - 4.6) / 4 = 0.100 mm/yr
    r = ap.corrosion_rates([(dt.date(2020, 1, 1), 5.0), (dt.date(2024, 1, 1), 4.6)])
    assert r.long_term_mm_yr == r.short_term_mm_yr == pytest.approx(0.10)
    assert r.governing_basis == "single-interval"


def test_zero_rate_gives_class_maximum():
    # No loss: interval = class 2 max 10 yr; 2024-01-01 + 3652 d = 2033-12-31
    readings = [("2016-01-01", 3.9), ("2020-01-01", 3.9), ("2024-01-01", 3.9)]
    r = ap.assess_piping(**nps2_args(readings=readings))
    assert r["governing_rate_basis"] == "none"
    assert r["remaining_life_years"] is None
    assert r["next_inspection_interval_years"] == 10.0
    assert r["next_inspection_date"] == "2033-12-31"


def test_wall_gain_is_refused_not_passed():
    readings = [("2016-01-01", 3.5), ("2020-01-01", 3.7), ("2024-01-01", 3.9)]
    with pytest.raises(ValueError, match="no pass"):
        ap.assess_piping(**nps2_args(readings=readings))


def test_wall_gain_below_tmin_still_fails():
    readings = [("2020-01-01", 1.5), ("2024-01-01", 1.7)]  # 1.7 < t_min 1.8
    r = ap.assess_piping(**nps2_args(readings=readings))
    assert r["screening_status"] == "fail"
    assert r["next_inspection_date"] == "2024-01-01"


def test_wall_below_tmin_fails_now():
    readings = [("2020-01-01", 2.0), ("2024-01-01", 1.75)]
    r = ap.assess_piping(**nps2_args(readings=readings))
    assert r["screening_status"] == "fail"
    assert r["remaining_life_years"] == 0.0
    assert r["interval_basis"] == "at or below t-min"


@pytest.mark.parametrize("bad", [float("nan"), -3.0, 0.0, float("inf")])
def test_bad_thickness_refused(bad):
    with pytest.raises(ValueError):
        ap.corrosion_rates([("2020-01-01", 4.0), ("2024-01-01", bad)])


def test_bool_thickness_refused():
    with pytest.raises(TypeError):
        ap.corrosion_rates([("2020-01-01", 4.0), ("2024-01-01", True)])


def test_numpy_unsigned_readings_do_not_wrap():
    # uint16 9 then 10: a wrap would give 65535 mm loss; the rate is wall gain
    r = ap.corrosion_rates([("2020-01-01", np.uint16(9)), ("2024-01-01", np.uint16(10))])
    assert r.short_term_mm_yr == pytest.approx(-0.25)
    assert r.governing_basis == "unresolved"


def test_bad_date_refused():
    with pytest.raises(ValueError, match="ISO date"):
        ap.corrosion_rates([("2020-13-01", 4.0), ("2024-01-01", 3.9)])


def test_single_reading_refused():
    with pytest.raises(ValueError, match="at least two"):
        ap.corrosion_rates([("2024-01-01", 3.9)])


# --- next_inspection_date and class table ---

def test_next_inspection_date_rounds_down():
    # 0.5 yr x 365.25 = 182.625 -> 182 d; 2024-01-01 + 182 d = 2024-07-01
    assert ap.next_inspection_date("2024-01-01", 0.5) == dt.date(2024, 7, 1)
    assert ap.next_inspection_date(dt.date(2024, 1, 1), np.float32(0.0)) == dt.date(2024, 1, 1)


@pytest.mark.parametrize("bad", [-1.0, float("nan")])
def test_next_inspection_date_rejects_bad_interval(bad):
    with pytest.raises(ValueError):
        ap.next_inspection_date("2024-01-01", bad)


def test_class_table_values():
    assert ap.code_max_interval(1)[0] == 5.0
    assert ap.code_max_interval("3")[0] == 10.0
    assert ap.code_max_interval("injection_point")[0] == 3.0
    assert ap.code_max_interval(None, 6)[0] == 6.0
    with pytest.raises(ValueError):
        ap.code_max_interval("4")
    with pytest.raises(TypeError):
        ap.code_max_interval(True)


def test_required_life_fails_status():
    # NPS 2 RL 15.0 yr < 20 required -> fail, interval still 7.5 yr
    r = ap.assess_piping(**nps2_args(required_remaining_life_years=20.0))
    assert r["screening_status"] == "fail"
    assert r["next_inspection_date"] == "2031-12-01"


# --- MCP tool ---

def test_run_tool_ok_and_json_safe():
    import json

    out = ap.run_tool(nps2_args())
    assert out["status"] == "ok"
    assert out["result"]["next_inspection_date"] == "2031-12-01"
    assert out["warnings"] and out["assumptions"]
    json.dumps(out)


def test_run_tool_refuses_bad_input():
    out = ap.run_tool(nps2_args(design_pressure_mpa=float("nan")))
    assert out["status"] == "refused" and out["result"] is None
    assert ap.run_tool({"bogus": 1})["status"] == "refused"
    assert "missing" in ap.run_tool({})["reason"]
    assert ap.run_tool([1, 2])["status"] == "refused"


def test_schema_required_fields_are_properties():
    props = ap.TOOL_INPUT_SCHEMA["properties"]
    assert set(ap.TOOL_INPUT_SCHEMA["required"]) <= set(props)
    assert math.isclose(ap.CLASS_MAX_INTERVAL_YEARS["2"], 10.0)


# --- Second reader, round 2 ---

def walls(a, b):
    # 2020-01-01 -> 2024-01-01 = 1461 d = 4.000 yr exactly
    return [{"date": "2020-01-01", "thickness_mm": a},
            {"date": "2024-01-01", "thickness_mm": b}]


X_130 = dict(name="X", allowable_stress_mpa=130.8, quality_factor=1)


def test_wall_equal_to_tmin_fails_with_structural_minimum():
    # t = 8 x 60.3 / (2 (130.8 + 8 x 0.4)) = 482.4 / 268 = 1.800 mm (1.7999999999999998
    # after the unit conversion); structural 1.800 mm; wall 1.800 mm -> at t-min, fail now.
    out = ap.run_tool(nps2_args(readings=walls(1.8, 1.8), design_pressure_mpa=8,
                                candidate_materials=[X_130], material_known=True))
    r = out["result"]
    assert out["status"] == "ok"
    assert r["t_min_mm"] >= r["t_min"]["pressure_plus_allowances_mm"]  # numerical max kept
    assert r["t_min_mm"] == pytest.approx(1.8)
    assert r["screening_status"] == "fail"
    assert r["remaining_life_years"] == 0.0
    assert r["next_inspection_date"] == "2024-01-01"
    assert r["interval_basis"] == "at or below t-min"


@pytest.mark.parametrize("b", [1.8, np.float32(1.8), np.int32(2)])
def test_wall_equal_to_pressure_tmin_fails_without_structural_minimum(b):
    # No structural minimum. P = 8 MPa: t_min = 482.4 / 268 = 1.800 mm (1.7999999999999998
    # in floating point); a 1.8 mm wall equals it and fails. For the int32 2 mm wall,
    # t = 2.000 needs 4 (130.8 + 0.4 P) = 60.3 P, so P = 523.2 / 58.7 = 8.913118 MPa.
    p = 8 if float(b) < 1.9 else 523.2 / 58.7
    out = ap.run_tool(nps2_args(readings=walls(3.0, b), design_pressure_mpa=p,
                                candidate_materials=[X_130], material_known=True,
                                structural_minimum_mm=None))
    r = out["result"]
    assert r["t_min_mm"] == pytest.approx(float(b), rel=1e-6)
    assert r["screening_status"] == "fail"
    assert r["remaining_life_years"] == 0.0
    assert r["next_inspection_date"] == "2024-01-01"


def test_tmin_tie_keeps_larger_value():
    r = ap.piping_tmin(design_pressure_mpa=8, outside_diameter_mm=60.3,
                       design_temperature_c=20.0, candidate_materials=[X_130],
                       material_known=True, structural_minimum_mm=1.8)
    assert r.t_min_mm == max(r.pressure_plus_allowances_mm, 1.8) == 1.8
    assert r.governs == "structural"


def test_quality_factor_is_required_on_every_path():
    # Without E the screen used E = 1: 889 / 238 = 3.735294 mm < 4.0 mm, a pass.
    # With E = 0.85: 889 / (2 (97.75 + 4)) = 889 / 203.5 = 4.368550 mm > 4.0 mm, a fail.
    no_e = dict(name="X", allowable_stress_mpa=115)
    out = ap.run_tool(nps3_args(readings=walls(4.4, 4.0), candidate_materials=[no_e],
                                material_known=True))
    assert out["status"] == "refused" and "quality_factor" in out["reason"]
    assert "quality_factor" in ap.TOOL_INPUT_SCHEMA["properties"]["candidate_materials"][
        "items"]["required"]
    with pytest.raises(ValueError, match="quality_factor"):
        ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                       design_temperature_c=20.0, candidate_materials=[no_e],
                       material_known=True)
    with pytest.raises(TypeError):
        ap.Candidate("X", 115.0)  # no default E
    with pytest.raises(ValueError):
        ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                       design_temperature_c=20.0,
                       candidate_materials=[dict(no_e, quality_factor=None)],
                       material_known=True)
    r = ap.run_tool(nps3_args(readings=walls(4.4, 4.0),
                              candidate_materials=[dict(no_e, quality_factor=0.85)],
                              material_known=True))["result"]
    assert r["t_min_mm"] == pytest.approx(889 / 203.5)
    assert r["screening_status"] == "fail"


def test_exact_four_year_interval_keeps_its_day():
    # Loss 0.6 mm over 1461 d = 4.000 yr -> 0.15 mm/yr; RL = (3.0 - 1.8) / 0.15 = 8 yr;
    # half 4 yr x 365.25 = 1461 d exactly -> 2024-01-01 + 1461 d = 2028-01-01.
    r = ap.assess_piping(**nps2_args(readings=walls(3.6, 3.0)))
    assert r["next_inspection_interval_years"] == pytest.approx(4.0)
    assert r["next_inspection_date"] == "2028-01-01"


def test_next_inspection_date_whole_days_and_fractions():
    # The interval is read as the decimal it prints as, then floored exactly:
    # 4.0 yr = 1461 d; 1460.5 d stays 1460 d.
    assert ap.next_inspection_date("2024-01-01", 4.0) == dt.date(2028, 1, 1)
    assert ap.next_inspection_date("2024-01-01", 1460.5 / 365.25) == dt.date(2027, 12, 31)
    assert ap.next_inspection_date("2024-01-01", np.int32(4)) == dt.date(2028, 1, 1)


@pytest.mark.parametrize("readings", [None, walls(3.9, 3.9), walls(3.6, 3.0)])
def test_stated_maximum_is_not_called_class_maximum(readings):
    # Stated 6 yr: zero rate -> 6 x 365.25 = 2191.5 -> 2191 d from 2024-06-01 = 2030-06-01.
    over = {} if readings is None else {"readings": readings}
    out = ap.run_tool(nps2_args(piping_class=None, code_max_interval_years=6, **over))
    basis = out["result"]["interval_basis"]
    assert "class" not in basis
    assert basis.startswith("stated maximum") or basis == "half remaining life"
    if readings is None:
        assert out["result"]["next_inspection_date"] == "2030-06-01"
        assert basis == "stated maximum"
    elif readings[0]["thickness_mm"] == 3.9:
        assert basis == "stated maximum (zero rate)"


def test_date_past_year_9999_is_refused_not_raised():
    out = ap.run_tool(nps2_args(readings=[{"date": "9998-01-01", "thickness_mm": 3.9},
                                          {"date": "9999-01-01", "thickness_mm": 3.9}]))
    assert out["status"] == "refused" and "date" in out["reason"]


def test_default_w_boundary_427_c():
    ok = ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                        design_temperature_c=427.0, candidate_materials=[CAND_A],
                        material_known=True)
    assert ok.weld_strength_factor == 1.0
    with pytest.raises(ValueError, match="weld_strength_factor"):
        ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                       design_temperature_c=428.0, candidate_materials=[CAND_A],
                       material_known=True)


def test_missing_candidate_column_refused():
    # A fully missing column: no candidate states S or E.
    out = ap.run_tool(nps2_args(candidate_materials=[{"name": "A"}, {"name": "B"}]))
    assert out["status"] == "refused"


# --- Second reader, round 3 ---

X_146 = dict(name="X", allowable_stress_mpa=146.35, quality_factor=1)


@pytest.mark.parametrize("wall", [2.2, np.float32(2.2)])
def test_float32_wall_at_structural_limit_fails(wall):
    # Zero rate (same wall twice). Pressure needs only 120.6 / 231.6 = 0.520725 mm;
    # the 2.200 mm structural minimum governs. float32 2.2 widens to
    # 2.200000047683716 (rounds up); the screen reads it as the 2.2 it was given.
    r = ap.run_tool(nps2_args(readings=walls(wall, wall), structural_minimum_mm=2.2))["result"]
    assert r["screening_status"] == "fail"
    assert r["remaining_life_years"] == 0.0
    assert r["next_inspection_date"] == "2024-01-01"


@pytest.mark.parametrize("wall,stress", [
    (2.2, 146.35), (np.float32(2.2), 146.35), (2.2, np.float32(146.35)),
    (np.float32(2.2), np.float32(146.35)),
])
def test_float32_wall_at_pressure_limit_fails(wall, stress):
    # No structural minimum: t = 11 x 60.3 / (2 (146.35 + 11 x 0.4)) = 663.3 / 301.5
    # = 2.200 mm exactly. float32 146.35 widens to 146.35000610 (up), which lowers t.
    out = ap.run_tool(nps2_args(
        readings=walls(3.0, wall), structural_minimum_mm=None, design_pressure_mpa=11,
        candidate_materials=[dict(X_146, allowable_stress_mpa=stress)], material_known=True))
    r = out["result"]
    assert r["t_min_mm"] == pytest.approx(2.2)
    assert r["screening_status"] == "fail"
    assert r["remaining_life_years"] == 0.0
    assert r["next_inspection_date"] == "2024-01-01"


@pytest.mark.parametrize("wall,limit", [
    (1.8, np.float32(1.8)), (np.float32(1.8), 1.8), (np.float32(1.8), np.float32(1.8)),
])
def test_float32_rounding_down_still_fails_at_equality(wall, limit):
    # float32 1.8 widens to 1.7999999523162842 (rounds down). As the limit it would
    # leave a 1.8 mm wall 4.8e-8 mm above it; read as 1.8 the wall equals it.
    r = ap.run_tool(nps2_args(readings=walls(wall, wall), structural_minimum_mm=limit))["result"]
    assert r["t_min_mm"] == 1.8
    assert r["screening_status"] == "fail"
    assert r["next_inspection_date"] == "2024-01-01"


def test_as_decimal_leaves_other_types_and_bad_values_alone():
    assert ap._as_decimal(np.float32(2.2)) == 2.2
    assert ap._as_decimal(np.float16(0.5)) == 0.5
    assert ap._as_decimal(np.int32(2)) == 2 and isinstance(ap._as_decimal(np.int32(2)), np.int32)
    assert ap._as_decimal(np.float64(2.2)) == 2.2
    assert math.isnan(ap._as_decimal(np.float32("nan")))
    with pytest.raises(ValueError):
        ap.corrosion_rates([("2020-01-01", 4.0), ("2024-01-01", np.float32("nan"))])
    with pytest.raises(ValueError):
        ap.piping_tmin(design_pressure_mpa=np.float32("inf"), outside_diameter_mm=60.3,
                       design_temperature_c=20.0, candidate_materials=[CAND_A],
                       material_known=True)


def test_real_fraction_below_whole_day_is_floored():
    # P 12.16, D 88.9, S 110, E 1: t = 1081.024 / 229.728 = 33782/7179 = 4.705669 mm.
    # Loss 0.28 mm in 3653 d. Half-life in days = (5.13 - 33782/7179) x 3653 / (2 x 0.28)
    # = 2768 - 1/402024 = 2767.999997512586 d (0.215 s short) -> 2767 d -> 2031-12-29.
    r = ap.run_tool(nps3_args(
        readings=[dict(date="2014-06-01", thickness_mm=5.41),
                  dict(date="2024-06-01", thickness_mm=5.13)],
        design_pressure_mpa=12.16, material_known=True,
        candidate_materials=[dict(name="X", allowable_stress_mpa=110, quality_factor=1)],
    ))["result"]
    assert r["t_min_mm"] == pytest.approx(33782 / 7179)
    assert r["next_inspection_interval_years"] * 365.25 == pytest.approx(2768 - 1 / 402024)
    assert r["next_inspection_date"] == "2031-12-29"
    # The exact four years beside it still keeps its day (2028-01-01).
    assert ap.assess_piping(**nps2_args(readings=walls(3.6, 3.0)))["next_inspection_date"] \
        == "2028-01-01"


def test_next_inspection_date_has_no_snap():
    # The ULP snap is cut: a year count just short of 4 is floored to 1460 d.
    # assess_piping passes exact day counts, so it never relies on a snap.
    assert ap.next_inspection_date("2024-01-01", 3.9999999999999947) == dt.date(2027, 12, 31)
    assert ap.next_inspection_date("2024-06-01", (2768 - 1e-6) / 365.25) == dt.date(2031, 12, 29)
    # 8 yr = 2922 d exactly: 2024-06-01 -> 2032-06-01.
    assert ap.next_inspection_date("2024-06-01", 8) == dt.date(2032, 6, 1)


def test_huge_stated_maximum_is_refused_not_raised():
    # 1e306 yr x 365.25 overflows to inf before the date is formed.
    out = ap.run_tool(nps2_args(piping_class=None, code_max_interval_years=1e306,
                                readings=walls(3.9, 3.9)))
    assert out["status"] == "refused" and "date" in out["reason"]
    with pytest.raises(ValueError, match="past"):
        ap.next_inspection_date("2024-01-01", 1e306)


def test_default_w_assumption_says_at_or_below():
    r = ap.piping_tmin(design_pressure_mpa=2.0, outside_diameter_mm=60.3,
                       design_temperature_c=427.0, candidate_materials=[CAND_A],
                       material_known=True)
    assert any("at or below 427 C" in a for a in r.assumptions)


# --- Second reader, round 4 ---

def test_exact_four_years_from_decimal_differences_keeps_its_day():
    # Loss 3.52 - 3.36 = 0.16 mm in 1461 d -> 0.04 mm/yr. Structural 3.04 governs
    # (pressure needs 0.520725 mm). RL = 0.32 / 0.04 = 8 yr, half 4 yr = 1461 d
    # -> 2028-01-01. In floats the product is 1460.999999999998 d (9 ULPs short).
    r = ap.run_tool(nps2_args(readings=walls(3.52, 3.36), structural_minimum_mm=3.04))["result"]
    assert r["next_inspection_date"] == "2028-01-01"


def _exact_half_life_days(a, b, limit, span=1461):
    # Exact: (b - limit) x span / (2 (a - b)) days, from the decimals given.
    from fractions import Fraction as F
    return (F(str(b)) - F(str(limit))) * span / (2 * (F(str(a)) - F(str(b))))


def test_exact_sweep_two_decimal_walls_and_limits():
    # Every 2-decimal wall pair and structural limit on a grid; the date must be
    # start + floor(exact days), never a day early or late.
    start = dt.date(2024, 1, 1)
    checked = whole = 0
    for a100 in range(300, 400, 7):
        for b100 in range(250, a100, 5):
            for l100 in range(180, b100, 9):
                a, b, lim = a100 / 100, b100 / 100, l100 / 100
                days = _exact_half_life_days(a, b, lim)
                if days >= 10 * 365.25:
                    continue  # class maximum governs
                r = ap.run_tool(nps2_args(readings=walls(a, b), structural_minimum_mm=lim))
                want = start + dt.timedelta(days=math.floor(days))
                assert r["result"]["next_inspection_date"] == want.isoformat(), (a, b, lim)
                checked += 1
                whole += days.denominator == 1
    assert checked > 500 and whole > 10


@pytest.mark.parametrize("make", [np.float32, lambda x: np.array(x, dtype=np.float32)])
def test_float32_zero_d_array_wall_at_structural_limit_fails(make):
    w = make(2.2)
    r = ap.run_tool(nps2_args(readings=walls(w, w), structural_minimum_mm=2.2))["result"]
    assert r["screening_status"] == "fail"
    assert r["next_inspection_date"] == "2024-01-01"


def test_zero_d_arrays_and_numpy_ints_read_as_their_values():
    assert ap._as_decimal(np.array(2.2, dtype=np.float32)) == 2.2
    assert ap._as_decimal(np.array(3, dtype=np.int32)) == 3
    out = ap.run_tool(nps2_args(readings=walls(np.array(3.6), np.int32(3)),
                                structural_minimum_mm=np.array(1, dtype=np.int32)))
    assert out["status"] == "ok"
    # Half-life days = (3 - 1) x 1461 / (2 x 0.6) = 2435 d exactly (6.667 yr).
    # 2024-01-01 + 2192 d = 2030-01-01, + 243 d (Jan to Aug) = 2030-09-01.
    assert out["result"]["next_inspection_date"] == "2030-09-01"
    bad = ap.run_tool(nps2_args(readings=walls(np.array([3.6, 3.5]), 3.0)))
    assert bad["status"] == "refused"
    nan = ap.run_tool(nps2_args(readings=walls(np.array(np.nan, dtype=np.float32), 3.0)))
    assert nan["status"] == "refused"


@pytest.mark.parametrize("temperature", [-273.15, -1e308])
def test_temperature_must_be_above_absolute_zero(temperature):
    assert ap.run_tool(nps2_args(design_temperature_c=temperature))["status"] == "refused"
    assert ap.run_tool(nps2_args(design_temperature_c=-1))["status"] == "ok"


def test_required_life_cannot_be_negative():
    assert ap.run_tool(nps2_args(required_remaining_life_years=-1))["status"] == "refused"
    assert ap.run_tool(nps2_args(required_remaining_life_years=0))["status"] == "ok"


@pytest.mark.parametrize("index", [0, 1, 2])
def test_every_reading_needs_a_positive_bore(index):
    # Even the intermediate reading omitted from LT and ST belongs to this pipe.
    readings = [*NPS2_READINGS[:1], dict(date="2018-06-01", thickness_mm=3.8), *NPS2_READINGS[1:]]
    readings[index] = dict(readings[index], thickness_mm=30.15)  # 60.3 - 2 * 30.15 = 0
    assert ap.run_tool(nps2_args(readings=readings))["status"] == "refused"


@pytest.mark.parametrize("date", ["20200101", "2020-W01-3"])
def test_reading_date_matches_calendar_date_schema(date):
    readings = [dict(date=date, thickness_mm=3.6), NPS2_READINGS[-1]]
    assert ap.run_tool(nps2_args(readings=readings))["status"] == "refused"


@pytest.mark.parametrize("candidate", [dict(CAND_A, source=False), ap.Candidate("X", 115, 1, np.nan)])
def test_source_must_be_text_on_both_paths(candidate):
    assert ap.run_tool(nps2_args(candidate_materials=[candidate]))["status"] == "refused"


def test_equal_effective_stresses_keep_first_candidate():
    # B31.3 (3a) uses SE = 140 * 0.81 = 113.4 MPa for both.
    cands = [ap.Candidate("first", 140, 0.81), ap.Candidate("second", 113.4, 1)]
    r = ap.assess_piping(**nps2_args(candidate_materials=cands))
    assert r["t_min"]["governing_material"] == "first"
    assert r["t_min"]["pressure_design_thickness_mm"] == pytest.approx(120.6 / 228.4)


@pytest.mark.parametrize("three", [False, True])
def test_decimal_loss_governs_life_as_well_as_date(three):
    # API 570 §§7.1.2, 7.2. Loss 1e-15 mm / 4 yr, margin 1.200 mm.
    readings = walls(3.000000000000001, 3.0)
    if three:
        readings.insert(0, dict(date="2016-01-01", thickness_mm=3.0))
    r = ap.assess_piping(**nps2_args(readings=readings, required_remaining_life_years=5e15))
    assert r["screening_status"] == "fail"
    assert r["governing_rate_mm_yr"] == pytest.approx(2.5e-16, abs=0)
    assert r["remaining_life_years"] == pytest.approx(4.8e15)


@pytest.mark.parametrize("first", [[], [("2020-01-01", 4)]])
def test_unrepresentable_rate_is_refused(first):
    # 1e308 mm in one day exceeds the finite mm/yr range.
    with pytest.raises(ValueError, match="rate"):
        ap.corrosion_rates(first + [("2023-12-31", 1e308), ("2024-01-01", 3)])


def test_integer_loss_cannot_round_to_zero():
    # Rounding both to 1e16 would give an unbounded life.
    with pytest.raises(ValueError, match="precision"):
        ap.corrosion_rates(walls(10**16 + 1, 10**16))


@pytest.mark.skipif(np.finfo(np.longdouble).nmant <= 52, reason="no extended precision")
def test_extended_precision_cannot_round_up_to_a_whole_day():
    years = np.nextafter(np.longdouble(4), np.longdouble(0))
    with pytest.raises(ValueError, match="precision"):
        ap.next_inspection_date("2024-01-01", years)


@pytest.mark.parametrize("bad", [True, float("nan"), "", 0, -1])
def test_stated_maximum_does_not_validate_a_bad_class(bad):
    with pytest.raises((ValueError, TypeError)):
        ap.code_max_interval(bad, 6)
    assert ap.code_max_interval("2", 6) == (6, "stated")


def test_decimal_margin_cannot_round_up_to_required_life():
    # 5.6e-9 mm / 0.1 mm/yr = 5.6e-8 yr, below the requirement by more than 1e-9 relative.
    r = ap.assess_piping(**nps2_args(
        readings=walls(3.4000000056, 3.0000000056), structural_minimum_mm=3,
        required_remaining_life_years=5.600000015e-8,
    ))
    assert r["screening_status"] == "fail"
    assert r["remaining_life_years"] == pytest.approx(5.6e-8, rel=1e-12, abs=0)


def test_elapsed_rate_overflow_cannot_govern():
    from digitalmodel.asset_integrity import inspection_planning

    with pytest.raises(ValueError, match="rate"):
        inspection_planning.api570_corrosion_rates(1e308, 4, 3, 0.02, 0.01)


@pytest.mark.parametrize("wall", [30.15, 31.0])
def test_structural_minimum_needs_a_positive_bore(wall):
    # ID = 60.3 - 2t gives 0 or -1.7 mm. A 1.800 mm minimum leaves 56.7 mm.
    out = ap.run_tool(nps2_args(structural_minimum_mm=wall))
    assert out["status"] == "refused"
    assert "structural_minimum_mm" in out["reason"]
    assert ap.assess_piping(**nps2_args())["t_min_mm"] == 1.8


def test_missing_calendar_date_cannot_give_nan_years():
    import pandas as pd

    # 2020 through 2023 include one leap day, 1461 / 365.25 = 4 yr.
    assert ap.years_between(pd.Timestamp("2020-01-01"), "2024-01-01") == 4
    with pytest.raises(ValueError, match="start"):
        ap.years_between(pd.NaT, pd.NaT)
    with pytest.raises(ValueError, match="last_date"):
        ap.next_inspection_date(pd.NaT, 5)
