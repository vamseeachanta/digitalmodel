"""API 570 piping screen (#5910): rates, t-min, remaining life, next inspection.

Every expected number below is a hand calculation written out in the comment
beside it, not a value read back from the code. The two worked examples use
synthetic readings on public pipe sizes (ASME B36.19 outside diameters).
"""

import datetime as dt

import pytest

from digitalmodel.asset_integrity.api570_piping import (
    CANDIDATE_LIBRARY,
    NOTICE,
    assess_piping,
    code_max_interval,
    corrosion_rates,
    piping_tmin,
    run_tool,
)
from digitalmodel.asset_integrity.inspection_planning import next_inspection_date

KSI = 6.894757293168361  # MPa per ksi

# Example A: NPS 2 (OD 60.3 mm) stainless, material unknown (TP304 or TP304L).
NPS2_READINGS = [
    {"date": "2012-03-15", "thickness_mm": 3.85},
    {"date": "2020-03-15", "thickness_mm": 3.69},
    {"date": "2024-03-15", "thickness_mm": 3.29},
]
NPS2 = dict(
    readings=NPS2_READINGS,
    design_pressure_mpa=1.5,
    outside_diameter_mm=60.3,
    design_temperature_c=38.0,
    candidate_materials=["A312 TP304 seamless", "A312 TP304L seamless"],
    material_known=False,
    structural_minimum_mm=1.8,
    piping_class="2",
)

# Example B: NPS 3 (OD 88.9 mm) stainless, material unknown, one welded candidate.
NPS3_READINGS = [
    {"date": "2016-05-01", "thickness_mm": 3.00},
    {"date": "2021-05-01", "thickness_mm": 2.80},
    {"date": "2025-05-01", "thickness_mm": 2.65},
]
NPS3 = dict(
    readings=NPS3_READINGS,
    design_pressure_mpa=4.0,
    outside_diameter_mm=88.9,
    design_temperature_c=38.0,
    candidate_materials=["A312 TP304L seamless", "A312 TP316L seamless", "A312 TP316L welded"],
    material_known=False,
    structural_minimum_mm=1.3,
    piping_class="2",
)


# --- 1. corrosion rates -----------------------------------------------------


def test_short_term_spike_governs_and_is_not_averaged():
    r = corrosion_rates(NPS2_READINGS)
    # 2012-03-15 -> 2024-03-15 = 4383 d = 12.0 yr; LT = (3.85 - 3.29)/12 = 0.046667
    assert r.long_term_mm_yr == pytest.approx(0.56 / 12.0, rel=1e-12)
    # 2020-03-15 -> 2024-03-15 = 1461 d = 4.0 yr; ST = 0.40/4 = 0.10
    assert r.short_term_mm_yr == pytest.approx(0.10, rel=1e-12)
    assert r.governing_mm_yr == pytest.approx(0.10, rel=1e-12)
    assert r.governing_basis == "short_term"
    assert "not averaged" in r.reason


def test_long_term_governs_when_the_recent_rate_is_lower():
    r = corrosion_rates(NPS3_READINGS)
    # 2016-05-01 -> 2025-05-01 = 3287 d; LT = 0.35/(3287/365.25) = 0.0388920
    assert r.long_term_mm_yr == pytest.approx(0.35 / (3287 / 365.25), rel=1e-12)
    # 2021-05-01 -> 2025-05-01 = 1461 d = 4.0 yr; ST = 0.15/4 = 0.0375
    assert r.short_term_mm_yr == pytest.approx(0.0375, rel=1e-12)
    assert r.governing_basis == "long_term"
    assert r.governing_mm_yr == pytest.approx(r.long_term_mm_yr, rel=1e-12)
    assert "corrosion specialist" in r.reason


def test_readings_are_sorted_by_date_before_rates():
    shuffled = [NPS2_READINGS[2], NPS2_READINGS[0], NPS2_READINGS[1]]
    r = corrosion_rates(shuffled)
    assert r.initial.date == dt.date(2012, 3, 15)
    assert r.previous.date == dt.date(2020, 3, 15)
    assert r.short_term_mm_yr == pytest.approx(0.10, rel=1e-12)


def test_wall_growth_warns_and_counts_as_zero_loss():
    # ST = (3.00 - 3.05)/4 = -0.0125 (growth); LT = (3.20 - 3.05)/8 = 0.01875
    r = corrosion_rates([
        {"date": "2016-01-01", "thickness_mm": 3.20},
        {"date": "2020-01-01", "thickness_mm": 3.00},
        {"date": "2024-01-01", "thickness_mm": 3.05},
    ])
    assert r.short_term_mm_yr < 0.0
    assert r.governing_basis == "long_term"
    assert any("negative" in w for w in r.warnings)


def test_an_earlier_faster_interval_is_flagged():
    # intervals: 0.02, 0.30 (spike), 0.02 mm/yr; LT = 0.34/3 = 0.1133, ST = 0.02
    r = corrosion_rates([
        {"date": "2020-01-01", "thickness_mm": 4.00},
        {"date": "2020-12-31", "thickness_mm": 3.98},
        {"date": "2021-12-31", "thickness_mm": 3.68},
        {"date": "2022-12-31", "thickness_mm": 3.66},
    ])
    assert r.governing_basis == "long_term"
    assert any("earlier interval" in w for w in r.warnings)


@pytest.mark.parametrize(
    "readings",
    [
        [{"date": "2020-01-01", "thickness_mm": 3.0}],
        [{"date": "2020-01-01", "thickness_mm": 3.0}, {"date": "2020-01-01", "thickness_mm": 2.9}],
        [{"date": "2020-13-01", "thickness_mm": 3.0}, {"date": "2021-01-01", "thickness_mm": 2.9}],
        [{"date": "2020-01-01", "thickness_mm": -3.0}, {"date": "2021-01-01", "thickness_mm": 2.9}],
    ],
    ids=["one-reading", "same-date", "bad-date", "negative-wall"],
)
def test_bad_readings_are_refused(readings):
    with pytest.raises(ValueError):
        corrosion_rates(readings)


# --- 2. t-min ---------------------------------------------------------------


def test_library_values_follow_the_stated_basis_and_are_assumed():
    # TP304L: min(70/3, 2*25/3) = 16.7 ksi; TP304: min(75/3, 2*30/3) = 20.0 ksi
    assert CANDIDATE_LIBRARY["A312 TP304L seamless"].allowable_stress_mpa == pytest.approx(16.7 * KSI)
    assert CANDIDATE_LIBRARY["A312 TP304 seamless"].allowable_stress_mpa == pytest.approx(20.0 * KSI)
    assert CANDIDATE_LIBRARY["A106 Grade B seamless"].allowable_stress_mpa == pytest.approx(20.0 * KSI)
    assert CANDIDATE_LIBRARY["A312 TP316L welded"].quality_factor == 0.85
    assert all(c.assumed for c in CANDIDATE_LIBRARY.values())


def test_unknown_material_takes_the_lowest_allowable_stress():
    t = piping_tmin(**{k: NPS2[k] for k in (
        "design_pressure_mpa", "outside_diameter_mm", "design_temperature_c",
        "candidate_materials", "material_known")})
    assert t.governing_material == "A312 TP304L seamless"
    # t = 1.5 * 60.3 / (2 (115.142 + 1.5 * 0.4)) = 90.45 / 231.484 = 0.390740 mm
    s = 16.7 * KSI
    assert t.pressure_design_thickness_mm == pytest.approx(90.45 / (2 * (s + 0.6)), rel=1e-12)
    assert t.pressure_design_thickness_mm == pytest.approx(0.39074, abs=5e-6)
    assert any("material unknown" in w for w in t.warnings)
    assert any("no structural minimum" in w for w in t.warnings)


def test_lowest_s_times_e_governs_with_a_welded_candidate():
    t = piping_tmin(**{k: NPS3[k] for k in (
        "design_pressure_mpa", "outside_diameter_mm", "design_temperature_c",
        "candidate_materials", "material_known", "structural_minimum_mm")})
    assert t.governing_material == "A312 TP316L welded"
    # SE = 115.1424 * 0.85 = 97.8711; t = 355.6 / (2 (97.8711 + 1.6)) = 355.6 / 198.9422 = 1.787454 mm
    se = 16.7 * KSI * 0.85
    assert t.t_min_mm == pytest.approx(355.6 / (2 * (se + 1.6)), rel=1e-12)
    assert t.t_min_mm == pytest.approx(1.787454, abs=5e-6)
    assert t.governs == "pressure"


def test_structural_minimum_governs_when_larger():
    t = piping_tmin(**{k: NPS2[k] for k in (
        "design_pressure_mpa", "outside_diameter_mm", "design_temperature_c",
        "candidate_materials", "material_known", "structural_minimum_mm")})
    assert t.governs == "structural"
    assert t.t_min_mm == 1.8
    assert t.pressure_plus_allowances_mm < 1.8


def test_allowances_add_to_the_pressure_thickness():
    t = piping_tmin(design_pressure_mpa=1.5, outside_diameter_mm=60.3, design_temperature_c=20.0,
                    candidate_materials=["A312 TP304L seamless"], material_known=True,
                    mechanical_allowance_mm=1.0, corrosion_allowance_mm=0.5)
    # t_m = t + c = 0.390740 + 1.0 + 0.5
    assert t.pressure_plus_allowances_mm == pytest.approx(t.pressure_design_thickness_mm + 1.5, rel=1e-12)
    assert any("corrosion allowance" in w for w in t.warnings)


def test_known_material_needs_exactly_one_candidate():
    with pytest.raises(ValueError, match="exactly one"):
        piping_tmin(design_pressure_mpa=1.5, outside_diameter_mm=60.3, design_temperature_c=20.0,
                    candidate_materials=["A312 TP304 seamless", "A312 TP304L seamless"],
                    material_known=True)


def test_library_value_refused_above_room_temperature():
    with pytest.raises(ValueError, match="state its allowable stress"):
        piping_tmin(design_pressure_mpa=1.5, outside_diameter_mm=60.3, design_temperature_c=150.0,
                    candidate_materials=["A312 TP304L seamless"], material_known=True)


def test_default_y_refused_above_482c():
    stated = {"name": "user alloy", "allowable_stress_mpa": 90.0, "quality_factor": 1.0}
    with pytest.raises(ValueError, match="state Y"):
        piping_tmin(design_pressure_mpa=1.0, outside_diameter_mm=60.3, design_temperature_c=500.0,
                    candidate_materials=[stated], material_known=True, weld_strength_factor=1.0)


# --- 3. worked examples, remaining life and date ---------------------------


def test_worked_example_nps2_hand_check():
    out = assess_piping(**NPS2)
    assert out["governing_rate_basis"] == "short_term"
    assert out["t_min_mm"] == 1.8 and out["t_min_governs"] == "structural"
    # RL = (3.29 - 1.80) / 0.10 = 14.9 yr; half = 7.45 yr < 10 yr class 2 maximum
    assert out["remaining_life_years"] == pytest.approx(14.9, rel=1e-12)
    assert out["next_inspection_interval_years"] == pytest.approx(7.45, rel=1e-12)
    assert out["interval_basis"] == "half remaining life"
    # floor(7.45 * 365.25) = 2721 d after 2024-03-15 = 2031-08-27
    assert out["next_inspection_date"] == "2031-08-27"
    # with LT alone: 1.49 / 0.046667 = 31.9 yr; the warning says so
    assert any("31.9 yr" in w for w in out["warnings"])


def test_worked_example_nps3_hand_check():
    out = assess_piping(**NPS3)
    assert out["governing_rate_basis"] == "long_term"
    assert out["governing_material"] == "A312 TP316L welded"
    # RL = (2.65 - 1.787454) / 0.0388920 = 22.18 yr; half 11.09 > 10, class maximum governs
    assert out["remaining_life_years"] == pytest.approx(22.178, abs=5e-3)
    assert out["next_inspection_interval_years"] == 10.0
    assert out["interval_basis"] == "class maximum"
    # floor(10 * 365.25) = 3652 d after 2025-05-01 = 2035-05-01
    assert out["next_inspection_date"] == "2035-05-01"


def test_at_or_below_tmin_fails_with_inspection_now():
    readings = [{"date": "2020-01-01", "thickness_mm": 2.0}, {"date": "2024-01-01", "thickness_mm": 1.7}]
    out = assess_piping(**{**NPS2, "readings": readings})
    assert out["screening_status"] == "fail"
    assert out["remaining_life_years"] == 0.0
    assert out["next_inspection_date"] == "2024-01-01"


def test_next_inspection_date_rounds_down():
    # 0.5 yr = 182.625 d -> 182 d
    assert next_inspection_date(dt.date(2024, 1, 1), 0.5) == dt.date(2024, 7, 1)
    with pytest.raises(ValueError):
        next_inspection_date(dt.date(2024, 1, 1), -1.0)


def test_class_maximum_from_table_or_refused():
    assert code_max_interval("1")[0] == 5.0
    assert code_max_interval("injection_point")[0] == 3.0
    assert code_max_interval(None, 4.0) == (4.0, "stated by the user")
    with pytest.raises(ValueError, match="piping_class"):
        code_max_interval(None, None)


# --- 4. Deckhand MCP tool ---------------------------------------------------


def test_tool_returns_rates_tmin_life_date_warnings_and_notice():
    out = run_tool(dict(NPS2))
    assert out["status"] == "ok"
    res = out["result"]
    for key in ("long_term_rate_mm_yr", "short_term_rate_mm_yr", "governing_rate_mm_yr",
                "governing_rate_reason", "t_min_mm", "remaining_life_years", "next_inspection_date"):
        assert key in res
    assert res["next_inspection_date"] == "2031-08-27"
    assert out["warnings"] and out["assumptions"]
    assert any("assumed" in a for a in out["assumptions"])
    assert out["notice"] == NOTICE == "Screening result. Verify with a qualified engineer before use."
    assert set(out["review"].values()) == {None}
    assert out["edition_basis"] and out["method_references"]


@pytest.mark.parametrize("drop", ["readings", "design_pressure_mpa", "candidate_materials", "material_known"])
def test_tool_refuses_a_missing_input(drop):
    args = {k: v for k, v in NPS2.items() if k != drop}
    out = run_tool(args)
    assert out["status"] == "refused"
    assert drop in out["reason"]
    assert out["result"] is None
    assert out["notice"] == NOTICE


def test_tool_refuses_unknown_inputs_and_missing_class():
    assert run_tool({**NPS2, "temperature": 20})["status"] == "refused"
    args = {k: v for k, v in NPS2.items() if k != "piping_class"}
    out = run_tool(args)
    assert out["status"] == "refused" and "piping_class" in out["reason"]


def test_tool_schema_names_units_in_titles():
    from digitalmodel.asset_integrity.api570_piping import TOOL_INPUT_SCHEMA

    props = TOOL_INPUT_SCHEMA["properties"]
    for key in ("design_pressure_mpa", "outside_diameter_mm", "design_temperature_c", "structural_minimum_mm"):
        title = props[key]["title"]
        assert "(" in title and ")" in title
    assert set(TOOL_INPUT_SCHEMA["required"]) <= set(props)
