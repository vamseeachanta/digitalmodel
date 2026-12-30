"""A missing or unsupported input cannot pass the stability screen (#3284).

Each test is a probe from the audit, named by its finding. The fixture has
W = 200 t, KG = 5 m and KM = 10 m, so GM = 5 m, with GZ = 0.03 m per degree to
40 deg. Values are arithmetic fixtures, not a design basis. The guards on
numeric input are in ``test_screening_numeric_guards.py``.
"""

import copy
import math

import pytest

from digitalmodel.naval_architecture.damage_stability_screening import (
    DamageCriteria,
    FloodedCompartment,
    damage_gz_analysis,
    evaluate_damage_case,
)
from digitalmodel.naval_architecture.vessel_stability_screening import (
    Citation,
    CraneHeelingCase,
    GZCurve,
    HydroRow,
    ImoIntactCriteria,
    LiftingCriteria,
    WeatherCriterion,
    WeightItem,
    imo_intact_criteria,
    lifting_check,
    max_kg_screening,
)
from digitalmodel.vessel_stability_screening.workflow import router

CITE_MAP = {"standard": "Synthetic basis", "edition": "2026", "clause": "1"}
CITE = Citation(**CITE_MAP)
HEEL = (0.0, 10.0, 20.0, 30.0, 40.0)
GZ = tuple(0.03 * h for h in HEEL)
CURVE = GZCurve(HEEL, GZ)
W = 200.0
WEATHER = {"wind_pressure_t_m2": 0.01, "windage_area_m2": 100.0,
           "windage_lever_m": 5.0, "citation": CITE_MAP}
LIFT = {"heeling_moment_t_m": 10.0,
        "criteria": {"max_equilibrium_heel_deg": 10.0, "citation": CITE_MAP}}
OFF = {"enabled": False, "reason": "screened in a separate run"}


def _settings(**changes):
    row = {"km_m": 10.0, "lcb_m": 20.0, "lcf_m": 20.0, "mct_t_m_per_cm": 5.0}
    return copy.deepcopy({
        "vessel": {"lbp_m": 40.0, "downflooding_angle_deg": 40.0,
                   "deck_edge_immersion_deg": 20.0,
                   "half_freeboard_immersion_deg": 10.3},
        "hydrostatics": {"table": [
            {"draft_m": 1.0, "displacement_t": 100.0, **row},
            {"draft_m": 3.0, "displacement_t": 300.0, **row}]},
        "loading_condition": {"items": [
            {"name": "ship", "weight_t": W, "vcg_m": 5.0, "lcg_m": 20.0,
             "contents": "solid"}]},
        "gz": {"heel_deg": list(HEEL), "gz_m": list(GZ)},
        **changes,
    })


def _run(tmp_path, settings):
    settings["output_dir"] = str(tmp_path / "results")
    cfg = router({"vessel_stability_screening": settings})
    result = cfg["vessel_stability_screening"]
    return cfg["screening_status"], result["status_reasons"], result


def _kn(kg=5.0):
    return [g + kg * math.sin(math.radians(h)) for g, h in zip(GZ, HEEL)]


def test_complete_case_passes_without_reasons(tmp_path):
    status, reasons, result = _run(tmp_path, _settings(
        criteria={"weather_cfr_170_170": WEATHER}, lifting=LIFT))
    assert (status, reasons) == ("pass", [])
    assert result["gm_fluid_m"] == pytest.approx(5.0)
    assert result["trim_status"] == "evaluated"
    assert result["excluded_checks"] == {}


# -- intact scope and inputs ---------------------------------------------------


def test_s01_missing_gz_is_not_a_pass(tmp_path):
    status, reasons, result = _run(tmp_path, _settings(
        gz=None, criteria={"weather_cfr_170_170": WEATHER}))
    assert result["criteria_failed"] == 0
    assert status == "not_evaluated"
    assert reasons == ["criteria.imo_intact was not evaluated: gz input is missing"]


@pytest.mark.parametrize("flag", [None, 0, "false"])
def test_s01_enable_flag_must_be_a_boolean(tmp_path, flag):
    with pytest.raises(ValueError, match="imo_intact.enabled must be true or false"):
        _run(tmp_path, _settings(criteria={
            "weather_cfr_170_170": WEATHER, "imo_intact": {"enabled": flag}}))


def test_s01_disabled_criteria_need_a_reason(tmp_path):
    def run(block):
        return _run(tmp_path, _settings(criteria={
            "weather_cfr_170_170": WEATHER, "imo_intact": block}))

    for reason in (None, "", "  ", True):
        status, reasons, _ = run({"enabled": False, "reason": reason})
        assert status == "not_evaluated"
        assert reasons == ["criteria.imo_intact is disabled without a reason"]
    status, _, result = run(OFF)
    assert status == "pass"
    assert result["excluded_checks"] == {"criteria.imo_intact": OFF["reason"]}


def test_s01_negative_curve_fails_with_the_intact_set_excluded(tmp_path):
    status, reasons, _ = _run(tmp_path, _settings(
        criteria={"weather_cfr_170_170": WEATHER, "imo_intact": OFF},
        gz={"heel_deg": list(HEEL), "gz_m": [-g for g in GZ]}))
    assert status == "fail"
    assert reasons == ["righting arm at 10 deg is -0.300 m, not positive"]


def test_s02_undeclared_free_surface_is_not_a_pass(tmp_path):
    settings = _settings()
    item = settings["loading_condition"]["items"][0]
    del item["contents"]
    status, reasons, result = _run(tmp_path, settings)
    assert status == "not_evaluated"
    assert reasons[0].startswith("free surface is not declared for ship")
    assert result["loading_condition_result"][0]["free_surface_basis"] == "not declared"
    # FSM 1200 t m over 200 t raises G by 6 m: GM = 5 - 6 = -1 m.
    item = _settings()["loading_condition"]["items"][0]
    item.update(contents="slack", fsm_t_m=1200.0)
    status, reasons, result = _run(tmp_path, _settings(loading_condition={"items": [item]}))
    assert status == "fail"
    assert result["gm_fluid_m"] == pytest.approx(-1.0)
    assert "fluid GM is -1.000 m, not positive" in reasons


@pytest.mark.parametrize("changes, basis", [
    ({"contents": "pressed_full"}, "pressed_full"),
    ({"contents": None, "fsm_t_m": 0.0}, "supplied fsm_t_m"),
    ({"contents": "slack", "fsm_t_m": 1.0}, "supplied fsm_t_m"),
    ({"contents": "slack", "free_surface": {
        "length_m": 2.0, "breadth_m": 2.0, "density_t_m3": 1.0}}, "rectangular tank"),
])
def test_s02_each_declaration_is_recorded(tmp_path, changes, basis):
    settings = _settings()
    settings["loading_condition"]["items"][0].update(changes)
    status, _, result = _run(tmp_path, settings)
    assert status == "pass"
    assert result["loading_condition_result"][0]["free_surface_basis"] == basis


@pytest.mark.parametrize("contents, fsm, message", [
    ("slack", 0.0, "does not match"), ("solid", 5.0, "does not match"),
    ("pressed_full", 5.0, "does not match"), ("water", 0.0, "must be one of"),
])
def test_s02_contents_and_moment_must_agree(contents, fsm, message):
    with pytest.raises(ValueError, match=message):
        WeightItem("tank", 1.0, 1.0, 1.0, fsm, contents)


@pytest.mark.parametrize("names, expected", [
    (("lcb_m",), "trim and end drafts not evaluated: lcb_m missing"),
    (("lcb_m", "mct_t_m_per_cm"),
     "trim and end drafts not evaluated: lcb_m, mct_t_m_per_cm missing"),
    (("lcf_m",), "end drafts not evaluated: lcf_m missing"),
])
def test_s03_missing_trim_data_is_stated(tmp_path, names, expected):
    settings = _settings()
    for row in settings["hydrostatics"]["table"]:
        for name in names:
            del row[name]
    _, _, result = _run(tmp_path, settings)
    assert result["trim_status"] == expected
    assert result["equilibrium_result"]["draft_aft_m"] is None


@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf])
@pytest.mark.parametrize("name", ["lcb_m", "lcf_m", "mct_t_m_per_cm", "tpc_t_per_cm"])
def test_s03_trim_data_is_finite(name, value):
    with pytest.raises(ValueError, match=f"{name} must be finite"):
        HydroRow(1.0, 100.0, 5.0, **{name: value})


@pytest.mark.parametrize("name", ["mct_t_m_per_cm", "tpc_t_per_cm"])
def test_s03_trim_rates_are_positive(name):
    with pytest.raises(ValueError, match=f"{name} must be > 0"):
        HydroRow(1.0, 100.0, 5.0, **{name: 0.0})


@pytest.mark.parametrize("value", [math.nan, math.inf])
def test_s06_criterion_values_are_finite(value):
    with pytest.raises(ValueError, match="value and limit must be finite"):
        imo_intact_criteria(CURVE, value)


@pytest.mark.parametrize("limit, key, extra", [  # S08, S09
    ("downflooding", "downflooding_angle_deg", {}),
    ("downflooding", "downflooding_angle_deg",
     {"lifting": LIFT, "criteria": {"imo_intact": OFF}}),
    ("half_freeboard", "half_freeboard_immersion_deg",  # 170.170 T, #6054
     {"criteria": {"weather_cfr_170_170": WEATHER}}),
    ("deck_edge", "deck_edge_immersion_deg", {"lifting": LIFT}),
])
def test_s08_s09_missing_limit_angle_is_not_a_pass(tmp_path, limit, key, extra):
    settings = _settings(**extra)
    del settings["vessel"][key]
    status, reasons, _ = _run(tmp_path, copy.deepcopy(settings))
    assert status == "not_evaluated"
    assert reasons == [f"vessel.{key} is not supplied; give it, or the reason in "
                       f"{limit}_not_limiting"]
    settings["vessel"][f"{limit}_not_limiting"] = "no openings below 60 deg"
    status, _, result = _run(tmp_path, copy.deepcopy(settings))
    assert status == "pass"
    assert result["excluded_checks"][f"vessel.{limit}"] == "no openings below 60 deg"
    settings["vessel"][key] = 30.0
    with pytest.raises(ValueError, match="not both"):
        _run(tmp_path, settings)


def test_s10_changed_threshold_needs_its_own_citation(tmp_path):
    with pytest.raises(ValueError, match="gm0_min_m differ from the cited IMO"):
        ImoIntactCriteria(gm0_min_m=0.01)
    with pytest.raises(ValueError, match="give the citation they come from"):
        _run(tmp_path, _settings(criteria={"imo_intact": {"gm0_min_m": 0.01}}))
    status, _, result = _run(tmp_path, _settings(criteria={
        "imo_intact": {"gm0_min_m": 0.30, "citation": CITE_MAP}}))
    assert status == "pass"
    assert result["criteria_results"][5]["citation"] == CITE.label()
    assert ImoIntactCriteria(gm0_min_m=0.15) == ImoIntactCriteria()


# -- lifting --------------------------------------------------------------------


def _lift(curve, moment, heel, ratio=None, **angles):
    result = lifting_check(
        curve, CraneHeelingCase("lift", moment), W,
        LiftingCriteria(heel, CITE, residual_area_ratio_min=ratio), **angles)
    return result, {c.key: c for c in result.criteria}


def test_s11_equilibrium_beyond_downflooding_fails_without_a_ratio():
    # 0.03 phi = (10/200) cos(phi) gives phi = 1.666 deg.
    result, rows = _lift(CURVE, 10.0, 10.0, downflooding_angle_deg=1.0)
    assert result.equilibrium_heel_deg == pytest.approx(1.666, abs=1e-3)
    assert rows["lifting_equilibrium_heel"].required == 1.0
    assert not result.passed
    assert _lift(CURVE, 10.0, 10.0, downflooding_angle_deg=2.0)[0].passed


def test_s13_positive_upright_arm_is_refused(tmp_path):
    arms = [0.1, 0.3, 0.5, 0.8, 1.0]
    with pytest.raises(ValueError, match="positive righting arm at 0 deg"):
        GZCurve(HEEL, tuple(arms))
    with pytest.raises(ValueError, match="positive righting arm at 0 deg"):
        _run(tmp_path, _settings(gz={"heel_deg": list(HEEL), "gz_m": arms}))
    assert GZCurve(HEEL, (-0.1, *GZ[1:])).gz_m[0] == -0.1


def test_s13_undefined_energy_ratio_fails():
    # An arm inside the rounding allowance: zero heel, so no heeling energy.
    curve = GZCurve(HEEL, (1e-6, *GZ[1:]))
    result, rows = _lift(curve, 1e-4, 10.0, ratio=2.0)
    assert result.equilibrium_heel_deg == 0.0
    assert result.residual_area_ratio is None
    assert "not defined" in rows["lifting_residual_area_ratio"].description
    assert not result.passed


def test_s14_residual_energy_stops_at_the_first_loss_of_net_arm():
    curve = GZCurve((0.0, 1.0, 2.0, 5.0, 10.0, 40.0), (0.0, 0.1, -0.1, -0.1, 10.0, 10.0))
    result, _ = _lift(curve, 1.0, 2.0, ratio=1000.0)
    # Arm 0.005 m: equilibrium at 0.05 deg, net arm lost at 1 + 0.095/0.2 deg.
    assert result.equilibrium_heel_deg == pytest.approx(0.05, abs=1e-4)
    assert result.residual_range_to_deg == pytest.approx(1.475, abs=1e-3)
    # Triangle 0.5 * 1.425 * 0.095 over rectangle 0.005 * 0.05: 271, not 1.3e6.
    assert result.residual_area_ratio == pytest.approx(
        0.5 * 1.425 * 0.095 / (0.005 * 0.05), rel=0.01)
    assert not result.passed


def test_s14_a_dip_narrower_than_one_search_step_is_found():
    curve = GZCurve((0.0, 10.0, 10.001, 10.002, 40.0), (0.0, 0.3, -0.1, 0.3, 1.2))
    result, _ = _lift(curve, 10.0, 10.0, ratio=1.0)
    assert result.residual_range_to_deg == pytest.approx(10.0, abs=1e-2)


@pytest.mark.parametrize("extra", [
    {"hook_load_t": 1000.0, "transverse_outreach_m": 100.0}, {"hook_load_t": 1.0},
])
def test_s23_lift_has_one_load_form(tmp_path, extra):
    with pytest.raises(ValueError, match="not both"):
        _run(tmp_path, _settings(lifting={**LIFT, **extra}))


@pytest.mark.parametrize("value", [math.nan, math.inf, 0.0])
def test_lift_and_wind_loads_are_finite(value):
    with pytest.raises(ValueError, match="heeling_moment_t_m must be > 0"):
        CraneHeelingCase("lift", value)
    with pytest.raises(ValueError, match="windage_area_m2 must be > 0"):
        WeatherCriterion(0.01, value, 5.0, CITE)


# -- max KG ---------------------------------------------------------------------


def test_s15_kg_limits_use_the_declared_criteria(tmp_path):
    status, _, result = _run(tmp_path, _settings(
        gz={"heel_deg": list(HEEL), "kn_m": _kn()}, max_kg={"enabled": True},
        criteria={"weather_cfr_170_170": WEATHER, "imo_intact": OFF}))
    assert [row["key"] for row in result["kg_limits"]] == ["cfr_170_170_weather_gm", "initial_gz"]
    # T = half-freeboard angle 10.3 deg < 14 (#6054): GM required =
    # 0.01*100*5 / (200 tan 10.3 deg), so KG limit = 10 - 0.1376 m.
    required = 5.0 / (W * math.tan(math.radians(10.3)))
    assert result["kg_limits"][0]["kg_limit_m"] == pytest.approx(10.0 - required, abs=2e-4)
    assert result["governing_kg_limit_m"] == pytest.approx(_kn()[1]/math.sin(math.radians(10)), abs=1e-4)
    assert status == "pass"
    with pytest.raises(ValueError, match="no criteria to limit the KG"):
        max_kg_screening(list(HEEL), _kn(), 10.0, W, include_imo=False)


def test_s15_failed_kg_limit_fails_the_screen(tmp_path):
    # No righting capacity at any KG: KN is zero at every angle.
    status, reasons, result = _run(tmp_path, _settings(
        gz={"heel_deg": list(HEEL), "kn_m": [0.0] * 5}, max_kg={"enabled": True}))
    assert result["governing_kg_limit_m"] is None
    assert status == "fail"
    assert "max KG: imo_gz_30 fails at any KG" in reasons


def test_s15_kg_above_the_limit_is_reported(tmp_path):
    settings = _settings(gz={"heel_deg": list(HEEL), "kn_m": _kn()},
                         max_kg={"enabled": True})
    settings["loading_condition"]["items"][0]["vcg_m"] = 9.9
    status, reasons, _ = _run(tmp_path, settings)
    assert status == "fail"
    assert any("fluid KG 9.900 m exceeds the imo_gm0 limit 9.850 m" in r for r in reasons)


def test_s15_max_kg_flag_must_be_a_boolean(tmp_path):
    with pytest.raises(ValueError, match="max_kg.enabled must be true or false"):
        _run(tmp_path, _settings(max_kg={"enabled": None}))


# -- damage ----------------------------------------------------------------------


def _case(criteria, gm=1.0, heel=0.0, analysis=None, limit=30.0):
    return evaluate_damage_case(
        "case", "direct", W, gm, DamageCriteria(CITE, **criteria), heel, limit, analysis)


def test_s17_negative_gm_fails_any_criterion_subset():
    result = _case({"max_equilibrium_heel_deg": 10.0}, gm=-1.0)
    assert all(c.passed for c in result.criteria)
    assert (result.passed, result.status) == (False, "fail")
    assert result.failures == ("fluid GM after flooding is -1.000 m, not positive",)
    assert _case({"max_equilibrium_heel_deg": 10.0}).passed
    for gm in (None, math.nan, math.inf):
        with pytest.raises(ValueError, match="gm_fluid_m must be finite"):
            _case({"max_equilibrium_heel_deg": 10.0}, gm=gm)


def test_s17_missing_equilibrium_fails_a_gm_only_set():
    capsized = damage_gz_analysis(CURVE, W, wind_heeling_arm_m=5.0)
    assert capsized.equilibrium_heel_deg is None
    result = _case({"min_gm_m": 0.1}, heel=None, analysis=capsized)
    assert result.status == "fail"
    assert result.failures == ("no static equilibrium under the heeling arm",)


def test_s17_unknown_heel_is_not_a_pass():
    result = _case({"min_gm_m": 0.1}, heel=None)
    assert (result.passed, result.status) == (False, "not_evaluated")
    assert "heel is not supplied" in result.open_items[0]


def test_s17_wind_crossing_does_not_stand_in_for_an_unknown_heel():
    analysis = damage_gz_analysis(CURVE, W, wind_heeling_arm_m=0.03)
    assert analysis.equilibrium_heel_deg == pytest.approx(1.0, abs=1e-3)
    result = _case({"max_equilibrium_heel_deg": 5.0}, heel=None, analysis=analysis)
    assert result.status == "not_evaluated"


def test_s17_heel_beyond_the_limit_angle_fails():
    result = _case({"min_gm_m": 0.1}, heel=31.0)
    assert result.status == "fail"
    assert "beyond the downflooding" in result.failures[0]


def test_s18_unknown_heel_is_not_taken_as_upright():
    analysis = damage_gz_analysis(CURVE, W)
    assert analysis.equilibrium_heel_deg is None
    assert analysis.range_beyond_equilibrium_deg is None
    result = _case({"min_range_beyond_equilibrium_deg": 5.0}, heel=None, analysis=analysis)
    assert result.status == "fail"
    upright = damage_gz_analysis(CURVE, W, static_heel_deg=0.0)
    assert upright.range_beyond_equilibrium_deg == pytest.approx(40.0)


def test_s19_wind_arm_does_not_reduce_a_supplied_heel():
    criteria = {"max_equilibrium_heel_deg": 5.0}
    analysis = damage_gz_analysis(CURVE, W, wind_heeling_arm_m=0.001, static_heel_deg=30.0)
    assert analysis.equilibrium_heel_deg == 30.0
    assert _case(criteria, heel=30.0, analysis=analysis).status == "fail"
    # The larger heel is also kept when the analysis was run without it.
    without = damage_gz_analysis(CURVE, W, wind_heeling_arm_m=0.001)
    assert _case(criteria, heel=30.0, analysis=without).heel_deg == 30.0
    # With the flooding moment in the arm, the crossing replaces the estimate.
    flooded = damage_gz_analysis(CURVE, W, transverse_moment_t_m=60.0, static_heel_deg=12.0)
    assert flooded.equilibrium_heel_deg == pytest.approx(9.85, abs=0.01)


COMPARTMENT = {"name": "wing", "volume_m3": 20.0, "permeability": 1.0, "vcg_m": 1.0,
               "lcg_m": 20.0, "tcg_m": 0.0, "fsm_t_m": 0.0, "free_communication": False}


def _damage(case, criteria=None, **shared):
    return {"cases": [{"name": "case", **case}], "criteria": {
        "min_gm_m": 0.1, "max_equilibrium_heel_deg": 5.0, "citation": CITE_MAP,
        **(criteria or {})}, **shared}


def _direct(heel, **case):
    return {"condition": {"displacement_t": W, "gm_fluid_m": 1.0, "heel_deg": heel}, **case}


@pytest.mark.parametrize("missing", ["tcg_m", "free_communication", "fsm_t_m"])
def test_s21_flooding_must_be_classified(tmp_path, missing):
    settings = _settings(damage_cases=_damage({"compartments": [COMPARTMENT]}))
    assert _run(tmp_path, copy.deepcopy(settings))[0] == "pass"
    del settings["damage_cases"]["cases"][0]["compartments"][0][missing]
    with pytest.raises(ValueError, match=f"{missing}.* is required"):
        _run(tmp_path, settings)


def test_s21_compartment_has_no_hidden_defaults():
    with pytest.raises(TypeError, match="tcg_m"):
        FloodedCompartment("wing", 100.0, 1.0, 1.0, 50.0)
    with pytest.raises(ValueError, match="free_communication must be"):
        FloodedCompartment(**{**COMPARTMENT, "free_communication": "no"})
    for name in ("volume_m3", "vcg_m", "lcg_m", "tcg_m", "fsm_t_m"):
        with pytest.raises(ValueError, match=f"{name} must be finite"):
            FloodedCompartment(**{**COMPARTMENT, name: math.nan})


@pytest.mark.parametrize("own", [
    {"min_gm_m": 0.1}, {"min_gm_m": 0.1, "max_equilibrium_heel_deg": None},
])
def test_s22_case_criteria_keep_the_shared_limits(tmp_path, own):
    other = {**CITE_MAP, "clause": "2"}
    case = _direct(30.0, criteria={**own, "citation": other})
    status, reasons, result = _run(tmp_path, _settings(damage_cases=_damage(case)))
    assert status == "fail"
    assert reasons == ["damage case 'case': damage_equilibrium_heel is 30, "
                       "required <= 5 deg"]
    cited = {r["key"]: r["citation"] for r in result["damage_criteria_results"]}
    assert cited == {"damage_gm": Citation(**other).label(),
                     "damage_equilibrium_heel": CITE.label()}


def test_s22_case_criteria_replace_the_limit_they_name(tmp_path):
    case = _direct(8.0, criteria={"max_equilibrium_heel_deg": 10.0, "citation": CITE_MAP})
    status, _, result = _run(tmp_path, _settings(damage_cases=_damage(case)))
    assert status == "pass"
    assert {r["key"]: r["required"] for r in result["damage_criteria_results"]} == {
        "damage_equilibrium_heel": 10.0, "damage_gm": 0.1}


def test_s08_damage_case_needs_a_limit_angle(tmp_path):
    settings = _settings(damage_cases=_damage(_direct(2.0)), gz=None,
                         criteria={"imo_intact": OFF})
    del settings["vessel"]["downflooding_angle_deg"]
    status, reasons, result = _run(tmp_path, copy.deepcopy(settings))
    assert status == "not_evaluated"
    assert "damage_cases.cases[0].downflooding_angle_deg is not supplied" in reasons[0]
    assert (result["damage_cases_failed"], result["damage_cases_not_evaluated"]) == (0, 1)
    settings["damage_cases"]["cases"][0]["downflooding_not_limiting"] = "closed deck"
    assert _run(tmp_path, settings)[0] == "pass"


def test_s18_direct_case_without_heel_is_not_a_pass(tmp_path):
    case = _direct(None)
    settings = _settings(damage_cases=_damage(case, {"max_equilibrium_heel_deg": None}))
    status, reasons, _ = _run(tmp_path, settings)
    assert status == "not_evaluated"
    assert "damaged heel is not supplied" in reasons[0]


def test_transverse_load_not_silently_centered(tmp_path):
    settings = _settings()
    settings["loading_condition"]["items"][0]["tcg_m"] = .5
    with pytest.raises(ValueError, match="tcg_m"):
        _run(tmp_path, settings)


def test_weather_only_kg_still_requires_positive_initial_arm(tmp_path):
    settings = _settings(gz={"heel_deg": list(HEEL), "kn_m": [0, .96, 2, 3, 3.9]},
                         max_kg={"enabled": True},
                         criteria={"weather_cfr_170_170": WEATHER, "imo_intact": OFF})
    result = _run(tmp_path, settings)[2]
    limit = result["governing_kg_limit_m"]
    assert limit == pytest.approx(.96 / math.sin(math.radians(10)), abs=1e-4)
    assert .96 - limit * math.sin(math.radians(10)) > 0


def test_damage_range_ends_at_zero_plateau(tmp_path):
    curve = {"heel_deg": [0, 5, 10, 20, 30], "gz_m": [0, .044, 0, 0, -.05]}
    case = _direct(0, gz=curve, downflooding_angle_deg=25)
    damage = _damage(case, {"min_range_beyond_equilibrium_deg": 15})
    status, _, result = _run(tmp_path, _settings(damage_cases=damage))
    assert result["damage_case_results"][0]["range_beyond_equilibrium_deg"] == 10
    assert status == "fail"


def test_margin_line_does_not_supply_opening_evidence(tmp_path):
    case = _direct(5, margin_line_immersion_deg=25)
    damage = _damage(case, {"min_downflooding_margin_deg": 7})
    settings = _settings(damage_cases=damage, gz=None, criteria={"imo_intact": OFF})
    del settings["vessel"]["downflooding_angle_deg"]
    status, reasons, _ = _run(tmp_path, settings)
    assert status == "not_evaluated" and "downflooding" in reasons[0]
    settings["damage_cases"]["cases"][0]["downflooding_angle_deg"] = 10
    assert _run(tmp_path, settings)[0] == "fail"


def test_ocean_example_pressure():
    import re
    from digitalmodel.vessel_stability_screening import workflow

    pressure = float(re.search(r"wind_pressure_t_m2: ([\d.]+)", workflow.__doc__)[1])
    # 46 CFR 170.170(a), 2024, ocean service at LBP 100 m.
    assert pressure == pytest.approx(.055 + (100/1309)**2, abs=5e-7)
    assert pressure*600*5/(5000*math.tan(math.radians(14))) == pytest.approx(.1464, abs=1e-5)


@pytest.mark.parametrize("field,value", [("heel_deg", False), ("draft_m", -2.6),
                                         ("downflooding_angle_deg", 0), ("margin_line_immersion_deg", 0)])
def test_damage_input_domain(tmp_path, field, value):
    case = _direct(0)
    target = case["condition"] if field in ("heel_deg", "draft_m") else case
    target[field] = value
    with pytest.raises(ValueError, match=field):
        _run(tmp_path, _settings(damage_cases=_damage(case)))


def test_hydrostatics_protected_before_first_write(tmp_path):
    source = tmp_path / "ship_equilibrium.csv"
    original = "draft_m,displacement_t,km_m\n1,100,10\n3,300,10\n"
    source.write_text(original)
    settings = _settings(hydrostatics={"csv": source.name}, output_dir=str(tmp_path))
    with pytest.raises(ValueError, match="hydrostatics"):
        router({"_config_dir_path": tmp_path, "basename": "ship", "vessel_stability_screening": settings})
    assert source.read_text() == original
    assert not (tmp_path / "ship_loading_condition.csv").exists()
