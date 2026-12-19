"""Fail-closed regressions for the viv_screening audit (issue #3283).

Each test reproduces the audit probe for one finding. The beam is an
independent zero-tension pinned-pinned Euler-Bernoulli span, so
f_n = n^2 * pi / (2 L^2) * sqrt(EI / m) with I = pi (D^4 - d^4) / 64.
SI units throughout; stress in MPa.
"""

import csv
import math

import pytest
import yaml

from digitalmodel.engine import engine
from digitalmodel.orcaflex.viv_screening import (
    BeamProperties,
    VIVScreeningInput,
    estimate_response_amplitude,
    viv_screening,
)
from digitalmodel.orcaflex.viv_screening_workflow import VIVParametricScreeningWorkflow
from digitalmodel.viv_screening import in_line_f105

LENGTH, OD, ID, E, MASS = 60.0, 0.2731, 0.2287, 2.07e11, 180.0


def first_frequency() -> float:
    inertia = math.pi * (OD**4 - ID**4) / 64
    return math.pi / (2 * LENGTH**2) * math.sqrt(E * inertia / MASS)


def case(speed, n_modes=3, stress=45.0, **environment):
    env = {
        "kinematic_viscosity_m2_s": 1.19e-6,
        "mass_ratio": 1.8,
        "damping_ratio": 0.01,
        "current": {"speed_m_s": speed},
        "exposure_fraction": 0.05,
    }
    env.update(environment)
    return {
        "basename": "viv_screening",
        "viv_screening": {
            "design_life_years": 25.0,
            "dff": 10.0,
            "n_modes": n_modes,
            "sn_curve": {"curve": "F1", "environment": "seawater_cp"},
            "structure": {
                "length_m": LENGTH,
                "outer_diameter_m": OD,
                "inner_diameter_m": ID,
                "youngs_modulus_Pa": E,
                "mass_per_length_kg_m": MASS,
                "effective_tension_N": 0.0,
                "boundary": "pinned_pinned",
            },
            "environment": env,
            "unit_modal_stress_MPa": stress,
        },
        "default": {"log_level": "INFO", "config": {"overwrite": {"output": True}}},
    }


def run(tmp_path, data):
    path = tmp_path / "input.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    return engine(inputfile=str(path))["viv_screening"]


def speed_for_vr(vr: float) -> float:
    return vr * first_frequency() * OD


# V01 -------------------------------------------------------------------------


def test_v01_inline_only_lock_in_does_not_pass(tmp_path):
    # Probe V(2,1)-equivalent: mode 1 at Vr=2 (in-line band), no cross-flow mode;
    # mode 2 at Vr=0.5 completes coverage below both bands.
    result = run(tmp_path, case(speed_for_vr(2.0), n_modes=2))
    assert result["il_lock_in_count"] == 1
    assert result["cf_lock_in_count"] == 0
    assert result["screening_status"] == "escalate"
    assert "T6" in result["escalation"]["reason"]
    assert result["screening_damage_rate_per_year"] is None


def test_v01_crossflow_fail_is_not_downgraded(tmp_path):
    # Cross-flow damage alone exceeds the required life; in-line damage could
    # only add to it, so FAIL stands rather than escalating.
    result = run(tmp_path, case(0.22, n_modes=10))
    assert result["il_lock_in_count"] >= 1
    assert result["screening_status"] == "fail"


# V02 -------------------------------------------------------------------------


def test_v02_suppressed_crossflow_amplitude_escalates(tmp_path):
    # Ks = 2 * 1e4 * 0.3 = 6000: exp(-0.15 Ks) underflows to zero A/D while the
    # mode is inside the inclusive cross-flow band. Zero response is not
    # established, so the screen shall not certify zero damage.
    data = case(speed_for_vr(6.0), n_modes=10, mass_ratio=1.0e4, damping_ratio=0.3)
    result = run(tmp_path, data)
    assert result["cf_lock_in_count"] == 1
    assert result["screening_status"] == "escalate"
    assert "T7" in result["escalation"]["reason"]


def test_v02_band_edge_lock_in_escalates(tmp_path):
    # Probe V(4,3): mode 1 exactly at the inclusive lower edge Vr=4, where the
    # parabolic amplitude is zero.
    frequency = BeamProperties(
        length=LENGTH, outer_diameter=OD, inner_diameter=ID, youngs_modulus=E,
        mass_per_length=MASS,
    ).natural_frequency(1)
    speed = 4.0 * frequency * OD
    while speed / (frequency * OD) < 4.0:
        speed = math.nextafter(speed, math.inf)
    while speed / (frequency * OD) > 4.0:
        speed = math.nextafter(speed, 0.0)
    assert speed / (frequency * OD) == 4.0
    result = run(tmp_path, case(speed, n_modes=3))
    assert result["cf_lock_in_count"] == 1
    assert result["screening_status"] == "escalate"
    assert "T7" in result["escalation"]["reason"]


# V03 -------------------------------------------------------------------------


def test_v03_amplitude_precision_is_retained_for_damage(tmp_path):
    # Probe V(4 + 1e-5, 3, stress=1e8): A/D ~ 1e-5 rounds to 0.0 at four
    # decimals; the unrounded response gives finite positive damage.
    vr = 4.0 + 1e-5
    ks = 2 * 1.8 * 0.01
    assert estimate_response_amplitude(vr, OD, ks) == 0.0
    assert estimate_response_amplitude(vr, OD, ks, decimals=None) > 0.0
    result = run(tmp_path, case(speed_for_vr(vr), n_modes=3, stress=1e8))
    assert result["cf_lock_in_count"] == 1
    assert result["screening_damage_rate_per_year"] > 0
    assert result["screening_status"] == "fail"


# V09 -------------------------------------------------------------------------


def test_v09_adapter_rejects_undeclared_physical_inputs(tmp_path):
    cfg = {
        "basename": "viv_parametric_screening",
        "Analysis": {"result_folder": str(tmp_path)},
        "viv_parametric_screening": {"beam": {"length": 10.0}},
    }
    with pytest.raises(ValueError, match="declared physical inputs.*input.current_speed"):
        VIVParametricScreeningWorkflow().router(cfg)
    assert not list(tmp_path.iterdir())


def test_v09_core_reports_defaulted_inputs():
    result = viv_screening(VIVScreeningInput(), BeamProperties(length=10.0))
    assert "input.current_speed" in result.undeclared_inputs
    assert "beam.youngs_modulus" in result.undeclared_inputs
    assert "beam.length" not in result.undeclared_inputs


# Legacy core and adapter (orcaflex/viv_screening.py), V02, V03 and V09 ---------

CORE_INPUT = {"outer_diameter": OD, "kinematic_viscosity": 1.19e-6, "mass_ratio": 1.8,
              "damping_ratio": 0.01}
CORE_BEAM = {"length": LENGTH, "outer_diameter": OD, "inner_diameter": ID,
             "youngs_modulus": E, "mass_per_length": MASS, "effective_tension": 0.0,
             "boundary": "pinned_pinned"}


def exact_speed(vr: float) -> float:
    """Current speed whose mode-1 reduced velocity is exactly ``vr`` in floating point."""
    frequency = BeamProperties(**CORE_BEAM).natural_frequency(1)
    speed = vr * frequency * OD
    while speed / (frequency * OD) < vr:
        speed = math.nextafter(speed, math.inf)
    while speed / (frequency * OD) > vr:
        speed = math.nextafter(speed, 0.0)
    assert speed / (frequency * OD) == vr
    return speed


def adapter(tmp_path, speed, n_modes=3, **inputs):
    params = {"input": {**CORE_INPUT, "current_speed": speed, **inputs},
              "beam": dict(CORE_BEAM), "n_modes": n_modes}
    cfg = {"basename": "viv_parametric_screening",
           "Analysis": {"result_folder": str(tmp_path)},
           "viv_parametric_screening": params}
    return VIVParametricScreeningWorkflow().router(cfg)["viv_parametric_screening"]


def test_v09_core_withholds_pass_on_model_defaults():
    # Audit probe: only the length is declared. The same case with every value
    # declared passes, so the withheld verdict comes from the defaults alone.
    result = viv_screening(VIVScreeningInput(), BeamProperties(length=10.0))
    assert result.screening_pass is False
    assert result.disposition == "undeclared_inputs"
    assert len(result.undeclared_inputs) == 11
    declared = viv_screening(
        VIVScreeningInput(outer_diameter=0.273, current_speed=0.8, kinematic_viscosity=1.19e-6,
                          mass_ratio=1.5, damping_ratio=0.01),
        BeamProperties(length=10.0, outer_diameter=0.273, inner_diameter=0.203,
                       youngs_modulus=207e9, mass_per_length=120.0, effective_tension=0.0,
                       boundary="pinned_pinned"),
    )
    assert declared.undeclared_inputs == []
    assert (declared.screening_pass, declared.disposition) == (True, "screened")


@pytest.mark.parametrize("vr", [4.0, 8.0])
def test_v02_core_band_edge_lock_in_has_no_zero_amplitude(tmp_path, vr):
    # Audit probe V(4,3): the parabola is zero at Vr = 4 and 8, both inside the
    # inclusive band. A locked mode reports no established A/D, not 0.0.
    speed = exact_speed(vr)
    result = viv_screening(VIVScreeningInput(**CORE_INPUT, current_speed=speed),
                           BeamProperties(**CORE_BEAM), n_modes=3)
    assert result.details[0]["cross_flow_lock_in"] is True
    assert result.details[0]["a_d_ratio"] is None
    assert result.screening_pass is False
    out = adapter(tmp_path, speed)
    assert (out["a_d_ratio"], out["fatigue_proxy"]) == (None, None)


def test_v02_core_suppressed_amplitude_is_not_zero_response(tmp_path):
    # Ks = pi^2 * 1e4 * 0.3 = 29609: exp(-0.15 Ks) underflows to 0 inside the band.
    speed = exact_speed(6.0)
    result = viv_screening(
        VIVScreeningInput(**{**CORE_INPUT, "mass_ratio": 1.0e4, "damping_ratio": 0.3},
                          current_speed=speed),
        BeamProperties(**CORE_BEAM), n_modes=3)
    assert result.details[0]["cross_flow_lock_in"] is True
    assert result.details[0]["a_d_ratio"] is None
    out = adapter(tmp_path, speed, mass_ratio=1.0e4, damping_ratio=0.3)
    assert out["fatigue_proxy"] is None


def test_v03_core_and_adapter_keep_a_positive_near_edge_amplitude(tmp_path):
    # Audit probe V(4 + 1e-5, 3): unrounded A/D is about 9.6e-6, which four
    # decimals turned into 0.0 and a zero fatigue proxy.
    vr = 4.0 + 1e-5
    ks = math.pi**2 * 1.8 * 0.01
    unrounded = estimate_response_amplitude(vr, OD, ks, decimals=None)
    assert 0 < unrounded < 5e-5
    speed = exact_speed(vr)
    result = viv_screening(VIVScreeningInput(**CORE_INPUT, current_speed=speed),
                           BeamProperties(**CORE_BEAM), n_modes=3)
    assert result.details[0]["a_d_ratio"] == pytest.approx(unrounded, rel=1e-3)
    out = adapter(tmp_path, speed)
    assert out["a_d_ratio"] == pytest.approx(unrounded, rel=1e-3)
    assert out["fatigue_proxy"] > 0
    # Values that four decimals keep positive are unchanged.
    assert estimate_response_amplitude(6.0, OD, ks) == round(
        estimate_response_amplitude(6.0, OD, ks, decimals=None), 4)


# V10 -------------------------------------------------------------------------


@pytest.mark.parametrize(
    "curve",
    [None, {}, {"curve": "F1"}, {"environment": "seawater_cp"}, {"curve": " ", "environment": "air"}],
)
def test_v10_sn_curve_selection_is_required(tmp_path, curve):
    data = case(0.22, n_modes=10)
    if curve is None:
        del data["viv_screening"]["sn_curve"]
    else:
        data["viv_screening"]["sn_curve"] = curve
    with pytest.raises(ValueError, match="viv_screening sn_curve"):
        run(tmp_path, data)


# In-line response by DNV-RP-F105 (February 2006) Sec. 4.3 ---------------------

NORMAL = {"safety_class": "normal", "span_type": "well_defined"}


def in_line_case(vr, stress=45.0, block=None, n_modes=2, **environment):
    data = case(speed_for_vr(vr), n_modes=n_modes, stress=stress, **environment)
    data["viv_screening"]["in_line"] = dict(NORMAL if block is None else block)
    return data


def test_in_line_response_coordinates_match_hand_calculation():
    # K_s = pi^2 * 1.8 * 0.01 = 0.177653; K_sd = K_s / 1.15 = 0.154481.
    # A_Y2/D = 0.13 (1 - 0.154481/1.8) = 0.118843
    # A_Y1/D = 0.18 (1 - 0.154481/1.2) = 0.156828
    # Onset = 1/1.1 = 0.909091; end = 4.5 - 0.8 * 0.154481 = 4.376415.
    model = in_line_f105.build("normal", "well_defined", 1.8, 0.01)
    assert model.k_s == pytest.approx(0.177653, abs=1e-6)
    assert model.k_sd == pytest.approx(0.154481, abs=1e-6)
    assert model.a_2 == pytest.approx(0.118843, abs=1e-6)
    assert model.a_1 == pytest.approx(0.156828, abs=1e-6)
    assert model.v_onset == pytest.approx(0.909091, abs=1e-6)
    assert model.v_end == pytest.approx(4.376415, abs=1e-6)
    # V_R1 = 0.909091 + 1.568279 = 2.477370; V_R2 = 4.376415 - 0.237686 = 4.138729
    assert model.amplitude(2.477370) == pytest.approx(model.a_1, abs=1e-6)
    assert model.amplitude(4.138729) == pytest.approx(model.a_2, abs=1e-6)
    assert model.amplitude(model.v_onset) == model.amplitude(model.v_end) == 0.0


def test_in_line_stability_parameter_matches_clause_4_1_8():
    # m_e = m* rho pi D^2 / 4, so 4 pi m_e zeta / (rho D^2) is free of rho and D.
    rho, diameter, m_star, zeta = 1025.0, 0.2731, 1.8, 0.01
    m_e = m_star * rho * math.pi * diameter**2 / 4
    expected = 4 * math.pi * m_e * zeta / (rho * diameter**2)
    assert in_line_f105.stability_parameter(m_star, zeta) == pytest.approx(expected)


@pytest.mark.parametrize(
    "k_sd, onset, end",
    [(0.0, 1.0, 4.5), (0.5, 1.1, 4.1), (1.0, 1.6, 3.7), (1.5, 2.1, 3.7), (2.0, 2.2, 3.7)],
)
def test_in_line_band_follows_clause_4_3_5(k_sd, onset, end):
    model = in_line_f105.InLineResponse("low", "very_well_defined", k_sd, 1.0, 1.0, 1.0)
    assert model.v_onset == pytest.approx(onset / 1.1)
    assert model.v_end == pytest.approx(end)
    # Figure 4-1: the peak is 0.18 without damping; no response from K_sd = 1.8.
    if k_sd == 0.0:
        assert model.a_1 == 0.18
    if k_sd == 2.0:
        assert model.maximum_amplitude(0.0, 10.0) == 0.0


def test_in_line_flow_reduction_factors():
    # I_c = 0.08, theta = 0: 1 - pi^2 * (pi/2) * 0.05 = 0.224843; 1 - 0.05/0.17 = 0.705882.
    assert in_line_f105.reduction_factors(0.08, 0.0) == pytest.approx((0.224843, 0.705882), abs=1e-6)
    assert in_line_f105.reduction_factors(0.0, 90.0) == (1.0, 1.0)
    assert in_line_f105.reduction_factors(0.5, 0.0) == (0.0, 0.0)


def test_in_line_maximum_over_an_envelope_is_the_curve_maximum():
    model = in_line_f105.build("high", "not_well_defined", 1.8, 0.02)
    for low, high in [(0.1, 1.2), (0.5, 3.0), (2.6, 3.3), (0.0, 9.0)]:
        sampled = max(
            model.amplitude((low + (high - low) * i / 4000) * model.gamma_f) for i in range(4001)
        )
        assert model.maximum_amplitude(low, high) == pytest.approx(sampled, abs=2e-4)


def test_in_line_lock_in_with_declared_class_gives_a_verdict(tmp_path):
    # Mode 1 at V_R = 1.6: V_Rd = 1.76, A_Y/D = (1.76 - 0.909091)/10 = 0.0850909,
    # S = 2 * 45 * 0.0850909 * 1.3 = 9.95564 MPa at f_1. Mode 2 at V_R = 0.4 is clear.
    result = run(tmp_path, in_line_case(1.6))
    with open(tmp_path / "results/input_viv_screening.csv", encoding="utf-8") as stream:
        first, second = csv.DictReader(stream)
    assert float(first["il_A_over_D"]) == pytest.approx(0.0850909, abs=1e-7)
    assert float(first["il_stress_range_MPa"]) == pytest.approx(9.95564, abs=1e-5)
    assert float(second["il_damage_per_year"]) == 0.0
    # F1 in seawater with CP, DNV-RP-C203 Table 2-2, lower branch:
    # log a = 14.832 and m = 5, so D = n S^5 / 10^14.832. Three decimals on
    # log a fix D to 0.12 %.
    cycles = first_frequency() * 0.05 * 365.25 * 86400
    assert result["il_damage_rate_per_year"] == pytest.approx(cycles * 9.95564**5 / 10**14.832, rel=1.2e-3)
    assert result["screening_damage_rate_per_year"] == result["il_damage_rate_per_year"]
    assert result["cf_damage_rate_per_year"] == 0.0
    assert result["il_lock_in_unassessed"] is False
    assert result["screening_status"] == "pass"
    assert result["in_line_response"]["gamma_f"] == 1.1
    assert "February 2006" in result["provenance"]["in_line"]["method"]


def test_in_line_damage_can_fail_the_screen(tmp_path):
    result = run(tmp_path, in_line_case(1.6, stress=900.0))
    assert result["cf_lock_in_count"] == 0
    assert result["screening_status"] == "fail"
    assert result["screening_life_years"] < result["required_life_years"]


def test_in_line_verdict_is_withheld_where_cross_flow_response_is_possible(tmp_path):
    # V_R = 2 gives V_Rd = 2.2, above the 2.0 start of the Figure 4-5 curve.
    result = run(tmp_path, in_line_case(2.0))
    assert result["screening_status"] == "escalate"
    assert "T9" in result["escalation"]["reason"]
    assert result["il_damage_rate_per_year"] is None
    assert result["screening_damage_rate_per_year"] is None


def test_in_line_coverage_uses_the_factored_onset(tmp_path):
    # Mode 1 at V_R = 0.9 is below the undeclared band but V_Rd = 0.99 > 0.909.
    result = run(tmp_path, in_line_case(0.9, n_modes=1))
    assert result["il_lock_in_count"] == 1
    assert "T4" in result["escalation"]["reason"]


@pytest.mark.parametrize("vr", [3.6, 3.99])
def test_lock_in_below_the_response_curve_does_not_pass(tmp_path, vr):
    # DNV-RP-C205 (2010) 9.1.7 locks in from 3; the amplitude curve starts at 4 (#5193).
    result = run(tmp_path, case(speed_for_vr(vr), n_modes=2))
    assert result["lock_in_modes"] == [1]
    assert result["screening_status"] == "escalate"
    assert "T7" in result["escalation"]["reason"]
    beam = BeamProperties(length=LENGTH, outer_diameter=OD, inner_diameter=ID, youngs_modulus=E,
                          mass_per_length=MASS, effective_tension=0.0)
    core = viv_screening(VIVScreeningInput(outer_diameter=OD, current_speed=speed_for_vr(vr)), beam, 2)
    assert core.screening_pass is False
    assert core.critical_mode == 1


@pytest.mark.parametrize(
    "change, message",
    [
        ({"safety_class": None}, "safety_class"),
        ({"span_type": "guessed"}, "span_type"),
        ({"turbulence_intensity": 0.05}, "required together"),
        ({"turbulence_intensity": 5, "flow_angle_deg": 0}, "at most 1"),
        ({"turbulence_intensity": 0.05, "flow_angle_deg": 120}, "at most 90"),
        ({"gamma_s": 1.0}, "unknown keys"),
    ],
)
def test_in_line_block_is_validated(tmp_path, change, message):
    with pytest.raises(ValueError, match=message):
        run(tmp_path, in_line_case(1.6, block={**NORMAL, **change}))


def test_in_line_safety_class_sets_the_lowest_design_factor(tmp_path):
    # eta = 0.25 for the high class, so a fatigue factor of 3 is below 1/eta = 4.
    data = in_line_case(1.6, block={"safety_class": "high", "span_type": "well_defined"})
    data["viv_screening"]["dff"] = 3.0
    with pytest.raises(ValueError, match="1/eta = 4"):
        run(tmp_path, data)
