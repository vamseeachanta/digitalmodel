"""Fail-closed regressions for the viv_screening audit (issue #3283).

Each test reproduces the audit probe for one finding. The beam is an
independent zero-tension pinned-pinned Euler-Bernoulli span, so
f_n = n^2 * pi / (2 L^2) * sqrt(EI / m) with I = pi (D^4 - d^4) / 64.
SI units throughout; stress in MPa.
"""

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
