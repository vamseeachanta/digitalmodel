"""Synthetic wall and pressure checks in inches and psi. Moments are in kN m."""

import math

import numpy as np
import pytest

from digitalmodel.asset_integrity.custom.PipeCapacity import (
    OtherMethodsTobeIncorporated,
    PipeCapacity,
    VonMises_Pipe,
)

from .test_custom_pipe_audit_022 import OUTER, RP, STD, burst, pipe


@pytest.mark.parametrize("moment", [-230, 230])
def test_pure_bending_governs_at_the_outer_fibre(moment):
    cfg = pipe(pi=0)
    cfg.Design[0]["BendingMoment"] = moment
    # Uniaxial bending, |sigma| = |M| c/I. 1 in = 0.0254 m, 1 lbf = 4.4482216152605 N.
    inertia = math.pi * (12**4 - 11**4) / 64
    expected = 230000 / (0.0254 * 4.4482216152605) * 6 / inertia
    assert VonMises_Pipe(cfg, OUTER, 0).vm_stress == pytest.approx(expected)
    assert expected > 0.67 * 60000


@pytest.mark.parametrize("wall", [True, 0, -0.5, 6, 7, math.nan, None, ""])
def test_vm_requires_a_hollow_section(wall):
    cfg = pipe()
    cfg[OUTER]["Geometry"]["Design_WT"] = wall
    with pytest.raises(ValueError, match="wall"):
        VonMises_Pipe(cfg, OUTER, 0)


@pytest.mark.parametrize("bore", [8, math.nan, True])
def test_end_thrust_and_stress_require_the_same_bore(bore):
    cfg = pipe(pi=1000)
    cfg.Design[0].update(AxialForce=None, EffectiveTension=0)
    # Both end thrust and the stress calculation need ID = 12 - 2(0.5) = 11.
    cfg[OUTER]["Geometry"]["Nominal_ID"] = bore
    with pytest.raises((TypeError, ValueError), match="Nominal_ID"):
        VonMises_Pipe(cfg, OUTER, 0)


@pytest.mark.parametrize("wall", [11.5, 12])
def test_trial_bore_must_be_positive_before_pressure_sweep(wall):
    vm = VonMises_Pipe(pipe(pi=0), OUTER, 0)
    with pytest.raises(ValueError, match="wall"):
        vm.get_burst_pressure(wall)
    assert (vm.t, vm.P_i) == (0.5, 0)


def external_case(code, load, pressure, **factors):
    cfg = pipe(code, 0, pressure)
    cfg.Design[0]["Load Condition"][OUTER] = load
    cfg.DesignFactors[code][load] = factors
    return PipeCapacity(cfg)


def test_collapse_design_factor_cannot_raise_unfactored_capacity():
    # Py = 2 Sy t/D, Pel = 2 E (t/D)^3 / (1-nu^2), Pc^-2 = Py^-2 + Pel^-2.
    py = 2 * 60000 / 24
    pel = 2 * 30e6 / (24**3 * (1 - 0.3**2))
    pc = 1 / math.hypot(1 / py, 1 / pel)
    model = external_case(STD, "external_pressure", 4000, Fd=1)
    assert model.evaluate_collapse_pressure_API_STD_2RD(OUTER, STD, 0, 0.5) == pytest.approx(pc)
    assert pc < 4000 < 1.5 * pc
    model.cfg.DesignFactors[STD]["external_pressure"]["Fd"] = 1.5
    with pytest.raises(ValueError, match="Fd"):
        model.evaluate_collapse_pressure_API_STD_2RD(OUTER, STD, 0, 0.5)
    with pytest.raises(ValueError, match="Fd"):
        model.evaluate_collapse_minimum_thickness_API_STD_2RD(OUTER, STD, 0)


def test_propagation_inverse_must_leave_a_bore():
    # Even t/D = 1/2 gives only 13,641 psi at Fp = 0.05.
    assert 24 * 60000 * 0.05 * 0.5**2.4 < 15000
    model = external_case(RP, "collapse_propagation", 15000, Fp=0.05)
    with pytest.raises(ValueError, match="wall"):
        model.evaluate_collapse_propagation_minimum_thickness_API_RP_1111(OUTER, RP, 0)


@pytest.mark.parametrize("pressure", [
    np.bool_(True), "1200", {"fluid_density": np.bool_(True), "fluid_column": 1000},
])
def test_pressure_cannot_be_coerced_from_boolean_or_text(pressure):
    collapse = external_case(STD, "external_pressure", pressure, Fd=0.7)
    propagation = external_case(RP, "collapse_propagation", pressure, Fp=0.05)
    for method, code in [
        (collapse.evaluate_collapse_minimum_thickness_API_STD_2RD, STD),
        (propagation.evaluate_collapse_propagation_minimum_thickness_API_RP_1111, RP),
    ]:
        with pytest.raises(ValueError, match="ExternalPressure|fluid_density"):
            method(OUTER, code, 0)


@pytest.mark.parametrize("code,factor", [(STD, 0.001), (STD, 0.0001), (RP, 0.0001)])
def test_unrepresentable_burst_bore_is_refused(code, factor):
    # Even the largest float wall below D/2 cannot meet the demand.
    bore = 12 - 2 * math.nextafter(6, 0)
    assert 0.45 * factor * 135000 * math.log(12 / bore) < 10000
    with pytest.raises(ValueError, match="wall"):
        burst(pipe(code, 10000, factor=factor), code)


@pytest.mark.parametrize("load", ["internal_pressure", "external_pressure", "collapse_propagation"])
@pytest.mark.parametrize("code", [None, True, "", "unsupported"])
def test_invalid_code_has_no_capacity_model(load, code):
    cfg = pipe()
    cfg.Design[0]["Load Condition"][OUTER] = load
    cfg.Design[0]["Code"][0][OUTER] = code
    with pytest.raises(ValueError, match="code"):
        PipeCapacity(cfg).evaluate_pipe_wall()
    assert "Result" not in cfg


@pytest.mark.parametrize("load,code", [
    ("internal_pressure", "API RP 16Q-2017"), ("external_pressure", "API TR 5C3-2018"),
])
def test_missing_assessed_wall_cannot_restore_nominal_capacity(load, code):
    cfg = pipe(code)
    cfg.Design[0]["Load Condition"][OUTER] = load
    evaluate = getattr(PipeCapacity(cfg), load + "_specification_code_based_evaluation")
    with pytest.raises(ValueError, match="wall"):
        evaluate(0, OUTER, code, None)


def test_one_design_code_cannot_select_two_burst_models():
    code = "API RP 1111-2009 / API RP 16Q-2017"
    with pytest.raises(ValueError, match="code"):
        burst(pipe(code), code)


@pytest.mark.parametrize("standard", ["314", "318"])
@pytest.mark.parametrize("check", ["Logitudinal", "Equivalent"])
def test_thermal_overload_cannot_be_cured_by_wall_at_zero_pressure(standard, check):
    data = dict(Condition="Restrained", D=12, t=0.5, S=60000, F=0.72,
                WeldFactor=1, T=1, E=30e6, Alpha=6e-6, T1=350, T2=50,
                Poissionsratio=0.3, Pi=0, Po=0)
    # Uniaxial compression |E alpha delta T| = 54,000 psi for every wall.
    assert 30e6 * 6e-6 * (350 - 50) > 60000 * 0.72
    method = getattr(OtherMethodsTobeIncorporated, f"ASMEB{standard}{check}Stress")
    with pytest.raises(ValueError, match="thermal"):
        method(data)
