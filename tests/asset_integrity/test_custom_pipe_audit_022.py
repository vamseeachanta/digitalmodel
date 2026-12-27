"""Synthetic pipe checks, inches, psi, lb/ft and kN. Hand checks alongside each case."""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.asset_integrity.custom.MaterialProperties import MaterialProperties
from digitalmodel.asset_integrity.custom.PipeCapacity import (
    API_TR_5C3,
    OtherMethodsTobeIncorporated,
    PipeCapacity,
    VonMises_Pipe,
)
from digitalmodel.asset_integrity.custom.PipeSizing import PipeSizing

from .test_calculations import _make_pipe_cfg

OUTER, INNER = "Outer_Pipe", "Inner_Pipe"
BARLOW, RP, STD, CFR = "ASME B31.8", "API RP 1111-2009", "API STD 2RD-2013", "30 CFR Part 250"
BURST = (BARLOW, RP, STD, CFR)
INVALID = (ValueError, TypeError)


def pipe(code=BARLOW, pi=3000, po=0, factor=0.72):
    factors = factor if code == BARLOW else {"Fd": factor, "k": {"API 5L": 0.45}}
    cfg = _make_pipe_cfg(12, 0.5, 60000, 75000, code, factors, pi, po,
                         rho=0.28, internal_fluid=0, external_fluid=0)
    PipeSizing(cfg).evaluate_pipe_system_properties()
    return cfg


@pytest.mark.parametrize("maximum", [500, math.nan, True, "500", {}])
def test_bad_maximum_cannot_hide_behind_82_degf(maximum):
    cfg = pipe()
    design = cfg.Design[0]
    design.pop("Material")
    design["Temperature"] = {"Operating": {OUTER: 82}, "Maximum": maximum}
    with pytest.raises(ValueError, match="temperature"):
        MaterialProperties(cfg).set_up_temperature_derating(OUTER)
    assert "Material" not in design


def test_below_absolute_zero():
    # K = (degF + 459.67) / 1.8
    with pytest.raises(ValueError, match="temperature"):
        MaterialProperties({}).temperatureDerating({"Code": BARLOW, "temperature": -500})


@pytest.mark.parametrize("field,value", [
    ("Rho", 0), ("Rho", math.nan), ("Coupling Mass Ratio", -1),
    ("InternalFluid", -0.05), ("ExternalFluid", True), ("ExternalFluid", None),
    ("ExternalFluid", ""), ("A", -1), ("Ai", -1), ("Ao", math.nan),
])
def test_mass_inputs(field, value):
    cfg = pipe()
    design = cfg.Design[0]
    if field == "Rho":
        cfg.Material["Steel"][field] = value
    elif "Fluid" in field:
        design[field][OUTER] = value
    elif field == "Coupling Mass Ratio":
        cfg[OUTER]["Manufacturing"][field] = value
    else:
        cfg[OUTER]["section_properties"]["pipe"][field] = value
    with pytest.raises(INVALID, match=field):
        MaterialProperties(cfg).evaluate_mass_and_weight_properties(OUTER)
    assert "mass" not in design


def test_mass_per_foot():
    cfg = pipe()
    MaterialProperties(cfg).evaluate_mass_and_weight_properties(OUTER)
    # Empty pipe, no coupling or displacement. Area = pi/4 (144 - 121) in².
    assert cfg.Design[0]["mass"]["wet"] == pytest.approx(5.75 * math.pi * 12 * 0.28)


def test_inner_pipe_uses_its_own_bore_area_and_strength():
    cfg = pipe()
    cfg[INNER] = _make_pipe_cfg(6, 0.5, 60000, 75000, BARLOW, 0.72, 0)[OUTER]
    load = cfg.Design[0]
    load["InternalPressure"][INNER] = load["ExternalPressure"][INNER] = 0
    load["AxialForce"] = 100
    PipeSizing(cfg).evaluate_pipe_system_properties()
    vm = VonMises_Pipe(cfg, INNER, 0)
    # Pure tension. 100 kN / (4.4482216152605 N/lbf) / annulus area.
    force = 100000 / 4.4482216152605
    assert vm.vm_stress == pytest.approx(force / (2.75 * math.pi))
    assert vm.D_i == 5
    # At the grid floor t=0.5/16 the axial stress is already below 40,200 psi.
    floor = 0.5 / 16
    assert force / (math.pi * floor * (6 - floor)) < 0.67 * 60000
    assert vm.get_burst_minimum_thickness() == pytest.approx(floor)


def test_torsion_cannot_be_dropped():
    cfg = pipe(pi=0)
    cfg.Design[0]["Torsion"] = 100
    # Pure torque gives nonzero shear Tr/J for r>0. No torque model here.
    with pytest.raises(NotImplementedError, match="Torsion"):
        VonMises_Pipe(cfg, OUTER, 0)


@pytest.mark.parametrize("change,field", [
    ({"AxialForce": None}, "AxialForce"), ({"EffectiveTension": 1}, "AxialForce"),
    ({"AxialForce": True}, "AxialForce"), ({"BendingMoment": math.nan}, "BendingMoment"),
    ({"InternalPressure": {OUTER: math.nan}}, "InternalPressure"),
    ({"allowable_stress_to_yield_ratio": True}, "allowable_stress_to_yield_ratio"),
])
def test_invalid_vm_load(change, field):
    cfg = pipe(pi=0)
    cfg.Design[0].update(change)
    with pytest.raises(INVALID, match=field):
        VonMises_Pipe(cfg, OUTER, 0).get_burst_pressure()


@pytest.mark.parametrize("code", BURST)
@pytest.mark.parametrize("allowance", [-0.1, 0.6])
def test_corrosion_cannot_add_metal_or_leave_negative_wall(code, allowance):
    cfg = pipe(code)
    cfg[OUTER]["Geometry"]["Corrosion_Allowance"] = allowance
    with pytest.raises(ValueError, match="Corrosion_Allowance"):
        PipeCapacity(cfg).evaluate_pipe_wall()
    assert "Result" not in cfg


def burst(cfg, code, wall=0.5):
    return PipeCapacity(cfg).internal_pressure_specification_code_based_evaluation(
        0, OUTER, code, wall)


@pytest.mark.parametrize("code", BURST)
@pytest.mark.parametrize("factor", [-0.5, 0, True, 1.5])
def test_invalid_design_factor(code, factor):
    with pytest.raises(INVALID, match="factor|Fd"):
        burst(pipe(code, factor=factor), code)


@pytest.mark.parametrize("code", BURST)
@pytest.mark.parametrize("pi,po", [(True, 0), (3000, True), (-1, 0)])
def test_invalid_burst_pressures(code, pi, po):
    with pytest.raises(INVALID, match="Pressure"):
        burst(pipe(code, pi, po), code)


@pytest.mark.parametrize("code", BURST)
def test_external_overpressure_needs_no_burst_wall(code):
    assert burst(pipe(code, 0, 1000), code)[0] == 0


@pytest.mark.parametrize("code", BURST)
def test_negative_yield_strength(code):
    cfg = pipe(code)
    cfg[OUTER]["Material"]["SMYS"] = -60000
    with pytest.raises(ValueError, match="SMYS"):
        burst(cfg, code)


@pytest.mark.parametrize("code", [RP, STD])
def test_zero_ultimate_strength(code):
    cfg = pipe(code)
    cfg[OUTER]["Material"]["SMUS"] = 0
    with pytest.raises(ValueError, match="SMUS"):
        burst(cfg, code)


@pytest.mark.parametrize("code", [BARLOW, RP])
def test_invalid_transition(code):
    cfg = pipe(code)
    cfg.DesignFactors[code]["D_over_T_Trasition_Ratio"] = math.nan
    with pytest.raises(ValueError, match="transition"):
        burst(cfg, code)


@pytest.mark.parametrize("code", [BARLOW, CFR])
@pytest.mark.parametrize("field", ["Seamless", "temperature_derating"])
def test_hoop_factors(code, field):
    cfg = pipe(code)
    if field == "Seamless":
        cfg[OUTER]["Material"]["WeldFactor"][field] = True
    else:
        cfg.Design[0]["Material"][field][OUTER][code] = 1.5
    with pytest.raises(INVALID, match=field):
        burst(cfg, code)


def test_invalid_k():
    cfg = pipe(STD)
    cfg.DesignFactors[STD]["internal_pressure"]["k"]["API 5L"] = True
    with pytest.raises(INVALID, match="API 5L"):
        burst(cfg, STD)


@pytest.mark.parametrize("code", [STD, CFR])
@pytest.mark.parametrize("wall", [-0.1, True, 6])
def test_burst_wall_needs_a_bore(code, wall):
    with pytest.raises(INVALID, match="wall|thickness"):
        burst(pipe(code), code, wall)


def test_cfr_impossible_wall():
    # 100,000 * 12 / (2 * 43,200) > 6 in.
    with pytest.raises(ValueError, match="wall"):
        burst(pipe(CFR, pi=100000), CFR)


@pytest.mark.parametrize("code,pressure", [
    (CFR, 43200 / 12), (BARLOW, 43200 / 11.5),
    (RP, 0.72 * 0.45 * 135000 * math.log(12 / 11)),
    (STD, 0.72 * 0.45 * 135000 * math.log(12 / 11)),
])
def test_burst_hand_case(code, pressure):
    assert burst(pipe(code, pi=pressure), code) == pytest.approx((0.5, pressure))


@pytest.mark.parametrize("fp,wall,smys", [
    (0, 0.5, 60000), (-1, 0.5, 60000), (True, 0.5, 60000), (1.5, 0.5, 60000),
    (0.8, -0.1, 60000), (0.8, 6, 60000), (0.8, True, 60000), (0.8, 0.5, -60000),
])
def test_propagation_inputs(fp, wall, smys):
    cfg = pipe(RP, po=1000)
    cfg.DesignFactors[RP]["internal_pressure"] = {"Fp": fp}
    cfg[OUTER]["Material"]["SMYS"] = smys
    with pytest.raises(INVALID, match="Fp|wall|thickness|SMYS"):
        PipeCapacity(cfg).collapse_propagation_specification_code_based_evaluation(
            0, OUTER, RP, wall)


def test_direct_collapse_checks_elastic_domain():
    cfg = pipe(STD)
    cfg.Material["Steel"]["Poissionsratio"] = 1
    with pytest.raises(ValueError, match="Poisson"):
        PipeCapacity(cfg).evaluate_collapse_pressure_API_STD_2RD(OUTER, STD, 0, 0.5)


@pytest.mark.parametrize("wall,pressure", [(0, 1000), (True, 1000), (6, 1000),
                                           (0.5, True), (0.5, -1)])
def test_casing_search_inputs(wall, pressure):
    cfg = pipe()
    cfg[OUTER]["Geometry"]["Design_WT"] = wall
    with pytest.raises(INVALID, match="wall|pressure"):
        API_TR_5C3(cfg, OUTER, 0).get_collapse_minimum_thickness(pressure)


@pytest.mark.parametrize("method", [OtherMethodsTobeIncorporated.ASMEB314InternalPressure,
                                    OtherMethodsTobeIncorporated.ASMEB318InternalPressure])
@pytest.mark.parametrize("field,value", [
    ("F", 0), ("F", False), ("F", 1.5), ("T", 1.5), ("WeldFactor", True),
    ("D", 0), ("t", 0), ("t", 6), ("Pi", math.nan), ("Pi", True), ("S", -1),
])
def test_legacy_pressure_inputs(method, field, value):
    data = dict(D=12, t=0.5, Pi=3000, Po=0, S=60000, F=0.72, WeldFactor=1, T=1)
    data[field] = value
    with pytest.raises(INVALID, match=field):
        method(data)


@pytest.mark.parametrize("method,key", [
    (OtherMethodsTobeIncorporated.ASMEB314InternalPressure, "MinimumWallThickness_Pressure"),
    (OtherMethodsTobeIncorporated.ASMEB318InternalPressure, "MinimumWallThickness"),
])
def test_legacy_pressure_external_overpressure(method, key):
    data = dict(D=12, t=0.5, Pi=3000, Po=10000, S=60000, F=0.72, WeldFactor=1, T=1)
    result = method(data)
    assert result[key] == 0
    assert result["MaximumDesignPressure"] == pytest.approx(2 * 43200 * 0.5 / 12)


@pytest.mark.parametrize("wall", [0, True, -0.1])
def test_vm_invalid_trial_wall(wall):
    vm = VonMises_Pipe(pipe(pi=0), OUTER, 0)
    with pytest.raises(INVALID, match="wall"):
        vm.get_burst_pressure(wall)
    assert vm.t == 0.5


@pytest.mark.parametrize("code,load,factors", [
    (RP, "collapse_propagation", {"Fp": 0.8}),
    (STD, "external_pressure", {"Fd": 0.7}),
])
def test_collapse_negative_corrosion(code, load, factors):
    cfg = pipe(code, 0, 1000)
    cfg.Design[0]["Load Condition"][OUTER] = load
    cfg.DesignFactors[code][load] = factors
    cfg[OUTER]["Geometry"]["Corrosion_Allowance"] = -0.1
    with pytest.raises(ValueError, match="Corrosion_Allowance"):
        PipeCapacity(cfg).evaluate_pipe_wall()


def test_propagation_hand_case():
    # 24 * 60,000 * 0.8 * (0.5 / 12)^2.4 = 560.978 psi.
    cfg = pipe(RP, 0, 560.9775727230998)
    cfg.Design[0]["Load Condition"][OUTER] = "collapse_propagation"
    cfg.DesignFactors[RP]["collapse_propagation"] = {"Fp": 0.8}
    result = PipeCapacity(cfg).collapse_propagation_specification_code_based_evaluation(
        0, OUTER, RP, 0.5)
    assert result == pytest.approx((0.5, 560.9775727230998))


def inner_pipe(pi=3000, smys=60000):
    """12 x 0.5 in outer pipe around a 6 x 0.5 in inner pipe with its own grade."""
    cfg = pipe(pi=0)
    cfg[INNER] = _make_pipe_cfg(6, 0.5, 60000, 75000, BARLOW, 0.72, 0)[OUTER]
    cfg[INNER]["Material"]["Material_Grade"] = "Inner"
    cfg.Material["Steel"]["Grades"]["Inner"] = {"SMYS": smys, "SMUS": 75000}
    load = cfg.Design[0]
    load["InternalPressure"][INNER] = pi
    load["ExternalPressure"][INNER] = 0
    load["InternalFluid"][INNER] = load["ExternalFluid"][INNER] = 0
    load["Load Condition"][INNER] = "internal_pressure"
    load["Code"][0][INNER] = "API RP 16Q-2017"
    load["Material"]["temperature_derating"][INNER] = {"API RP 16Q-2017": 1}
    PipeSizing(cfg).evaluate_pipe_system_properties()
    return cfg


def test_inner_pipe_burst_wall_at_design_pressure():
    # Second reader's search result at 3,000 psi, zero axial force, 0.67 x 60,000 psi.
    vm = VonMises_Pipe(inner_pipe(), INNER, 0)
    assert vm.get_burst_minimum_thickness() == pytest.approx(0.212756, abs=5e-7)


@pytest.mark.parametrize("override", [True, np.bool_(True), -1000, math.nan, math.inf,
                                      "3000", 3000j, np.timedelta64(1, "s"),
                                      datetime.date(2026, 1, 1), np.ma.masked])
def test_invalid_pressure_override_refused(override):
    vm = VonMises_Pipe(inner_pipe(), INNER, 0)
    with pytest.raises(INVALID, match="internal_pressure"):
        vm.get_burst_minimum_thickness(internal_pressure=override)
    assert (vm.P_i, vm.t) == (3000, 0.5)


def test_pressure_override_accepts_numpy_integer():
    vm = VonMises_Pipe(inner_pipe(), INNER, 0)
    assert vm.get_burst_minimum_thickness(internal_pressure=np.int32(3000)) == \
        pytest.approx(0.212756, abs=5e-7)
    assert vm.P_i == 3000


@pytest.mark.parametrize("smys", [0, -60000, True, np.bool_(True), math.nan, None, "60000", np.ma.masked,
                                  np.timedelta64(1, "s")])
def test_invalid_inner_pipe_yield_strength_refused(smys):
    cfg = inner_pipe(pi=0, smys=smys)
    cfg.Design[0]["AxialForce"] = 0
    vm = VonMises_Pipe(cfg, INNER, 0)
    with pytest.raises(INVALID, match="SMYS"):
        vm.get_burst_minimum_thickness()
    with pytest.raises(INVALID, match="SMYS"):
        vm.get_burst_pressure()
    with pytest.raises(INVALID, match="SMYS"):
        PipeCapacity(cfg).evaluate_pipe_wall()
