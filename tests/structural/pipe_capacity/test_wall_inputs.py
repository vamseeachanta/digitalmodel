"""Synthetic pressure checks in inches and psi, steel density in lb/in³."""

from copy import deepcopy
import math

import numpy as np
import pytest

from digitalmodel.structural.pipe_capacity import burst_regime, PipeSizing
from digitalmodel.structural.pipe_capacity.common import PipeCapacity as common
from digitalmodel.structural.pipe_capacity.common.PipeSizing import PipeSizing as CommonSizing
from digitalmodel.structural.pipe_capacity.common.pipe_components import PipeComponents
from digitalmodel.structural.pipe_capacity.custom import PipeCapacity as custom
from digitalmodel.structural.pipe_capacity.custom.MaterialProperties import MaterialProperties
from digitalmodel.structural.pipe_capacity.custom.PipeSizing import PipeSizing as CustomSizing

PIPE = "Outer_Pipe"
GAS = "ASME B31.8"
LOAD = "internal_pressure"
NOMINAL = "Zero Corrosion Allowance"
SIZING = [PipeSizing.PipeSizing, CommonSizing, CustomSizing]


def config(code=GAS, pressure=3000):
    steel = dict(SMYS=65000, SMUS=77000, Material="Steel", Material_Grade="X65",
                 WeldFactor={"Seamless": 1})
    return {
        "basename": "Result",
        PIPE: {"Geometry": dict(Nominal_OD=12, Nominal_ID=11.25, Design_WT=.375,
                                Corrosion_Allowance=.125), "Material": steel,
               "Manufacturing": {"Coupling Mass Ratio": 0}},
        "Inner_Pipe": None,
        "Material": {"Steel": dict(E=30e6, Poissionsratio=.3, Rho=.284,
                                   Grades={"X65": dict(SMYS=65000, SMUS=77000)})},
        "DesignFactors": {code: {LOAD: .72, "D_over_T_Trasition_Ratio": 30}},
        "Design": [{"Load Condition": {PIPE: LOAD}, "Code": [{PIPE: code}],
                    "InternalPressure": {PIPE: pressure}, "ExternalPressure": {PIPE: 0},
                    "BendingMoment": 0, "EffectiveTension": 0, "AxialForce": None,
                    "allowable_stress_to_yield_ratio": .8,
                    "InternalFluid": {PIPE: 0}, "ExternalFluid": {PIPE: 0},
                    "Material": {"temperature_derating": {PIPE: {code: 1}}}}],
    }


@pytest.mark.parametrize("cls", SIZING)
def test_sweep(cls):
    cfg = config()
    g = cfg[PIPE]["Geometry"]
    g.update(Nominal_OD=10, Nominal_ID=None, Design_WT=1)
    cls(cfg).evaluate_pipe_system_properties()
    g["Design_WT"] = .5
    result = cls(cfg).get_pipe_system_properties()
    assert result["section_properties"]["pipe"]["A"] == pytest.approx(19 * math.pi / 4)
    g["Nominal_ID"] = 7
    with pytest.raises(ValueError):
        cls(cfg).evaluate_pipe_system_properties()


@pytest.mark.parametrize("cls", SIZING)
@pytest.mark.parametrize("od, wall, inner, inner_wall, field, expected", [
    (12, .375, 6, .25, "MassPerUnitLength", 5.17204),
    (12, .5, 8, .5, "EA", 895353906),
])
def test_concentric(cls, od, wall, inner, inner_wall, field, expected):
    cfg = config()
    cfg["Inner_Pipe"] = deepcopy(cfg[PIPE])
    cfg[PIPE]["Geometry"].update(Nominal_OD=od, Nominal_ID=None, Design_WT=wall)
    cfg["Inner_Pipe"]["Geometry"].update(Nominal_OD=inner, Nominal_ID=None, Design_WT=inner_wall)
    result = cls(cfg).get_pipe_system_properties()
    assert result["section_properties"]["pipe"][field] == pytest.approx(expected)


@pytest.mark.parametrize("cls", SIZING)
def test_layers(cls):
    cfg = {"geometry": dict(NominalOD=12, NominalID=11, ExternalCoating={"Thickness": .5}),
           "LazyWaveCatenaryDefinition": {"UniformBuoyancy": {"Thickness": 2}}}
    sizing = cls(cfg)
    sizing.insulationSectionProperties(cfg)
    sizing.buoyancySectionProperties(cfg)
    assert cfg["InsulationSection"]["A"] == pytest.approx(math.pi * 25 / 4)
    assert cfg["BuoyancySection"]["A"] == pytest.approx(math.pi * 120 / 4)


@pytest.mark.parametrize("method", [burst_regime.barlow_required_wall, burst_regime.rp1111_required_wall])
def test_negative_strength(method):
    with pytest.raises(ValueError):
        method(10, -40000, 20, 3200)
    assert burst_regime.barlow_required_wall(10, 40000, 20, 3200) == pytest.approx(.4)


@pytest.mark.parametrize("module", [common, custom])
@pytest.mark.parametrize("code, expected", [
    ("API TR 5C3-2018", 46950000 / (48 * 47**2)),
    ("30 CFR Part 250", 1950),
    ("API RP 16Q-2017", 52000 / 20.342384),
])
def test_assessed_wall(module, code, expected):
    cfg = config(code)
    cfg["DesignFactors"][code][LOAD] = {"Fd": .72}
    CommonSizing(cfg).evaluate_pipe_system_properties()
    route = module.PipeCapacity(cfg)
    if "5C3" in code:
        cfg["Design"][0]["ExternalPressure"][PIPE] = 1000
        check = route.external_pressure_specification_code_based_evaluation
    else:
        check = route.internal_pressure_specification_code_based_evaluation
    assert check(0, PIPE, code, .25)[1] == pytest.approx(expected)


@pytest.mark.parametrize("module", [common, custom])
@pytest.mark.parametrize("start", [500, 8500])
def test_burst_bracket(module, start):
    cfg = config(pressure=start)
    CommonSizing(cfg).evaluate_pipe_system_properties()
    vm = module.VonMises_Pipe(cfg, PIPE, 0)
    # Unit-pressure principal stresses = -15/31, 15 and 225/31 psi.
    assert vm.get_burst_pressure() == pytest.approx(52000 / 13.409426)
    assert vm.P_i == start and vm.t == .375


def test_selected_k():
    code = "API STD 2RD-2013"
    cfg = config(code, 2300)
    cfg["DesignFactors"][code][LOAD] = {"Fd": .6, "k": {"API 5L": .45, "API 5CT": .4},
                                        "k_basis": "API 5CT"}
    wall, pressure = common.PipeCapacity(cfg).internal_pressure_specification_code_based_evaluation(
        0, PIPE, code, .375)
    assert pressure == pytest.approx(.6 * .4 * 142000 * math.log(12 / 11.25))
    assert wall == pytest.approx(.39157, abs=.00001)


@pytest.mark.parametrize("module", [common, custom])
def test_envelope(module):
    cfg = config()
    cfg["Design"].append(deepcopy(cfg["Design"][0]))
    cfg["Design"][1]["InternalPressure"][PIPE] = 1000
    for _ in range(2):
        module.PipeCapacity(cfg).evaluate_pipe_wall()
        result = cfg["Result"][PIPE][LOAD][GAS]
        assert result["minimum_thickness"][NOMINAL] == pytest.approx(3000 * 12 / 93600)
        cfg["Design"].reverse()


@pytest.mark.parametrize("module", [common, custom])
def test_negative_allowance(module):
    cfg = config()
    cfg[PIPE]["Geometry"]["Corrosion_Allowance"] = -.125
    with pytest.raises(ValueError, match="Corrosion_Allowance"):
        module.PipeCapacity(cfg).internal_pressure(PIPE, GAS, 0)


def test_explicit_derating():
    from digitalmodel.structural.pipe_capacity.common.MaterialProperties import MaterialProperties as Common

    for cls in (MaterialProperties, Common):
        cfg = config()
        cfg["Design"][0]["Material"]["temperature_derating"][PIPE][GAS] = .8
        cls(cfg).set_up_temperature_derating(PIPE)
        common.PipeCapacity(cfg).evaluate_pipe_wall()
        assert cfg["Result"][PIPE][LOAD][GAS]["Design_WT_Max_Pressure"][NOMINAL] == 2340
        cfg["Design"][0]["Material"]["temperature_derating"][PIPE][GAS] = 1.1
        with pytest.raises(ValueError, match="temperature_derating"):
            cls(cfg).set_up_temperature_derating(PIPE)


def test_temperature():
    # 49 CFR 192.115 (2025), 400 degF.
    cfg = config()
    case = cfg["Design"][0]
    case.pop("Material")
    case["Temperature"] = {"Operating": {PIPE: 100}, "Maximum": {PIPE: 400}}
    material = MaterialProperties(cfg)
    material.set_up_temperature_derating(PIPE)
    assert case["Material"]["temperature_derating"][PIPE][GAS] == .9
    with pytest.raises(ValueError):
        material.temperatureDerating({"Code": GAS, "temperature": 500})


def concentric(fluid=.037):
    cfg = config()
    case = cfg["Design"][0]
    cfg["Inner_Pipe"] = deepcopy(cfg[PIPE])
    cfg["Inner_Pipe"]["Geometry"].update(Nominal_OD=6, Nominal_ID=5.5, Design_WT=.25)
    case["Code"][0]["Inner_Pipe"] = GAS
    case["Material"]["temperature_derating"]["Inner_Pipe"] = {GAS: 1}
    case["InternalFluid"] = {PIPE: fluid, "Inner_Pipe": 0}      # annulus, empty bore
    case["ExternalFluid"] = {PIPE: fluid, "Inner_Pipe": fluid}  # sea, annulus
    CommonSizing(cfg).evaluate_pipe_system_properties()
    return cfg


def test_system_mass():
    # 12 x 0.375 in outer, 6 x 0.25 in inner, steel 0.284 lb/in³, fluids 0.037 lb/in³:
    # steel pi/4 (17.4375 + 5.75) x 0.284 x 12 = 62.0645 lb/ft; annulus
    # pi/4 (126.5625 - 36) x 0.037 x 12 = 31.5807 lb/ft; sea pi/4 x 144 x 0.444 = 50.2152 lb/ft.
    cfg = concentric()
    case = cfg["Design"][0]
    MaterialProperties(cfg).evaluate_material_properties()
    assert case["mass"]["dry"] == pytest.approx(93.6452, abs=.0001)
    assert case["mass"]["buoyancy"] == pytest.approx(50.2152, abs=.0001)
    assert case["mass"]["wet"] == pytest.approx(43.4300, abs=.0001)
    assert case["mass_by_pipe"][PIPE]["dry"] == pytest.approx(90.8083, abs=.0001)


@pytest.mark.parametrize("change", [
    {("InternalFluid", PIPE): math.nan}, {("ExternalFluid", "Inner_Pipe"): .03},
    {("InternalFluid", "Inner_Pipe"): None}, {("ExternalFluid", PIPE): True},
    {("InternalFluid", PIPE): -.037}, {("InternalFluid", "Inner_Pipe"): "0"},
])
def test_system_mass_domain(change):
    cfg = concentric()
    for (key, flag), value in change.items():
        cfg["Design"][0][key][flag] = value
    with pytest.raises((ValueError, TypeError)):
        MaterialProperties(cfg).evaluate_material_properties()


def test_inner_pipe_must_fit():
    cfg = concentric()
    cfg["Inner_Pipe"]["section_properties"]["pipe"]["Ao"] = 200
    with pytest.raises(ValueError, match="bore"):
        MaterialProperties(cfg).evaluate_material_properties()


def test_temperature_sweep():
    # 49 CFR 192.115 (2025): 0.900 at 400 degF, 1.000 at or below 250 degF.
    cfg = config()
    case = cfg["Design"][0]
    case.pop("Material")
    case["Temperature"] = {"Operating": {PIPE: 100}, "Maximum": {PIPE: 400}}
    material = MaterialProperties(cfg)
    material.set_up_temperature_derating(PIPE)
    assert case["Material"]["temperature_derating"][PIPE][GAS] == .9
    case["Temperature"]["Maximum"][PIPE] = np.int32(100)
    material.set_up_temperature_derating(PIPE)
    assert case["Material"]["temperature_derating"][PIPE][GAS] == 1
    common.PipeCapacity(cfg).evaluate_pipe_wall()
    assert cfg["Result"][PIPE][LOAD][GAS]["Design_WT_Max_Pressure"][NOMINAL] == pytest.approx(2925)


def test_supplied_factor_survives_sweep():
    cfg = config()
    case = cfg["Design"][0]
    case["Material"]["temperature_derating"][PIPE][GAS] = .95
    case["Temperature"] = {"Maximum": {PIPE: 400}}
    material = MaterialProperties(cfg)
    material.set_up_temperature_derating(PIPE)
    assert case["Material"]["temperature_derating"][PIPE][GAS] == .9
    case["Temperature"]["Maximum"][PIPE] = 100
    material.set_up_temperature_derating(PIPE)
    assert case["Material"]["temperature_derating"][PIPE][GAS] == .95


def test_default_riser_factor():
    code = "API RP 1111-2009 Risers"
    cfg = config(code, 2000)
    del cfg["DesignFactors"]
    PipeComponents().evaluate_pipe_capacity(cfg)
    pressure = cfg["Result"][PIPE][LOAD][code]["Design_WT_Max_Pressure"][NOMINAL]
    assert pressure == pytest.approx(.9 * .67 * 142000 * .375 / 11.625)


def test_concentric_16q():
    # Each pipe uses its own SMYS: closed end, no tension or moment, von Mises at
    # 0.8 x 65 ksi gives 3877.869 psi (12 x 0.375 in) and 5231.143 psi (6 x 0.25 in).
    code = "API RP 16Q-2017"
    cfg = config(code, 1000)
    cfg["Inner_Pipe"] = deepcopy(cfg[PIPE])
    cfg["Inner_Pipe"]["Geometry"].update(Nominal_OD=6, Nominal_ID=5.5, Design_WT=.25)
    case = cfg["Design"][0]
    for key in ("Load Condition", "InternalPressure", "ExternalPressure", "InternalFluid",
                "ExternalFluid"):
        case[key]["Inner_Pipe"] = case[key][PIPE]
    case["Code"][0]["Inner_Pipe"] = code
    case["Material"]["temperature_derating"]["Inner_Pipe"] = {code: 1}
    PipeComponents().evaluate_pipe_capacity(cfg)
    pressure = {flag: cfg["Result"][flag][LOAD][code]["Design_WT_Max_Pressure"][NOMINAL]
                for flag in (PIPE, "Inner_Pipe")}
    assert pressure == pytest.approx({PIPE: 3877.869, "Inner_Pipe": 5231.143}, abs=.001)


@pytest.mark.parametrize("factor", [True, np.bool_(True), 0, -.4, 1.1, math.nan, math.inf, None,
                                    "0.4", np.timedelta64(1, "s"), .4j])
@pytest.mark.parametrize("table", [True, False])
def test_selected_k_domain(factor, table):
    code = "API STD 2RD-2013"
    cfg = config(code, 2300)
    k = {"API 5L": .45, "API 5CT": factor} if table else factor
    cfg["DesignFactors"][code][LOAD] = {"Fd": .6, "k": k}
    if table:
        cfg["DesignFactors"][code][LOAD]["k_basis"] = "API 5L"  # an unselected row is checked too
    with pytest.raises((ValueError, TypeError)):
        common.PipeCapacity(cfg).internal_pressure_specification_code_based_evaluation(
            0, PIPE, code, .375)
    assert "Result" not in cfg


def test_selected_k_numpy():
    code = "API STD 2RD-2013"
    cfg = config(code, 2300)
    cfg["DesignFactors"][code][LOAD] = {"Fd": .6, "k": {"API 5L": np.float32(.45), "API 5CT": .4}}
    _, pressure = common.PipeCapacity(cfg).internal_pressure_specification_code_based_evaluation(
        0, PIPE, code, .375)
    assert pressure == pytest.approx(.6 * .4 * 142000 * math.log(12 / 11.25))


@pytest.mark.parametrize("module", [common, custom])
@pytest.mark.parametrize("demand", [math.nan, None, True, -1000, "1000", np.timedelta64(1, "s")])
@pytest.mark.parametrize("code", ["API RP 16Q-2017", "30 CFR Part 250", "API STD 2RD-2013"])
def test_invalid_demand(module, demand, code):
    cfg = config(code, 1000)
    cfg["DesignFactors"][code][LOAD] = {"Fd": .72, "k": .45}
    cfg["Design"].insert(0, deepcopy(cfg["Design"][0]))
    cfg["Design"][0]["InternalPressure"][PIPE] = demand  # first case missing, second valid
    CommonSizing(cfg).evaluate_pipe_system_properties()
    with pytest.raises((ValueError, TypeError), match="InternalPressure"):
        module.PipeCapacity(cfg).evaluate_pipe_wall()
    assert PIPE not in cfg.get("Result", {})


@pytest.mark.parametrize("module", [common, custom])
def test_numpy_demand(module):
    cfg = config("30 CFR Part 250", np.int32(1000))
    cfg["DesignFactors"]["30 CFR Part 250"][LOAD] = {"Fd": .72}
    CommonSizing(cfg).evaluate_pipe_system_properties()
    module.PipeCapacity(cfg).evaluate_pipe_wall()
    result = cfg["Result"][PIPE][LOAD]["30 CFR Part 250"]
    assert result["minimum_thickness"][NOMINAL] == pytest.approx(1000 * 12 / 2 / (65000 * .72))


@pytest.mark.parametrize("module", [common, custom])
@pytest.mark.parametrize("demand", [math.nan, None, "missing", np.timedelta64(1, "s")])
def test_direct_evaluator_demand(module, demand):
    # The direct evaluator once returned (0.7265625, 3877.869): a search ceiling for a NaN demand.
    code = "API RP 16Q-2017"
    cfg = config(code, 1000)
    if demand == "missing":
        del cfg["Design"][0]["InternalPressure"][PIPE]
    else:
        cfg["Design"][0]["InternalPressure"][PIPE] = demand
    CommonSizing(cfg).evaluate_pipe_system_properties()
    with pytest.raises((ValueError, TypeError), match="InternalPressure"):
        module.PipeCapacity(cfg).internal_pressure_specification_code_based_evaluation(
            0, PIPE, code, .375)


def external_only(code, condition, factors):
    cfg = config(code)
    case = cfg["Design"][0]
    case["Load Condition"][PIPE] = condition
    del case["InternalPressure"]
    case["ExternalPressure"][PIPE] = np.int32(444)
    cfg["DesignFactors"][code] = {condition: factors}
    CommonSizing(cfg).evaluate_pipe_system_properties()
    return cfg


@pytest.mark.parametrize("module", [common, custom])
@pytest.mark.parametrize("code, condition, factors, expected", [
    # Collapse: Fd Pc(t) = 444 psi solved for t, 12 in OD, 65 ksi, E 30e6, nu 0.3.
    ("API STD 2RD-2013", "external_pressure", {"Fd": .6}, .271613),
    # Propagation: 12 x (444 / 0.8 / 24 / 65000)^(1/2.4) = 0.438700 in.
    ("API RP 1111-2009 Risers", "collapse_propagation", {"Fp": .8}, .438700),
])
def test_external_only(module, code, condition, factors, expected):
    cfg = external_only(code, condition, factors)
    module.PipeCapacity(cfg).evaluate_pipe_wall()
    result = cfg["Result"][PIPE][condition][code]
    assert result["minimum_thickness"][NOMINAL] == pytest.approx(expected, abs=1e-6)


@pytest.mark.parametrize("module", [common, custom])
@pytest.mark.parametrize("demand", [math.nan, None, "missing", -444, True])
def test_external_only_demand(module, demand):
    cfg = external_only("API STD 2RD-2013", "external_pressure", {"Fd": .6})
    if demand == "missing":
        del cfg["Design"][0]["ExternalPressure"]
    else:
        cfg["Design"][0]["ExternalPressure"][PIPE] = demand
    with pytest.raises((ValueError, TypeError), match="ExternalPressure"):
        module.PipeCapacity(cfg).evaluate_pipe_wall()


def swept(maximum):
    cfg = config(GAS, 2800)
    case = cfg["Design"][0]
    case.pop("Material")
    case["Temperature"] = {"Operating": {PIPE: 150}, "Maximum": maximum}
    return cfg


def test_missing_maximum_temperature():
    # 400 degF: 0.900 x 2 x 65000 x 0.375 / 12 x 0.72 = 2632.50 psi < 2800 psi.
    cfg = swept({PIPE: np.int32(400)})
    PipeComponents().evaluate_pipe_capacity(cfg)
    assert cfg["Result"][PIPE][LOAD][GAS]["Design_WT_Max_Pressure"][NOMINAL] == pytest.approx(
        2632.5)
    # A null or empty maximum once gave 2925 psi (factor 1.0 from 150 degF alone).
    for maximum in (None, {}, {"Inner_Pipe": 400}, {PIPE: None}, {PIPE: math.nan}):
        cfg = swept(maximum)
        with pytest.raises((ValueError, TypeError), match="Temperature"):
            PipeComponents().evaluate_pipe_capacity(cfg)
        assert "Result" not in cfg


@pytest.mark.parametrize("temperatures", [None, {}, "400", True, np.timedelta64(1, "s")])
def test_supplied_temperature_domain(temperatures):
    cfg = config()
    cfg["Design"][0]["Temperature"] = temperatures
    with pytest.raises((ValueError, TypeError)):
        MaterialProperties(cfg).set_up_temperature_derating(PIPE)


def test_omitted_temperature():
    cfg = config()
    cfg["Design"][0]["Material"]["temperature_derating"][PIPE][GAS] = .95
    MaterialProperties(cfg).set_up_temperature_derating(PIPE)
    assert cfg["Design"][0]["Material"]["temperature_derating"][PIPE][GAS] == .95


@pytest.mark.parametrize("module", [common, custom])
def test_assumed_16q_mean_radius_in_pure_bending(module):
    # Both pressures and effective tension vanish, leaving |M| r / I.
    # Assumed inherited fibre, unconfirmed against licensed API RP 16Q.
    # Mean radius = (6 + 5.625) / 2 = 5.8125 in. The outer fibre would
    # give 2,293.028 psi under the same 10 kN m bending moment.
    cfg = config("API RP 16Q-2017", 0)
    cfg["Design"][0]["BendingMoment"] = 10
    CommonSizing(cfg).evaluate_pipe_system_properties()
    inertia = math.pi * (12**4 - 11.25**4) / 64
    expected = 88507.46 * 5.8125 / inertia
    assert module.VonMises_Pipe(cfg, PIPE, 0).get_stress() == pytest.approx(expected, abs=1e-6)


@pytest.mark.parametrize("module", [common, custom])
@pytest.mark.parametrize("moment, external, low, high", [
    (0, 0, 74.028843, 3205.654402),
    (10, 500, 1009.863934, 3439.733722),
    (-10, 500, 1009.863934, 3439.733722),
])
def test_fixed_force_interval(module, moment, external, low, high):
    # Hand roots at 52 ksi. With q = Pi - Po, radial and hoop relative to
    # -Po are -15q/31 and 15q. Axial is 3200000/(4.4482216152605 A)
    # +/- M (12 - .375)/(2 I). Check the governing fibre at both ends.
    cfg = config("API RP 16Q-2017", np.int32(2000))
    cfg[PIPE]["Geometry"]["Corrosion_Allowance"] = 0
    cfg["Design"][0].update(AxialForce=np.int32(3200), EffectiveTension=None,
                            BendingMoment=moment, ExternalPressure={PIPE: external})
    CommonSizing(cfg).evaluate_pipe_system_properties()
    vm = module.VonMises_Pipe(cfg, PIPE, 0)
    for pressure, passes in [(external, False), (low + .01, True), (2000, True),
                             (high - .01, True), (high + .01, False)]:
        vm.P_i = pressure
        assert (vm.get_stress() <= 52000) == passes
        assert vm.get_burst_pressure() == pytest.approx(high, abs=1e-6)
        assert (vm.P_i, vm.D_i, vm.t) == (pressure, 11.25, .375)


@pytest.mark.parametrize("force", [4000, -3200])
def test_no_feasible_internal_overpressure(force):
    # At 4000 kN the minimum exceeds 52 ksi. At -3200 both roots are negative.
    cfg = config("API RP 16Q-2017", 2000)
    cfg["Design"][0].update(AxialForce=force, EffectiveTension=None)
    CommonSizing(cfg).evaluate_pipe_system_properties()
    vm = common.VonMises_Pipe(cfg, PIPE, 0)
    with pytest.raises(ValueError, match="no feasible"):
        vm.get_burst_pressure()
    assert (vm.P_i, vm.D_i, vm.t) == (2000, 11.25, .375)


INVALID_SCALARS = (None, True, np.bool_(True), np.ma.masked, np.ma.array(.25, mask=True),
                   math.nan, math.inf, np.timedelta64(1, "s"), np.datetime64("2020-01-01"),
                   .25 + 0j, ".25", "bad")


@pytest.mark.parametrize("module", [common, custom])
@pytest.mark.parametrize("code, mode", [("API RP 16Q-2017", LOAD), ("30 CFR Part 250", LOAD),
                                        ("API TR 5C3-2018", "external_pressure"),
                                        ("API RP 1111-2009", "collapse_propagation")])
def test_required_assessed_wall(module, code, mode):
    cfg = config(code)
    cfg["DesignFactors"][code][LOAD] = {"Fd": .72, "Fp": .8}
    CommonSizing(cfg).evaluate_pipe_system_properties()
    check = getattr(module.PipeCapacity(cfg), mode + "_specification_code_based_evaluation")
    for bad in (*INVALID_SCALARS, -.1, 6):
        with pytest.raises((TypeError, ValueError), match="thickness"):
            check(0, PIPE, code, bad)
    assert "Result" not in cfg


@pytest.mark.parametrize("field", ["BendingMoment", "AxialForce", "EffectiveTension",
                                   "allowable_stress_to_yield_ratio"])
def test_16q_numeric_loads(field):
    cfg = config("API RP 16Q-2017")
    CommonSizing(cfg).evaluate_pipe_system_properties()
    case = cfg["Design"][0]
    if field == "AxialForce":
        case["EffectiveTension"] = None
    for bad in INVALID_SCALARS:
        case[field] = bad
        with pytest.raises((TypeError, ValueError), match=field):
            common.VonMises_Pipe(cfg, PIPE, 0).get_burst_pressure()


@pytest.mark.parametrize("rerun", [False, True])
def test_supplied_factor_must_be_numeric(rerun):
    for bad in (*INVALID_SCALARS, 1 + 0j, 0, -.1, 1.1):
        cfg = config(GAS, 2800)
        cfg[PIPE]["Geometry"]["Corrosion_Allowance"] = 0
        factors = cfg["Design"][0]["Material"]["temperature_derating"][PIPE]
        if rerun:
            factors[GAS] = .8
            PipeComponents().evaluate_pipe_capacity(cfg)
            result = cfg["Result"][PIPE][LOAD][GAS]
            assert result["Design_WT_Max_Pressure"][NOMINAL] == pytest.approx(2340)
            assert result["minimum_thickness"][NOMINAL] == pytest.approx(33600 / 77680)
        factors[GAS] = bad
        with pytest.raises((TypeError, ValueError), match="temperature_derating"):
            PipeComponents().evaluate_pipe_capacity(cfg)
        if not rerun:
            assert "Result" not in cfg


def test_missing_temperature_column_after_omission():
    cfg = swept({PIPE: np.int32(400)})
    case = cfg["Design"][0]
    PipeComponents().evaluate_pipe_capacity(cfg)
    assert case["Material"]["temperature_derating_supplied"][PIPE][GAS] is None
    case["Temperature"] = {"Operating": {}, "Maximum": {}}
    with pytest.raises(ValueError, match="Temperature"):
        PipeComponents().evaluate_pipe_capacity(cfg)
    case["Temperature"] = np.int32(100)
    PipeComponents().evaluate_pipe_capacity(cfg)
    assert case["Material"]["temperature_derating"][PIPE][GAS] == 1
    case["Material"]["temperature_derating"][PIPE][GAS] = np.bool_(True)
    with pytest.raises(TypeError, match="temperature_derating"):
        PipeComponents().evaluate_pipe_capacity(cfg)


@pytest.mark.parametrize("module", [common, custom])
@pytest.mark.parametrize("mode", [LOAD, "external_pressure", "collapse_propagation"])
def test_direct_evaluator_selectors(module, mode):
    cfg = config()
    check = getattr(module.PipeCapacity(cfg), mode + "_specification_code_based_evaluation")
    with pytest.raises(ValueError, match="specification_code"):
        check(0, PIPE, "unknown", .25)
    for bad in INVALID_SCALARS:
        with pytest.raises((TypeError, ValueError), match="load_condition_index"):
            check(bad, PIPE, GAS, .25)
        with pytest.raises(ValueError, match="pipe_flag"):
            check(0, bad, GAS, .25)
        with pytest.raises(ValueError, match="specification_code"):
            check(0, PIPE, bad, .25)
