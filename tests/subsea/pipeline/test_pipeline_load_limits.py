"""Synthetic checks against section equilibrium and hand-calculated limits."""

import math

import numpy as np
import pytest

from digitalmodel.specialized.api_analysis.apistd2rd import APISTD2RDAnalyzer
from digitalmodel.subsea.pipeline import asme_b31_pipeline_stress as b31
from digitalmodel.subsea.pipeline import pipeline_pressure as pressure
from digitalmodel.subsea.pipeline import pipeline_pressure_workflow as workflow
from digitalmodel.subsea.pipeline import simplified_checks as simple
from digitalmodel.subsea.pipeline.api_rp_1111_installation import slay_allowable_bending_strain
from digitalmodel.subsea.pipeline.calculations.pipe_properties import calculate_section_properties
from digitalmodel.subsea.pipeline.calculations.stress_calculations import (
    APISTD2RDCalculations as RD, calculate_utilization,
)
from digitalmodel.subsea.pipeline.pipe_sizing import PipeSizing
from digitalmodel.subsea.pipeline.pipeline_pressure_dnv import dnv_combined_loading_check
from digitalmodel.subsea.pipeline.pressure_loss import Pressureloss
from digitalmodel.subsea.pipeline.reliability import normal_limit_state

D, T = 0.3239, 0.0159
X65 = pressure.PipeMaterial("X65", 448, 531)
INVALID = [True, np.bool_(False), np.ma.masked, math.nan, math.inf, None,
           np.timedelta64(1, "D"), np.datetime64("2026-01-01"), 1j, "bad"]


def test_b31_scalar_stresses():
    assert b31.von_mises_combined_stress(np.int16(300), np.int16(0)) == 300
    assert b31.pipe_section_modulus(np.int32(500), np.int32(20)) == pytest.approx(3480382.01)


@pytest.mark.parametrize("bad", ["false", math.nan])
def test_tresca_mode(bad):
    assert b31.tresca_combined_stress(100, 100, in_plane_only=False) == 100
    with pytest.raises((TypeError, ValueError)):
        b31.tresca_combined_stress(100, 100, in_plane_only=bad)


def test_b31_offshore_transition():
    for diameter in (0.57, 570):
        assert b31.offshore_hoop_stress(10, 0, diameter, diameter / 30) == pytest.approx(150)
        wall = b31.wall_for_allowable_hoop_stress(10, 0, diameter, 145)
        assert b31.offshore_hoop_stress(10, 0, diameter, wall) <= 145 + 1e-10


def test_slay_factor():
    args = (0.5, 0.0125, 450, 0, 0, "seamless")
    assert slay_allowable_bending_strain(*args, 2)["allowable_strain"] == 0.00625
    with pytest.raises((TypeError, ValueError)):
        slay_allowable_bending_strain(*args, True)


def pipe(od, bore, wall=None):
    return {"Geometry": dict(Nominal_OD=od, Nominal_ID=bore, Design_WT=wall),
            "Material": dict(Material="steel", Material_Grade="grade")}


def sizing(outer, inner=None):
    steel = dict(E=30e6, Rho=0.28, Poissionsratio=0.3, Grades={"grade": dict(SMYS=60000, SMUS=75000)})
    return PipeSizing(dict(Outer_Pipe=outer, Inner_Pipe=inner, Material={"steel": steel}))


@pytest.mark.parametrize("dims", [(12, 11, 0.25), (12, None, -0.5), (12, None, True),
                                  (12, math.nan, None), (12, 12, None)])
def test_sizing_dimensions(dims):
    with pytest.raises((TypeError, ValueError)):
        sizing(pipe(*dims)).get_pipe_system_properties()


def test_concentric_ea():
    result = sizing(pipe(12, 11), pipe(8, 7)).get_pipe_system_properties()
    assert result["section_properties"]["pipe"]["EA"] == pytest.approx(30e6 * math.pi * 38 / 4)


def test_concentric_clearance():
    # Infer the bore from the wall, and the inner OD from its bore and wall:
    # bore 12 - 2(0.5) = 11 in, inner OD 10 + 2(0.75) = 11.5 in overlaps.
    with pytest.raises(ValueError, match="Inner_Pipe"):
        sizing(pipe(12, None, 0.5), pipe(None, 10, 0.75)).get_pipe_system_properties()
    with pytest.raises(ValueError, match="Inner_Pipe"):
        sizing(pipe(12, 11), pipe(math.nextafter(11, 12), 10)).get_pipe_system_properties()
    # Contact (zero clearance) is a real fit, as on main: EA sums both annuli,
    # 30e6 * pi/4 * ((144 - 121) + (121 - 100)) = 30e6 * pi * 44 / 4.
    result = sizing(pipe(12, 11), pipe(11, 10)).get_pipe_system_properties()
    assert result["section_properties"]["pipe"]["EA"] == pytest.approx(30e6 * math.pi * 44 / 4)


@pytest.mark.parametrize("coating", [True, False])
def test_layer_dimensions(coating):
    solver = PipeSizing({})
    for bad in [-0.25, *INVALID]:
        cfg = dict(geometry=dict(NominalOD=12, ExternalCoating=dict(Thickness=bad)),
                   InsulationSection=dict(OD=13),
                   LazyWaveCatenaryDefinition=dict(UniformBuoyancy=dict(Thickness=bad)))
        with pytest.raises((TypeError, ValueError)):
            if coating:
                solver.insulationSectionProperties(cfg)
            else:
                solver.buoyancySectionProperties(cfg)
    cfg = dict(geometry=dict(NominalOD=np.int32(500), ExternalCoating=dict(Thickness=np.int32(0))),
               LazyWaveCatenaryDefinition=dict(UniformBuoyancy=dict(Thickness=np.int32(2))))
    solver.insulationSectionProperties(cfg)
    solver.buoyancySectionProperties(cfg)
    assert cfg["InsulationSection"]["A"] == 0
    assert cfg["BuoyancySection"]["I"] == pytest.approx(math.pi * (504**4 - 500**4) / 64)


def test_annular_layers():
    cfg = dict(geometry=dict(NominalOD=12, NominalID=11, ExternalCoating=dict(Thickness=0.5)),
               LazyWaveCatenaryDefinition=dict(UniformBuoyancy=dict(Thickness=2)))
    solver = PipeSizing(cfg)
    solver.insulationSectionProperties(cfg)
    solver.buoyancySectionProperties(cfg)
    assert cfg["InsulationSection"]["A"] == pytest.approx(25 * math.pi / 4)
    assert cfg["BuoyancySection"]["A"] == pytest.approx(120 * math.pi / 4)


@pytest.mark.parametrize("factor", [90, 0, True, math.inf, math.nan])
def test_internal_factor(factor):
    check = pressure.api_combined_loading_internal_check
    args = (50, 0, 0, 0, D, T, X65)
    assert check(*args)["utilization"] == pytest.approx(1.22139, abs=1e-5)
    with pytest.raises((TypeError, ValueError)):
        check(*args, phi=factor)


def test_arrestor_hydrostatic_load():
    out = pressure.api_propagating_buckle_check(np.float16(700), D, T, 448)
    assert out["p_water"] == pytest.approx(7.038675)
    assert out["utilization"] == pytest.approx(1.13382, abs=1e-5)
    assert out["arrestors_required"] and not out["pass"]


def test_external_collapse():
    out = pressure.api_combined_loading_external_check(0, 30, 0, D, np.float16(T), 448)
    assert out["p_c"] == pytest.approx(34.05524)
    assert out["utilization"] == pytest.approx(1.25846, abs=1e-5)
    assert not out["pass"]


def test_plastic_moment():
    mat = pressure.PipeMaterial("X65", np.float16(448), 531)
    args = (0.1143, 0.00635, mat)
    api = pressure.api_combined_loading_internal_check(0, 0, 0, 40000, *args)
    dnv = dnv_combined_loading_check(*args, 40000, 0, 0, 0)
    mp = 448e6 * (0.1143 - 0.00635)**2 * 0.00635
    assert api["M_p"] == pytest.approx(mp)
    assert api["utilization"] == pytest.approx(40000 / (0.9 * mp))
    # Main's D607 screen uses reduced yield and squares the factored moment ratio.
    assert dnv["M_p"] == pytest.approx(0.96 * mp)
    assert dnv["utilization"] == pytest.approx((1.15 * 1.14 * 40000 / (0.96 * mp))**2)
    assert not api["pass"] and not dnv["pass"]


def test_hydrostatic_sign():
    check = pressure.api_combined_loading_external_check
    assert check(0.004, 15, 0, D, T, 448)["utilization"] == pytest.approx(1.17189, abs=1e-5)
    with pytest.raises(ValueError):
        check(0.004, -15, 0, D, T, 448)


def test_containment_unsigned():
    out = pressure.dnv_pressure_containment_check(np.uint8(0), D, T, X65, p_e=np.uint8(15))
    assert out["utilization"] == 0 and out["pass"]


def test_uniaxial_stress():
    assert simple.von_mises_equivalent_stress(np.int32(100000000), 0, 0) == 100000000


def test_negative_normal_margin():
    assert normal_limit_state(np.uint32(90), 3, np.uint32(100), 4) == pytest.approx((-2, 0.977249868))


@pytest.mark.parametrize("check,loads", [(simple.burst_pressure_capacity, (535e6,)),
                                         (simple.local_buckling_combined_loading, (0, 0, 0)),
                                         (simple.buckle_arrest_capacity, ())])
def test_hollow_wall(check, loads):
    with pytest.raises(ValueError):
        check(D, 12.7, 450e6, *loads)


def test_workflow_moment_factor():
    args = (D, 0.0127, X65, 700000, 0, 5, 5)
    with pytest.warns(DeprecationWarning):
        assert workflow.api_combined_loading_check(*args)["utilization"] == pytest.approx(1.76345, abs=1e-5)
        with pytest.raises(ValueError):
            workflow.api_combined_loading_check(*args, 72)


def test_hipps_boolean():
    config = dict(outer_diameter_m=D, design_pressure_MPa=20, depth_m=500,
                  material="X65", hipps_setpoint_MPa=True)
    with pytest.raises((TypeError, ValueError), match="hipps_setpoint"):
        workflow.WallThicknessSizingWorkflow({"pipeline": config}).run()


@pytest.mark.parametrize("flow,d,area", [(0.4, 0.114, 0.0102), (0.05, 0.2, 0.0314)])
def test_laminar_head(flow, d, area):
    data = dict(inner_diameter=d, internal_area=area, depth_in_meters=3048, acceleration=9.81, e_by_D=0)
    out = Pressureloss().flow_parameters({"pipe_data": {"flow_rate": flow}}, data,
                                         dict(density=1797.4, viscosity=0.06))
    velocity = flow * 0.1589873 / 60 / area
    assert out["friction_loss"] == pytest.approx(32 * 0.06 * 3048 * velocity / (1797.4 * 9.81 * d**2))


def limits(factor=0.8, **kwargs):
    factors = {"internalPressure": {"design": factor}}
    return RD.calculate_method1_limits(12, 11, 0.5, 60000, 5285.94, factors, "design", **kwargs)


def analyzer(external, corrosion=0):
    model = APISTD2RDAnalyzer()
    model.config = model.config_manager.config = {
        "geometry": dict(NominalOD=np.int32(12), NominalID=11, DesignWT=0.5),
        "material": dict(SMYS=np.int32(60000), SMUS=75000, E=30e6, Poissionsratio=0.3, alphafab=1),
        "designFactors": {"internalPressure": {"design": 0.8}},
        "nominalWTAPISTD2RDMethod1": {"data": [
            dict(ExternalPressure=external, CorrosionAllowance=corrosion)]},
    }
    return model


def test_method1_rerun_replaces_cases():
    model = analyzer(0)
    model.config["designFactors"]["internalPressure"]["test"] = 0.90
    cases = model.config["nominalWTAPISTD2RDMethod1"]["data"]
    cases[0]["LimitState"] = "test"
    cases.append(dict(ExternalPressure=100))
    model.run_nominal_wt_method1_analysis()

    cases.pop()
    cases[0]["LimitState"] = "design"
    curve, = model.run_nominal_wt_method1_analysis()
    load, = model.calculate_load_utilization([{"Tension": np.int32(4100)}])
    # Zero differential pressure and moment. Nominal area times SMYS in kN.
    yield_kn = math.pi / 4 * (12**2 - 11**2) * 60000 * 4.4482216152605 / 1000
    for method in ("method1", "method2"):
        assert load[f"utilization_{method}"] == pytest.approx(4100 / (0.80 * yield_kn))
        assert load[f"utilization_{method}"] > 1
    current, = model.results["method1_cases"]
    assert current["interaction_curves"] is curve
    with pytest.raises(ValueError, match="not available"):
        model.calculate_load_utilization([{}], case_index=1)


def test_method1_keeps_factor_used_for_the_curve_until_rerun():
    model = analyzer(0)
    model.run_nominal_wt_method1_analysis()
    model.config["designFactors"]["internalPressure"]["design"] = 0.90
    load, = model.calculate_load_utilization([{"Tension": 4100}])
    assert load["design_factor"] == 0.80
    assert load["utilization_method1"] > 1


@pytest.mark.parametrize("failure", ["empty", "second_case"])
def test_failed_method1_rerun_invalidates_all_cases(failure):
    model = analyzer(0)
    model.run_nominal_wt_method1_analysis()
    cases = model.config["nominalWTAPISTD2RDMethod1"]["data"]
    if failure == "empty":
        cases.clear()
    else:
        cases.append(dict(InternalPressure=math.nan))
    with pytest.raises(ValueError):
        model.run_nominal_wt_method1_analysis()
    with pytest.raises(ValueError, match="not available"):
        model.calculate_load_utilization([{"Tension": 4100}])
    assert "method1_cases" not in model.results


def test_corroded_external_collapse():
    # Minimum wall 0.4 in. The yield and elastic limits combine in inverse squares.
    elastic = 2 * 30e6 / (1 - 0.3**2) / 30**3
    pc = 1 / math.hypot(1 / 4000, 1 / elastic)
    assert 2000 / (0.8 * pc) == pytest.approx(1.19945365)
    model = analyzer(1500, 0.1)
    model.run_nominal_wt_method1_analysis()
    assert model.results["method1_cases"][0]["collapse_data"]["combined_collapse"] == pytest.approx(pc)
    with pytest.raises(ValueError, match="pressure"):
        analyzer(2000, 0.1).run_nominal_wt_method1_analysis()
    with pytest.raises(ValueError, match="pressure"):
        model.calculate_load_utilization([dict(ExternalPressure=np.uint32(2000),
                                               InternalPressure=np.uint32(0))])


def test_exhausted_pressure_capacity():
    external = 0.8 * 3451.170295375747
    model = analyzer(external)
    curve, = model.run_nominal_wt_method1_analysis()
    assert (curve.to_numpy() == 0).all()
    cases = [dict(ExternalPressure=external, **load) for load in
             ({}, {"Tension": -1}, {"BendingMoment": 1})]
    results = model.calculate_load_utilization(cases)
    for method in ("method1", "method2"):
        assert [row[f"utilization_{method}"] for row in results] == [1, math.inf, math.inf]
    with pytest.raises(ValueError, match="pressure"):
        analyzer(math.nextafter(external, math.inf)).run_nominal_wt_method1_analysis()


def test_method1_scalar_domains():
    for bad in INVALID:
        for section, key in (("material", "SMYS"), ("material", "SMUS"), ("material", "E"),
                             ("material", "Poissionsratio"), ("material", "alphafab"),
                             ("geometry", "NominalOD"), ("geometry", "NominalID"),
                             ("geometry", "DesignWT")):
            model = analyzer(0)
            model.config[section][key] = bad
            with pytest.raises((TypeError, ValueError, KeyError)):
                model.run_nominal_wt_method1_analysis()
        for index in range(5):
            args = [100, 100, 120, 0.8, np.int32(3)]
            args[index] = bad
            with pytest.raises((TypeError, ValueError)):
                RD.generate_interaction_curves(*args)
        with pytest.raises((TypeError, ValueError)):
            analyzer(0, bad).run_nominal_wt_method1_analysis()


def test_external_overpressure_needs_collapse():
    with pytest.raises(ValueError, match="collapse"):
        limits(external_pressure=4000)
    with pytest.raises(ValueError, match="pressure"):
        limits(external_pressure=4000, collapse_pressure=3451.17)
    out = limits(external_pressure=1000, collapse_pressure=3451.17)
    assert out["pressure_corrected_factor"] == pytest.approx(math.sqrt(0.8**2 - (1000 / 3451.17)**2))


def test_method2_cosine():
    capacity = 0.8 * 400 / math.pi * math.cos(0.45 * math.pi)
    assert calculate_utilization(720, 32, 1000, 100, 0.8, "method2") == pytest.approx(32 / capacity)
    assert calculate_utilization(820, 0, 1000, 100, 0.8, "method2") > 1


def test_annulus_inertia():
    out = calculate_section_properties(np.int32(508), np.int32(468))
    assert out["I"] == pytest.approx(math.pi * (508**4 - 468**4) / 64)


def test_collapse_wall():
    assert RD.calculate_collapse_pressure(12, 11, 0.5, 60000, 30e6, 0.3)["combined_collapse"] == pytest.approx(3451.17, abs=0.01)
    with pytest.raises(ValueError):
        RD.calculate_collapse_pressure(12, 11, 1, 60000, 30e6, 0.3)


def test_corrosion_allowance():
    assert RD.calculate_burst_pressure(12, 11, 60000, 75000) == pytest.approx(5285.94, abs=0.01)
    with pytest.raises(ValueError):
        RD.calculate_burst_pressure(12, 11, 60000, 75000, -0.1)


def test_method1_negative_factor():
    with pytest.raises(ValueError):
        limits(-0.8)


def test_method1_factor_is_a_fraction():
    model = analyzer(0)
    factors = model.config["designFactors"]["internalPressure"]
    model.config["nominalWTAPISTD2RDMethod1"]["data"][0]["LimitState"] = "test"
    for bad in (90, math.nextafter(1, math.inf), 0, *INVALID):
        factors["test"] = bad
        with pytest.raises((TypeError, ValueError), match="design_factor"):
            model.run_nominal_wt_method1_analysis()
        assert "method1_cases" not in model.results

    factors.update(test=0.90, full=np.int32(1), percent=90)
    model.run_nominal_wt_method1_analysis()
    with pytest.raises(ValueError, match="design_factor"):
        model.calculate_load_utilization([{"Tension": 5000, "LoadCategory": "percent"}])
    # Nominal steel area times yield stress, converted from lbf to kN.
    yield_kn = math.pi / 4 * (12**2 - 11**2) * 60000 * 4.4482216152605 / 1000
    loads = [{"Tension": np.int32(5000)}, {"Tension": 5000, "LoadCategory": "full"}]
    for result, factor in zip(model.calculate_load_utilization(loads), (0.90, 1), strict=True):
        for method in ("method1", "method2"):
            assert result[f"utilization_{method}"] == pytest.approx(5000 / (yield_kn * factor))
            assert result[f"utilization_{method}"] > 1


def test_pressure_corrected_factor_cannot_exceed_unreduced_capacity():
    for bad in (90, math.nextafter(1, math.inf), -1, *INVALID):
        with pytest.raises((TypeError, ValueError), match="pressure_corrected_factor"):
            RD.generate_interaction_curves(100, 100, 120, bad)
        with pytest.raises((TypeError, ValueError), match="pressure_corrected_factor"):
            calculate_utilization(100, 0, 100, 100, bad)
    assert calculate_utilization(100, 0, 100, 100, np.int32(1)) == 1


def test_method1_capacity_inputs():
    # A collapse capacity may be omitted for internal pressure. Any supplied
    # capacity must be numeric, even if burst governs the case.
    for bad in INVALID:
        args = [12, 11, 0.5, 60000, 5285.94, {"internalPressure": {"design": 0.8}},
                "design", 0, 0, 3451.17]
        for index in reversed(range(len(args))):
            inputs = args.copy()
            inputs[index] = bad
            with pytest.raises((TypeError, ValueError)):
                RD.calculate_method1_limits(*inputs)


def test_case_corrosion_overrides_geometry_allowance():
    model = analyzer(2000)
    model.config["geometry"]["CorrosionAllowance"] = 0.1
    case = model.config["nominalWTAPISTD2RDMethod1"]["data"][0]
    case.pop("CorrosionAllowance")
    with pytest.raises(ValueError, match="pressure"):
        model.run_nominal_wt_method1_analysis()
    case["CorrosionAllowance"] = 0
    model.run_nominal_wt_method1_analysis()
    assert model.results["method1_cases"][0]["collapse_data"]["combined_collapse"] == pytest.approx(3451.17)


def test_applied_load_does_not_override_exhaustion():
    model = analyzer(0.8 * 3451.170295375747)
    model.run_nominal_wt_method1_analysis()
    result, = model.calculate_load_utilization([{"Tension": 1, "utilization_method1": 0}])
    assert result["utilization_method1"] == math.inf
    for key in ("Tension", "BendingMoment", "InternalPressure", "ExternalPressure"):
        for bad in INVALID:
            with pytest.raises((TypeError, ValueError)):
                model.calculate_load_utilization([{key: bad}])


def test_collapse_analysis_uses_remaining_wall():
    # t_min = 0.5 - 0.1 = 0.400 in: Py = 2(60,000)(0.4)/12 = 4,000 psi,
    # Pel = 2(30e6)(0.4/12)^3/0.91 = 2,442.00 psi, Pc = 1/hypot(1/Py, 1/Pel) = 2,084.28 psi.
    assert analyzer(0, np.int32(0)).run_collapse_analysis()["combined_collapse"] == pytest.approx(3451.17, abs=0.01)
    assert analyzer(0, 0.1).run_collapse_analysis()["combined_collapse"] == pytest.approx(2084.28, abs=0.01)
    # An allowance that consumes the wall, or any non-real allowance, is refused.
    for bad in [0.5, 0.6, -0.1, *INVALID]:
        with pytest.raises((TypeError, ValueError)):
            analyzer(0, bad).run_collapse_analysis()
