"""Synthetic checks against section equilibrium and hand-calculated limits."""

import math

import numpy as np
import pytest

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
    for out, ratio in [(api, 1.34067), (dnv, 1.57908)]:
        assert out["M_p"] == pytest.approx(33151.03)
        assert out["utilization"] == pytest.approx(ratio, abs=1e-5)
        assert not out["pass"]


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
