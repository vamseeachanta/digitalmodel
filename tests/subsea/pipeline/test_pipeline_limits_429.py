"""Synthetic pipeline checks in inches, lbf and psi unless noted."""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.specialized.api_analysis.apistd2rd import APISTD2RDAnalyzer
from digitalmodel.subsea.pipeline.lateral_buckling import LateralBuckling
from digitalmodel.subsea.pipeline.pipe_sizing import PipeSizing


def analyzer(external, corrosion=0):
    model = APISTD2RDAnalyzer()
    model.config = model.config_manager.config = {
        "geometry": dict(NominalOD=12, NominalID=11, DesignWT=0.5),
        "material": dict(SMYS=60000, SMUS=75000, E=30e6, Poissionsratio=0.3, alphafab=1),
        "designFactors": {"internalPressure": {"design": 0.8}},
        "nominalWTAPISTD2RDMethod1": {
            "data": [dict(ExternalPressure=external, CorrosionAllowance=corrosion)]
        },
    }
    return model


def test_corroded_collapse():
    # Orcina API STD 2RD code check, minimum wall. At t/D = 0.400/12
    # yield and elastic pressures are 4000 and 2442.002442 psi.
    model = analyzer(1000, 0.1)
    pc = 1 / math.hypot(1 / 4000, 1 / 2442.002442)
    assert model.run_collapse_analysis()["combined_collapse"] == pytest.approx(pc)
    model.run_nominal_wt_method1_analysis()
    case = model.results["method1_cases"][0]
    assert case["collapse_data"]["combined_collapse"] == pytest.approx(pc)
    assert case["method1_results"]["pressure_corrected_factor"] == pytest.approx(
        math.sqrt(0.8**2 - (1000 / pc)**2)
    )
    with pytest.raises(ValueError, match="pressure"):
        model.calculate_load_utilization([{"ExternalPressure": 2000}])


@pytest.mark.parametrize("run", ["run_nominal_wt_method1_analysis", "run_collapse_analysis"])
def test_design_wall_must_match_diameters(run):
    # Orcina API STD 2RD code check: nominal wall is (12 - 11) / 2 = 0.500 in.
    # DesignWT 0.75 would give a 0.650 in remaining wall instead of 0.400 in.
    model = analyzer(3500, 0.1)
    model.config["geometry"]["DesignWT"] = 0.75
    with pytest.raises(ValueError, match="DesignWT"):
        getattr(model, run)()
    assert "method1_cases" not in model.results


@pytest.mark.parametrize("key", ["NominalOD", "NominalID", "DesignWT"])
@pytest.mark.parametrize("bad", [
    True, np.bool_(True), math.nan, math.inf, -0.5, 0, 1 + 0j, "0.5",
    np.timedelta64(1, "D"), datetime.timedelta(1), datetime.datetime(2026, 1, 1),
    np.ma.masked, None,
])
def test_collapse_geometry_domain(key, bad):
    model = analyzer(1000)
    model.config["geometry"][key] = bad
    with pytest.raises((TypeError, ValueError, KeyError)):
        model.run_collapse_analysis()


@pytest.mark.parametrize("key", ["NominalOD", "NominalID", "DesignWT"])
def test_collapse_geometry_missing(key):
    model = analyzer(1000)
    del model.config["geometry"][key]
    with pytest.raises(KeyError, match=key[-2:] if key != "DesignWT" else "'t'"):
        model.run_collapse_analysis()


def test_collapse_geometry_accepts_numpy_numbers():
    model = analyzer(1000)
    model.config["geometry"].update(
        NominalOD=np.int32(12), NominalID=np.int64(11), DesignWT=np.float32(0.5)
    )
    assert model.run_collapse_analysis()["combined_collapse"] == pytest.approx(3451.17, abs=0.01)


def test_geometry_corrosion_applies_unless_case_overrides_it():
    model = analyzer(2000)
    model.config["geometry"]["CorrosionAllowance"] = 0.1
    case = model.config["nominalWTAPISTD2RDMethod1"]["data"][0]
    # Explicit zero selects the intact wall. Omitting the override uses 0.400 in.
    assert model.run_collapse_analysis()["combined_collapse"] == pytest.approx(3451.17, abs=0.01)
    del case["CorrosionAllowance"]
    assert model.run_collapse_analysis()["combined_collapse"] == pytest.approx(2084.28, abs=0.01)
    with pytest.raises(ValueError, match="pressure"):
        model.run_nominal_wt_method1_analysis()


def test_corroded_pressure_alone_exceeds_limit():
    # 2000 / (0.8 x 2084.2823) = 1.19945 before any mechanical load.
    with pytest.raises(ValueError, match="pressure"):
        analyzer(2000, 0.1).run_nominal_wt_method1_analysis()


def test_pressure_limit_has_only_the_origin():
    # At the intact pressure limit the residual factor sqrt(f² - (p/pc)²) is zero.
    pressure = 0.8 * 3451.170295375747
    model = analyzer(pressure)
    (curve,) = model.run_nominal_wt_method1_analysis()
    assert not curve.empty and (curve == 0).all().all()


def test_pressure_limit_leaves_no_mechanical_reserve():
    pressure = 0.8 * 3451.170295375747
    model = analyzer(0)
    model.run_nominal_wt_method1_analysis()
    loads = model.calculate_load_utilization([
        {"ExternalPressure": pressure, **load}
        for load in ({}, {"Tension": -1}, {"BendingMoment": 1})
    ])
    for key in ("utilization_method1", "utilization_method2"):
        assert loads[0][key] == 1
        assert loads[1][key] == loads[2][key] == math.inf


@pytest.mark.parametrize("axis", ["axial", "lateral"])
def test_negative_breakout(axis):
    # Chee et al. (2018), equation 3 and section 4: axial and lateral friction
    # resistance is the equivalent coefficient times the submerged weight.
    soil = dict(submerged_load_basis="weight_per_length", axial_breakout_friction_coeff=0.4,
                lateral_breakout_friction_coeff=0.6)
    pipe = dict(soil=soil, pipe_properties=[],
                system_properties={"mass": {"water": {"with_internal_fluid": 5}}})
    friction = LateralBuckling().get_friction_force
    assert friction({"pipeline": pipe}) == {"axial": 2, "lateral": 3}
    soil[f"{axis}_breakout_friction_coeff"] = -0.4
    with pytest.raises(ValueError, match=axis):
        friction({"pipeline": pipe})


def test_overlapping_steel():
    def pipe(od, bore):
        return dict(Geometry=dict(Nominal_OD=od, Nominal_ID=bore, Design_WT=None),
                    Material=dict(Material="steel", Material_Grade="grade"))

    steel = dict(E=30e6, Rho=0.28, Poissionsratio=0.3,
                 Grades={"grade": dict(SMYS=60000, SMUS=75000)})
    sizing = PipeSizing(dict(Outer_Pipe=pipe(12, 11), Inner_Pipe=pipe(11.5, 10),
                             Material={"steel": steel}))
    with pytest.raises(ValueError, match="Inner_Pipe"):
        sizing.get_pipe_system_properties()


@pytest.mark.parametrize("thickness", [-0.25, math.nan, math.inf])
@pytest.mark.parametrize("layer", ["insulation", "buoyancy"])
def test_invalid_layer_thickness(layer, thickness):
    cfg = dict(geometry=dict(NominalOD=12, ExternalCoating=dict(Thickness=thickness)),
               InsulationSection=dict(OD=13),
               LazyWaveCatenaryDefinition=dict(UniformBuoyancy=dict(Thickness=thickness)))
    sizing = PipeSizing(cfg)
    with pytest.raises(ValueError, match="Thickness"):
        getattr(sizing, layer + "SectionProperties")(cfg)
