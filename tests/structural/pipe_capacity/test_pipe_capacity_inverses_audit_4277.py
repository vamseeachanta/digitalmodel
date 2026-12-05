"""Regression cases for pipe capacity audit items 26 and 27."""

import math

import pytest

from digitalmodel.asset_integrity.custom.PipeCapacity import PipeCapacity as AssetCapacity
from digitalmodel.structural.pipe_capacity.common.PipeCapacity import PipeCapacity as CommonCapacity
from digitalmodel.structural.pipe_capacity.custom.PipeCapacity import (
    DNVWallThickness,
    PipeCapacity as CustomCapacity,
)
from .test_pipe_capacity_common import make_api_std_2rd_cfg
from .test_pipe_capacity_custom import _make_dnv_cfg


PIPE = "Outer_Pipe"
API = "API STD 2RD-2013"
DNV = "DNV-OS-F101-2013"


@pytest.fixture(params=[CommonCapacity, CustomCapacity, AssetCapacity],
                ids=["common", "custom", "asset-integrity"])
def collapse(request):
    cfg = make_api_std_2rd_cfg(load_condition="external_pressure", nominal_od=12.0,
                               design_wt=0.7, fd=0.7)
    cfg["Material"]["Carbon Steel"]["E"] = 30e6
    return request.param(cfg)


def test_api_collapse_round_trip(collapse):
    wall = 0.5
    # Issue 4277 item 26: D=12 in, t=0.500 in, SMYS=65000 psi,
    # E=30000000 psi, nu=0.3, Fd=0.7. Independently evaluated with
    # 60-digit decimal arithmetic: Py=2*S*t/D, Pel=2*E*(t/D)^3/(1-nu^2),
    # Pe=Fd*Py*Pel/sqrt(Py^2+Pel^2), rounded once to binary64.
    demand = 2505.7302098210494
    collapse.cfg["Design"][0]["ExternalPressure"][PIPE] = demand
    required, allowable = collapse.external_pressure_specification_code_based_evaluation(
        0, PIPE, API, wall
    )
    assert allowable == pytest.approx(demand, rel=1e-15)
    assert required == pytest.approx(wall, abs=1e-9)
    recovered = collapse.evaluate_collapse_pressure_API_STD_2RD(PIPE, API, 0, required)
    assert demand <= recovered <= demand * (1 + 1e-10)


@pytest.mark.parametrize("above_bound", [False, True], ids=["at", "above"])
def test_api_collapse_upper_bound(collapse, above_bound):
    design_pressure = collapse.cfg["Design"][0]["ExternalPressure"]
    max_wall = 6.0
    # Issue 4277 item 26: D=12 in, t=6.000 in, SMYS=65000 psi,
    # E=30000000 psi, nu=0.3, Fd=0.7. Independently, Py=65000 psi,
    # Pel=7500000/0.91 psi; Fd*Py*Pel/sqrt(Py^2+Pel^2) is evaluated
    # with 60-digit decimal arithmetic and rounded once to binary64.
    capacity = 45498.58502712985
    assert collapse.evaluate_collapse_pressure_API_STD_2RD(
        PIPE, API, 0, max_wall
    ) == capacity
    if above_bound:
        design_pressure[PIPE] = math.nextafter(capacity, math.inf)
        with pytest.raises(ValueError):
            collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0)
    else:
        design_pressure[PIPE] = capacity
        assert collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0) == max_wall


def test_api_collapse_zero_demand(collapse):
    collapse.cfg["Design"][0]["ExternalPressure"][PIPE] = 0.0
    required = collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0)
    assert required == 0.0
    assert collapse.external_pressure_specification_code_based_evaluation(
        0, PIPE, API, required
    ) == (0.0, 0.0)


def test_api_collapse_fluid_column_demand(collapse):
    collapse.cfg["Design"][0]["ExternalPressure"][PIPE] = {
        "fluid_density": 0.037, "fluid_column": 300.0
    }
    required = collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0)
    recovered = collapse.evaluate_collapse_pressure_API_STD_2RD(PIPE, API, 0, required)
    assert recovered == pytest.approx(0.037 * 300.0 * 12, rel=1e-10)


@pytest.mark.parametrize("demand", [-1.0, math.nan, math.inf])
def test_api_collapse_invalid_demand(collapse, demand):
    collapse.cfg["Design"][0]["ExternalPressure"][PIPE] = demand
    with pytest.raises(ValueError):
        collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0)


@pytest.mark.parametrize("demand", [1000.0, 0.0])
@pytest.mark.parametrize(("field", "value"), [
    ("SMYS", 0.0), ("SMYS", -1.0), ("SMUS", 0.0), ("SMUS", math.nan),
])
def test_dnv_burst_rejects_invalid_resistance(demand, field, value):
    cfg = _make_dnv_cfg(p_internal=demand, p_external=0.0)
    cfg[PIPE]["Material"][field] = value
    with pytest.raises(ValueError):
        DNVWallThickness(cfg, PIPE, 0, DNV).get_burst_minimum_thickness()


@pytest.mark.parametrize("demand", [1000.0, 0.0])
@pytest.mark.parametrize(("strength", "factor"), [
    (0.0, 1.0), (-1.0, 1.0), (65000.0, 0.0), (65000.0, -1.0), (65000.0, math.inf),
])
def test_dnv_propagation_rejects_invalid_resistance(demand, strength, factor):
    cfg = _make_dnv_cfg(p_external=demand, smys=strength, design_factors_overrides={
        DNV: {"collapse_propagation": {"alpha_fab": factor}}
    })
    with pytest.raises(ValueError):
        DNVWallThickness(cfg, PIPE, 0, DNV).get_propagation_minimum_thickness()


def test_dnv_valid_resistance_zero_demand():
    cfg = _make_dnv_cfg(p_internal=0.0, p_external=0.0)
    dnv = DNVWallThickness(cfg, PIPE, 0, DNV)
    assert dnv.get_burst_minimum_thickness() == 0.0
    assert dnv.get_propagation_minimum_thickness() == 0.0


@pytest.mark.parametrize("field", ["fluid_density", "fluid_column"])
@pytest.mark.parametrize("value", [False, True, None, "invalid", [], math.nan, math.inf])
def test_api_collapse_rejects_malformed_column(collapse, field, value):
    pressure = {"fluid_density": 0.037, "fluid_column": 300.0}
    pressure[field] = value
    collapse.cfg["Design"][0]["ExternalPressure"][PIPE] = pressure
    with pytest.raises(ValueError):
        collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0)


@pytest.mark.parametrize("field", ["fluid_density", "fluid_column"])
def test_api_collapse_accepts_numeric_column_zero(collapse, field):
    pressure = {"fluid_density": 0.037, "fluid_column": 300.0}
    pressure[field] = 0.0
    collapse.cfg["Design"][0]["ExternalPressure"][PIPE] = pressure
    required = collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0)
    assert required == 0.0
    assert collapse.evaluate_collapse_pressure_API_STD_2RD(PIPE, API, 0, required) == 0.0


@pytest.mark.parametrize("diameter", [True, False, None, "12", "invalid", [],
                                      math.nan, math.inf, 0.0, -12.0])
def test_api_collapse_rejects_invalid_diameter(collapse, diameter):
    collapse.cfg[PIPE]["Geometry"]["Nominal_OD"] = diameter
    with pytest.raises(ValueError):
        collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0)


@pytest.mark.parametrize("demand", [0.0, 2505.7302098210494])
@pytest.mark.parametrize("field", ["SMYS", "E", "Poissionsratio", "Fd"])
@pytest.mark.parametrize("value", [True, None, "invalid", math.nan, math.inf])
def test_api_collapse_rejects_malformed_resistance(collapse, demand, field, value):
    collapse.cfg["Design"][0]["ExternalPressure"][PIPE] = demand
    if field == "SMYS":
        collapse.cfg[PIPE]["Material"][field] = value
    elif field == "Fd":
        collapse.cfg["DesignFactors"][API]["external_pressure"][field] = value
    else:
        collapse.cfg["Material"]["Carbon Steel"][field] = value
    with pytest.raises(ValueError):
        collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0)


@pytest.mark.parametrize("demand", [0.0, 2505.7302098210494])
@pytest.mark.parametrize(("strength", "modulus", "poisson", "factor"), [
    (-65000.0, -30e6, 0.3, 0.7), (0.0, 30e6, 0.3, 0.7),
    (65000.0, 0.0, 0.3, 0.7), (65000.0, 30e6, -1.0, 0.7),
    (65000.0, 30e6, 0.5, 0.7), (65000.0, 30e6, 1.5, 0.7),
    (65000.0, 30e6, 0.3, 0.0), (-65000.0, 30e6, 0.3, -0.7),
])
def test_api_collapse_rejects_nonphysical_resistance(
    collapse, demand, strength, modulus, poisson, factor
):
    collapse.cfg["Design"][0]["ExternalPressure"][PIPE] = demand
    collapse.cfg[PIPE]["Material"]["SMYS"] = strength
    collapse.cfg["Material"]["Carbon Steel"].update(E=modulus, Poissionsratio=poisson)
    collapse.cfg["DesignFactors"][API]["external_pressure"]["Fd"] = factor
    with pytest.raises(ValueError):
        collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0)


@pytest.mark.parametrize("poisson", [-0.5, 0.0, 0.49])
def test_api_collapse_supported_poisson_range(collapse, poisson):
    collapse.cfg["Material"]["Carbon Steel"]["Poissionsratio"] = poisson
    collapse.cfg["Design"][0]["ExternalPressure"][PIPE] = 1000.0
    required = collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0)
    recovered = collapse.evaluate_collapse_pressure_API_STD_2RD(PIPE, API, 0, required)
    assert 1000.0 <= recovered <= 1000.0 * (1 + 1e-10)


@pytest.mark.parametrize("demand", [0.0, 500.0])
@pytest.mark.parametrize("factor", [1.5, math.nextafter(1.0, math.inf), True])
def test_dnv_propagation_rejects_amplifying_fabrication_factor(demand, factor):
    cfg = _make_dnv_cfg(p_external=demand, design_factors_overrides={
        DNV: {"collapse_propagation": {"alpha_fab": factor}}
    })
    with pytest.raises(ValueError):
        DNVWallThickness(cfg, PIPE, 0, DNV).get_propagation_minimum_thickness()


@pytest.mark.parametrize("factor", [0.93, 1.0])
def test_dnv_propagation_normalized_fabrication_factor_round_trip(factor):
    cfg = _make_dnv_cfg(p_external=500.0, design_factors_overrides={
        DNV: {"collapse_propagation": {"alpha_fab": factor}}
    })
    dnv = DNVWallThickness(cfg, PIPE, 0, DNV)
    required = dnv.get_propagation_minimum_thickness()
    assert dnv.get_propagation_pressure(required) == pytest.approx(500.0)
