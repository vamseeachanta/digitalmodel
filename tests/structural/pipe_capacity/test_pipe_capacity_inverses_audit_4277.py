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
    demand = collapse.evaluate_collapse_pressure_API_STD_2RD(PIPE, API, 0, wall)
    assert demand == pytest.approx(2505.73, abs=0.005)
    collapse.cfg["Design"][0]["ExternalPressure"][PIPE] = demand
    required, allowable = collapse.external_pressure_specification_code_based_evaluation(
        0, PIPE, API, wall
    )
    assert allowable == demand
    assert required == pytest.approx(wall, abs=1e-9)
    recovered = collapse.evaluate_collapse_pressure_API_STD_2RD(PIPE, API, 0, required)
    assert demand <= recovered <= demand * (1 + 1e-10)


@pytest.mark.parametrize("above_bound", [False, True], ids=["at", "above"])
def test_api_collapse_upper_bound(collapse, above_bound):
    design_pressure = collapse.cfg["Design"][0]["ExternalPressure"]
    max_wall = 6.0
    capacity = collapse.evaluate_collapse_pressure_API_STD_2RD(PIPE, API, 0, max_wall)
    if above_bound:
        design_pressure[PIPE] = math.nextafter(capacity, math.inf)
        with pytest.raises(ValueError):
            collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0)
    else:
        design_pressure[PIPE] = capacity
        assert collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0) == max_wall


def test_api_collapse_zero_demand(collapse):
    collapse.cfg["Design"][0]["ExternalPressure"][PIPE] = 0.0
    assert collapse.evaluate_collapse_minimum_thickness_API_STD_2RD(PIPE, API, 0) == 0.0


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
