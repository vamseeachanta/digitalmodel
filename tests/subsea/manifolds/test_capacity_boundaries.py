"""Synthetic capacity, pressure and dose checks."""

import math

import numpy as np
import pytest

from digitalmodel.subsea.manifolds.chemical_injection import (
    ChemicalFluid, InjectionDemand, UmbilicalTube, distribute_chemical,
)
from digitalmodel.subsea.manifolds.design_checks import HeaderScreen, LoadCaseScreen, load_case_screen
from digitalmodel.subsea.manifolds.flow_aggregator import aggregate_flow
from digitalmodel.subsea.manifolds.manifold_catalog import ManifoldCatalog
from digitalmodel.subsea.manifolds.pressure_balance import manifold_balance, well_balance

FLUID = ChemicalFluid(1000, 0.001)
TUBE = UmbilicalTube(0.01, 1000)
DEMAND = InjectionDemand(0.01, 0.001, 25e6, 0)


def test_gas_volume_basis():
    with pytest.raises(ValueError, match="basis"):
        aggregate_flow([dict(q_oil=1000, q_gas=100)], 2000)
    # NIST Handbook 44 Appendix C. One barrel = 42 US gallons = 42 × 231 in³.
    result = aggregate_flow([dict(q_oil=1000, q_gas=100000 * 1728 / (42 * 231))], 2000,
                            common_basis=True)
    assert result.q_total == pytest.approx(18810.76, abs=0.01)
    assert not result.within_capacity


def test_hydrostatic_span():
    with pytest.raises(ValueError, match="length"):
        distribute_chemical(1e-5, (DEMAND,), TUBE, FLUID, 10e6, 2000)


def test_transition_pressure():
    demand = InjectionDemand(0.01, 0.0025, 9.6e6, 0)
    result = distribute_chemical(2.5132741228718343e-5, (demand,), UmbilicalTube(0.008, 1000),
                                 FLUID, 10e6, 0)
    assert result.delivery.reynolds == pytest.approx(4000)
    assert not result.hydraulically_feasible


def test_demand_iterator():
    result = distribute_chemical(1e-5, iter([DEMAND]), TUBE, FLUID, 10e6, 0)
    assert not result.hydraulically_feasible
    # Hagen-Poiseuille loss 128 mu L Q / (pi D^4) adds 40.744 kPa.
    assert result.wells[0].pressure_deficit_pa == pytest.approx(15.040744e6)


def test_impact_energy():
    result = load_case_screen(10000, 10000, np.int16(500), np.int16(10), 20000, 20000, 20000)
    assert result.impact_utilisation == 1.25 and not result.passed


def test_unsigned_pressure():
    result = well_balance("B", np.uint16(5), 100, np.uint16(10))
    assert (result.p_arrival, result.dp_choke, result.feasible) == (-5, -105, False)


@pytest.mark.parametrize("result", [HeaderScreen(0.6, math.nan), LoadCaseScreen(0.5, 0.5, math.nan)])
def test_unknown_utilisation(result):
    assert not result.passed


@pytest.mark.parametrize("call", [
    lambda: load_case_screen(10000, 10000, 1000, False, 20000, 20000, 5000),
    lambda: manifold_balance([dict(well_id="A", p_tree=250, dp_jumper=False)], 245),
    lambda: aggregate_flow([dict(q_water=False)], 1),
    lambda: InjectionDemand(0.01, False, 25e6, 0),
    lambda: ManifoldCatalog().select("gathering", 1, True),
])
def test_boolean_quantities(call):
    with pytest.raises(ValueError):
        call()
