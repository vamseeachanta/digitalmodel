"""Issue #7106, power report revision S: SPOFs counted per path (F25) and the
effective-capacity hand case of datacenter/topology."""

import pytest

from digitalmodel.power.datacenter.models import PowerComponent
from digitalmodel.power.datacenter.topology import DataCenterPowerPath
from digitalmodel.power.datacenter.validator import TopologyValidator


def comp(name, kva=100.0, eff=1.0):
    return PowerComponent(component_type="x", rated_kva=kva, efficiency=eff, name=name)


def test_effective_capacity_hand_case():
    # [H] ratings 400, 200, 100 kVA; efficiencies 0.5, 0.75, 0.8.
    # Product 0.5 x 0.75 x 0.8 = 0.3; minimum rating 100 kVA; 100 x 0.3 = 30 kVA.
    path = DataCenterPowerPath("A", [comp("a", 400, 0.5), comp("b", 200, 0.75), comp("c", 100, 0.8)])
    assert path.cascaded_efficiency == pytest.approx(0.3, rel=1e-12)
    assert path.bottleneck_kva == 100.0
    assert path.effective_capacity_kva == pytest.approx(30.0, rel=1e-12)


def test_component_repeated_in_one_path_is_not_a_shared_spof():
    # F25: path A lists the same breaker twice; path B is independent.
    breaker = comp("breaker")
    validator = TopologyValidator([
        DataCenterPowerPath("A", [breaker, breaker]),
        DataCenterPowerPath("B", [comp("other")]),
    ])
    assert validator.find_spofs() == []


def test_component_in_every_path_is_a_spof_once():
    shared = comp("switchgear")
    validator = TopologyValidator([
        DataCenterPowerPath("A", [shared, comp("ups_a")]),
        DataCenterPowerPath("B", [shared, shared, comp("ups_b")]),
    ])
    assert validator.find_spofs() == [shared]


def test_component_in_two_of_three_paths_is_not_a_spof():
    shared = comp("feeder")
    validator = TopologyValidator([
        DataCenterPowerPath("A", [shared]),
        DataCenterPowerPath("B", [shared]),
        DataCenterPowerPath("C", [comp("c")]),
    ])
    assert validator.find_spofs() == []
