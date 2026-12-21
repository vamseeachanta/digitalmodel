"""Arithmetic checks, not physical validation; sources in the method note."""
import math

import pytest

from digitalmodel.hydrodynamics.wageningen import (
    WageningenBSeries, momentum_rudder_inflow, open_water_point,
)
from digitalmodel.hydrodynamics.propeller_rudder import actuator_disk_velocity


@pytest.mark.parametrize("j, kt, kq, thrust, torque, velocity", [
    (0, 0.4547393104, 0.06753840264, 1818.9572416, 270.15361056, 2.152193434702),
    (0.5, 0.271032648635, 0.043432623827, 1084.13059454, 173.730495308, 1.939256530027),
])
def test_hand_reduced_b4_70(j, kt, kq, thrust, torque, velocity):
    # P/D=1; collect the 39/47 source terms by J power. See note for sums.
    p = open_water_point(WageningenBSeries(4, 1, 0.7), j,
                         n_rev_s=2, diameter_m=1, density_kg_m3=1000,
                         wake_development=1)
    assert (p.KT, p.KQ) == pytest.approx((kt, kq), abs=1e-12)
    assert (p.thrust_N, p.torque_Nm) == pytest.approx((thrust, torque), abs=1e-8)
    assert p.power_W == pytest.approx(4*math.pi*torque, abs=1e-8)
    assert p.rudder_inflow_m_s == pytest.approx(velocity, abs=1e-11)
    assert "not established" in p.validation


def test_published_helma_table_a3_b4_55():
    # Helma (2020), doi:10.3390/jmse8030211, Table A3 exact solution.
    kt, kq = WageningenBSeries(4, 1.004, 0.55).coefficients(0.7007)
    assert kt == pytest.approx(0.1823, abs=5e-5)
    assert kq == pytest.approx(0.03124, abs=5e-6)
    assert 0.7007*kt/(2*math.pi*kq) == pytest.approx(0.6509, abs=5e-5)


@pytest.mark.parametrize("advance,thrust,disk,far", [
    (0, 2000*math.pi, 1, 2), (1, 1500*math.pi, 1.5, 2), (3, 0, 3, 3), (0, 0, 0, 0),
])
def test_momentum_hand_balance(advance, thrust, disk, far):
    # D=2: A=pi; T=rho*A*U_disk*(U_far-U_advance).
    for fraction, expected in [(0, disk), (1, far), (0.5, (disk+far)/2)]:
        assert momentum_rudder_inflow(advance, thrust, 1000, 2, wake_development=fraction) == pytest.approx(expected)


def test_existing_finite_distance_model_agrees_for_positive_advance():
    # Existing model's development x/hypot(x,R), x=R=1.
    actual = momentum_rudder_inflow(2, 1000, 1000, 2, wake_development=1/math.sqrt(2))
    assert actual == pytest.approx(actuator_disk_velocity(2, 1/(2*math.pi), 1, 1))


def test_continuity_bollard_and_free_running():
    s = WageningenBSeries(4, 1, 0.7)
    end = s.free_running_j()
    assert end == pytest.approx(1.061801100111685, abs=1e-12)
    args = dict(n_rev_s=2, diameter_m=1, density_kg_m3=1000, wake_development=1)
    previous = math.inf
    for i in range(101):
        p = open_water_point(s, end*i/100, **args)
        assert 0 <= p.thrust_N <= previous
        previous = p.thrust_N
    assert p.thrust_N == pytest.approx(0, abs=1e-9)
    assert p.rudder_inflow_m_s == pytest.approx(2*end)
    assert open_water_point(s, 1e-10, **args).rudder_inflow_m_s == pytest.approx(open_water_point(s, 0, **args).rudder_inflow_m_s)
    with pytest.raises(ValueError, match="exceeds"):
        s.coefficients(end+1e-6)


@pytest.mark.parametrize("j", [-1, math.inf, math.nan])
def test_invalid_j(j):
    with pytest.raises(ValueError):
        WageningenBSeries(4, 1, 0.7).coefficients(j)


@pytest.mark.parametrize("geometry", [(True,1,.7), (4.5,1,.7), (8,1,.7), (4,.4,.7), (4,1,1.1), (4,math.nan,.7)])
def test_invalid_geometry(geometry):
    with pytest.raises(ValueError):
        WageningenBSeries(*geometry)


@pytest.mark.parametrize("change", [
    {"n_rev_s": 0}, {"n_rev_s": -1}, {"diameter_m": 0},
    {"density_kg_m3": math.nan}, {"wake_development": -1}, {"wake_development": math.nan},
])
def test_invalid_operating_inputs(change):
    args = dict(n_rev_s=2, diameter_m=1, density_kg_m3=1000, wake_development=1)
    args.update(change)
    with pytest.raises(ValueError):
        open_water_point(WageningenBSeries(4, 1, 0.7), 0, **args)


def test_negative_thrust_refused():
    with pytest.raises(ValueError):
        momentum_rudder_inflow(1, -1, 1000, 1, wake_development=1)
