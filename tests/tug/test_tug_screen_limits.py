"""Synthetic tug cases at the contact, engine and pull limits."""

import numpy as np
import pytest

from digitalmodel.tug.bollard_pull import escort_force
from digitalmodel.tug.emissions import OperatingPhase, cycle_energy, fuel_and_emissions
from digitalmodel.tug.fendering import AssistedVessel, optimize_fender_height


def test_touching_edge_is_not_fender_contact():
    fleet = [AssistedVessel("A", 1, 2.4), AssistedVessel("B", 2.4, 3.4)]
    result = optimize_fender_height(fleet, 1.4)
    assert result.fender_height_m == pytest.approx(1.7)
    assert result.worst_overlap_fraction == 0
    assert not result.all_vessels_contact


@pytest.mark.parametrize("rate,rpm", [(-1, 1600), (2.5, True), (np.nan, 1600)])
def test_invalid_tier_iii_data(rate, rpm):
    with pytest.raises(ValueError):
        fuel_and_emissions(1000, [OperatingPhase("tow", .5, 2)],
                           nox_rate_g_per_kwh=rate, rated_rpm=rpm)


def test_tow_energy_uses_full_precision():
    profile = [OperatingPhase("tow", np.int16(1), np.int16(10))]
    power = np.int16(4000)
    assert cycle_energy(power, profile) == 40000
    # 195 g/kWh of MGO and 3.206 tonnes CO2 per tonne.
    result = fuel_and_emissions(power, profile)
    assert result.fuel_mass_t == pytest.approx(7.8)
    assert result.co2_t == pytest.approx(25.0068)


def test_reverse_steering_exceeds_direct_pull():
    result = escort_force(10, 100, 50, lift_coefficient=-1.6)
    # 0.5 rho V² A CL / (1000 g), rho = 1025 kg/m³.
    assert result.steering_force_t == pytest.approx(-221.294, abs=.001)
    assert result.exceeds_bollard_pull
