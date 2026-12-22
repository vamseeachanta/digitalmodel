# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Steady surface pressure of a pump-down stage; synthetic field inputs (#3820)."""

import pytest

from digitalmodel.units import Q_
from digitalmodel.well.completion.pump_down.envelope import surface_pressure

# Hand constants, independent of the units registry.
PSI = 6894.757293168  # Pa
FT = 0.3048  # m
PPG = 119.8264273  # kg/m^3 per lbm/US gal
BPM = 0.158987294928 / 60  # m^3/s per bbl/min


def _case(**overrides):
    kw = dict(
        rate=Q_(15, "bbl/min"),
        reservoir_pressure=Q_(6000, "psi"),
        injectivity_index=Q_(0.05, "bbl/min/psi"),
        friction_gradient=Q_(0.03685, "psi/ft"),
        measured_depth=Q_(20000, "ft"),
        true_vertical_depth=Q_(9500, "ft"),
        density=Q_(8.34, "ppg"),
        restriction_loss=Q_(134.1, "psi"),
    )
    kw.update(overrides)
    return surface_pressure(**kw)


def test_field_case_hand_value():
    result = _case()
    head_psi = 8.34 * PPG * 9.80665 * 9500 * FT / PSI
    # Oilfield shortcut 0.052 psi/ft/ppg agrees to 0.1 %.
    assert head_psi == pytest.approx(0.052 * 8.34 * 9500, rel=0.001)
    expected = 6000 + 15 / 0.05 + 0.03685 * 20000 + 134.1 - head_psi
    assert result.injectivity_drawdown.to("psi").magnitude == pytest.approx(300)
    assert result.friction_loss.to("psi").magnitude == pytest.approx(737)
    assert result.hydrostatic_head.to("psi").magnitude == pytest.approx(head_psi)
    assert result.surface_pressure.to("psi").magnitude == pytest.approx(expected)
    assert expected == pytest.approx(3055.26, abs=0.05)
    assert not result.on_vacuum


def test_bare_si_matches_field_units():
    si = surface_pressure(
        rate=15 * BPM,
        reservoir_pressure=6000 * PSI,
        injectivity_index=0.05 * BPM / PSI,
        friction_gradient=0.03685 * PSI / FT,
        measured_depth=20000 * FT,
        true_vertical_depth=9500 * FT,
        density=8.34 * PPG,
        restriction_loss=134.1 * PSI,
    )
    assert si.surface_pressure.magnitude == pytest.approx(
        _case().surface_pressure.to("Pa").magnitude, rel=1e-9
    )


def test_underpressured_well_reported_on_vacuum():
    result = _case(reservoir_pressure=Q_(2000, "psi"), restriction_loss=0)
    assert result.surface_pressure.magnitude < 0
    assert result.on_vacuum


@pytest.mark.parametrize(
    "overrides",
    [
        {"injectivity_index": 0},
        {"true_vertical_depth": Q_(21000, "ft")},
        {"rate": Q_(-1, "bbl/min")},
        {"density": 0},
    ],
)
def test_invalid_inputs_rejected(overrides):
    with pytest.raises(ValueError):
        _case(**overrides)
