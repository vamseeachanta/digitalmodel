"""Laminar Bingham annulus friction against the textbook field-unit form (#5434).

Bourgoyne, Millheim, Chenevert and Young, Applied Drilling Engineering (SPE,
1986), section 4.6: dp/dL [psi/ft] = PV v / (1000 (d2 - d1)^2) + YP / (200 (d2 - d1)),
v in ft/s, d in in, PV in cP, YP in lbf/100 ft^2. Inputs are synthetic.
"""


import pytest

from digitalmodel.well.drilling.hydraulics import WellboreHydraulics
from digitalmodel.well.drilling.swab_surge import SwabSurge


def _textbook_psi_per_ft(pv, yp, v_ft_min, d2, d1):
    return pv * (v_ft_min / 60) / (1000 * (d2 - d1) ** 2) + yp / (200 * (d2 - d1))


def _first_principles_psi_per_ft(pv, yp, v_ft_min, d2, d1):
    """Slot flow, gap h = (d2 - d1)/2: dp/dz = 12 mu v / h^2 + 3 tau_y / h, in SI."""
    h = (d2 - d1) / 2 * 0.0254
    v = v_ft_min * 0.3048 / 60
    tau_y = yp * 4.4482216 / (100 * 0.3048**2)
    pa_per_m = 12 * pv * 1e-3 * v / h**2 + 3 * tau_y / h
    return pa_per_m / 6894.757 * 0.3048


def test_annular_loss_matches_the_textbook_and_slot_flow():
    hyd = WellboreHydraulics(pipe_od=5.0, pipe_id=4.276, hole_diameter=8.5, mud_weight=12.0,
                             flow_rate=400.0, tvd=10000.0, plastic_viscosity=20.0, yield_point=15.0)
    av = hyd.annular_velocity()
    textbook = _textbook_psi_per_ft(20.0, 15.0, av, 8.5, 5.0) * 10000.0
    assert _first_principles_psi_per_ft(20.0, 15.0, av, 8.5, 5.0) * 10000.0 == pytest.approx(
        textbook, rel=5e-3)
    # The constant 59850 is 1000 * 60 to 0.25 %; the textbook rounds it.
    assert hyd.pressure_drop_annulus() == pytest.approx(textbook, rel=3e-3)
    # Before #5434 the viscous term was 4 times too small: 228.4 psi, not 270.7.
    assert hyd.pressure_drop_annulus() == pytest.approx(270.7, abs=0.5)


def test_swab_pressure_uses_the_same_viscous_term():
    c = SwabSurge(pipe_od=5.0, pipe_id=4.276, hole_diameter=8.5, mud_weight=12.0, tvd=12000.0,
                  plastic_viscosity=20.0, yield_point=15.0)
    v_e = c.effective_velocity(90.0)
    assert c.pressure(90.0) == pytest.approx(
        _textbook_psi_per_ft(20.0, 15.0, v_e, 8.5, 5.0) * 12000.0, rel=3e-3)
