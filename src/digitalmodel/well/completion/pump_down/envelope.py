"""Steady surface treating pressure for a pump-down stage (#3820, Job B part).

Pressure balance along the flow path from the pump to the open perforations
of the previous stage, with flow leaving the casing into the formation:

    p_surface = p_reservoir + Q / J + (dp/dL) * MD + dp_restriction - rho g TVD

- p_reservoir: formation pressure at the open perforations (caller input).
- Q / J: injectivity drawdown for a linear injectivity index J (rate per unit
  pressure), the steady productivity-index relation run in reverse. J is a
  caller input from a step-rate or injection test; none is assumed.
- (dp/dL) * MD: casing friction gradient (for example from
  ``friction.darcy_weisbach_gradient``) times the measured flow-path length.
- dp_restriction: the plug or ring bypass loss from ``restriction.restriction``.
- rho g TVD: hydrostatic head of the pumped fluid to the perforation true
  vertical depth, with standard gravity 9.80665 m/s^2.

A negative result means the well would take fluid on vacuum at this rate; it
is reported, not clipped. Transient surge and the premature-set margin are not
included: the governing transient event for that margin is an open question on
#3820.
"""

from __future__ import annotations

from dataclasses import dataclass

from digitalmodel.units import Q_

from ._validation import scalar

G = 9.80665  # m/s^2, standard gravity


@dataclass(frozen=True)
class SurfacePressure:
    """Surface pressure and its components, all in Pa."""

    surface_pressure: Q_
    reservoir_pressure: Q_
    injectivity_drawdown: Q_
    friction_loss: Q_
    restriction_loss: Q_
    hydrostatic_head: Q_

    @property
    def on_vacuum(self) -> bool:
        return self.surface_pressure.magnitude < 0


def surface_pressure(
    *,
    rate,
    reservoir_pressure,
    injectivity_index,
    friction_gradient,
    measured_depth,
    true_vertical_depth,
    density,
    restriction_loss=0.0,
) -> SurfacePressure:
    """Return the steady surface pressure; quantities or bare SI inputs.

    ``injectivity_index`` is a rate per pressure (bare values m^3/s/Pa).
    """
    q = scalar(rate, "m**3/s", "rate")
    p_res = scalar(reservoir_pressure, "Pa", "reservoir pressure")
    j = scalar(injectivity_index, "m**3/s/Pa", "injectivity index", positive=True)
    grad = scalar(friction_gradient, "Pa/m", "friction gradient")
    md = scalar(measured_depth, "m", "measured depth")
    tvd = scalar(true_vertical_depth, "m", "true vertical depth")
    if tvd > md * (1 + 1e-12):
        raise ValueError("true vertical depth must not exceed measured depth")
    rho = scalar(density, "kg/m**3", "density", positive=True)
    dp_r = scalar(restriction_loss, "Pa", "restriction loss")
    if q == 0 and (grad or dp_r):
        raise ValueError("flow losses must vanish at zero rate")
    drawdown = q / j
    friction = grad * md
    head = rho * G * tvd
    total = p_res + drawdown + friction + dp_r - head
    return SurfacePressure(
        Q_(total, "Pa"), Q_(p_res, "Pa"), Q_(drawdown, "Pa"),
        Q_(friction, "Pa"), Q_(dp_r, "Pa"), Q_(head, "Pa"),
    )
