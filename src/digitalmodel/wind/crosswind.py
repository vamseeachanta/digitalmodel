"""Cross-wind response of a cantilevered stack at vortex resonance, EN 1991-1-4 Annex E.

Two approaches are printed in the standard and shall not be mixed (E.1.5.1):

* approach 1 (E.1.5.2): ``y/b = K Kw clat / (St^2 Sc)`` with a correlation
  length that grows with the amplitude, solved by iteration;
* approach 2 (E.1.5.3): amplitude from the balance of structural damping and
  negative aerodynamic damping, times a peak factor. ``Ka = Ka,max``
  (turbulence intensity 0), which the standard calls conservative.

The equivalent static load is the inertia force (E.6),
``m (2 pi n)^2 phi(z) y_max``, with the mode shape ``phi = (z/h)^2`` of Table E.5.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.wind.coefficients import interpolate
from digitalmodel.wind.sources import Register, positive_number
from digitalmodel.wind.vortex import critical_speed, scruton_number


@dataclass(frozen=True)
class CrossWindResponse:
    approach: str
    critical_speed: float
    reynolds: float
    scruton: float
    amplitude: float  #: peak tip displacement, m
    base_shear: float  #: N, peak inertia force
    base_moment: float  #: N m


def _loads(mass_per_length: float, frequency: float, height: float, amplitude: float) -> tuple[float, float]:
    peak = mass_per_length * (2.0 * math.pi * frequency) ** 2 * amplitude
    # integrals of (z/h)^2 and z (z/h)^2 over the height
    return peak * height / 3.0, peak * height**2 / 4.0


def en1991_crosswind(register: Register, approach: int, *, height: float, diameter: float,
                     natural_frequency: float, mass_per_length: float, log_decrement: float,
                     mean_speed_top: float | None = None) -> CrossWindResponse:
    """Cross-wind amplitude and base loads.

    ``mean_speed_top`` is the 10 min mean design speed near the top. When the
    critical speed exceeds 0.83 times it, approach 1 lowers ``clat`` (Table
    E.3) and above 1.25 times it there is no excitation.
    """
    rho = register["loads.en1991.air_density"].require()
    st = register["vortex.en1991.strouhal"].require()
    v_cr = critical_speed(natural_frequency, diameter, st)
    re = v_cr * diameter / register["viscosity.en1991"].require()
    sc = scruton_number(mass_per_length, log_decrement, rho, diameter)
    if mean_speed_top is not None:
        mean_speed_top = positive_number(mean_speed_top, "mean_speed_top")
    ratio = 0.0 if mean_speed_top is None else v_cr / mean_speed_top
    if approach == 1:
        c = register["vortex.en1991.approach1"].require()
        clat = interpolate(re, register["vortex.en1991.clat0"].require(), log_x=True)
        # EN 1991-1-4 Table E.3: clat against Vcrit / vm,Lj.
        if ratio >= 1.25:
            clat = 0.0
        elif ratio > 0.83:
            clat *= 3.0 - 2.4 * ratio
        slenderness = height / diameter
        y = 0.0
        for _ in range(200):
            if y < c["y_low"]:
                lj = c["L_low"]
            elif y > c["y_high"]:
                lj = c["L_high"]
            else:
                lj = c["L_0"] + c["L_1"] * y
            x = min(lj / slenderness, 1.0)
            kw = min(3.0 * x * (1.0 - x + x * x / 3.0), c["Kw_max"])  # Table E.5, cantilever
            new = c["K"] * kw * clat / (st**2 * sc)
            if abs(new - y) < 1e-12:
                break
            y = new
        amplitude = y * diameter
    elif approach == 2:
        c = register["vortex.en1991.approach2"].require()
        if ratio >= register["vortex.en1991.investigate_ratio"].require():
            amplitude = 0.0
        else:
            cc = interpolate(re, c["Cc"], log_x=True)
            ka = interpolate(re, c["Ka"], log_x=True)
            s = sc / (4.0 * math.pi * ka)
            c1 = c["a_L"] ** 2 / 2.0 * (1.0 - s)
            c2 = (rho * diameter**2 / mass_per_length * c["a_L"] ** 2 / ka * cc**2 / st**4
                  * diameter / height)
            sigma = math.sqrt(c1 + math.sqrt(c1**2 + c2))
            kp = math.sqrt(2.0) * (1.0 + 1.2 * math.atan(0.75 * s**4))  # E.1.5.3 peak factor
            amplitude = sigma * kp * diameter
    else:
        raise ValueError("approach must be 1 or 2")
    shear, moment = _loads(mass_per_length, natural_frequency, height, amplitude)
    return CrossWindResponse(f"EN 1991-1-4 approach {approach}", v_cr, re, sc, amplitude, shear, moment)
