# ABOUTME: Real-gas static column: Kay pseudo-criticals, Wichert-Aziz sour
# ABOUTME: correction, Hall-Yarborough Z, stepwise shut-in wellhead pressure.
"""Real-gas static column and shut-in wellhead pressure (screening).

Units: pressure psia, temperature degF (degR = degF + 459.67 throughout),
depth ft, density lb/ft3, gradient psi/ft. ``composition`` maps the component
names ``N2, C1, CO2, C2, H2S, C3, iC4, nC4, iC5, nC5, C6`` to mole fractions
or percentages; they are normalised to 1. C7+ is out of scope and refused.

Method:

* Kay mixing: ``Tpc = sum(y Tc)``, ``Ppc = sum(y Pc)``, ``M = sum(y M)``,
  ``gamma_g = M / 28.96``.
* Wichert-Aziz, ``A = y_CO2 + y_H2S``, ``B = y_H2S``:
  ``eps = 120 (A^0.9 - A^1.6) + 15 (B^0.5 - B^4)`` degR,
  ``T'pc = Tpc - eps``, ``P'pc = Ppc T'pc / (Tpc + B (1 - B) eps)``.
* Hall-Yarborough reduced density ``Y`` by Newton from ``Y = 0.001``
  (``|f| <= 1e-6``, at most 60 iterations), ``Z = a Ppr / Y``. Fitted to the
  Standing-Katz chart; a warning is raised outside ``1.2 <= Tpr <= 3`` or
  ``Ppr > 30``.
* Density ``rho = p M / (Z 10.732 T_R)``, gradient ``G = rho / 144``.
* Column, bottom up: ``n = round(TVD / step_ft)`` steps, linear temperature
  from ``T_bh`` to ``T_s``; each step iterates
  ``p2 = p1 exp(-0.01875 gamma_g dz / (T_avg Z_avg))`` from ``p2 = 0.8 p1``
  (at most 10 passes). A pass whose update is under 0.1 psi stops the step
  and keeps the ``p2`` it started from (test before assign).

Golden-case agreement (issue #7827, synthetic inputs): pseudo-criticals,
gamma_g and Z agree to 1e-6 relative. The legacy density uses 459.69, so
density and gradient here sit 2.8e-5 relative above the golden values. The
wellhead pressure agrees to 3.3e-7 relative at worst (case 3), inside the
issue's 1e-5; assigning the update before the 0.1 psi test instead gives
1.7e-5 in case 3. The RK4 integration of ``dp/dh = -rho/144``
(``shut_in_wellhead_pressure_ode``) sits 1.4e-4 to 1.8e-4 relative above the
golden values, inside the issue's 0.05 % allowance for an ODE variant.

Hall-Yarborough is a private helper here until the gas PVT port (#7824)
provides ``production_engineering.gas_pvt.z_hall_yarborough``.

References (not confirmed against the publications): Hall and Yarborough,
*Oil & Gas Journal*, 18 June 1973; Wichert and Aziz, *Hydrocarbon
Processing*, May 1972; Kay, *Ind. Eng. Chem.* 28 (1936); average-T,
average-Z static column as in Craft and Hawkins, *Applied Petroleum Reservoir
Engineering*. Critical properties: GPSA *Engineering Data Book*, physical
constants table, older edition (edition not established).
"""
from __future__ import annotations

import math
import warnings
from collections.abc import Mapping
from dataclasses import dataclass

from digitalmodel.common.validate import finite, non_negative, positive

RANKINE_OFFSET = 459.67
R_PSIA_FT3 = 10.732
AIR_MW = 28.96

# Tc (degR), Pc (psia), M (lb/lbmol): GPSA Engineering Data Book physical
# constants table, older edition, as given in issue #7827.
CRITICAL_PROPERTIES: dict[str, tuple[float, float, float]] = {
    "N2": (227.29, 493.0, 28.016),
    "C1": (343.91, 673.1, 16.042),
    "CO2": (547.49, 1073.0, 44.01),
    "C2": (550.01, 709.8, 30.068),
    "H2S": (672.39, 1306.0, 34.076),
    "C3": (665.95, 617.4, 44.094),
    "iC4": (734.65, 529.1, 58.12),
    "nC4": (765.31, 550.7, 58.12),
    "iC5": (828.69, 483.0, 72.146),
    "nC5": (845.19, 489.5, 72.146),
    "C6": (913.79, 440.0, 86.172),
}


@dataclass(frozen=True)
class PseudoCriticals:
    """Wichert-Aziz corrected pseudo-criticals of a gas mixture."""

    tpc_r: float
    ppc_psia: float
    mw: float
    gamma_g: float
    epsilon_r: float


@dataclass(frozen=True)
class ProfilePoint:
    depth_ft: float
    pressure_psia: float
    temperature_f: float
    z: float
    gradient_psi_ft: float


def pseudo_criticals(composition: Mapping[str, float]) -> PseudoCriticals:
    """Kay mixing with the Wichert-Aziz sour-gas correction."""
    for name, value in composition.items():
        if name not in CRITICAL_PROPERTIES:
            if "C7" in name:
                raise ValueError("C7+ is out of scope: give C1 to C6, N2, CO2 and H2S only")
            raise ValueError(f"unknown component {name!r}")
        non_negative(f"composition[{name}]", value)
    total = sum(composition.values())
    if total <= 0.0:
        raise ValueError("composition must have a positive total")
    y = {k: v / total for k, v in composition.items()}
    tpc = sum(yi * CRITICAL_PROPERTIES[k][0] for k, yi in y.items())
    ppc = sum(yi * CRITICAL_PROPERTIES[k][1] for k, yi in y.items())
    mw = sum(yi * CRITICAL_PROPERTIES[k][2] for k, yi in y.items())
    a = y.get("CO2", 0.0) + y.get("H2S", 0.0)
    b = y.get("H2S", 0.0)
    eps = 120.0 * (a ** 0.9 - a ** 1.6) + 15.0 * (b ** 0.5 - b ** 4)
    tpc_c = tpc - eps
    ppc_c = ppc * tpc_c / (tpc + b * (1.0 - b) * eps)
    return PseudoCriticals(tpc_c, ppc_c, mw, mw / AIR_MW, eps)


def _z_hall_yarborough(tpr: float, ppr: float) -> float:
    t = 1.0 / tpr
    a = 0.06125 * t * math.exp(-1.2 * (1.0 - t) ** 2)
    b = t * (14.76 - 9.76 * t + 4.58 * t * t)
    c = t * (90.7 - 242.2 * t + 42.4 * t * t)
    d = 1.18 + 2.82 * t
    y = 0.001
    for _ in range(60):
        g = (1.0 + y + y * y - y ** 3) / (1.0 - y) ** 3
        f = -a * ppr / y + g - b * y + c * y ** d
        if abs(f) <= 1e-6:
            break
        dg = ((1.0 + 2.0 * y - 3.0 * y * y) / (1.0 - y) ** 3
              + 3.0 * (1.0 + y + y * y - y ** 3) / (1.0 - y) ** 4)
        y -= f / (a * ppr / y ** 2 + dg - b + c * d * y ** (d - 1.0))
        if y > 1.0:
            y = 0.9
        elif y < 0.0:
            y = 1e-6
    return a * ppr / y


def z_factor(p_psia: float, t_f: float, pc: PseudoCriticals) -> float:
    """Hall-Yarborough Z at ``p_psia``, ``t_f`` with the corrected pseudo-criticals."""
    positive("p_psia", p_psia)
    finite("t_f", t_f)
    tpr = (t_f + RANKINE_OFFSET) / pc.tpc_r
    ppr = p_psia / pc.ppc_psia
    if not (1.2 <= tpr <= 3.0) or ppr > 30.0:
        warnings.warn(
            f"Hall-Yarborough outside its Standing-Katz fit: Tpr={tpr:.3f}, Ppr={ppr:.2f}",
            stacklevel=2,
        )
    return _z_hall_yarborough(tpr, ppr)


def gas_density(p_psia: float, t_f: float, z: float, mw: float) -> float:
    """Real-gas density ``p M / (Z R T)``, lb/ft3."""
    positive("z", z)
    positive("mw", mw)
    return p_psia * mw / (z * R_PSIA_FT3 * (t_f + RANKINE_OFFSET))


def gas_gradient_psi_ft(p_psia: float, t_f: float, pc: PseudoCriticals) -> float:
    """Static gas gradient ``rho / 144`` at ``p_psia`` and ``t_f``, psi/ft."""
    return gas_density(p_psia, t_f, z_factor(p_psia, t_f, pc), pc.mw) / 144.0


def pressure_profile(p_bh: float, t_bh: float, t_s: float, tvd: float,
                     composition: Mapping[str, float],
                     step_ft: float = 100.0) -> list[ProfilePoint]:
    """Pressure, Z and gradient from the bottom (``tvd``) to the surface (0)."""
    positive("p_bh", p_bh)
    finite("t_bh", t_bh)
    finite("t_s", t_s)
    non_negative("tvd", tvd)
    positive("step_ft", step_ft)
    pc = pseudo_criticals(composition)
    z1 = z_factor(p_bh, t_bh, pc)
    p1, t1 = p_bh, t_bh
    out = [ProfilePoint(tvd, p1, t1, z1, gas_density(p1, t1, z1, pc.mw) / 144.0)]
    n = round(tvd / step_ft)
    if n == 0:
        return out
    dz = tvd / n
    for i in range(1, n + 1):
        t2 = t_bh + (t_s - t_bh) * i / n
        t_avg = 0.5 * (t1 + t2) + RANKINE_OFFSET
        p2 = 0.8 * p1
        for _ in range(10):
            z2 = z_factor(p2, t2, pc)
            p_new = p1 * math.exp(-0.01875 * pc.gamma_g * dz / (t_avg * 0.5 * (z1 + z2)))
            # Test before assign: a converged pass keeps p2 (and its Z), so
            # the step returns the last pressure that Z was evaluated at.
            if abs(p_new - p2) < 0.1:
                break
            p2 = p_new
        else:
            z2 = z_factor(p2, t2, pc)
        p1, t1, z1 = p2, t2, z2
        out.append(ProfilePoint(tvd - i * dz, p1, t1, z1,
                                gas_density(p1, t1, z1, pc.mw) / 144.0))
    return out


def shut_in_wellhead_pressure(p_bh: float, t_bh: float, t_s: float, tvd: float,
                              composition: Mapping[str, float],
                              step_ft: float = 100.0) -> float:
    """Shut-in wellhead pressure of a static gas column, psia."""
    return pressure_profile(p_bh, t_bh, t_s, tvd, composition, step_ft)[-1].pressure_psia


def shut_in_wellhead_pressure_ode(p_bh: float, t_bh: float, t_s: float, tvd: float,
                                  composition: Mapping[str, float],
                                  rtol: float = 1e-8) -> float:
    """Shut-in wellhead pressure by integrating ``dp/dh = -rho(p, T) / 144``, psia.

    ``h`` is the height above the bottom; the temperature is linear from
    ``t_bh`` to ``t_s``. Classical Runge-Kutta (RK4) with the step count
    doubled from 16 until two successive results differ by less than
    ``rtol`` relative (at most 2**16 steps). An independent check of the
    stepwise scheme: issue #7827 allows up to 0.05 % between the two.
    """
    positive("p_bh", p_bh)
    finite("t_bh", t_bh)
    finite("t_s", t_s)
    non_negative("tvd", tvd)
    positive("rtol", rtol)
    if tvd == 0.0:
        return p_bh
    pc = pseudo_criticals(composition)

    def slope(h: float, p: float) -> float:
        t = t_bh + (t_s - t_bh) * h / tvd
        return -gas_density(p, t, z_factor(p, t, pc), pc.mw) / 144.0

    def integrate(n: int) -> float:
        dh = tvd / n
        p = p_bh
        for i in range(n):
            h = i * dh
            k1 = slope(h, p)
            k2 = slope(h + 0.5 * dh, p + 0.5 * dh * k1)
            k3 = slope(h + 0.5 * dh, p + 0.5 * dh * k2)
            k4 = slope(h + dh, p + dh * k3)
            p += dh * (k1 + 2.0 * k2 + 2.0 * k3 + k4) / 6.0
        return p

    n = 16
    prev = integrate(n)
    while n < 2 ** 16:
        n *= 2
        cur = integrate(n)
        if abs(cur - prev) <= rtol * abs(cur):
            return cur
        prev = cur
    raise ValueError(f"RK4 did not converge to rtol={rtol} in {n} steps")
