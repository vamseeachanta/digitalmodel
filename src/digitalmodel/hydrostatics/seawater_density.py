"""
Sea-water density through the water column (issue #7738).
=========================================================

``seawater_density_simplified_kg_m3`` ports the short empirical equation of
state used by a legacy riser-design workbook. It is an approximation for
engineering screening only. The reference methods are EOS-80 (UNESCO 1983,
Technical Papers in Marine Science 44; planned in #1766) and TEOS-10; this
module does not implement either yet.

Method (T in degC, S in g/l, p = depth in km used as the pressure variable)::

    C(p)    = 999.83 + 5.053 p - 0.048 p^2
    beta(p) = 0.808 - 0.0085 p
    alpha   = 0.0708 (1 + 0.351 p + 0.068 (1 - 0.0683 p) T)
    gamma   = 0.003 (1 - 0.059 p - 0.012 (1 - 0.064 p) T)
    rho     = C + beta S - alpha T - gamma (35 - S) T          [kg/m^3]

References
----------
- Coefficients: legacy workbook, simplified EOS. The primary source of the
  coefficients is not established; the functional form matches a lecture
  note that points to Gill (1982), *Atmosphere-Ocean Dynamics*, appendix,
  for the accurate formula.
"""

from __future__ import annotations

from statistics import median
from typing import Iterable, Sequence

from digitalmodel.common.validate import finite, in_range, positive

__all__ = [
    "T_RANGE_C",
    "S_RANGE_G_PER_L",
    "P_RANGE_KM",
    "seawater_density_simplified_kg_m3",
    "density_profile",
    "depth_averaged_density",
]

# Validity window of the simplified method (issue #7738).
T_RANGE_C = (-2.0, 40.0)
S_RANGE_G_PER_L = (0.0, 42.0)
P_RANGE_KM = (0.0, 11.0)


def seawater_density_simplified_kg_m3(
    temperature_c: float, salinity_g_per_l: float, depth_km: float
) -> float:
    """Sea-water density, kg/m^3, from the simplified workbook EOS.

    Approximation for engineering screening; EOS-80 or TEOS-10 is the
    reference method. Raises ``ValueError`` for non-finite input or input
    outside T -2 to 40 degC, S 0 to 42 g/l, depth 0 to 11 km.
    """
    t = in_range("temperature_c", temperature_c, *T_RANGE_C)
    s = in_range("salinity_g_per_l", salinity_g_per_l, *S_RANGE_G_PER_L)
    p = in_range("depth_km", depth_km, *P_RANGE_KM)
    c = 999.83 + 5.053 * p - 0.048 * p * p
    beta = 0.808 - 0.0085 * p
    alpha = 0.0708 * (1.0 + 0.351 * p + 0.068 * (1.0 - 0.0683 * p) * t)
    gamma = 0.003 * (1.0 - 0.059 * p - 0.012 * (1.0 - 0.064 * p) * t)
    return c + beta * s - alpha * t - gamma * (35.0 - s) * t


def density_profile(
    depths_km: Iterable[float],
    t_range: Sequence[float],
    s_range: Sequence[float],
) -> tuple[list[float], list[float], list[float]]:
    """Minimum, median and maximum density at each depth, kg/m^3.

    At each depth the workbook evaluates every temperature in ``t_range``
    with every salinity in ``s_range`` (its 3 x 3 grid of min, median and
    max inputs) and reports the minimum, median and maximum of the results.
    """
    temps = [in_range("temperature_c", t, *T_RANGE_C) for t in t_range]
    sals = [in_range("salinity_g_per_l", s, *S_RANGE_G_PER_L) for s in s_range]
    if not temps or not sals:
        raise ValueError("t_range and s_range must each hold at least one value")
    lows: list[float] = []
    meds: list[float] = []
    highs: list[float] = []
    for p in depths_km:
        values = [seawater_density_simplified_kg_m3(t, s, p) for t in temps for s in sals]
        lows.append(min(values))
        meds.append(median(values))
        highs.append(max(values))
    return lows, meds, highs


def depth_averaged_density(
    depths_km: Sequence[float], densities_kg_m3: Sequence[float]
) -> float:
    """Trapezoid-rule depth average of density between stations, kg/m^3.

    ``rho_bar = sum(0.5 (rho_i + rho_i+1) dz_i) / sum(dz_i)``. Depths must
    be finite and strictly increasing, with at least two stations.
    """
    for name, stations in (("depths_km", depths_km), ("densities_kg_m3", densities_kg_m3)):
        if isinstance(stations, (bytes, bytearray)):
            raise ValueError(f"{name} requires numeric stations")
    z = [finite("depths_km", d) for d in depths_km]
    rho = [positive("densities_kg_m3", r) for r in densities_kg_m3]
    if len(z) != len(rho):
        raise ValueError("depths_km and densities_kg_m3 must have the same length")
    if len(z) < 2:
        raise ValueError("depth averaging needs at least two stations")
    num = 0.0
    den = 0.0
    for i in range(len(z) - 1):
        dz = z[i + 1] - z[i]
        if dz <= 0.0:
            raise ValueError("depths_km must be strictly increasing")
        num += 0.5 * (rho[i] + rho[i + 1]) * dz
        den += dz
    return num / den
