"""Turbine layer: power and thrust curves, density correction, energy.

A :class:`PowerCurve` holds a tabulated power (kW) and thrust coefficient
curve against hub height wind speed. It is the single turbine description used
by the wake model, the rotor thrust load and the energy yield.

References
----------
* Density normalisation of a pitch regulated power curve,
  V_norm = V (rho / rho_0)^(1/3), as in IEC 61400-12-1 and the open-source
  FLORIS ``rotor_velocity`` module.
* IEA Wind TCP Task 37, IEA-15-240-RWT reference turbine (Apache-2.0); the
  packaged table is ``data/iea15mw_power_ct.csv``.
"""

from __future__ import annotations

import csv
from dataclasses import dataclass, field
from pathlib import Path

import numpy as np
from scipy.special import gamma, gammaincc

from digitalmodel.common import validate as _v

from .atmosphere import RHO_STANDARD

HOURS_PER_YEAR = 8760.0
DATA_DIR = Path(__file__).resolve().parent / "data"


@dataclass
class PowerCurve:
    """Tabulated turbine power and thrust curve at reference density."""

    wind_speed: np.ndarray  # m/s
    power_kw: np.ndarray
    ct: np.ndarray
    rotor_diameter_m: float
    hub_height_m: float
    rated_kw: float | None = None
    rho_ref: float = RHO_STANDARD
    name: str = "turbine"
    meta: dict = field(default_factory=dict)

    def __post_init__(self) -> None:
        self.wind_speed = np.asarray(self.wind_speed, dtype=float)
        self.power_kw = np.asarray(self.power_kw, dtype=float)
        self.ct = np.asarray(self.ct, dtype=float)
        if not (self.wind_speed.shape == self.power_kw.shape == self.ct.shape):
            raise ValueError("speed, power and ct tables must have the same length")
        if np.any(np.diff(self.wind_speed) <= 0.0):
            raise ValueError("wind speeds must increase")
        if self.rated_kw is None:
            self.rated_kw = float(self.power_kw.max())
        self.power_kw = np.minimum(self.power_kw, self.rated_kw)

    @property
    def cut_in(self) -> float:
        return float(self.wind_speed[np.argmax(self.power_kw > 0.0)])

    @property
    def cut_out(self) -> float:
        return float(self.wind_speed[-1])

    @property
    def rotor_area_m2(self) -> float:
        return np.pi * self.rotor_diameter_m**2 / 4.0

    def power(self, u):
        """Power in kW at hub height speed ``u`` (zero outside the table)."""
        u = np.asarray(u, dtype=float)
        p = np.interp(u, self.wind_speed, self.power_kw, left=0.0, right=0.0)
        return np.where((u < self.wind_speed[0]) | (u > self.cut_out) | ~np.isfinite(u), 0.0, p)

    def thrust_coefficient(self, u):
        """Ct at speed ``u``; zero for a parked rotor outside the table."""
        u = np.asarray(u, dtype=float)
        c = np.interp(u, self.wind_speed, self.ct, left=0.0, right=0.0)
        return np.where((u < self.wind_speed[0]) | (u > self.cut_out) | ~np.isfinite(u), 0.0, c)

    def thrust_kn(self, u, rho: float | None = None):
        """Rotor thrust 0.5 rho A Ct U^2, kN."""
        rho = self.rho_ref if rho is None else rho
        u = np.asarray(u, dtype=float)
        return 0.5 * rho * self.rotor_area_m2 * self.thrust_coefficient(u) * u**2 / 1000.0

    def at_density(self, rho: float) -> "PowerCurve":
        """Power curve at site density (IEC 61400-12-1, pitch regulated).

        A turbine at density ``rho`` sees the same power at speed V as the
        reference curve at V_eq = V (rho / rho_ref)^(1/3), capped at rated
        power. The site table holds the reference speed points plus each
        reference point mapped to site speed (V_ref / factor), so for a speed
        V inside the site table whose V_eq is inside the reference table,
        linear interpolation of the returned curve equals the reference curve
        at V_eq, between table points as well as on them.

        Bounds are kept at actual speed, not at V_eq:

        * cut-out stays at the reference cut-out speed, exactly;
        * for rho < rho_ref the site turbine cuts in later, at
          V_min = V_ref,0 / factor; the table starts there, so :meth:`power`
          gives zero below it (and the thrust coefficient is that of a parked
          rotor);
        * for rho > rho_ref, speeds just below cut-out have V_eq beyond the
          reference table; the site curve keeps the last reference power
          there (rated, for a pitch regulated table) where the reference
          curve would give zero.

        The thrust coefficient is kept as a function of the actual speed
        (screening simplification; it matters above rated, where pitch control
        acts).
        """
        rho = float(rho)
        if not (np.isfinite(rho) and rho > 0.0):
            raise ValueError(f"air density must be finite and positive, got {rho}")
        factor = (rho / self.rho_ref) ** (1.0 / 3.0)
        lo = max(float(self.wind_speed[0]), float(self.wind_speed[0]) / factor)
        hi = self.cut_out
        if lo > hi:
            raise ValueError(f"air density {rho} puts site cut-in {lo:.3f} m/s above cut-out")
        mapped = self.wind_speed / factor
        u = np.concatenate([self.wind_speed, mapped, [lo]])
        # keep every point, including near-duplicates: np.unique already gives
        # strictly increasing speeds, and a spacing filter could drop the exact
        # cut-out (a mapped point a rounding error below it) or the cut-in
        u = np.unique(u[(u >= lo) & (u <= hi)])
        # u >= lo, so v_eq >= the first reference speed; clip only rounding
        v_eq = np.maximum(u * factor, self.wind_speed[0])
        p = np.minimum(np.interp(v_eq, self.wind_speed, self.power_kw, left=0.0), self.rated_kw)
        c = np.interp(u, self.wind_speed, self.ct)
        return PowerCurve(u, p, c, self.rotor_diameter_m, self.hub_height_m,
                          self.rated_kw, rho, self.name, dict(self.meta, density=rho))

    # --- energy -----------------------------------------------------------
    def mean_power_kw(self, u_series) -> float:
        """Mean power over the finite records of a hub height speed series."""
        u = np.asarray(u_series, dtype=float)
        u = u[np.isfinite(u)]
        if u.size == 0:
            raise ValueError("wind speed series has no finite record")
        return float(self.power(u).mean())

    def aep_mwh_from_series(self, u_series) -> float:
        """Annual energy, MWh, scaling the series mean to a full year."""
        return self.mean_power_kw(u_series) * HOURS_PER_YEAR / 1000.0

    def aep_mwh_from_weibull(self, weibull, du: float = 0.05) -> float:
        """Annual energy, MWh, integrated exactly over a Weibull distribution.

        Between table points :meth:`power` is linear, P = p_a + s (u - a), so
        each segment contributes (p_a - s a) dF + s dM. dF is the Weibull
        probability of the segment and dM its partial mean,
        A Gamma(1 + 1/k) [Q(1 + 1/k, (a/A)^k) - Q(1 + 1/k, (b/A)^k)], with Q the
        regularised upper incomplete gamma function. No speed grid is needed,
        so a narrow distribution near cut-in or rated speed is resolved.

        Accepted input: ``weibull`` with finite positive ``k`` and ``A``, a
        finite positive ``du`` (kept for callers; it no longer affects the
        result), and a table of at least two speed and power points, all
        finite. An empty table, or one with a NaN speed or power, raises
        ValueError: annual energy is not established without a power curve.
        """
        _v.positive("du", du)
        k = _v.positive("Weibull k", weibull.k)
        scale = _v.positive("Weibull A", weibull.A)
        _v.finite_values("wind_speed", self.wind_speed)
        _v.finite_values("power_kw", self.power_kw)
        if self.wind_speed.size < 2:
            raise ValueError("annual energy needs at least two power curve points")
        a, b = self.wind_speed[:-1], self.wind_speed[1:]
        p_a, p_b = self.power_kw[:-1], self.power_kw[1:]
        slope = (p_b - p_a) / (b - a)
        with np.errstate(over="ignore"):
            z = (self.wind_speed / scale) ** k
        survival = np.exp(-z)
        upper = gammaincc(1.0 + 1.0 / k, z)
        probability = survival[:-1] - survival[1:]
        partial_mean = scale * gamma(1.0 + 1.0 / k) * (upper[:-1] - upper[1:])
        mean_kw = np.sum((p_a - slope * a) * probability + slope * partial_mean)
        return float(mean_kw * HOURS_PER_YEAR / 1000.0)

    # --- construction -----------------------------------------------------
    @classmethod
    def from_csv(cls, path, rotor_diameter_m: float, hub_height_m: float, **kw) -> "PowerCurve":
        """Read columns ``wind_speed_ms, power_kw, ct``."""
        rows = list(csv.DictReader(Path(path).read_text(encoding="utf-8").splitlines()))
        return cls(
            np.array([float(r["wind_speed_ms"]) for r in rows]),
            np.array([float(r["power_kw"]) for r in rows]),
            np.array([float(r["ct"]) for r in rows]),
            rotor_diameter_m, hub_height_m, **kw,
        )

    @classmethod
    def iea_15mw(cls) -> "PowerCurve":
        """IEA-15-240-RWT: 15 MW, 240 m rotor, 150 m hub (IEA Wind Task 37)."""
        return cls.from_csv(DATA_DIR / "iea15mw_power_ct.csv", 240.0, 150.0,
                            rated_kw=15000.0, name="IEA-15-240-RWT")

    @classmethod
    def generic(cls, rated_kw: float, rotor_diameter_m: float, hub_height_m: float,
                cp: float = 0.45, cut_in: float = 3.0, cut_out: float = 25.0,
                ct_below_rated: float = 0.8, rho: float = RHO_STANDARD) -> "PowerCurve":
        """Idealised curve: constant Cp up to rated, constant power above.

        Above rated the thrust coefficient follows Ct = ct_rated (U_r / U)^3, the
        steady pitch-to-feather shape. Useful when no turbine table exists.
        """
        area = np.pi * rotor_diameter_m**2 / 4.0
        u = np.arange(cut_in, cut_out + 1e-9, 0.25)
        p = np.minimum(0.5 * rho * area * cp * u**3 / 1000.0, rated_kw)
        u_rated = (rated_kw * 1000.0 / (0.5 * rho * area * cp)) ** (1.0 / 3.0)
        ct = np.where(u <= u_rated, ct_below_rated, ct_below_rated * (u_rated / u) ** 3)
        return cls(u, p, ct, rotor_diameter_m, hub_height_m, rated_kw, rho, "generic")
