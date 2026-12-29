"""Pipe section: moment-curvature of a steel tube in pure bending (SI units).

Steel follows the Ramberg-Osgood relation anchored at the specified minimum
yield strength (SMYS), taken at 0.5 % total strain:

    eps = sigma/E + (0.005 - SMYS/E) * (sigma/SMYS)**n

The section stays plane and circular. Axial force, pressure, ovalisation and
load history are not part of the moment-curvature relation.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from functools import cached_property

import numpy as np

from digitalmodel.common import validate as _v

YIELD_TOTAL_STRAIN = 0.005
_TABLE_STRAIN = 0.04  # outer-fibre strain at the end of the table
_TABLE_POINTS = 1601


@dataclass(frozen=True)
class PipeSection:
    """Steel tube; ``hardening_exponent=None`` gives a linear elastic pipe."""

    outer_diameter_m: float
    wall_thickness_m: float
    smys_pa: float
    youngs_modulus_pa: float = 207e9
    hardening_exponent: float | None = 25.0

    def __post_init__(self) -> None:
        for name in ("outer_diameter_m", "wall_thickness_m", "smys_pa", "youngs_modulus_pa"):
            value = getattr(self, name)
            _v.real(name, value)  # a boolean, None or text is a TypeError
            if not math.isfinite(value) or value <= 0:
                raise ValueError(f"{name} must be finite and positive")
        if self.wall_thickness_m >= self.outer_diameter_m / 2:
            raise ValueError("wall_thickness_m must be less than half the outer diameter")
        n = self.hardening_exponent
        if n is not None:
            _v.real("hardening_exponent", n)
            if not math.isfinite(n) or n < 3:
                raise ValueError("hardening_exponent must be finite and at least 3")
            if self.smys_pa / self.youngs_modulus_pa >= YIELD_TOTAL_STRAIN:
                raise ValueError("smys_pa is too high for a yield point at 0.5 % total strain")

    @property
    def inner_diameter_m(self) -> float:
        return self.outer_diameter_m - 2 * self.wall_thickness_m

    @property
    def steel_area_m2(self) -> float:
        return math.pi / 4 * (self.outer_diameter_m**2 - self.inner_diameter_m**2)

    @property
    def second_moment_m4(self) -> float:
        return math.pi / 64 * (self.outer_diameter_m**4 - self.inner_diameter_m**4)

    @property
    def bending_stiffness_nm2(self) -> float:
        return self.youngs_modulus_pa * self.second_moment_m4

    @property
    def axial_stiffness_n(self) -> float:
        return self.youngs_modulus_pa * self.steel_area_m2

    def stress(self, strain: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        """Stress and tangent modulus for non-negative strain."""
        e = self.youngs_modulus_pa
        strain = np.asarray(strain, dtype=float)
        if not np.all(np.isfinite(strain)) or np.any(strain < 0):
            raise ValueError("strain must be finite and nonnegative")
        if self.hardening_exponent is None:
            return e * strain, np.full_like(strain, e)
        n, sy = self.hardening_exponent, self.smys_pa
        plastic = YIELD_TOTAL_STRAIN - sy / e
        # Newton from above on a convex increasing function converges monotonically.
        s = np.minimum(e * strain, sy * (np.maximum(strain, 1e-30) / plastic) ** (1 / n))
        for _ in range(60):
            f = s / e + plastic * (s / sy) ** n - strain
            df = 1 / e + plastic * n / sy * (s / sy) ** (n - 1)
            step = f / df
            s = s - step
            if np.max(np.abs(step)) < 1e-9 * sy:
                break
        return s, 1 / (1 / e + plastic * n / sy * (s / sy) ** (n - 1))

    @cached_property
    def _table(self) -> tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
        kappa = np.linspace(0, 2 * _TABLE_STRAIN / self.outer_diameter_m, _TABLE_POINTS)
        ri, ro = self.inner_diameter_m / 2, self.outer_diameter_m / 2
        gp, gw = np.polynomial.legendre.leggauss(4)
        r = (ri + ro) / 2 + (ro - ri) / 2 * gp
        wr = (ro - ri) / 2 * gw * r
        ap, aw = np.polynomial.legendre.leggauss(24)
        angle, wa = math.pi / 4 * (1 + ap), math.pi / 4 * aw
        y = np.outer(r, np.sin(angle)).ravel()
        area = 4 * np.outer(wr, wa).ravel()  # four symmetric quadrants
        sigma, tangent = self.stress(np.outer(kappa, y))
        moment = sigma @ (y * area)
        stiffness = tangent @ (y * y * area)
        dk = kappa[1]
        energy = np.concatenate([[0.0], np.cumsum((moment[1:] + moment[:-1]) / 2 * dk)])
        return kappa, moment, stiffness, energy

    def moment(self, kappa: np.ndarray) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        """Signed moment, tangent stiffness and stored energy per length."""
        if self.hardening_exponent is None:
            ei = self.bending_stiffness_nm2
            return ei * kappa, np.full_like(kappa, ei), ei * kappa**2 / 2
        _, m_tab, _, u_tab = self._table
        dk = self._table[0][1]
        a = np.abs(kappa)
        i = np.minimum((a / dk).astype(int), _TABLE_POINTS - 2)
        # Piecewise linear moment: tangent and energy are consistent with it.
        slope = (m_tab[i + 1] - m_tab[i]) / dk
        d = a - i * dk
        m = m_tab[i] + slope * d
        return np.sign(kappa) * m, slope, u_tab[i] + m_tab[i] * d + slope * d * d / 2

    def curvature(self, moment: float | np.ndarray) -> np.ndarray:
        """Signed curvature that carries a moment; inverse of :meth:`moment`."""
        moment = np.asarray(moment, dtype=float)
        if self.hardening_exponent is None:
            return moment / self.bending_stiffness_nm2
        kappa, m_tab, stiffness, _ = self._table
        a = np.abs(moment)
        inside = np.interp(a, m_tab, kappa)
        beyond = kappa[-1] + (a - m_tab[-1]) / stiffness[-1]
        return np.sign(moment) * np.where(a > m_tab[-1], beyond, inside)

    def bending_strain(self, kappa: float | np.ndarray) -> np.ndarray:
        """Outer-fibre bending strain, as ``bending_strain_from_radius``."""
        return np.asarray(kappa) * self.outer_diameter_m / 2
