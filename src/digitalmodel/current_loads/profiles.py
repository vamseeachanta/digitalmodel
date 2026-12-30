"""Depth-varying current profiles for unidirectional, in-line current.

Depth ``s`` is measured downward from still water level (``s = 0``) to the
seabed (``s = water_depth``). Speeds are non-negative and act in one direction.

Each profile returns the depth integrals the load calculation needs:

* ``I0 = integral of V(s)^2 ds``
* ``I1 = integral of s V(s)^2 ds``

between two depths. Power law integrals are closed-form. Piecewise-linear
profiles (slab, linear shear, tabulated) are integrated segment by segment with
Simpson's rule, which is exact for V^2 (quadratic) and s V^2 (cubic) on a
linear segment.
"""

from __future__ import annotations

import math

from dataclasses import dataclass, field
from typing import Sequence

import numpy as np

from digitalmodel.common import validate


def _numeric_text(value: object) -> object:
    """Numeric text (``"1025"``, accepted by main) as a float; other values unchanged."""
    return float(value) if isinstance(value, str) else value


def _check_positive(value: float, name: str) -> float:
    """A finite real scalar (or numeric text) above zero; booleans, None, time,
    complex values and malformed text are refused."""
    try:
        return validate.positive(name, _numeric_text(value))
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be finite and > 0") from exc


def _check_speed(value: float, name: str) -> float:
    """A finite real scalar (or numeric text) of at least zero; booleans, None,
    time, complex values and malformed text are refused."""
    try:
        return validate.non_negative(name, _numeric_text(value))
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be finite and >= 0 (unidirectional current)") from exc


class CurrentProfile:
    """Base class. Subclasses set ``water_depth`` and implement ``speed`` and ``_integrals``."""

    water_depth: float
    label: str = "profile"

    def speed(self, depth: float) -> float:  # pragma: no cover - abstract
        raise NotImplementedError

    def speeds(self, depths: Sequence[float]) -> np.ndarray:
        return np.array([self.speed(s) for s in depths])

    def _check_depth(self, depth: float) -> float:
        depth = float(depth)
        # Both bound comparisons are false for NaN, so check it first (#6213).
        if not math.isfinite(depth):
            raise ValueError(f"depth must be finite, got {depth}")
        if depth < -1e-12 or depth > self.water_depth * (1 + 1e-12):
            raise ValueError(f"depth {depth} outside 0..{self.water_depth} m")
        return min(max(depth, 0.0), self.water_depth)

    def integrals(self, s_top: float, s_bottom: float) -> tuple[float, float]:
        """Return (integral V^2 ds, integral s V^2 ds) from s_top to s_bottom."""
        s_top, s_bottom = self._check_depth(s_top), self._check_depth(s_bottom)
        if s_bottom < s_top:
            raise ValueError("s_bottom must be >= s_top")
        return self._integrals(s_top, s_bottom)

    def _integrals(self, s1: float, s2: float) -> tuple[float, float]:  # pragma: no cover
        raise NotImplementedError


@dataclass(frozen=True)
class PowerLawProfile(CurrentProfile):
    """V(s) = V_s ((d - s)/d)^alpha. ``alpha = 1/7`` gives the 1/7th power law."""

    surface_speed: float
    water_depth: float
    exponent: float = 1.0 / 7.0
    label: str = field(default="power law")

    def __post_init__(self) -> None:
        object.__setattr__(self, "surface_speed", _check_speed(self.surface_speed, "surface_speed"))
        object.__setattr__(self, "water_depth", _check_positive(self.water_depth, "water_depth"))
        object.__setattr__(self, "exponent", _check_positive(self.exponent, "exponent"))

    def speed(self, depth: float) -> float:
        s = self._check_depth(depth)
        return self.surface_speed * ((self.water_depth - s) / self.water_depth) ** self.exponent

    def _integrals(self, s1: float, s2: float) -> tuple[float, float]:
        d, a, vs = self.water_depth, self.exponent, self.surface_speed
        h1, h2 = d - s1, d - s2  # heights above seabed, h1 >= h2
        p, q = 1.0 + 2.0 * a, 2.0 + 2.0 * a
        scale = vs**2 / d ** (2.0 * a)
        j0 = (h1**p - h2**p) / p  # integral h^(2a) dh
        j1 = (h1**q - h2**q) / q  # integral h^(2a+1) dh
        i0 = scale * j0
        i1 = scale * (d * j0 - j1)  # s = d - h
        return i0, i1


@dataclass(frozen=True)
class TabulatedProfile(CurrentProfile):
    """Measured profile: speeds at depths, linear between points.

    The first depth must be 0 and the last the water depth, so the profile
    covers the whole column without extrapolation.

    Accepted inputs: ``depths`` a 1-D sequence or array of at least two
    finite, strictly increasing real values (m); ``speeds_table`` the same
    length, finite and >= 0 (m/s); ``water_depth`` finite and > 0 (m).
    Booleans, masked entries, NaN, None, time values, complex values and
    text are refused (``digitalmodel.common.validate``).
    """

    depths: tuple[float, ...]
    speeds_table: tuple[float, ...]
    water_depth: float
    label: str = field(default="tabulated")

    def __post_init__(self) -> None:
        object.__setattr__(self, "water_depth", _check_positive(self.water_depth, "water_depth"))
        # finite_values refuses a masked entry before the float cast drops the mask.
        try:
            z = validate.finite_values("depths", self.depths)
        except (TypeError, ValueError) as exc:
            raise ValueError(f"depths must be finite and unmasked real values: {exc}") from exc
        try:
            v = validate.non_negative_values("speeds", self.speeds_table)
        except (TypeError, ValueError) as exc:
            raise ValueError(
                f"speeds must be finite and >= 0 (unidirectional current): {exc}") from exc
        if z.ndim != 1 or z.size < 2 or z.size != v.size or v.ndim != 1:
            raise ValueError("depths and speeds must be 1-D, equal length, at least 2 points")
        if not np.all(np.isfinite(z)):
            raise ValueError("depths must be finite")
        if np.any(np.diff(z) <= 0):
            raise ValueError("depths must be finite and increase strictly")
        if abs(z[0]) > 1e-9 or abs(z[-1] - self.water_depth) > 1e-9:
            raise ValueError("tabulated profile must run from depth 0 to the water depth")
        object.__setattr__(self, "depths", tuple(float(x) for x in z))
        object.__setattr__(self, "speeds_table", tuple(float(x) for x in v))

    def speed(self, depth: float) -> float:
        s = self._check_depth(depth)
        return float(np.interp(s, self.depths, self.speeds_table))

    def _integrals(self, s1: float, s2: float) -> tuple[float, float]:
        if s2 == s1:
            return 0.0, 0.0
        inner = [z for z in self.depths if s1 < z < s2]
        nodes = [s1, *inner, s2]
        i0 = i1 = 0.0
        for a, b in zip(nodes[:-1], nodes[1:]):
            m = 0.5 * (a + b)
            va, vm, vb = self.speed(a), self.speed(m), self.speed(b)
            w = (b - a) / 6.0
            i0 += w * (va**2 + 4 * vm**2 + vb**2)
            i1 += w * (a * va**2 + 4 * m * vm**2 + b * vb**2)
        return i0, i1


def slab_profile(surface_speed: float, water_depth: float) -> TabulatedProfile:
    """Uniform speed from surface to seabed."""
    surface_speed = _check_speed(surface_speed, "surface_speed")
    return TabulatedProfile((0.0, water_depth), (surface_speed, surface_speed), water_depth, label="slab")


def linear_shear_profile(
    surface_speed: float,
    water_depth: float,
    bottom_speed: float = 0.0,
    shear_depth: float | None = None,
) -> TabulatedProfile:
    """Linear from ``surface_speed`` at s = 0 to ``bottom_speed`` at ``shear_depth``.

    Below ``shear_depth`` the speed stays at ``bottom_speed``. With
    ``shear_depth=None`` the shear runs over the full water depth. The
    DNV-RP-C205 wind-generated current is ``bottom_speed=0, shear_depth=d0``.
    """
    surface_speed = _check_speed(surface_speed, "surface_speed")
    bottom_speed = _check_speed(bottom_speed, "bottom_speed")
    water_depth = _check_positive(water_depth, "water_depth")
    L = water_depth if shear_depth is None else _check_positive(shear_depth, "shear_depth")
    if L >= water_depth:
        # shear reaches (or passes) the seabed: interpolate the seabed speed
        vb = bottom_speed if L == water_depth else (
            surface_speed + (bottom_speed - surface_speed) * water_depth / L)
        return TabulatedProfile((0.0, water_depth), (surface_speed, vb), water_depth, label="linear shear")
    return TabulatedProfile(
        (0.0, L, water_depth), (surface_speed, bottom_speed, bottom_speed), water_depth, label="linear shear"
    )


@dataclass(frozen=True)
class SumProfile(CurrentProfile):
    """Sum of co-directional components, e.g. tidal plus wind-generated current.

    Speeds add before squaring, so the integrals are evaluated numerically on a
    fine Gauss-Legendre grid split at every component breakpoint.
    """

    components: tuple[CurrentProfile, ...]
    label: str = field(default="sum")

    def __post_init__(self) -> None:
        if not self.components:
            raise ValueError("at least one component")
        depths = {c.water_depth for c in self.components}
        if len(depths) != 1:
            raise ValueError("components must share the water depth")

    @property
    def water_depth(self) -> float:  # type: ignore[override]
        return self.components[0].water_depth

    def speed(self, depth: float) -> float:
        return sum(c.speed(depth) for c in self.components)

    def _integrals(self, s1: float, s2: float) -> tuple[float, float]:
        breaks = {s1, s2}
        breaks.update(z for z in _breakpoints(self) if s1 < z < s2)
        nodes = sorted(breaks)
        x, w = np.polynomial.legendre.leggauss(64)
        i0 = i1 = 0.0
        for a, b in zip(nodes[:-1], nodes[1:]):
            # 16 sub-intervals per segment keep the power-law seabed end accurate
            edges = np.linspace(a, b, 17)
            for lo, hi in zip(edges[:-1], edges[1:]):
                s = 0.5 * (hi - lo) * x + 0.5 * (hi + lo)
                v2 = self.speeds(s) ** 2
                i0 += 0.5 * (hi - lo) * float(np.sum(w * v2))
                i1 += 0.5 * (hi - lo) * float(np.sum(w * s * v2))
        return i0, i1


def _breakpoints(profile: CurrentProfile) -> set[float]:
    """Kink depths of a profile, through nested sums (#7986 F1)."""
    if isinstance(profile, TabulatedProfile):
        return set(profile.depths)
    if isinstance(profile, SumProfile):
        return set().union(*(_breakpoints(c) for c in profile.components))
    return set()
