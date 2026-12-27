"""Averaging-period conversion of wind speed by more than one model.

Two model families are implemented. Neither ships with coefficients: the
numbers are read from the cited document into the register
(``data/wind_basis_register.yml``) or passed as inputs.

Froya-type offshore model (:class:`FroyaTypeModel`)
    The offshore storm profile used by DNV-RP-C205, ISO 19901-1 and API RP 2MET
    (section "Wind profile and atmospheric stability" of DNV-RP-C205). With
    reference speed ``U0`` (mean over ``t_ref`` at ``z_ref``)::

        U(t, z) = U0 * [1 + C * ln(z / z_ref)] * [1 - a * I_U(z) * ln(t / t_ref)]
        C       = c0 * (1 + c1 * U0) ** c2
        I_U(z)  = i0 * (1 + i1 * U0) * (z / z_ref) ** (-i2)

    The conversion depends on the speed and the height. The form is that of
    DNV-RP-C205 (October 2010) 2.3.2.12 and API Bulletin 2INT-MET 4.1.1.

Durst-type gust curve (:class:`GustCurveModel`)
    A tabulated curve of ``U_t / U_ref`` against averaging time ``t``,
    interpolated linearly in ``ln t``. The conversion ratio is independent of
    speed and height. No extrapolation outside the tabulated range.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Mapping, Protocol, Sequence

from digitalmodel.common import validate
from digitalmodel.wind.sources import Source, SourcedValue, as_number, positive_number
from digitalmodel.wind.table import ResultsTable

#: The averaging periods named in issue #4974, in seconds (definitions, not code values).
STANDARD_PERIODS: Mapping[str, float] = {
    "3 s": 3.0,
    "10 s": 10.0,
    "30 s": 30.0,
    "1 min": 60.0,
    "10 min": 600.0,
    "1 h": 3600.0,
}


def period_seconds(period: float | str) -> float:
    """Accept seconds or one of the :data:`STANDARD_PERIODS` labels.

    Seconds must be a finite, positive Python or NumPy real scalar; booleans,
    ``None``, complex, date and time values and masked entries raise
    :class:`ValueError`. Text must be one of the labels.
    """
    if isinstance(period, str):
        try:
            return STANDARD_PERIODS[period]
        except KeyError as exc:
            raise ValueError(f"unknown averaging period label {period!r}") from exc
    try:
        return validate.positive("averaging period", period)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _unwrap(value: object) -> object:
    return value.require() if isinstance(value, SourcedValue) else value


class ConversionModel(Protocol):
    name: str
    source: Source | None

    def convert(self, speed: float, t_from: float | str, t_to: float | str, z: float) -> float:
        ...


@dataclass(frozen=True)
class FroyaTypeModel:
    """Speed- and height-dependent offshore conversion (form in module docstring)."""

    name: str
    z_ref: float
    t_ref: float
    a: float
    c0: float
    c1: float
    c2: float
    i0: float
    i1: float
    i2: float
    source: Source | None = None
    restricted_height: float | None = None

    @classmethod
    def from_mapping(cls, name: str, coefficients: Mapping[str, float] | SourcedValue,
                     source: Source | None = None) -> "FroyaTypeModel":
        if isinstance(coefficients, SourcedValue):
            source = coefficients.source
            coefficients = coefficients.require()
        keys = ("z_ref", "t_ref", "a", "c0", "c1", "c2", "i0", "i1", "i2")
        missing = [k for k in keys if k not in coefficients]
        if missing:
            raise ValueError(f"{name}: coefficients missing {missing}")
        return cls(name=name, source=source, restricted_height=coefficients.get("restricted_height"),
                   **{k: float(coefficients[k]) for k in keys})

    def __post_init__(self) -> None:
        if self.z_ref <= 0.0 or self.t_ref <= 0.0:
            raise ValueError("z_ref and t_ref must be positive")
        if self.restricted_height is not None:
            object.__setattr__(self, "restricted_height",
                               validate.positive("restricted height", self.restricted_height))

    def checked_height(self, z: float) -> float:
        """Validate the height and snap roundoff to the registered restriction."""
        z = positive_number(z, "height")
        if self.restricted_height is not None:
            if not math.isclose(z, self.restricted_height, rel_tol=1e-9):
                raise ValueError("source conversion is confirmed only at its restricted height")
            z = self.restricted_height
        return z

    def speed(self, u0: float, t: float | str, z: float) -> float:
        """U(t, z) from the reference speed U0.

        Domain: ``u0`` finite and non-negative (m/s), ``z`` finite and positive
        (m), ``t`` a :data:`STANDARD_PERIODS` label or finite positive seconds.
        ``u0`` and ``z`` may be :class:`SourcedValue`. Booleans, complex, None,
        dates, masked values and numeric text are refused with :class:`ValueError`.
        With a ``restricted_height``, ``z`` must equal it within
        ``math.isclose(rel_tol=1e-9)`` (so 10 m built from 100 steps of 0.1 m
        counts as 10 m) and is then taken as the restricted height.
        """
        try:
            u0 = validate.non_negative("reference speed", _unwrap(u0))
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        t_s = period_seconds(t)
        z = self.checked_height(z)
        c = self.c0 * (1.0 + self.c1 * u0) ** self.c2
        intensity = self.i0 * (1.0 + self.i1 * u0) * (z / self.z_ref) ** (-self.i2)
        profile = 1.0 + c * math.log(z / self.z_ref)
        gust = 1.0 - self.a * intensity * math.log(t_s / self.t_ref)
        if profile <= 0.0 or gust <= 0.0:
            raise ValueError("outside the range where the model gives a positive speed")
        return u0 * profile * gust

    def _speed_or_none(self, u0: float, t: float | str, z: float) -> float | None:
        try:
            return self.speed(u0, t, z)
        except ValueError:
            return None

    def _rising_branch_end(self, t: float | str, z: float, target: float) -> float:
        """Upper end of a bracket on the rising branch of ``U(U0)`` that reaches ``target``.

        For ``t > t_ref`` the gust term ``1 - a I_U ln(t/t_ref)`` falls as ``U0``
        rises when ``i1 > 0``, so ``U(U0)`` can peak and then fall or leave the
        valid domain. Doubling ``U0`` past that peak would skip the root on the
        rising branch. The bracket grows by doubling while ``U`` still rises;
        once it stops rising, a golden-section search locates the peak. A target
        above the peak has no reference speed for this period and height.
        """
        prev2, prev, u_prev = 0.0, 0.0, 0.0
        hi = max(target, 1.0)
        for _ in range(64):  # bounded: the 1e4 guard ends it after about 14 doublings
            u_hi = self._speed_or_none(hi, t, z)
            if u_hi is None or u_hi <= u_prev:
                break  # U stopped rising: the peak lies in (prev2, hi)
            if u_hi >= target:
                return hi
            prev2, prev, u_prev = prev, hi, u_hi
            hi *= 2.0
            if not hi <= 1e4:  # also true for NaN
                raise ValueError("no reference speed found below 1e4 m/s")
        else:
            raise ValueError("no reference speed found below 1e4 m/s")

        def f(u: float) -> float:
            value = self._speed_or_none(u, t, z)
            return -math.inf if value is None else value

        lo, up = prev2, hi
        g = 0.5 * (math.sqrt(5.0) - 1.0)
        x1, x2 = up - g * (up - lo), lo + g * (up - lo)
        f1, f2 = f(x1), f(x2)
        for _ in range(200):
            if up - lo <= 1e-12 * max(1.0, up):
                break
            if f1 < f2:
                lo, x1, f1 = x1, x2, f2
                x2 = lo + g * (up - lo)
                f2 = f(x2)
            else:
                up, x2, f2 = x2, x1, f1
                x1 = up - g * (up - lo)
                f1 = f(x1)
        peak_u0, peak = (x1, f1) if f1 >= f2 else (x2, f2)
        if peak < target:
            raise ValueError(
                f"{self.name}: {target:g} m/s exceeds the largest speed the model gives for "
                f"{period_seconds(t):g} s at {z:g} m ({peak:.4g} m/s at U0 = {peak_u0:.4g} m/s)"
            )
        return peak_u0

    def reference_speed(self, speed: float, t: float | str, z: float) -> float:
        """Invert :meth:`speed` for U0 by bisection on the rising branch of ``U(U0)``."""
        speed = as_number(speed, "speed")
        z = as_number(z, "height")
        if speed < 0.0:
            raise ValueError("speed must be non-negative")
        if speed == 0.0:
            return 0.0
        lo, hi = 0.0, self._rising_branch_end(t, z, speed)
        for _ in range(200):
            mid = 0.5 * (lo + hi)
            if self.speed(mid, t, z) < speed:
                lo = mid
            else:
                hi = mid
            if hi - lo <= 1e-12 * max(1.0, hi):
                break
        return 0.5 * (lo + hi)

    def convert(self, speed: float, t_from: float | str, t_to: float | str, z: float) -> float:
        return self.speed(self.reference_speed(speed, t_from, z), t_to, z)


@dataclass(frozen=True)
class GustCurveModel:
    """Tabulated ``U_t / U_ref`` against ``t`` (Durst-type curve)."""

    name: str
    points: Sequence[tuple[float, float]]
    source: Source | None = None
    _ln_t: tuple[float, ...] = field(init=False, repr=False)
    _ratio: tuple[float, ...] = field(init=False, repr=False)

    @classmethod
    def from_sourced(cls, name: str, curve: SourcedValue) -> "GustCurveModel":
        return cls(name=name, points=[tuple(p) for p in curve.require()], source=curve.source)

    def __post_init__(self) -> None:
        pts = sorted((float(t), float(r)) for t, r in self.points)
        if len(pts) < 2:
            raise ValueError("a gust curve needs at least two points")
        if any(t <= 0.0 or r <= 0.0 for t, r in pts):
            raise ValueError("gust curve times and ratios must be positive")
        if len({t for t, _ in pts}) != len(pts):
            raise ValueError("gust curve times must be distinct")
        object.__setattr__(self, "_ln_t", tuple(math.log(t) for t, _ in pts))
        object.__setattr__(self, "_ratio", tuple(r for _, r in pts))

    def ratio(self, t: float | str) -> float:
        x = math.log(period_seconds(t))
        xs, ys = self._ln_t, self._ratio
        if x < xs[0] - 1e-12 or x > xs[-1] + 1e-12:
            raise ValueError(
                f"{self.name}: averaging period {math.exp(x):g} s is outside the tabulated "
                f"range {math.exp(xs[0]):g}-{math.exp(xs[-1]):g} s"
            )
        for k in range(1, len(xs)):
            if x <= xs[k] + 1e-12:
                w = (x - xs[k - 1]) / (xs[k] - xs[k - 1])
                return ys[k - 1] + w * (ys[k] - ys[k - 1])
        return ys[-1]

    def convert(self, speed: float, t_from: float | str, t_to: float | str, z: float = 10.0) -> float:
        return as_number(speed, "speed") * self.ratio(t_to) / self.ratio(t_from)


def compare_conversions(
    speed: float,
    t_from: float | str,
    z: float,
    models: Sequence[ConversionModel],
    targets: Sequence[float | str] = tuple(STANDARD_PERIODS),
) -> ResultsTable:
    """Convert one speed to every target period by every model.

    One row per model, one column per target period; the table's spread gives
    the max/min across models for each period.
    """
    speed = as_number(speed, "speed")
    if not models:
        raise ValueError("at least one model is required")
    columns = [t if isinstance(t, str) else f"{float(t):g} s" for t in targets]
    rows = []
    for model in models:
        row: dict[str, object] = {"model": model.name}
        for label, target in zip(columns, targets):
            row[label] = model.convert(speed, t_from, target, z)
        row["source"] = model.source.cite() if model.source else "caller input"
        rows.append(row)
    return ResultsTable(label="model", columns=[*columns, "source"], rows=rows)
