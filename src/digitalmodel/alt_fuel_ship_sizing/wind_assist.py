# ABOUTME: Wind-assist integration: user-supplied thrust matrix (thrust vs true
# ABOUTME: wind speed/angle) applied over a route wind rose -> power/fuel saving.
"""Wind-assist propulsion integration (concept-design screening).

A wind-assist device (rotor, rigid wingsail, DynaRig, ...) is characterised
by a *thrust matrix*: net thrust along the ship track [kN] tabulated
against true wind speed [m/s] and true wind angle off the bow [deg,
0..180]. The matrix is a user input (vendor polar or model-test data); this
module only applies it.

Per wind-rose bin the equivalent shaft-power saving is::

    dP_shaft [kW] = T [kN] * V_ship [m/s] / eta_D

where ``T * V_ship`` is the effective (towrope) power delivered by the
device and ``eta_D`` is the quasi-propulsive coefficient of the
conventional propulsion chain the thrust displaces (a kW of towrope power
replaces ``1/eta_D`` kW of shaft power). The saving in each bin is capped
at the required shaft power (the device cannot drive the demand negative
at fixed speed). The expected saving is the probability-weighted mean over
the rose; probability mass not covered by the rose is treated as calm (no
thrust).

Interpolation: bilinear inside the matrix. True wind angle is folded into
[0, 180] (port/starboard symmetry) and clamped to the tabulated range.
True wind speed above the tabulated maximum is clamped to the edge row
(devices are sheeted out / depowered); below the tabulated minimum the
edge-row thrust is scaled by ``(tws / tws_min)**2`` (aerodynamic force
scales with dynamic pressure), reaching zero in a calm.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from math import fsum

from digitalmodel.alt_fuel_ship_sizing.constants import KNOT_MPS
from digitalmodel.common import validate


def _finite(name: str, value: float) -> float:
    """Accept finite real scalars and preserve this API's ValueError contract."""
    try:
        return validate.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _vector(name: str, values) -> tuple[float, ...]:
    """Copy a one-dimensional list or tuple of finite reals."""
    if not isinstance(values, (list, tuple)):
        raise ValueError(f"{name} must be a list or tuple")
    numbers = validate.finite_values(name, values)
    if numbers.ndim != 1:
        raise ValueError(f"{name} must be one-dimensional")
    return tuple(numbers.tolist())


@dataclass(frozen=True)
class ThrustMatrix:
    """Finite thrust [kN] on increasing speed [m/s >= 0] and angle [0..180°] axes.

    A sail matrix records its finite nonnegative ship speed in m/s. Generic
    thrust tables have no speed tag.
    """

    tws_mps: tuple[float, ...]
    twa_deg: tuple[float, ...]
    thrust_kn: tuple[tuple[float, ...], ...]  # [i_tws][j_twa]
    ship_speed_mps: float | None = None  # set for matrices derived from a sail polar

    def __post_init__(self) -> None:
        if self.ship_speed_mps is not None:
            speed = _finite("ship_speed_mps", self.ship_speed_mps)
            if speed < 0:
                raise ValueError("ship_speed_mps must be non-negative")
            object.__setattr__(self, "ship_speed_mps", speed)
        # Copy even direct list inputs so later edits cannot invalidate the grid.
        object.__setattr__(self, "tws_mps", _vector("tws_mps", self.tws_mps))
        object.__setattr__(self, "twa_deg", _vector("twa_deg", self.twa_deg))
        if not isinstance(self.thrust_kn, (list, tuple)):
            raise ValueError("thrust_kn must contain rows")
        rows = tuple(_vector("thrust_kn", row) for row in self.thrust_kn)
        object.__setattr__(self, "thrust_kn", rows)
        if len(self.tws_mps) < 2 or len(self.twa_deg) < 2:
            raise ValueError("ThrustMatrix needs at least 2 tws and 2 twa points")
        if any(b <= a for a, b in zip(self.tws_mps, self.tws_mps[1:])):
            raise ValueError("ThrustMatrix.tws_mps must be strictly increasing")
        if any(b <= a for a, b in zip(self.twa_deg, self.twa_deg[1:])):
            raise ValueError("ThrustMatrix.twa_deg must be strictly increasing")
        if self.tws_mps[0] < 0.0:
            raise ValueError("ThrustMatrix.tws_mps must be non-negative")
        if self.twa_deg[0] < 0.0 or self.twa_deg[-1] > 180.0:
            raise ValueError("ThrustMatrix.twa_deg must lie in [0, 180]")
        if len(self.thrust_kn) != len(self.tws_mps) or any(
            len(row) != len(self.twa_deg) for row in self.thrust_kn
        ):
            raise ValueError(
                "ThrustMatrix.thrust_kn shape must be (len(tws_mps), len(twa_deg))"
            )

        if self.tws_mps[0] == 0.0 and any(t > 0 for t in rows[0]):
            raise ValueError("thrust_kn cannot give propulsion credit in calm wind")

    @staticmethod
    def from_lists(
        tws_mps: list[float], twa_deg: list[float], thrust_kn: list[list[float]]
    ) -> "ThrustMatrix":
        return ThrustMatrix(tws_mps, twa_deg, thrust_kn)


@dataclass(frozen=True)
class WindRoseBin:
    """One route wind-rose bin: true wind seen by the ship, with probability."""

    tws_mps: float
    twa_deg: float
    probability: float

    def __post_init__(self) -> None:
        for name in ("tws_mps", "twa_deg", "probability"):
            object.__setattr__(self, name, _finite(name, getattr(self, name)))
        if self.tws_mps < 0.0:
            raise ValueError("WindRoseBin.tws_mps must be non-negative")
        if not 0.0 <= self.probability <= 1.0:
            raise ValueError("WindRoseBin.probability must be in [0, 1]")


@dataclass(frozen=True)
class WindAssistBinResult:
    tws_mps: float
    twa_deg: float
    probability: float
    thrust_kn: float
    power_saving_kw: float


@dataclass(frozen=True)
class WindAssistResult:
    expected_power_saving_kw: float
    saving_fraction: float
    effective_shaft_power_kw: float
    required_shaft_power_kw: float
    bins: list[WindAssistBinResult] = field(default_factory=list)


def fold_twa_deg(twa_deg: float) -> float:
    """Fold any wind angle to [0, 180] using port/starboard symmetry."""
    angle = abs(_finite("twa_deg", twa_deg)) % 360.0
    return 360.0 - angle if angle > 180.0 else angle


def interpolate_thrust(matrix: ThrustMatrix, tws_mps: float, twa_deg: float) -> float:
    """Bilinear thrust lookup with the edge handling documented above."""
    if not isinstance(matrix, ThrustMatrix):
        raise ValueError("matrix must be a ThrustMatrix")
    tws_mps = _finite("tws_mps", tws_mps)
    if tws_mps < 0.0:
        raise ValueError("tws_mps must be non-negative")
    twa = min(max(fold_twa_deg(twa_deg), matrix.twa_deg[0]), matrix.twa_deg[-1])

    scale = 1.0
    tws = tws_mps
    if tws <= matrix.tws_mps[0]:
        low = matrix.tws_mps[0]
        scale = (tws / low) ** 2 if low > 0.0 else 1.0
        tws = low
    elif tws >= matrix.tws_mps[-1]:
        tws = matrix.tws_mps[-1]

    i = _bracket(matrix.tws_mps, tws)
    j = _bracket(matrix.twa_deg, twa)
    t0, t1 = matrix.tws_mps[i], matrix.tws_mps[i + 1]
    a0, a1 = matrix.twa_deg[j], matrix.twa_deg[j + 1]
    ft = (tws - t0) / (t1 - t0)
    fa = (twa - a0) / (a1 - a0)
    z00 = matrix.thrust_kn[i][j]
    z01 = matrix.thrust_kn[i][j + 1]
    z10 = matrix.thrust_kn[i + 1][j]
    z11 = matrix.thrust_kn[i + 1][j + 1]
    value = (
        z00 * (1.0 - ft) * (1.0 - fa)
        + z10 * ft * (1.0 - fa)
        + z01 * (1.0 - ft) * fa
        + z11 * ft * fa
    )
    return _finite("interpolated thrust_kn", scale * value)


def _bracket(grid: tuple[float, ...], value: float) -> int:
    """Index i with grid[i] <= value <= grid[i+1] (value already clamped)."""
    for i in range(len(grid) - 2, -1, -1):
        if value >= grid[i]:
            return i
    return 0


def wind_assist_saving(
    matrix: ThrustMatrix,
    wind_rose: list[WindRoseBin],
    ship_speed_kn: float,
    required_shaft_power_kw: float,
    propulsive_efficiency: float,
    probability_tolerance: float = 1e-6,
) -> WindAssistResult:
    """Expected saving against positive shaft demand at fixed speed.

    Supply a ThrustMatrix, a nonempty sequence of WindRoseBin records, finite
    positive speed and power, efficiency in (0, 1] and tolerance in [0, 1e-6].
    A sail matrix must match the converted speed to floating-point roundoff
    or give that conversion rounded to three decimal places in m/s.
    Probability tolerance can tighten the default rounding allowance (1e-6).
    Normalise only a tolerated excess above one. Missing mass remains calm.
    Speed conversion follows NIST SP 811 (2008), Appendix B.8, knot.
    """
    if not isinstance(matrix, ThrustMatrix):
        raise ValueError("matrix must be a ThrustMatrix")
    ship_speed_kn = _finite("ship_speed_kn", ship_speed_kn)
    required_shaft_power_kw = _finite("required_shaft_power_kw", required_shaft_power_kw)
    propulsive_efficiency = _finite("propulsive_efficiency", propulsive_efficiency)
    probability_tolerance = _finite("probability_tolerance", probability_tolerance)
    if not 0.0 <= probability_tolerance <= 1e-6:
        raise ValueError("probability_tolerance must be in [0, 1e-6]")
    if ship_speed_kn <= 0.0:
        raise ValueError("ship_speed_kn must be positive")
    if required_shaft_power_kw <= 0.0:
        raise ValueError("required_shaft_power_kw must be positive")
    if not 0.0 < propulsive_efficiency <= 1.0:
        raise ValueError("propulsive_efficiency must be in (0, 1]")
    if not isinstance(wind_rose, (list, tuple)) or not wind_rose or not all(
        isinstance(item, WindRoseBin) for item in wind_rose
    ):
        raise ValueError("wind_rose must contain WindRoseBin records")
    total_probability = fsum(b.probability for b in wind_rose)
    if total_probability > 1.0 + probability_tolerance:
        raise ValueError(
            f"wind_rose probabilities sum to {total_probability:.12g} > 1"
        )

    speed_mps = ship_speed_kn * KNOT_MPS
    if matrix.ship_speed_mps is not None:
        # One ulp covers multiplying by 1852 before dividing by 3600.
        exact = abs(matrix.ship_speed_mps - speed_mps) <= math.ulp(speed_mps)
        rounded = matrix.ship_speed_mps == round(speed_mps, 3)
        if matrix.ship_speed_mps == 0 or not (exact or rounded):
            raise ValueError("sail thrust matrix was generated for a different ship speed")
    bins: list[WindAssistBinResult] = []
    divisor = max(1.0, total_probability)
    for item in wind_rose:
        thrust = interpolate_thrust(matrix, item.tws_mps, item.twa_deg)
        thrust = max(thrust, 0.0)  # drag-dominated bins give no propulsion credit
        saving = thrust * speed_mps / propulsive_efficiency
        saving = min(_finite("power_saving_kw", saving), required_shaft_power_kw)
        bins.append(
            WindAssistBinResult(
                tws_mps=item.tws_mps,
                twa_deg=item.twa_deg,
                probability=item.probability / divisor,
                thrust_kn=thrust,
                power_saving_kw=saving,
            )
        )

    # Normalised weights can still sum to one plus a rounding error.
    expected = min(
        fsum(b.probability * b.power_saving_kw for b in bins), required_shaft_power_kw
    )
    fraction = expected / required_shaft_power_kw
    return WindAssistResult(
        expected_power_saving_kw=expected,
        saving_fraction=fraction,
        effective_shaft_power_kw=required_shaft_power_kw - expected,
        required_shaft_power_kw=required_shaft_power_kw,
        bins=bins,
    )
