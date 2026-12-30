"""Coupled synthetic patch test. Geometry and derivation in patch_test_example.md."""

from dataclasses import dataclass
from math import fsum, hypot, radians, tan
from statistics import fmean

from digitalmodel.common import validate

from .patch_test import (
    ReciprocalSwaths,
    correct_roll,
    estimate_latency,
    estimate_pitch,
    estimate_roll,
    estimate_yaw,
    synthetic_roll_swaths,
)

# IHO S-44 ed. 6.2.0 (October 2024), Table 1, depth TVU (a in m, b dimensionless).
# https://iho.int/uploads/user/pubs/standards/s-44/S-44_Edition_6.2.0_adopted.pdf
_TVU = {
    "Exclusive": (0.15, 0.0075),
    "Special": (0.25, 0.0075),
    "1a": (0.5, 0.013),
    "1b": (0.5, 0.013),
    "2": (1.0, 0.023),
}


def _finite(value, name):
    try:
        return validate.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _positive(value, name):
    value = _finite(value, name)
    if value <= 0:
        raise ValueError(f"{name} must be positive")
    return value


def _values(values, name):
    if not isinstance(values, (tuple, list)) or not values:
        raise ValueError(f"missing {name} observations")
    return tuple(_finite(v, name) for v in values)


def _speeds(values):
    speeds = _values(values, "speeds")
    if len(speeds) != 2 or not speeds[0] > speeds[1] > 0:
        raise ValueError("provide two positive distinct speeds, faster first")
    return speeds


@dataclass(frozen=True)
class Acquisition:
    """Metadata already applied to the synthetic observations, in a common clock."""

    sensor_offset_m: tuple[float, float, float]
    sound_speed_m_s: tuple[float, ...]
    ping_s: tuple[float, ...]
    navigation_s: tuple[float, ...]
    slope: float
    roll_site_slope: float

    def validate(self) -> None:
        if len(_values(self.sensor_offset_m, "sensor offsets")) != 3:
            raise ValueError("sensor offsets require x, y and z")
        if min(_values(self.sound_speed_m_s, "sound speed")) <= 0:
            raise ValueError("sound speed must be positive")
        times = _values(self.ping_s, "ping time")
        if len(times) < 2:
            raise ValueError("missing time stamps")
        if any(a >= b for a, b in zip(times, times[1:])):
            raise ValueError("time stamps must increase strictly")
        if times != _values(self.navigation_s, "navigation time"):
            raise ValueError("time stamps are not synchronised")
        if _finite(self.slope, "slope") == 0:
            raise ValueError("pitch and latency need a slope")
        if _finite(self.roll_site_slope, "roll site slope") != 0:
            raise ValueError("roll needs a flat bottom")


@dataclass(frozen=True)
class SlopeSample:
    """Matching depth contour on fast, slow and reciprocal fast lines."""

    depth_m: float
    fast_x_m: float
    slow_x_m: float
    reverse_x_m: float


@dataclass(frozen=True)
class Feature:
    """One point target observed from an outer beam of each parallel line."""

    y_m: float
    x_m: float
    depth_m: float


@dataclass(frozen=True)
class Survey:
    acquisition: Acquisition
    depth_m: float
    speeds_m_s: tuple[float, float]
    slope_samples: tuple[SlopeSample, ...]
    flat: ReciprocalSwaths
    targets: tuple[Feature, Feature]


@dataclass(frozen=True)
class PatchResult:
    latency_s: float
    pitch_deg: float
    roll_deg: float
    yaw_deg: float
    feature_mismatch_m: float
    max_overlap_m: float
    order: str
    tvu_limit_m: float
    overlap_margin_m: float


def _tangent(angle: float, name: str) -> float:
    angle = _finite(angle, name)
    if not -90 < angle < 90:
        raise ValueError(f"{name} must lie strictly between -90 and 90 degrees")
    return tan(radians(angle))


def synthetic_survey(
    acquisition: Acquisition,
    *,
    depth_m: float,
    speeds_m_s: tuple[float, float],
    across_m: tuple[float, ...],
    roll_deg: float,
    pitch_deg: float,
    yaw_deg: float,
    latency_s: float,
    noise_m: tuple[float, ...] | None = None,
) -> Survey:
    """Inject biases into matched slope contours, reciprocal swaths and a point.

    Optional noise is a deterministic vertical perturbation to the forward
    flat swath. The survey carries observations only, without the input biases.
    """
    if not isinstance(acquisition, Acquisition):
        raise ValueError("missing acquisition metadata")
    acquisition.validate()
    depth = _positive(depth_m, "depth")
    fast, slow = _speeds(speeds_m_s)
    latency = _finite(latency_s, "latency")
    pitch = _tangent(pitch_deg, "pitch")
    roll = _tangent(roll_deg, "roll")
    yaw = _tangent(yaw_deg, "yaw")
    flat = synthetic_roll_swaths(
        _values(across_m, "across_m"), depth_m=depth, roll_deg=roll_deg,
        forward_noise_m=None if noise_m is None else _values(noise_m, "noise_m"),
    )
    left, right = min(flat.across_track_m), max(flat.across_track_m)
    if not left < 0 < right:
        raise ValueError("parallel lines must straddle the target")
    samples = []
    times = _values(acquisition.ping_s, "ping time")
    for time in times:
        x = fast * (time - times[0])
        z = _positive(depth + float(acquisition.slope) * x, "slope depth")
        samples.append(
            SlopeSample(
                z,
                _finite(x + fast * latency + z * pitch, "fast_x_m"),
                _finite(x + slow * latency + z * pitch, "slow_x_m"),
                _finite(x - fast * latency - z * pitch, "reverse_x_m"),
            )
        )

    if samples[0].depth_m == samples[-1].depth_m:
        raise ValueError("slope observations must span distinct depths")

    def target(y: float) -> Feature:
        # Point at x=0. Roll biases the measured depth, while true depth
        # sets the pitch lever. Both parallel passes run at the fast speed.
        return Feature(
            y,
            _finite(fast * latency + depth * pitch - y * yaw, "feature x_m"),
            _positive(depth + y * roll, "feature depth"),
        )

    return Survey(
        acquisition,
        depth,
        (fast, slow),
        tuple(samples),
        flat,
        (target(left), target(right)),
    )


def calibrate(survey: Survey, *, order: str) -> PatchResult:
    """Estimate latency, pitch, roll and yaw, then screen overlap at datum depth.

    Overlap is a relative diagnostic. Total survey uncertainty and S-44
    compliance are not established by a repeatability comparison.
    """
    if not isinstance(survey, Survey) or not isinstance(survey.acquisition, Acquisition):
        raise ValueError("survey requires acquisition metadata")
    survey.acquisition.validate()
    if not isinstance(order, str) or order not in _TVU:
        raise ValueError("choose S-44 order Exclusive, Special, 1a, 1b or 2")
    depth = _positive(survey.depth_m, "depth")
    fast, slow = _speeds(survey.speeds_m_s)
    samples = survey.slope_samples
    if not isinstance(samples, (tuple, list)) or len(samples) != len(survey.acquisition.ping_s):
        raise ValueError("one slope observation required per ping")
    # Use the validated floats so unsigned coordinate differences can be negative.
    rows = []
    for row in samples:
        if not isinstance(row, SlopeSample):
            raise ValueError("invalid slope observation")
        rows.append(SlopeSample(
            _positive(row.depth_m, "slope depth"),
            _finite(row.fast_x_m, "fast_x_m"),
            _finite(row.slow_x_m, "slow_x_m"),
            _finite(row.reverse_x_m, "reverse_x_m"),
        ))
    if len({row.depth_m for row in rows}) < 2:
        raise ValueError("slope observations must span distinct depths")
    if not isinstance(survey.flat, ReciprocalSwaths):
        raise ValueError("missing flat swaths")
    if not isinstance(survey.targets, (tuple, list)) or len(survey.targets) != 2:
        raise ValueError("two target observations required")
    targets = []
    for point in survey.targets:
        if not isinstance(point, Feature):
            raise ValueError("invalid target observation")
        targets.append(Feature(
            _finite(point.y_m, "feature y_m"),
            _finite(point.x_m, "feature x_m"),
            _positive(point.depth_m, "feature depth"),
        ))
    first, second = targets
    if not min(first.y_m, second.y_m) < 0 < max(first.y_m, second.y_m):
        raise ValueError("parallel lines must straddle the target")
    latency = estimate_latency(
        fmean(row.fast_x_m - row.slow_x_m for row in rows),
        first_speed_m_s=fast,
        second_speed_m_s=slow,
    )
    # Sum dx = 2 * sum(z) * tan(p) after opposite timing shifts are removed.
    pitch = estimate_pitch(
        fmean(row.fast_x_m - row.reverse_x_m for row in rows) - 2 * fast * latency,
        depth_m=fmean(row.depth_m for row in rows),
    )
    roll = estimate_roll(survey.flat).roll_deg
    corrected = correct_roll(survey.flat, roll)
    p, r = _tangent(pitch, "pitch"), _tangent(roll, "roll")

    def point_x(point: Feature) -> float:
        z = _positive(point.depth_m - point.y_m * r, "corrected feature depth")
        return point.x_m - fast * latency - z * p

    yaw = estimate_yaw(
        point_x(first) - point_x(second),
        first_across_track_m=first.y_m,
        second_across_track_m=second.y_m,
    )
    # Remove the fitted yaw term from both along-track positions.
    h = _tangent(yaw, "yaw")
    mismatch = abs(
        fsum((point_x(first), first.y_m * h, -point_x(second), -second.y_m * h))
    )
    # On a plane, an along-track registration error dx gives dz = slope * dx.
    slope = abs(float(survey.acquisition.slope))
    gaps = [
        abs(a - b) for a, b in zip(corrected.forward_depth_m, corrected.reverse_depth_m)
    ]
    for row in rows:
        shift = fast * latency + row.depth_m * p
        xs = (
            row.fast_x_m - shift,
            row.slow_x_m - slow * latency - row.depth_m * p,
            row.reverse_x_m + shift,
        )
        gaps.append(slope * (max(xs) - min(xs)))
    gaps.append(
        abs(fsum((first.depth_m, -first.y_m * r, -second.depth_m, second.y_m * r)))
    )
    overlap = _finite(max(gaps), "overlap")
    a, b = _TVU[order]
    limit = hypot(a, b * depth)
    return PatchResult(
        latency, pitch, roll, yaw, mismatch, overlap, order, limit, limit - overlap
    )
