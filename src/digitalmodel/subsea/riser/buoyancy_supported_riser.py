"""Buoyancy-supported riser: tether reaction on a subsurface buoy from prescribed loads.

Planar static force balance (x horizontal, z upward) on a tethered subsurface
buoy. The buoy carries a net uplift ``U`` (N, upward) and attachment loads
``(Fx, Fz)`` (N, force on the buoy) from steel catenary risers and jumpers. The
tether force on the buoy closes the polygon (first equilibrium condition,
OpenStax University Physics Volume 1, 2016, section 12.1, equations 12.2 and
12.3)::

    tether force on buoy = (-sum Fx, -(U + sum Fz))

A tether carries tension only, so ``U + sum Fz`` must be positive; otherwise the
tether is slack and no tension or inclination is reported. Inclination is
measured from the vertical.

The SCR and jumper functions supply inextensible catenary loads for the
worked configuration builder. Dynamic response, tether fatigue and
installation sequence loads are not established. Limits are caller inputs.
"""

from __future__ import annotations

import math
import sys
from dataclasses import asdict, dataclass
from typing import Sequence

from digitalmodel.common.limits import within_limit


@dataclass(frozen=True)
class AttachmentLoad:
    """Force applied to the buoy by one riser or jumper, N; z positive upward."""

    name: str
    fx_n: float
    fz_n: float


@dataclass(frozen=True)
class TetherReaction:
    """Aggregate tether reaction; ``tension_n`` is None when the tether is slack."""

    uplift_n: float
    sum_fx_n: float
    sum_fz_n: float
    tether_fx_n: float
    tether_fz_n: float
    slack: bool
    tension_n: float | None
    inclination_deg: float | None
    tension_ratio: float | None
    closure_residual: float


def net_uplift_from_volume(
    displaced_volume_m3: float,
    buoy_mass_kg: float,
    water_density_kg_m3: float,
    gravity_m_s2: float,
) -> float:
    """Net uplift, N: (rho V - m) g. Raises ValueError if it is not positive."""
    for label, value in (
        ("displaced volume", displaced_volume_m3),
        ("water density", water_density_kg_m3),
        ("gravity", gravity_m_s2),
    ):
        if not (math.isfinite(value) and value > 0.0):
            raise ValueError(f"{label} must be positive and finite, got {value}")
    if not (math.isfinite(buoy_mass_kg) and buoy_mass_kg >= 0.0):
        raise ValueError(f"buoy mass must be non-negative and finite, got {buoy_mass_kg}")
    uplift = (water_density_kg_m3 * displaced_volume_m3 - buoy_mass_kg) * gravity_m_s2
    if not (math.isfinite(uplift) and uplift > 0.0):
        raise ValueError(f"net uplift must be positive and finite, got {uplift} N")
    return uplift


def tether_reaction(uplift_n: float, loads: Sequence[AttachmentLoad]) -> TetherReaction:
    """Close the force polygon on the buoy for the supplied uplift and loads."""
    if not (math.isfinite(uplift_n) and uplift_n > 0.0):
        raise ValueError(f"net uplift must be positive and finite, got {uplift_n} N")
    loads = tuple(loads)  # iterated several times; a one-shot iterator would drop loads
    names =[load.name for load in loads]
    if len(set(names)) != len(names):
        raise ValueError("attachment load names must be unique")
    for load in loads:
        if not (math.isfinite(load.fx_n) and math.isfinite(load.fz_n)):
            raise ValueError(f"{load.name}: attachment loads must be finite")
    sum_fx = math.fsum(load.fx_n for load in loads)
    sum_fz = math.fsum(load.fz_n for load in loads)
    rx, rz = -sum_fx, uplift_n + sum_fz  # rz > 0 means the tether pulls downward
    residual_x = math.fsum([sum_fx, rx])
    residual_z = math.fsum([uplift_n, sum_fz, -rz])
    scale = uplift_n + math.fsum(abs(load.fx_n) + abs(load.fz_n) for load in loads)
    slack = rz <= 0.0
    tension = None if slack else math.hypot(rx, rz)
    return TetherReaction(
        uplift_n=uplift_n,
        sum_fx_n=sum_fx,
        sum_fz_n=sum_fz,
        tether_fx_n=rx,
        tether_fz_n=-rz,
        slack=slack,
        tension_n=tension,
        inclination_deg=None if slack else math.degrees(math.atan2(abs(rx), rz)),
        tension_ratio=None if tension is None else tension / uplift_n,
        closure_residual=math.hypot(residual_x, residual_z) / scale,
    )


def _case(
    label: str, reaction: TetherReaction, min_ratio: float, max_angle: float
) -> dict:
    ratio, angle = reaction.tension_ratio, reaction.inclination_deg
    return {
        "case": label,
        "tension_n": reaction.tension_n,
        "tension_ratio": ratio,
        "tension_status": "pass"
        if ratio is not None and within_limit(min_ratio, ratio)
        else "fail",
        "tension_criterion": f"tension positive and tension / uplift >= {min_ratio} (supplied, assumed)",
        "inclination_deg": angle,
        "inclination_status": (
            "not established"
            if angle is None
            else ("pass" if within_limit(angle, max_angle) else "fail")
        ),
        "inclination_criterion": f"inclination from vertical <= {max_angle} deg (supplied, assumed)",
        "closure_residual": reaction.closure_residual,
    }


def screen_tether_cases(
    uplift_n: float,
    loads: Sequence[AttachmentLoad],
    *,
    min_tension_ratio: float,
    max_inclination_deg: float,
) -> list[dict]:
    """Screen the intact case and each case with one attachment removed."""
    if not (0.0 < min_tension_ratio and math.isfinite(min_tension_ratio)):
        raise ValueError("tension ratio limit must be positive and finite")
    if not 0.0 < max_inclination_deg < 90.0:
        raise ValueError("inclination limit must lie between 0 and 90 deg")
    loads = tuple(loads)
    cases = [
        _case(
            "intact",
            tether_reaction(uplift_n, loads),
            min_tension_ratio,
            max_inclination_deg,
        )
    ]
    for index, removed in enumerate(loads):
        remaining = [load for i, load in enumerate(loads) if i != index]
        reaction = tether_reaction(uplift_n, remaining)
        cases.append(
            _case(
                f"{removed.name} removed",
                reaction,
                min_tension_ratio,
                max_inclination_deg,
            )
        )
    return cases


def _change(value: float | None, base: float | None) -> float | None:
    if value is None or base is None or base == 0.0:
        return None  # not established: no base value to compare against
    return 100.0 * (value / base - 1.0)


def uplift_sensitivity(
    uplift_n: float, loads: Sequence[AttachmentLoad], fraction: float = 0.10
) -> list[dict]:
    """Tension and inclination at uplift x (1 - f, 1, 1 + f), percentage change against base."""
    if not 0.0 < fraction < 1.0:
        raise ValueError("sensitivity fraction must lie between 0 and 1")
    loads = tuple(loads)
    base =tether_reaction(uplift_n, loads)
    rows = []
    for factor in (1.0 - fraction, 1.0, 1.0 + fraction):
        reaction = tether_reaction(uplift_n * factor, loads)
        rows.append(
            {
                "uplift_factor": round(factor, 12),
                "uplift_n": reaction.uplift_n,
                "tension_n": reaction.tension_n,
                "inclination_deg": reaction.inclination_deg,
                "tension_change_percent": _change(reaction.tension_n, base.tension_n),
                "inclination_change_percent": _change(
                    reaction.inclination_deg, base.inclination_deg
                ),
            }
        )
    return rows


def scr_load(height_m: float, weight_n_m: float, angle_deg: float):
    """SCR on the left with horizontal touchdown and departure from vertical."""
    if not all(math.isfinite(v) and v > 0 for v in (height_m, weight_n_m, angle_deg)) or angle_deg >= 90:
        raise ValueError("require positive height, weight and angle below 90 degrees")
    angle = math.radians(angle_deg)
    # T-H=wz with H=T sin(angle). Avoid cancellation near horizontal.
    tension = weight_n_m*height_m*(1+math.sin(angle))/math.cos(angle)**2
    return AttachmentLoad("SCR", -tension*math.sin(angle), -tension*math.cos(angle)), tension


def jumper_load(span_m: float, rise_m: float, length_m: float, weight_n_m: float):
    """Force on the lower endpoint and minimum radius on the finite cable."""
    from scipy.optimize import brentq

    if not all(math.isfinite(v) and v > 0 for v in (span_m, length_m, weight_n_m)):
        raise ValueError("positive finite span, length and weight required")
    if not 0 <= rise_m < length_m or length_m <= math.hypot(span_m, rise_m):
        raise ValueError("jumper must have slack and nonnegative rise")
    target = math.sqrt((length_m-rise_m)*(length_m+rise_m))/span_m

    def residual(u):
        return math.sinh(u)/u-target if u else 1-target

    u = brentq(residual, 0, 700, xtol=1e-14)
    a = span_m/(2*u)
    left = math.atanh(rise_m/length_m)-u
    force = AttachmentLoad("jumper", weight_n_m*a, weight_n_m*a*math.sinh(left))
    return force, a*math.cosh(max(0, left))**2


def solve_equilibrium(c: dict, removed: int, factor: float) -> dict:
    """Solve the #3950 planar worked case at a specified uplift factor.

    The tether rotates about a fixed foundation. SCR departure is measured
    from vertical, with sliding touchdown. All jumpers remain attached.
    Signed margins use assumed limits. Positive values mean spare capacity.
    See digitalmodel, Subsurface buoy equilibrium (b64bea4f5), Tables 1–3.
    """
    if not isinstance(c, dict):
        raise ValueError("configuration must be a mapping")
    for key in (
        "depth_m", "buoy_depth_m", "uplift_n", "scr_weight_n_m", "departure_deg",
        "host_x_m", "jumper_length_m", "jumper_weight_n_m", "min_ratio",
        "max_angle_deg", "allowable_scr_n", "min_radius_m", "uplift_factor",
    ):
        value = factor if key == "uplift_factor" else c.get(key)
        if type(value) not in (float, int) or not 0 < value <= sys.float_info.max:
            raise ValueError(f"{key} must be positive and finite")
    for key in ("riser_count", "jumper_count"):
        if type(c.get(key)) is not int or not 1 <= c[key] <= sys.float_info.max:
            raise ValueError(f"{key} must be a positive integer")
    if type(removed) is not int or removed not in (0, 1) or removed >= c["riser_count"]:
        raise ValueError("removed must be 0 or 1 with at least one SCR remaining")
    if c["buoy_depth_m"] >= c["depth_m"]:
        raise ValueError("buoy_depth_m must be less than depth_m")
    if c["min_ratio"] > 1 or c["max_angle_deg"] >= 90 or c["departure_deg"] >= 90:
        raise ValueError("require min_ratio <= 1 and max_angle_deg and departure_deg < 90")
    try:
        result = _solve_equilibrium(c, removed, factor)
    except ArithmeticError as exc:
        raise ValueError("equilibrium outside supported numeric range") from exc
    quantities = [v for key, v in result.items() if key != "margins"]
    if not all(math.isfinite(v) for v in (*result["margins"].values(), *quantities)):
        raise ValueError("non-finite equilibrium result")
    return result


def _solve_equilibrium(c, removed, factor):
    from scipy.optimize import brentq

    length = c["depth_m"] - c["buoy_depth_m"]
    uplift = c["uplift_n"] * factor

    def forces(x):
        h = math.sqrt(length**2-x*x)
        scr, tension = scr_load(h, c["scr_weight_n_m"], c["departure_deg"])
        jumper, radius = jumper_load(c["host_x_m"]-x, c["depth_m"]-h,
                                     c["jumper_length_m"], c["jumper_weight_n_m"])
        # Aggregate identical attachments without allocating one object per line.
        loads = [
            AttachmentLoad(line.name, count * line.fx_n, count * line.fz_n)
            for line, count in ((scr, c["riser_count"] - removed), (jumper, c["jumper_count"]))
        ]
        return tether_reaction(uplift, loads), tension, radius, jumper

    def residual(x):
        r, _, _, _ = forces(x)
        return r.sum_fx_n - (uplift+r.sum_fz_n)*x/math.sqrt(length**2-x*x)

    # Find a sign change from the vertical position without crossing a taut jumper.
    initial = residual(0)
    x = 0.0
    if initial != 0:
        direction = math.copysign(1, initial)
        # Only motion toward the host shortens the horizontal span to zero.
        bound = min(length, c["host_x_m"]) if direction > 0 else length
        step = bound / 100
        distance = 0.0
        while True:
            # Approach the open tether/span limit or the first taut chord
            # without stepping over a root in the last interval.
            probe = min(distance + step, (distance + bound) / 2)
            if not distance < probe < bound:
                raise ValueError("no equilibrium bracket in the suspended span")
            trial = direction * probe
            rise = c["depth_m"] - math.sqrt(length**2 - trial**2)
            if math.hypot(c["host_x_m"] - trial, rise) >= c["jumper_length_m"]:
                bound = probe
                continue
            if direction * residual(trial) <= 0:
                x = brentq(residual, *sorted((0, trial)))
                break
            distance = probe
    r, scr, radius, jumper = forces(x)
    if r.slack or abs(residual(x)) > 1e-9*uplift:
        raise ValueError("no taut closed equilibrium")
    # The inextensible jumper must stay suspended even after the buoy moves.
    height = math.sqrt(length**2 - x*x)
    if jumper.fz_n < 0:
        sag = (math.hypot(jumper.fx_n, jumper.fz_n) - jumper.fx_n) / c["jumper_weight_n_m"]
        if sag >= height:
            raise ValueError("jumper contacts seabed")
    margins = dict(tension_ratio=r.tension_ratio-c["min_ratio"],
                   angle_deg=c["max_angle_deg"]-r.inclination_deg,
                   scr_n=c["allowable_scr_n"]-scr, radius_m=radius-c["min_radius_m"])
    return dict(**asdict(r), offset_m=x, scr_n=scr, radius_m=radius, removed=removed,
                uplift_factor=factor, scr_ratio=scr/c["allowable_scr_n"], margins=margins)
