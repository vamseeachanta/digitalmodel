"""Displacement ship resistance at subcritical speeds in uniform depth.

Rotteveel (TU Delft, 2013), pp. 24 and 28, equations 5.1 and 5.4.
ITTC 7.5-04-01-01.1 rev. 07 (2017), pp. 10, 20–21 and 69.
Zeng (TU Delft, 2019), p. 30, equation 3.1.
See docs/domains/naval_architecture/shallow-water-resistance.md for links,
the interpolation conventions and the limits of the model comparisons.
"""

from math import asin, exp, inf, nextafter, sin, sqrt, tanh

import numpy as np
from scipy.optimize import brentq

from digitalmodel.common import validate
from digitalmodel.naval_architecture.holtrop_coefficients import G

NOTICE = "Screening result. Verify with a qualified engineer before use."


def _critical_speed(depth, beam, width, area):
    """Zeng eq. 3.1 for rectangular channels. Width affects only this limit."""
    wave_speed = sqrt(G * depth)
    if width is None:
        return wave_speed
    width = validate.positive("channel_width_m", width)
    if width <= beam:
        raise ValueError("channel_width_m must exceed beam_m")
    if area is None:
        raise ValueError("channel_width_m requires midship_area_m2 for blockage")
    blockage = area / (width * depth)
    return wave_speed * (2 * sin(asin(1 - blockage) / 3)) ** 1.5


def _effective_speeds(speeds, depth, draft, sinkage, name):
    """Jiang as given in Rotteveel eq. 5.4, with downward sinkage positive."""
    z = validate.non_negative_values(name, sinkage)
    if z.shape != speeds.shape or np.any(z >= depth - draft):
        raise ValueError(f"{name} must match the curve and leave positive keel clearance")
    effective = np.sqrt((speeds**2 + 2 * G * z) / (1 - z / depth))
    if np.any(np.diff(effective) <= 0):
        raise ValueError(f"{name} must give increasing effective speeds")
    return effective


def _gap(limit, reason):
    return dict(
        status="not established", reason=reason, speed_limit_m_s=limit,
        resistance_n=None, effective_power_w=None, extra_power_w=None,
        constant_power_speed_m_s=None, speed_loss_m_s=None,
    )


def _estimate(speed, target_w, limit, low, high, resistance):
    """Evaluate at fixed speed and independently bracket the equal-power point."""
    row = _gap(limit, "")
    gaps = []
    if speed <= high:
        force = resistance(speed)
        power = force * speed
        row.update(resistance_n=force, effective_power_w=power, extra_power_w=power - target_w)
    else:
        gaps.append("deep curve ends before the equivalent speed")

    upper = min(speed, high)

    def residual(v):
        return v * resistance(v) - target_w

    if low <= upper and residual(low) <= 0 <= residual(upper):
        matched = brentq(residual, low, upper)
        row.update(constant_power_speed_m_s=matched, speed_loss_m_s=speed - matched)
    else:
        gaps.append("curve does not bracket the constant-power speed")
    return _status(row, gaps)


def _status(row, gaps):
    if not gaps:
        row["status"] = "computed"
    elif row["resistance_n"] is not None or row["speed_loss_m_s"] is not None:
        row["status"] = "partial"
    row["reason"] = ". ".join(gaps)
    return row


def _lackenby(v, target, h, bt, area, limit, deep_limit, high, deep):
    # ITTC rev. 07 p. 10 eq. 3 and p. 69 K-1. Vs is the through-water
    # trial speed. Transfer power to Vs + delta V at unchanged efficiency.
    if h < 2 * sqrt(bt) or v > limit:
        return _gap(limit, "outside ITTC 2017 p. 10 depth or speed range")
    if area is None or area / h**2 < 0.05:
        return _gap(limit, "need midship_area_m2 / depth_m² >= 0.05")

    def equivalent_speed(u):
        if u == 0:
            return 0.0
        loss = 0.1242 * (area / h**2 - 0.05) + 1 - sqrt(tanh(G * h / u**2))
        return u * (1 + loss)

    # The speed correction itself gives the equal-power speed even at
    # the last deep curve point, without extrapolating the force.
    matched = brentq(lambda u: equivalent_speed(u) - v, 0, v)
    equivalent = equivalent_speed(v)
    row = _gap(limit, "")
    gaps = []
    if matched > deep_limit:
        row.update(constant_power_speed_m_s=matched, speed_loss_m_s=v - matched)
    else:
        gaps.append("constant-power speed crosses the deep-water boundary")
    if equivalent <= high:
        power = deep(equivalent) * equivalent
        row.update(resistance_n=power / v, effective_power_w=power, extra_power_w=power - target)
    else:
        gaps.append("deep curve ends before the equivalent speed")
    return _status(row, gaps)


def shallow_water_resistance(
    *,
    deep_water_curve: list[tuple[float, float]],
    speed_m_s: float,
    beam_m: float,
    draft_m: float,
    depth_m: float,
    midship_area_m2: float | None = None,
    channel_width_m: float | None = None,
    deep_water_depth_m: float | None = None,
    deep_sinkage_m: list[float] | None = None,
    shallow_sinkage_m: list[float] | None = None,
) -> dict:
    """Compare effective power at speed and speed at the deep-water power.

    Give at least two positive (speed through water in m/s, total resistance
    in N) pairs, sorted by speed with nondecreasing resistance. For example,
    use (speed_m_s, rt_n) from computed hull_resistance_holtrop rows. Only
    interpolate within the curve. Use the same hull, loading and fluid.

    SURSIM uses beam and midship draft. Lackenby also needs immersed midship
    area. For Jiang give the deep test depth and both downward sinkages in m
    at every curve speed. Width requires midship area and only lowers critical
    speed. No bank resistance, propeller efficiency change or shaft power.
    Method limits are upper speed bounds before curve coverage is considered.
    """
    v = validate.positive("speed_m_s", speed_m_s)
    b = validate.positive("beam_m", beam_m)
    t = validate.positive("draft_m", draft_m)
    h = validate.positive("depth_m", depth_m)
    if h <= t:
        raise ValueError("depth_m must exceed draft_m")
    area = midship_area_m2
    if area is not None:
        area = validate.in_range("midship_area_m2", area, 0, b * t, low_inclusive=False)
    critical = _critical_speed(h, b, channel_width_m, area)
    curve = validate.non_negative_values("deep_water_curve", deep_water_curve)
    if curve.ndim != 2 or curve.shape[1] != 2 or len(curve) < 2 or np.any(curve == 0):
        raise ValueError("deep_water_curve needs at least two positive speed, force pairs")
    speeds, forces = curve.T
    if np.any(np.diff(speeds) <= 0) or np.any(np.diff(forces) < 0):
        raise ValueError("deep_water_curve needs increasing speeds and nondecreasing force")
    low, high = float(speeds[0]), float(speeds[-1])
    if not low <= v <= high:
        raise ValueError("speed_m_s outside deep_water_curve")

    def deep(speed):
        return float(np.interp(speed, speeds, forces))

    force = deep(v)
    target = v * force
    methods = {}
    result = dict(
        speed_m_s=v, depth_froude_number=v / sqrt(G * h), critical_speed_m_s=critical,
        deep_resistance_n=force, deep_effective_power_w=target, methods=methods,
        notice=NOTICE, limits="Displacement speeds only. Width limits speed only. No bank effects.",
    )
    # ITTC rev. 07 p. 10 eq. 2 used as a shared no-correction convention.
    deep_limit = sqrt(G * h / 2.75) if h >= 3 * sqrt(b * t) else 0.0
    deep_water = v <= deep_limit
    # Round toward the excluded side at the algebraic Frh = 1 boundary.
    at_critical = nextafter(v, inf) >= critical
    limit = min(critical, sqrt(G * h / 2))
    if at_critical or deep_water:
        for name in ("sursim", "jiang", "lackenby"):
            ceiling = limit if name == "lackenby" else critical
            if at_critical:
                methods[name] = _gap(ceiling, "at or above critical speed")
            else:
                methods[name] = dict(
                    status="deep water", reason="", speed_limit_m_s=ceiling,
                    resistance_n=force, effective_power_w=target, extra_power_w=0.0,
                    constant_power_speed_m_s=v, speed_loss_m_s=0.0,
                )
        return result

    # The no-correction convention can leave a jump in the power curve.
    # Never return a root from the other side of that boundary.
    low = max(low, nextafter(deep_limit, inf))

    # Rotteveel p. 24, eq. 5.1. The exponent uses clearance divided by draft.
    clearance = (h - t) / t
    k0 = 1 + 0.97 * exp(-2.74 * clearance)
    k1 = 0.75 * exp(-4.875 * clearance)
    ratio = 0.125 + 0.875 * (k0 + 0.4 * b / t * k1)
    methods["sursim"] = _estimate(v, target, critical, low, high, lambda u: ratio * deep(u))

    # Match effective speed on the two measured curves (Rotteveel p. 28).
    if deep_water_depth_m is None and deep_sinkage_m is None and shallow_sinkage_m is None:
        methods["jiang"] = _gap(critical, "need deep test depth and both sinkage series")
    else:
        if deep_water_depth_m is None or deep_sinkage_m is None or shallow_sinkage_m is None:
            raise ValueError("supply deep_water_depth_m, deep_sinkage_m and shallow_sinkage_m together")
        hd = validate.positive("deep_water_depth_m", deep_water_depth_m)
        if hd <= h:
            raise ValueError("deep_water_depth_m must exceed depth_m")
        ed = _effective_speeds(speeds, hd, t, deep_sinkage_m, "deep_sinkage_m")
        es = _effective_speeds(speeds, h, t, shallow_sinkage_m, "shallow_sinkage_m")
        if np.any(es < ed):
            raise ValueError("shallow_sinkage_m gives lower effective speed than in deep water")

        def jiang(u):
            equivalent = np.interp(u, speeds, es)
            return float(np.interp(equivalent, ed, forces))

        if es[0] > ed[-1]:
            methods["jiang"] = _gap(critical, "no overlap in effective speeds")
        else:
            end = float(np.interp(ed[-1], es, speeds))
            methods["jiang"] = _estimate(v, target, critical, low, end, jiang)

    methods["lackenby"] = _lackenby(v, target, h, b * t, area, limit, deep_limit, high, deep)
    return result
