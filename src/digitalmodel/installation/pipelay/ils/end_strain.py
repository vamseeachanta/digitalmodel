"""Strain at the structure ends with the real moment-curvature curve.

Same equilibrium as :mod:`closed_form`, without its linear elastic pipe:

* Sagbend: M'' = H*k - w. Multiplying by M' and integrating from the far field
  (k0 = w/H, M' = 0) gives M'**2 = 2*[H*(C(k) - C(k0)) - w*(M(k) - M(k0))] with
  C the complementary energy. Half the structure weight is carried by the end
  slope and the end shear: H*M/k_end + M' = W/2.
* Overbend: hogging positive, M'' = T*k + w between the structure and the point
  where the pipe lands on the arc again; integrated from that point.
"""

from __future__ import annotations

import math

import numpy as np
from scipy.optimize import brentq

from digitalmodel.installation.pipelay.ils.closed_form import overbend_end_curvature
from digitalmodel.installation.pipelay.ils.model import SlayCase
from digitalmodel.installation.pipelay.ils.section import PipeSection

_STEPS = 160
_SHEARS = 48


class NoEndSolutionError(ValueError):
    """The end equations have no solution: the pipe yields too far at the ends."""


def _complementary(section: PipeSection, kappa: float) -> tuple[float, float]:
    m, _, u = section.moment(np.array([kappa]))
    return float(m[0]), float(kappa * m[0] - u[0])


def sagbend_end_strain(case: SlayCase) -> float:
    """Sagging outer-fibre strain at the structure end near touchdown."""
    section, ils, line = case.section, case.structure, case.line()
    h, w = line.horizontal_tension_n, case.submerged_weight_n_per_m
    k0 = w / h
    m0, c0 = _complementary(section, k0)

    def residual(kappa: float) -> float:
        m, c = _complementary(section, kappa)
        square = 2 * (h * (c - c0) - w * (m - m0))
        shear = math.copysign(math.sqrt(max(square, 0.0)), kappa - k0)
        return (h * m / ils.end_rotational_stiffness_nm_per_rad + shear
                - ils.submerged_weight_n / 2)

    high = k0
    for _ in range(80):
        high *= 1.5
        if residual(high) > 0:
            return float(section.bending_strain(brentq(residual, 0.0, high, rtol=1e-12)))
    raise NoEndSolutionError("no sagbend end strain balances the structure weight")


def overbend_end_strains(case: SlayCase) -> tuple[float, float]:
    """Hogging outer-fibre strain at the structure ends: top of the arc, lift-off.

    Tension and the weight across the pipe both fall along the stinger.
    """
    w, phi = case.submerged_weight_n_per_m, case.line().lift_off_angle_rad
    drop = w * case.stinger_radius_m * (1 - math.cos(phi))
    return (_overbend(case, case.tension_n, w),
            _overbend(case, case.tension_n - drop, w * math.cos(phi)))


def overbend_end_strain(case: SlayCase) -> float:
    """The larger of :func:`overbend_end_strains`."""
    return max(overbend_end_strains(case))


def _overbend(case: SlayCase, tension: float, normal: float) -> float:
    """Strain at the ends of a structure resting on the arc at one tension."""
    section, ils, r = case.section, case.structure, case.stinger_radius_m
    ei, k_end = section.bending_stiffness_nm2, ils.end_rotational_stiffness_nm_per_rad
    half = ils.length_m / 2
    lam = math.sqrt(ei / tension)
    elastic = overbend_end_curvature(
        tension_n=tension, normal_weight_n_per_m=normal, bending_stiffness_nm2=ei,
        stinger_radius_m=r, structure_length_m=ils.length_m, end_flexibility_m=ei / k_end)
    height = half**2 / (2 * r)
    m_arc = float(section.moment(np.array([1 / r]))[0][0])

    def shoot(shear: np.ndarray, span: float) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        """Height error, end curvature and distance where the end slope is met.

        Two rows: the first and the second point that meet the slope. Rigid ends
        use the first, ends more flexible than the pipe the second.
        """
        n = shear.size
        state = np.stack([np.zeros(n), np.zeros(n), np.full(n, m_arc), -shear])  # v v' M M'
        step = span / _STEPS

        def rate(s: np.ndarray) -> np.ndarray:
            kappa = section.curvature(s[2])
            return np.stack([s[1], 1 / r - kappa, s[3], tension * kappa + normal])

        def slope_error(s: np.ndarray) -> np.ndarray:
            return -s[1] + s[2] / k_end - half / r

        error = slope_error(state)
        out, curvature, distance = (np.full((2, n), np.nan) for _ in range(3))
        live, seen = np.ones(n, bool), np.zeros(n, int)
        for k in range(_STEPS):
            a = rate(state)
            b = rate(state + step / 2 * a)
            c = rate(state + step / 2 * b)
            d = rate(state + step * c)
            new = state + step / 6 * (a + 2 * b + 2 * c + d)
            new_error = slope_error(new)
            hit = live & (error * new_error <= 0)
            if hit.any():
                f = error[hit] / (error[hit] - new_error[hit])
                row = seen[hit], np.flatnonzero(hit)
                out[row] = state[0, hit] + f * (new[0, hit] - state[0, hit]) - height
                curvature[row] = section.curvature(
                    state[2, hit] + f * (new[2, hit] - state[2, hit]))
                distance[row] = (k + f) * step
                seen[hit] += 1
                live &= seen < 2
            state, error = new, new_error
            live &= np.abs(state[2]) < 50 * ei / r
            if not live.any():
                break
        return out, curvature, distance

    def bracket(outs: np.ndarray) -> tuple[int, int, int, int] | None:
        """(branch, index) on both sides of the solution along the trial shears."""
        for branch in (0, 1):
            sign = np.flatnonzero(outs[branch, :-1] * outs[branch, 1:] <= 0)
            if sign.size:
                return branch, sign[0], branch, sign[0] + 1
        # The solution may lie where the two crossings merge: at the smallest
        # shear that still meets the slope, one branch below and one above.
        both = np.flatnonzero(outs[0] * outs[1] <= 0)
        return (0, both[0], 1, both[0]) if both.size and both[0] > 0 else None

    shear = ei / lam * max(elastic, 1 / r) * np.geomspace(1e-5, 100, _SHEARS)
    # The landing length can be far below the bending length for a short
    # structure, so the integration step follows the solution.
    full = 4 * (lam + half)
    for span in (full / 64, full / 16, full / 4, full):
        outs, curvatures, distances = shoot(shear, span)
        found = bracket(outs)
        if found is not None:
            break
    else:
        raise NoEndSolutionError("the pipe yields too far at the structure ends for the "
                                 "overbend end equation")
    for _ in range(4):
        b0, i0, b1, i1 = found
        f = outs[b0, i0] / (outs[b0, i0] - outs[b1, i1]) if outs[b0, i0] != outs[b1, i1] else 0.5
        result = curvatures[b0, i0] + f * (curvatures[b1, i1] - curvatures[b0, i0])
        span = min(span, 1.5 * max(distances[b0, i0], distances[b1, i1]))
        low, high = (shear[i0 - 1], shear[i0]) if i0 == i1 else (shear[i0], shear[i1])
        margin = 0.5 * (high - low)  # a new step moves the bracket slightly
        shear = np.linspace(max(low - margin, low / 2), high + margin, _SHEARS)
        outs, curvatures, distances = shoot(shear, span)
        refined = bracket(outs)
        if refined is None:
            break
        found = refined
    return float(section.bending_strain(result))
