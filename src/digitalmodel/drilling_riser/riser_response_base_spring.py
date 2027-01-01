"""Static tensioned beam with a rotational spring at the lower end (#7292).

Extends :mod:`digitalmodel.drilling_riser.riser_response` without changing it
(its source is fingerprinted by the operability atlas): the pinned
finite-difference solution of that module is superposed with a unit
base-curvature solution of the same block-tridiagonal system, scaled so that
``EI y''(0) = k_theta y'(0)``. ``k_theta = 0`` is the pinned end and
``k_theta = inf`` the clamped end. Richardson extrapolation over spacings h and
h/2 is as in the pinned solve. SI units.
"""
from __future__ import annotations

import math
from functools import lru_cache

import numpy as np

from digitalmodel.common import validate
from digitalmodel.drilling_riser.riser_response import (
    _FD_MAX_INTERVALS,
    _FD_MIN_INTERVALS,
    _UNIFORM_TENSION_RTOL,
    SMALL_ANGLE_LIMIT_DEG,
    RiserResponse,
    _fd_solve,
    solve_static_response,
)


@lru_cache(maxsize=64)
def _fd_base_curvature_basis(L, tb, q, EI, n):
    """Solution of the finite-difference system of :func:`_fd_basis` for
    ``y(0) = y(L) = 0``, ``u(L) = 0``, ``w = 0`` and a unit curvature
    ``u(0) = 1`` at the lower end (#7292).

    Added to the pinned solution it carries a lower-end moment ``EI u(0)``,
    as from a rotational spring (stress joint) at the wellhead. The known
    ``v_0 = h^2`` enters the second row of node 1 only.
    """
    h = L / n
    a = h * h / EI
    c = q * h**3 / (2.0 * EI)
    v0 = h * h
    inverses, rights = [], []
    prev = None
    for i in range(1, n):
        t = tb + q * (i * h)
        b11, b12, b21, b22 = -2.0, -1.0, 0.0, -(2.0 + t * a)
        d1, d2 = 0.0, 0.0
        if i == 1:
            d2 -= v0
        if i > 1:
            p11, p12, p21, p22, e1, e2 = prev
            m21, m22 = c * p11 + p21, c * p12 + p22
            b11 -= p11 - c * p12
            b12 -= p12
            b21 -= m21 - c * m22
            b22 -= m22
            d1 -= p11 * e1 + p12 * e2
            d2 -= m21 * e1 + m22 * e2
        det = b11 * b22 - b12 * b21
        inv = (b22 / det, -b12 / det, -b21 / det, b11 / det)
        inverses.append(inv)
        rights.append((d1, d2))
        prev = (*inv, d1, d2)
    y = [0.0] * (n + 1)
    v = [0.0] * (n + 1)
    v[0] = v0
    ny, nv = 0.0, 0.0
    for i in range(n - 1, 0, -1):
        p11, p12, p21, p22 = inverses[i - 1]
        d1, d2 = rights[i - 1]
        if i < n - 1:
            d1 -= ny
            d2 -= nv - c * ny
        ny = p11 * d1 + p12 * d2
        nv = p21 * d1 + p22 * d2
        y[i], v[i] = ny, nv
    y_arr, u_arr = np.array(y), np.array(v) / (h * h)
    y_arr.flags.writeable = False
    u_arr.flags.writeable = False
    return y_arr, u_arr


def _fd_slopes_shear(y, u, h, EI, tb):
    lower = (y[1] - y[0]) / h - h * (2.0 * u[0] + u[1]) / 6.0
    upper = (y[-1] - y[-2]) / h + h * (2.0 * u[-1] + u[-2]) / 6.0
    shear = EI * (-3.0 * u[0] + 4.0 * u[1] - u[2]) / (2.0 * h) - tb * lower
    return lower, upper, shear


def _fd_solve_base_spring(L, X, tb, q, EI, w, n, k_theta):
    """Solve one grid with a pinned top and EI y''(0) = k_theta y'(0).

    L, tb and EI are positive, q is nonnegative, and X and w are signed.
    All are finite real scalars. n is an integer count of at least two
    intervals. Real k_theta is nonnegative, including +inf for a clamp.
    """
    L = validate.positive("L", L)
    X = validate.finite("X", X)
    tb = validate.positive("tb", tb)
    q = validate.non_negative("q", q)
    EI = validate.positive("EI", EI)
    w = validate.finite("w", w)
    validate.positive("n", n)
    if not isinstance(n, (int, np.integer)) or n < 2:
        raise ValueError("n must be an integer >= 2")
    n = int(n)
    k_theta = validate.real("k_theta", k_theta)
    if math.isnan(k_theta) or k_theta < 0:
        raise ValueError("k_theta must be nonnegative or inf")

    h = L / n
    pinned = _fd_solve(L, X, tb, q, EI, w, n)
    if k_theta == 0:
        return (*pinned, 0.0)
    z, y_p, u_p, lower_p, _, _ = pinned
    y_m, u_m = _fd_base_curvature_basis(L, tb, q, EI, n)
    lower_m, _, _ = _fd_slopes_shear(y_m, u_m, h, EI, tb)
    # Switch at the beam stiffness scale. Dividing by k avoids overflow
    # near a clamp, while the unscaled form also works for tiny springs.
    stiff = k_theta >= EI / L
    if stiff:
        amp = lower_p / (EI / k_theta - lower_m)
    else:
        amp = k_theta * lower_p / (EI - k_theta * lower_m)
    y = y_p + amp * y_m
    u = u_p + amp * u_m
    moment = EI * amp
    lower, upper, shear = _fd_slopes_shear(y, u, h, EI, tb)
    if stiff:
        # The pinned and correction slopes nearly cancel at a clamp.
        angle = moment / k_theta
        shear += tb * (lower - angle)
        lower = angle
    return z, y, u, lower, upper, shear, moment


def solve_static_response_base_spring(
    *,
    length_m: float,
    top_offset_m: float,
    tension_n: float,
    bottom_tension_n: float,
    ei_nm2: float,
    line_load_n_per_m: float,
    base_rotational_stiffness_nm_per_rad: float,
    n_nodes: int = 201,
    small_angle_limit_deg: float = SMALL_ANGLE_LIMIT_DEG,
) -> tuple[RiserResponse, float]:
    """Varying-tension beam with a rotational spring at the lower end (#7292).

    The lower boundary condition ``EI y''(0) = k_theta y'(0)`` models a stress
    joint (or a flex joint of known stiffness) at the wellhead; ``k_theta = 0``
    is the pinned end of :func:`solve_static_response` and ``k_theta = inf``
    clamps the base. The upper end stays pinned. ``k_theta`` is a caller input:
    this module holds no stress-joint stiffness. The tapered stress-joint
    section is not modelled; the riser keeps one ``EI`` down to the spring.

    Returns the response and the lower-end moment ``M(0) = k_theta y'(0)`` [N.m],
    both from the same Richardson extrapolation as the pinned solve.

    Length, EI and both tensions must be finite and positive, with bottom
    tension no greater than top tension. Offset and line load are signed
    finite reals. The warning limit is strictly between 0 and 90 degrees.
    Supply an integer node count of at least three and a nonnegative real
    stiffness (including +inf). Only a pin permits a relative tension drop
    below the varying-tension cutoff.
    """
    L = validate.positive("length_m", length_m)
    X = validate.finite("top_offset_m", top_offset_m)
    tt = validate.positive("tension_n", tension_n)
    tb = validate.in_range("bottom_tension_n", bottom_tension_n, 0, tt, low_inclusive=False)
    EI = validate.positive("ei_nm2", ei_nm2)
    w = validate.finite("line_load_n_per_m", line_load_n_per_m)
    limit = validate.in_range(
        "small_angle_limit_deg", small_angle_limit_deg, 0, 90,
        low_inclusive=False, high_inclusive=False,
    )
    validate.positive("n_nodes", n_nodes)
    if not isinstance(n_nodes, (int, np.integer)) or n_nodes < 3:
        raise ValueError("n_nodes must be an integer >= 3")
    n_nodes = int(n_nodes)
    k = validate.real("base_rotational_stiffness_nm_per_rad", base_rotational_stiffness_nm_per_rad)
    if math.isnan(k) or k < 0:
        raise ValueError("base_rotational_stiffness_nm_per_rad must be nonnegative or inf")
    if k == 0:
        return solve_static_response(
            length_m=L, top_offset_m=X, tension_n=tt, bottom_tension_n=tb,
            ei_nm2=EI, current_load_n_per_m=w, n_nodes=n_nodes, small_angle_limit_deg=limit,
        ), 0.0
    if (tt - tb) / tt < _UNIFORM_TENSION_RTOL:
        raise ValueError("the base-spring solve needs a tension that varies along the riser")
    q = (tt - tb) / L
    n = int(min(max(math.ceil(5.0 * math.sqrt(tt / EI) * L), _FD_MIN_INTERVALS), _FD_MAX_INTERVALS))
    coarse = _fd_solve_base_spring(L, X, tb, q, EI, w, n, k)
    fine = _fd_solve_base_spring(L, X, tb, q, EI, w, 2 * n, k)

    def extrapolate(idx):
        return (4.0 * fine[idx] - coarse[idx]) / 3.0

    z_fine, y_fine, u_fine = fine[0], fine[1], fine[2]
    z = np.linspace(0.0, L, n_nodes)
    moment_fine = EI * u_fine
    peak = int(np.argmax(np.abs(moment_fine)))
    base_moment = float(extrapolate(6))
    response = RiserResponse(
        z_m=z,
        deflection_m=np.interp(z, z_fine, y_fine),
        bending_moment_nm=np.interp(z, z_fine, moment_fine),
        angle_lower_rad=0.0 if math.isinf(k) else float(extrapolate(3)),
        angle_upper_rad=float(extrapolate(4)),
        shear_lower_n=float(abs(extrapolate(5))),
        tension_n=tb + q * z,
        small_angle_limit_deg=limit,
        peak_bending_moment_nm=float(moment_fine[peak]),
        peak_location_m=float(z_fine[peak]),
    )
    return response, base_moment
