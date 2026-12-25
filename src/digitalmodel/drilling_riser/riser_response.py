"""Static tensioned beam-column riser response — analytical screening tier (#1281a).

Solves the tensioned beam-column boundary-value problem

    EI y'''' - (T y')' = w      (SI: y[m], z[m], T[N], EI[N.m^2], w[N/m])

for a top-tensioned drilling riser under a static vessel offset and a uniform
current-drag load, yielding the deflected shape, the flex-joint angles (slopes
at the ends) and the bending-moment distribution ``M(z) = EI y''(z)``.

``z`` runs 0 (lower flex-joint, at the wellhead/BOP) to L (upper flex-joint, at
the vessel). Flex-joints transmit ~no moment, so the boundary conditions are
pinned (``M=0``) at both ends with ``y(0)=0`` and ``y(L)=offset`` (the vessel
watch-circle radius).

This is a STATIC SCREENING model: uniform current load, no dynamic
amplification / VIV / vessel-motion dynamics — those require the solver tier
(#1281c). Provenance: standard tensioned-beam / beam-column marine-riser
mechanics (e.g. Sparks, *Fundamentals of Marine Riser Mechanics*), NOT any
licensed project material.

Tension model: no default (#4860)
---------------------------------
A caller gives either ``bottom_tension_n`` (the effective tension at the lower
flex joint, for example the top tension less the submerged weight of riser and
contents) or ``constant_tension=True``. A call with neither is refused, so no
result uses a constant tension by accident. ``RiserResponse.tension_model``
names the model used and ``RiserResponse.notes`` carries the statement that a
constant-tension lower flex-joint angle is not conservative.

Constant tension (``constant_tension=True``)
--------------------------------------------
Closed-form solution (stable exponential form, avoiding the cosh/sinh
cancellation that blows up at the large ``kL`` of a real riser):

    k = sqrt(T/EI),  C = EI w / T^2,  eps = exp(-kL),  P = Q = C/(1+eps)
    y(z) = -C + B z - w z^2/(2T) + P e^{-kz} + Q e^{-k(L-z)},  B = X/L + wL/(2T)
    M(z) = -EI w/T + T P e^{-kz} + T Q e^{-k(L-z)}

Sanity: pure offset (w=0) -> rigid tilt y=Xz/L, both angles X/L, zero moment;
pure current -> lower-joint angle ~ wL/(2T) with a small -w/(kT) beam
correction, and a nonzero interior moment.

A constant tension understates the lower flex-joint angle of a riser whose
effective tension falls towards the seabed: by about half on bare joints with
the mid-length tension (#4860). It is kept as an explicit option.

Linearly varying tension (``bottom_tension_n`` given, #4860)
------------------------------------------------------------
``T(z) = Tb + q z``, ``q = (Tt - Tb)/L``, so ``EI y'''' - T y'' - q y' = w``.
It is solved as two second-order equations (``y'' = u``,
``EI u'' - T u - q y' = w``) by central finite differences (block-tridiagonal
elimination in plain double arithmetic, reproducible bit for bit) on a uniform grid
whose spacing is a fifth of the shortest bending length ``sqrt(EI/Tt)``,
twice (spacing h and h/2), with Richardson extrapolation of the end angles.

Hand check: for a bending length short against the riser the lower angle
tends to the taut-string value ``C/Tb`` with ``T y' = C - w z`` and

    C = [X + w (L/q - Tb ln(Tt/Tb)/q^2)] q / ln(Tt/Tb),

less the pinned-end bending layer term (``w/(k T)`` at q = 0).
``tests/drilling_riser/test_riser_response.py`` checks the solution against
this string value, against the constant-tension closed form as q -> 0, and
against an independent ``scipy.integrate.solve_bvp`` solution.

Small-angle limit
-----------------
The model takes ``tan(theta) = theta``. At 10 degrees the angle in radians is
1.0 % below ``tan(theta)``. ``RiserResponse.small_angle_exceeded`` is True when
either flex-joint angle exceeds ``small_angle_limit_deg`` (default 10 deg);
such an angle lies outside the model and is not a valid result.
"""
from __future__ import annotations

import math
from dataclasses import dataclass
from functools import lru_cache
from typing import Optional

import numpy as np

#: Small-angle model limit [deg]: tan(10 deg) = 0.17633 against 0.17453 rad,
#: a 1.0 % difference (#4860).
SMALL_ANGLE_LIMIT_DEG = 10.0

#: Below this relative tension change (Tt - Tb)/Tt the constant-tension closed
#: form is used with the mean tension; the varying-tension terms lose precision.
_UNIFORM_TENSION_RTOL = 1e-6

#: Values of ``RiserResponse.tension_model``.
TENSION_VARYING = "varying"
TENSION_CONSTANT = "constant"

#: Statement carried by every constant-tension result (#4860).
CONSTANT_TENSION_NOTE = (
    "constant tension: the lower flex-joint angle is not conservative; with the "
    "effective tension falling towards the seabed it is up to about 2 times larger "
    "(#4860). Pass bottom_tension_n for the varying-tension result."
)

#: Finite-difference interval bounds for the varying-tension solve (#4860).
_FD_MIN_INTERVALS = 400
_FD_MAX_INTERVALS = 20000


@dataclass(frozen=True)
class RiserResponse:
    """Result of :func:`solve_static_response` (SI units).

    ``angle_*`` are the flex-joint rotations (slopes) at the ends, radians,
    signed; ``bending_moment_nm`` is ``M(z)`` along ``z_m``.
    """

    z_m: np.ndarray
    deflection_m: np.ndarray
    bending_moment_nm: np.ndarray
    angle_lower_rad: float
    angle_upper_rad: float
    #: Lateral shear (transverse reaction) at the lower flex-joint, V(0) magnitude
    #: [N]. A pinned end carries zero moment but non-zero shear; this is the
    #: lateral load handed to the conductor model (#1345). Equals T*X/L + w*L/2
    #: at constant tension.
    shear_lower_n: float = 0.0
    #: Effective tension along ``z_m`` [N]; constant unless a bottom tension
    #: was given (#4860).
    tension_n: Optional[np.ndarray] = None
    #: Angle above which the small-angle model is not valid [deg] (#4860).
    small_angle_limit_deg: float = SMALL_ANGLE_LIMIT_DEG
    #: Largest |M| of the solution [N.m] and its coordinate z [m], when the
    #: solver resolves it between the output nodes (varying tension, #4860).
    peak_bending_moment_nm: Optional[float] = None
    peak_location_m: Optional[float] = None
    #: ``"varying"`` (bottom tension given) or ``"constant"`` (#4860).
    tension_model: str = TENSION_VARYING

    @property
    def lower_angle_conservative(self) -> bool:
        """False for a constant-tension result: its lower angle is not conservative (#4860)."""
        return self.tension_model == TENSION_VARYING

    @property
    def notes(self) -> tuple:
        """Statements that qualify this result: constant tension, small-angle limit (#4860)."""
        out = []
        if self.tension_model == TENSION_CONSTANT:
            out.append(CONSTANT_TENSION_NOTE)
        if self.small_angle_exceeded:
            largest = max(abs(self.angle_lower_deg), abs(self.angle_upper_deg))
            out.append(
                f"flex-joint angle {largest:.2f} deg is above the small-angle limit "
                f"{self.small_angle_limit_deg:g} deg; the linear model is not valid there"
            )
        return tuple(out)

    @property
    def angle_lower_deg(self) -> float:
        return math.degrees(self.angle_lower_rad)

    @property
    def angle_upper_deg(self) -> float:
        return math.degrees(self.angle_upper_rad)

    @property
    def max_bending_moment_nm(self) -> float:
        sampled = float(np.max(np.abs(self.bending_moment_nm)))
        if self.peak_bending_moment_nm is None:
            return sampled
        return max(sampled, abs(self.peak_bending_moment_nm))

    @property
    def small_angle_exceeded(self) -> bool:
        """True when either flex-joint angle is beyond the small-angle limit (#4860)."""
        largest = max(abs(self.angle_lower_deg), abs(self.angle_upper_deg))
        return largest > self.small_angle_limit_deg


def solve_static_response(
    *,
    length_m: float,
    top_offset_m: float,
    tension_n: float,
    ei_nm2: float,
    current_load_n_per_m: float,
    n_nodes: int = 201,
    bottom_tension_n: Optional[float] = None,
    small_angle_limit_deg: float = SMALL_ANGLE_LIMIT_DEG,
    constant_tension: bool = False,
) -> RiserResponse:
    """Solve the static tensioned beam-column BVP; see module docstring.

    Parameters
    ----------
    length_m : float
        Riser length between flex-joints L [m].
    top_offset_m : float
        Vessel offset at the upper flex-joint X [m] (e.g. watch-circle radius).
    tension_n : float
        Effective tension [N], must be > 0. With ``bottom_tension_n`` it is the
        tension at the upper flex joint (z = L). With ``constant_tension=True``
        it is one constant screening tension, which understates the lower
        flex-joint angle of a riser whose tension falls towards the seabed (#4860).
    ei_nm2 : float
        Bending stiffness EI [N.m^2], must be > 0.
    current_load_n_per_m : float
        Uniform lateral current-drag load w [N/m] (w = 1/2 rho Cd D U^2).
    n_nodes : int
        Number of z-grid nodes (>= 3).
    bottom_tension_n : float, optional
        Effective tension at the lower flex joint (z = 0) [N], with
        0 < Tb <= ``tension_n``. Tension then varies linearly between the ends.
    small_angle_limit_deg : float
        Angle above which ``RiserResponse.small_angle_exceeded`` is set [deg].
    constant_tension : bool
        Explicit choice of the constant-tension model. Exactly one of
        ``bottom_tension_n`` and ``constant_tension=True`` is required (#4860).
    """
    if bottom_tension_n is None and not constant_tension:
        raise ValueError(
            "give bottom_tension_n (lower flex-joint effective tension: top tension "
            "less the submerged weight of riser and contents) or constant_tension=True; "
            "a constant tension understates the lower flex-joint angle (#4860)"
        )
    if bottom_tension_n is not None and constant_tension:
        raise ValueError("give bottom_tension_n or constant_tension=True, not both")
    if length_m <= 0 or tension_n <= 0 or ei_nm2 <= 0:
        raise ValueError("length_m, tension_n, ei_nm2 must all be positive")
    if n_nodes < 3:
        raise ValueError("n_nodes must be >= 3")
    if not (math.isfinite(small_angle_limit_deg) and 0.0 < small_angle_limit_deg < 90.0):
        raise ValueError(
            f"small_angle_limit_deg must be in (0, 90), got {small_angle_limit_deg!r}"
        )
    if bottom_tension_n is not None:
        tb = float(bottom_tension_n)
        if not (math.isfinite(tb) and 0.0 < tb <= float(tension_n)):
            raise ValueError(
                "bottom_tension_n must be finite, > 0 and <= tension_n (the top "
                f"tension), got {bottom_tension_n!r}"
            )
        if (float(tension_n) - tb) / float(tension_n) >= _UNIFORM_TENSION_RTOL:
            return _solve_varying_tension(
                length_m=float(length_m),
                top_offset_m=float(top_offset_m),
                top_tension_n=float(tension_n),
                bottom_tension_n=tb,
                ei_nm2=float(ei_nm2),
                w=float(current_load_n_per_m),
                n_nodes=n_nodes,
                small_angle_limit_deg=float(small_angle_limit_deg),
            )
        tension_n = 0.5 * (float(tension_n) + tb)

    L = float(length_m)
    X = float(top_offset_m)
    T = float(tension_n)
    EI = float(ei_nm2)
    w = float(current_load_n_per_m)

    k = math.sqrt(T / EI)
    C = EI * w / (T * T)
    eps = math.exp(-k * L)  # tiny for a real riser; kept for correctness
    P = C / (1.0 + eps)
    Q = P
    B = X / L + w * L / (2.0 * T)

    z = np.linspace(0.0, L, n_nodes)
    e_lo = np.exp(-k * z)          # boundary layer at z=0
    e_hi = np.exp(-k * (L - z))    # boundary layer at z=L

    y = -C + B * z - w * z * z / (2.0 * T) + P * e_lo + Q * e_hi
    moment = -EI * w / T + T * P * e_lo + T * Q * e_hi

    # slopes at the ends (analytic derivative of y)
    # y'(z) = B - w z/T - P k e^{-kz} + Q k e^{-k(L-z)}
    angle_lower = B - 0.0 - P * k * 1.0 + Q * k * eps
    angle_upper = B - w * L / T - P * k * eps + Q * k * 1.0

    # Lateral shear at the lower flex-joint: V(0) = EI y'''(0) - T y'(0); the
    # boundary-layer terms cancel (EI k^3 = T k), leaving V(0) = -T*B, so the
    # magnitude is T*X/L + w*L/2 (rises with offset X and with current via w).
    shear_lower = abs(T * B)

    return RiserResponse(
        z_m=z,
        deflection_m=y,
        bending_moment_nm=moment,
        angle_lower_rad=float(angle_lower),
        angle_upper_rad=float(angle_upper),
        shear_lower_n=float(shear_lower),
        tension_n=np.full(z.size, T),
        small_angle_limit_deg=float(small_angle_limit_deg),
        tension_model=TENSION_CONSTANT if constant_tension else TENSION_VARYING,
    )


@lru_cache(maxsize=64)
def _fd_basis(L, tb, q, EI, n):
    """Unit-offset and unit-load solutions of the finite-difference system (#4860).

    Rows at interior node i, unknowns y_i and v_i = h^2 u_i (u = y''):
    ``y_{i-1} - 2 y_i + y_{i+1} - v_i = 0`` and, after multiplying by h^4/EI,
    ``v_{i-1} - (2 + T_i h^2/EI) v_i + v_{i+1} + q h^3/(2 EI) (y_{i-1} - y_{i+1}) = w h^4/EI``,
    with y(0) = 0, y(L) = X and u(0) = u(L) = 0. The system is block
    tridiagonal with 2 x 2 blocks; it is eliminated node by node in plain
    IEEE double arithmetic, without a BLAS or LAPACK call, so the result is
    the same bit for bit on every machine (the operability atlas pins it).
    Returns ``(y, u)`` for (X = 1, w = 0) and for (X = 0, w = 1); the system
    is linear, so any (X, w) is their sum.
    """
    h = L / n
    a = h * h / EI
    c = q * h**3 / (2.0 * EI)
    out = []
    for X, w in ((1.0, 0.0), (0.0, 1.0)):
        rhs_u = w * h**4 / EI
        inverses, rights = [], []
        prev = None
        for i in range(1, n):
            t = tb + q * (i * h)
            b11, b12, b21, b22 = -2.0, -1.0, 0.0, -(2.0 + t * a)
            d1, d2 = 0.0, rhs_u
            if i == n - 1:  # known end node (X, 0) moved to the right side
                d1 -= X
                d2 += c * X
            if i > 1:
                # Schur update with A_i = [[1, 0], [c, 1]] and C_{i-1} = [[1, 0], [-c, 1]]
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
        y[n] = X
        ny, nv = X, 0.0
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
        out.append((y_arr, u_arr))
    return tuple(out)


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
    """Pinned solution plus the base-curvature basis scaled so that
    ``EI u(0) = k_theta y'(0)``; ``k_theta = inf`` clamps the base (#7292).
    """
    h = L / n
    z, y_p, u_p, lower_p, _, _ = _fd_solve(L, X, tb, q, EI, w, n)
    y_m, u_m = _fd_base_curvature_basis(float(L), float(tb), float(q), float(EI), int(n))
    lower_m, _, _ = _fd_slopes_shear(y_m, u_m, h, EI, tb)
    if math.isinf(k_theta):
        amp = -lower_p / lower_m
    else:
        amp = k_theta * lower_p / (EI - k_theta * lower_m)
    y = y_p + amp * y_m
    u = u_p + amp * u_m
    lower, upper, shear = _fd_slopes_shear(y, u, h, EI, tb)
    if math.isinf(k_theta):
        lower = 0.0
    return z, y, u, lower, upper, shear, EI * amp


def solve_static_response_base_spring(
    *,
    length_m: float,
    top_offset_m: float,
    tension_n: float,
    bottom_tension_n: float,
    ei_nm2: float,
    current_load_n_per_m: float,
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
    """
    k = float(base_rotational_stiffness_nm_per_rad)
    if math.isnan(k) or k < 0.0:
        raise ValueError(f"base_rotational_stiffness_nm_per_rad must be >= 0 or inf, got {k!r}")
    if length_m <= 0 or tension_n <= 0 or ei_nm2 <= 0:
        raise ValueError("length_m, tension_n, ei_nm2 must all be positive")
    tb, tt = float(bottom_tension_n), float(tension_n)
    if not (math.isfinite(tb) and 0.0 < tb <= tt):
        raise ValueError(f"bottom_tension_n must be finite, > 0 and <= tension_n, got {bottom_tension_n!r}")
    if (tt - tb) / tt < _UNIFORM_TENSION_RTOL:
        raise ValueError("the base-spring solve needs a tension that varies along the riser")
    if n_nodes < 3:
        raise ValueError("n_nodes must be >= 3")
    L, X, EI, w = float(length_m), float(top_offset_m), float(ei_nm2), float(current_load_n_per_m)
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
        small_angle_limit_deg=float(small_angle_limit_deg),
        peak_bending_moment_nm=float(moment_fine[peak]),
        peak_location_m=float(z_fine[peak]),
    )
    return response, base_moment


def _fd_solve(L, X, tb, q, EI, w, n):
    """Second-order finite differences on n intervals for y and u = y'' (#4860).

    The solution is ``X`` times the unit-offset basis plus ``w`` times the
    unit-load basis of :func:`_fd_basis`, cached per riser and grid.
    """
    h = L / n
    z = np.linspace(0.0, L, n + 1)
    (y_x, u_x), (y_w, u_w) = _fd_basis(float(L), float(tb), float(q), float(EI), int(n))
    y = X * y_x + w * y_w
    u = X * u_x + w * u_w
    # end slopes, exact for a cubic: y'(0) = (y1 - y0)/h - h (2 u0 + u1)/6
    lower = (y[1] - y[0]) / h - h * (2.0 * u[0] + u[1]) / 6.0
    upper = (y[-1] - y[-2]) / h + h * (2.0 * u[-1] + u[-2]) / 6.0
    # V(0) = EI u'(0) - Tb y'(0), one-sided second-order u'(0)
    shear = EI * (-3.0 * u[0] + 4.0 * u[1] - u[2]) / (2.0 * h) - tb * lower
    return z, y, u, lower, upper, shear


def _solve_varying_tension(
    *,
    length_m: float,
    top_offset_m: float,
    top_tension_n: float,
    bottom_tension_n: float,
    ei_nm2: float,
    w: float,
    n_nodes: int,
    small_angle_limit_deg: float,
) -> RiserResponse:
    """Varying-tension beam by finite differences with Richardson extrapolation (#4860).

    The grid spacing is a fifth of the shortest bending length ``sqrt(EI/Tt)``
    (at least ``_FD_MIN_INTERVALS`` intervals, at most ``_FD_MAX_INTERVALS``).
    Two solutions, at spacing h and h/2, are combined as ``(4 f(h/2) - f(h))/3``
    for the end angles and the lower-end shear.
    """
    L, X, EI = length_m, top_offset_m, ei_nm2
    tb, tt = bottom_tension_n, top_tension_n
    q = (tt - tb) / L
    k_top = math.sqrt(tt / EI)
    n = int(min(max(math.ceil(5.0 * k_top * L), _FD_MIN_INTERVALS), _FD_MAX_INTERVALS))
    coarse = _fd_solve(L, X, tb, q, EI, w, n)
    fine = _fd_solve(L, X, tb, q, EI, w, 2 * n)

    def extrapolate(idx):
        return (4.0 * fine[idx] - coarse[idx]) / 3.0

    z_fine, y_fine, u_fine = fine[0], fine[1], fine[2]
    z = np.linspace(0.0, L, n_nodes)
    moment_fine = EI * u_fine
    # M(z) is interpolated onto the output nodes (zero at the pinned ends); the
    # fine-grid extreme is reported separately with its own coordinate.
    moment = np.interp(z, z_fine, moment_fine)
    peak = int(np.argmax(np.abs(moment_fine)))

    return RiserResponse(
        z_m=z,
        deflection_m=np.interp(z, z_fine, y_fine),
        bending_moment_nm=moment,
        angle_lower_rad=float(extrapolate(3)),
        angle_upper_rad=float(extrapolate(4)),
        shear_lower_n=float(abs(extrapolate(5))),
        tension_n=tb + q * z,
        small_angle_limit_deg=small_angle_limit_deg,
        peak_bending_moment_nm=float(moment_fine[peak]),
        peak_location_m=float(z_fine[peak]),
    )
