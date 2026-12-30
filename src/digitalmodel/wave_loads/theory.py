"""Regular-wave kinematics: linear (Airy) and stream function, Doppler shift, selection chart.

Coordinates: ``z`` is measured upward from still water level (seabed at
``z = -d``). ``theta = k x - omega t`` is the phase; the crest is at
``theta = 0`` and the wave travels in +x. All kinematics are horizontal
particle velocity ``u`` and local acceleration ``du/dt`` at a fixed point,
in the frame of the current (the current is added in :mod:`.loads`).

* Airy: closed form, with Wheeler stretching above still water level.
* Stream function: Fourier approximation of the steady nonlinear wave
  (Fenton 1988), order ``N``, solved by Newton iteration with height
  stepping. It is used for both the Stokes 5th and stream-function regions of
  the selection chart: it converges to the exact steady wave that the Stokes
  5th-order expansion approximates. A separate Stokes 5th expansion is not
  implemented.
* Doppler shift: the period seen in the frame moving with the in-line
  current (API RP 2A-WSD apparent period ``T_app``).

The dispersion solver is the repository's shared one
(:func:`digitalmodel.subsea.pipeline.free_span.wave_velocity.solve_dispersion`).
"""

from __future__ import annotations

import math
import warnings
from dataclasses import dataclass, field
from itertools import pairwise
from typing import Callable, Sequence

import numpy as np

from digitalmodel.common import validate
from digitalmodel.current_loads.profiles import _breakpoints
from digitalmodel.subsea.pipeline.free_span.wave_velocity import _G as G
from digitalmodel.subsea.pipeline.free_span.wave_velocity import solve_dispersion

__all__ = [
    "G", "AiryWave", "StreamFunctionWave", "TheoryChoice", "apparent_period",
    "breaking_height", "effective_inline_current", "select_theory", "wave_number",
    "make_wave", "ORDER_TAIL_LIMIT", "StreamFunctionOrderWarning",
]

# Module choice (#6382), not a code value: largest |E_N|/|E_1| of the surface
# series accepted as converged in the order. Order 18 vs 22 inertia base shear
# differed by 0.15 % at a tail of 1.6e-3 and 0.75 % at 9.9e-3 in the cases scanned.
ORDER_TAIL_LIMIT = 1.0e-3


class StreamFunctionOrderWarning(UserWarning):
    """A stream-function wave whose Fourier series is not converged in the order."""


def _real(value: float, name: str) -> float:
    """Return ``value`` as a finite float; refuse anything that is not a real number.

    Accepts ``int``, ``float``, NumPy integer/floating scalars (``dtype.kind``
    in ``iuf``) and a 0-d numeric array, through
    :func:`digitalmodel.common.validate.finite`. Refuses ``bool``/``numpy.bool_``
    (issue 6378), ``numpy.timedelta64``/``datetime64`` (issue 7493), complex,
    ``None``, strings and NaN/infinity with ``ValueError``.
    """
    try:
        return validate.finite(name, value)
    except TypeError as exc:
        raise ValueError(f"{name} must be a finite number, not {type(value).__name__}") from exc


def _positive(value: float, name: str) -> float:
    value = _real(value, name)
    if value <= 0.0:
        raise ValueError(f"{name} must be finite and > 0")
    return value


def _finite(value: float, name: str) -> float:
    """Finite real number (see :func:`_real`); refuse bool, timedelta, text, None, NaN, inf."""
    return _real(value, name)


def wave_number(period: float, depth: float) -> float:
    """Linear-dispersion wave number k (1/m) for ``omega^2 = g k tanh(k d)``.

    Shared ``solve_dispersion`` (Newton, tol 1e-13) with g = 9.80665 m/s2.
    """
    omega = 2.0 * math.pi / _positive(period, "period")
    k = float(solve_dispersion(np.array([omega]), _positive(depth, "depth"), tol=1e-13, max_iter=100)[0])
    return k


# --------------------------------------------------------------------- Doppler
def effective_inline_current(current: Callable[[float], float], k: float, depth: float, n: int = 96,
                             breakpoints: Sequence[float] = ()) -> float:
    """API RP 2A-WSD effective in-line current for the Doppler shift.

    ``V_I = 2k / sinh(2kd) * integral_{-d}^{0} U(z) cosh(2k(z + d)) dz``.
    ``current(s)`` is the speed at depth ``s`` below still water (``s = -z``).
    A uniform current returns its own speed. For a bound ``profile.speed``,
    split the integral at every tabulated depth, including those in nested
    sums. Supply extra ``breakpoints`` for plain callables whose narrow peaks
    might otherwise fall between adaptive samples.

    ``k`` (1/m) and ``depth`` (m) must be positive finite reals. ``n`` is a
    positive integer limiting subdivisions per segment. Breakpoint depths
    must be finite nonnegative reals in metres. Depths below the bed are
    ignored. The callable must return a finite real speed (m/s) at every
    sampled depth, including in-water breakpoints.
    """
    from scipy.integrate import quad

    if not callable(current):
        raise ValueError("current must be a callable speed profile")
    depth = _positive(depth, "depth")
    k = _positive(k, "k")
    limit = _positive(n, "n")
    if not limit.is_integer():
        raise ValueError("n must be a positive integer")
    depths = _breakpoints(getattr(current, "__self__", None))
    depths.update(validate.non_negative_values("breakpoints", breakpoints).flat)
    # x = 2 k s resolves the surface even when kd is large. Beyond x = 40
    # the remaining kernel mass is below 1e-17. Include the bed reflection.
    extent = 2 * k * depth
    norm = -math.expm1(-2 * extent)
    upper = min(extent, 40.0)
    nodes = {0.0, upper}
    for s in depths:
        s = validate.non_negative("breakpoints", s)
        if s <= depth:
            # QUADPACK samples only the interior of each segment.
            _finite(current(s), "current profile")
            nodes.add(min(2 * k * s, upper))

    def integrand(x: float) -> float:
        speed = _finite(current(x / (2 * k)), "current profile")
        return speed * (math.exp(-x) + math.exp(x - 2 * extent)) / norm

    total = 0.0
    for a, b in pairwise(sorted(nodes)):
        result = quad(integrand, a, b, limit=int(limit), full_output=True, epsabs=1e-12, epsrel=1e-12)
        # QUADPACK appends a diagnostic on failure when full_output is set.
        if len(result) > 3 or not math.isfinite(result[0]):
            raise ValueError("current profile quadrature did not converge")
        total += result[0]
    return float(total)


def apparent_period(period: float, depth: float, current: float | Callable[[float], float] = 0.0,
                    tol: float = 1e-12) -> tuple[float, float, float]:
    """Doppler shift of a wave of absolute period ``period`` on an in-line current.

    Solves ``(omega - k V_I)^2 = g k tanh(k d)`` with ``omega = 2 pi / period``
    (the period at a fixed point). ``current`` is a speed (uniform) or a
    function of depth below still water; for a profile ``V_I`` depends on
    ``k`` and is iterated. Returns ``(T_app, k, V_I)``; ``T_app = 2 pi / sigma``
    is the period in the frame moving with the current. A following current
    (V_I > 0) lengthens the wave and gives ``T_app > T``.

    Accepted input: ``period`` and ``depth`` finite and > 0; a uniform
    ``current`` a finite real number (int, float or NumPy real scalar, m/s).
    NaN, inf, booleans, None and text raise ``ValueError`` naming the
    current, as does a profile whose effective in-line speed is not finite.
    """
    period, depth = _positive(period, "period"), _positive(depth, "depth")
    omega = 2.0 * math.pi / period
    if callable(current):
        def residual(k: float) -> float:
            if k == 0:
                return -omega
            vi = effective_inline_current(current, k, depth)
            return math.sqrt(G * k * math.tanh(k * depth)) + k * vi - omega

        k = _profile_root(residual, period, depth, omega)
        vi = effective_inline_current(current, k, depth)
        sigma = omega - k * vi
        if sigma <= 0 or abs(sigma - math.sqrt(G * k * math.tanh(k * depth))) > tol * omega:
            raise ValueError("current dispersion did not converge")
        return 2.0 * math.pi / sigma, k, vi

    # Uniform current: keep the vectorised bracket used by the lookup tables.
    vi = _finite(current, "current")

    def f(kk: float) -> float:
        return (omega - kk * vi) ** 2 - G * kk * math.tanh(kk * depth)

    k_max = omega / vi * (1 - 1e-12) if vi > 0 else 50.0 * omega**2 / G + 50.0 / depth
    grid = np.geomspace(1e-9 / depth, k_max, 2000)
    vals = (omega - grid * vi) ** 2 - G * grid * np.tanh(grid * depth)
    neg = np.nonzero(vals <= 0)[0]
    if neg.size == 0:
        raise ValueError("current opposes the wave strongly enough to block it")
    i = int(neg[0])
    k = _brent(f, grid[i - 1], grid[i])
    sigma = omega - k * vi
    if sigma <= 0:
        raise ValueError("current opposes the wave strongly enough to block it")
    return 2.0 * math.pi / sigma, k, vi


def _profile_root(residual: Callable[[float], float], period: float, depth: float, omega: float) -> float:
    # First positive-intrinsic-frequency root. Near blocking both roots can
    # lie between samples, so refine a local maximum before ruling it out.
    left = middle = 0.0
    previous = value = -omega
    right = wave_number(period, depth) / 8
    while right <= 50 * (omega**2 / G + 1 / depth):
        trial = residual(right)
        if trial >= 0:
            break
        if previous < value > trial:
            from scipy.optimize import minimize_scalar

            peak = minimize_scalar(lambda k: -residual(k), bounds=(left, right), method="bounded")
            if peak.success and peak.fun <= 0:
                middle, right = left, peak.x
                break
        left, middle = middle, right
        previous, value = value, trial
        right *= 1.2
    else:
        raise ValueError("current opposes the wave strongly enough to block it")
    return _brent(residual, middle, right)


def _brent(f: Callable[[float], float], a: float, b: float) -> float:
    from scipy.optimize import brentq

    return float(brentq(f, a, b, xtol=1e-15, rtol=4 * np.finfo(float).eps, maxiter=500))


# ------------------------------------------------------------------ selection
def breaking_height(period: float, depth: float, miche: float = 0.142, depth_ratio: float = 0.78) -> float:
    """Breaking height: the lower of Miche ``0.142 L tanh(kd)`` and ``0.78 d`` (linear L)."""
    miche = _positive(miche, "miche")
    depth_ratio = _positive(depth_ratio, "depth_ratio")
    k = wave_number(period, depth)
    L = 2.0 * math.pi / k
    return min(miche * L * math.tanh(k * depth), depth_ratio * depth)


@dataclass(frozen=True)
class TheoryChoice:
    region: str  # linear / stokes_5th / stream_function / breaking
    steepness: float  # H / (g T^2)
    relative_depth: float  # d / (g T^2)
    ursell: float  # H L^2 / d^3, linear L
    relative_height: float  # H / H_b
    breaking_height: float

    @property
    def method(self) -> str:
        """Numerical method this module uses for the region."""
        return {"linear": "airy", "stokes_5th": "stream_function", "stream_function": "stream_function"}.get(
            self.region, "none")


def select_theory(height: float, period: float, depth: float) -> TheoryChoice:
    """Selection-chart rule (DNV-RP-C205 Fig. 3-2 / API RP 2A-WSD Fig. 2.3.1-3).

    Enter with the apparent period when a current acts. The chart boundaries
    are approximated by register entries ``module.chart.*`` and
    ``dnv.theory.ursell_limit`` (all ``to verify``):

    1. ``H >= H_b`` -> breaking (no regular-wave theory applies);
    2. Ursell number ``> 30`` or ``H/H_b > 0.5`` -> stream function, whatever
       the steepness (long waves in shallow water are nonlinear at low H/(g T^2));
    3. ``H/(g T^2) < 0.001`` -> linear (Airy);
    4. otherwise -> Stokes 5th.
    """
    from digitalmodel.wave_loads.sources import load_register

    reg = load_register()
    height, period, depth = _positive(height, "height"), _positive(period, "period"), _positive(depth, "depth")
    k = wave_number(period, depth)
    L = 2.0 * math.pi / k
    hb = breaking_height(period, depth, float(reg["module.chart.breaking_miche"].require()),
                         float(reg["module.chart.breaking_depth_ratio"].require()))
    gt2 = G * period**2
    ur = height * L**2 / depth**3
    rel = height / hb
    if rel >= 1.0:
        region = "breaking"
    elif ur > float(reg["dnv.theory.ursell_limit"].require()) or rel > float(
            reg["module.chart.stokes5_relative_height"].require()):
        region = "stream_function"  # nonlinear limits take precedence over low steepness
    elif height / gt2 < float(reg["module.chart.linear_steepness"].require()):
        region = "linear"
    else:
        region = "stokes_5th"
    return TheoryChoice(region, height / gt2, depth / gt2, ur, rel, hb)


# ------------------------------------------------------------------------ Airy
@dataclass(frozen=True)
class AiryWave:
    """Linear wave of height ``height``, period ``period`` (in the current frame), depth ``depth``.

    ``stretching``: ``"wheeler"`` evaluates the kinematics at
    ``z' = d (z - eta)/(d + eta)`` up to the instantaneous surface; ``"none"``
    evaluates at ``z`` and the loads stop at still water level.
    """

    height: float
    period: float
    depth: float
    stretching: str = "wheeler"
    k: float = field(init=False)
    omega: float = field(init=False)

    def __post_init__(self) -> None:
        _positive(self.height, "height")
        object.__setattr__(self, "depth", _positive(self.depth, "depth"))
        if self.stretching not in ("wheeler", "none"):
            raise ValueError("stretching must be 'wheeler' or 'none'")
        object.__setattr__(self, "k", wave_number(self.period, self.depth))
        object.__setattr__(self, "omega", 2.0 * math.pi / self.period)

    theory = "airy"

    @property
    def wavelength(self) -> float:
        return 2.0 * math.pi / self.k

    @property
    def celerity(self) -> float:
        return self.omega / self.k

    def surface(self, theta: np.ndarray | float) -> np.ndarray:
        return 0.5 * self.height * np.cos(theta)

    def top(self, theta: float) -> float:
        """Upper limit of the load integral at phase ``theta``."""
        return float(self.surface(theta)) if self.stretching == "wheeler" else 0.0

    def kinematics(self, theta: float, z: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        """(u, du/dt) at elevations ``z`` (<= top) and phase ``theta``."""
        z = np.asarray(z, dtype=float)
        d, k = self.depth, self.k
        if self.stretching == "wheeler":
            eta = float(self.surface(theta))
            z = d * (z - eta) / (d + eta)
        # cosh(k(z+d))/sinh(kd), overflow-safe
        shape = (np.exp(k * z) + np.exp(-k * (z + 2 * d))) / (1.0 - math.exp(-2 * k * d))
        a = 0.5 * self.height
        u = self.omega * a * shape * math.cos(theta)
        dudt = self.omega**2 * a * shape * math.sin(theta)
        return u, dudt


# ------------------------------------------------------------ stream function
@dataclass(frozen=True)
class StreamFunctionWave:
    """Steady nonlinear wave by Fourier stream function (Fenton 1988), order ``order``.

    Solved in units of depth and sqrt(g d). Stream function in the frame
    moving with the wave, height ``Y`` above the seabed::

        psi = -u_bar Y + sum_j B_j sinh(j k Y)/cosh(j k d) cos(j k X)

    Unknowns: k, eta at N+1 points over half a wavelength, B_1..B_N, u_bar, Q,
    R. Conditions: psi = -Q and Bernoulli = R on the surface, mean depth d,
    crest-to-trough height H, and Eulerian mean current ``c - u_bar = c_e``
    (``c_e = 0``: no current; the current is added in the loads).

    Inputs: ``height``, ``period`` and ``depth`` are finite real numbers > 0
    (NaN, inf, None, bool and text raise ``ValueError``). A wave the solver
    cannot converge, including a singular Newton Jacobian near breaking,
    raises ``RuntimeError`` ("stream function did not converge").
    ``order`` is an ``int`` or NumPy integer >= 2 (bool, float, text, None
    raise ``ValueError``).

    If Newton follows an extra crest, the solver retries with smaller
    height increments and twice the Fourier order. ``order`` records the
    order actually used.

    ``tail_ratio`` is ``|E_N| / |E_1|`` of the surface cosine series, a check
    of convergence in the order: above :data:`ORDER_TAIL_LIMIT` a
    :class:`StreamFunctionOrderWarning` is issued; raise ``order`` (e.g. by 4)
    and compare. The residual only shows that the order-``N`` equations are
    solved, not that ``N`` is high enough (issue 6382).
    """

    height: float
    period: float
    depth: float
    order: int = 18
    current_e: float = 0.0
    steps: int | None = None
    k: float = field(init=False)
    celerity: float = field(init=False)
    _B: np.ndarray = field(init=False, repr=False)
    _E: np.ndarray = field(init=False, repr=False)
    _eta_nodes: np.ndarray = field(init=False, repr=False)
    ubar: float = field(init=False)
    Q: float = field(init=False)
    R: float = field(init=False)
    residual: float = field(init=False)
    tail_ratio: float = field(init=False)

    theory = "stream_function"

    def __post_init__(self) -> None:
        h, T, d = (_positive(self.height, "height"), _positive(self.period, "period"),
                   _positive(self.depth, "depth"))
        if isinstance(self.order, bool) or not (
                isinstance(self.order, int)
                or (isinstance(self.order, np.integer) and self.order.dtype.kind in "iu")):
            raise ValueError(f"order must be an integer >= 2, not {type(self.order).__name__}")
        N = int(self.order)
        if N < 2:
            raise ValueError("order must be >= 2")
        Hn, Tn, cen = h / d, T * math.sqrt(G / d), _finite(self.current_e, "current_e") / math.sqrt(G * d)
        kn0 = wave_number(T, d) * d
        hb = breaking_height(T, d) / d
        steps = self.steps or max(1, int(math.ceil(4 * Hn / hb)))
        # Newton can converge to a higher harmonic with extra crests.
        # Retry with smaller increments, allowing 0.01% H for truncation
        # ripple at the surface nodes. The order check below still applies.
        for count, N in ((steps, N), (max(16, 2 * steps), 2 * N)):
            x = self._linear_guess(Hn / count, Tn, kn0, cen, N)
            prev = None
            for s in range(1, count + 1):
                guess = x if prev is None else 2 * x - prev
                prev, x = x, self._solve(guess, Hn * s / count, Tn, cen, N)
            eta = x[1:N + 2]
            if np.all(eta - np.minimum.accumulate(eta) <= 1e-4 * Hn):
                break
        else:
            raise RuntimeError("stream function did not converge to a single crest")
        res = float(np.max(np.abs(self._residuals(x, Hn, Tn, cen, N))))
        if not np.all(np.isfinite(x)) or res > 1e-8:
            raise RuntimeError(f"stream function did not converge (H={h}, T={T}, d={d}, residual {res:.2e})")
        kn = x[0]
        B = x[N + 2:2 * N + 2]
        ubar, Q, R = x[2 * N + 2:2 * N + 5]
        # cosine series of the surface: eta(X) = sum_j E_j cos(j k X)
        m = np.arange(N + 1)
        wts = np.ones(N + 1)
        wts[0] = wts[-1] = 0.5
        E = np.array([2.0 / N * np.sum(wts * eta * np.cos(j * m * np.pi / N)) for j in range(N + 1)])
        E[0] *= 0.5
        E[-1] *= 0.5
        sg = math.sqrt(G * d)
        object.__setattr__(self, "order", N)
        object.__setattr__(self, "k", kn / d)
        object.__setattr__(self, "celerity", 2.0 * math.pi / (kn * Tn) * sg)
        object.__setattr__(self, "_B", B * sg * d)  # dimensional psi coefficients, m2/s
        object.__setattr__(self, "_E", E * d)
        object.__setattr__(self, "_eta_nodes", eta * d)
        object.__setattr__(self, "ubar", float(ubar) * sg)
        object.__setattr__(self, "Q", float(Q) * sg * d)
        object.__setattr__(self, "R", float(R) * G * d)
        object.__setattr__(self, "residual", res)
        tail = float(abs(E[-1]) / abs(E[1])) if E[1] != 0.0 else float("inf")
        object.__setattr__(self, "tail_ratio", tail)
        if not tail <= ORDER_TAIL_LIMIT:
            warnings.warn(StreamFunctionOrderWarning(
                f"stream function order {N} is not converged (H={h}, T={T}, d={d}): |E_N|/|E_1| = {tail:.2e} > "
                f"{ORDER_TAIL_LIMIT:.0e}; raise the order and compare"), stacklevel=3)

    # ---------------------------------------------------------------- solver
    @staticmethod
    def _ratio(jk: np.ndarray, Y: np.ndarray, kind: str) -> np.ndarray:
        """sinh(jkY)/cosh(jk) or cosh(jkY)/cosh(jk) for unit depth, overflow-safe."""
        den = 1.0 + np.exp(-2.0 * jk)
        a, b = np.exp(jk * (Y - 1.0)), np.exp(-jk * (Y + 1.0))
        return (a - b) / den if kind == "s" else (a + b) / den

    @staticmethod
    def _linear_guess(Hn: float, Tn: float, kn: float, cen: float, N: int) -> np.ndarray:
        m = np.arange(N + 1)
        c = 2.0 * math.pi / (kn * Tn)
        ubar = c - cen
        eta = 1.0 + 0.5 * Hn * np.cos(m * np.pi / N)
        B = np.zeros(N)
        B[0] = ubar * 0.5 * Hn / math.tanh(kn)
        return np.concatenate([[kn], eta, B, [ubar, ubar, 0.5 * ubar**2 + 1.0]])

    def _residuals(self, x: np.ndarray, Hn: float, Tn: float, cen: float, N: int) -> np.ndarray:
        k = x[0]
        eta = x[1:N + 2]
        B = x[N + 2:2 * N + 2]
        ubar, Q, R = x[2 * N + 2:2 * N + 5]
        j = np.arange(1, N + 1)[None, :]
        m = np.arange(N + 1)[:, None]
        jk = j * k
        cosx = np.cos(j * m * np.pi / N)
        sinx = np.sin(j * m * np.pi / N)
        Y = eta[:, None]
        S = self._ratio(jk, Y, "s")
        C = self._ratio(jk, Y, "c")
        psi = -ubar * eta + np.sum(B * S * cosx, axis=1)
        U = -ubar + np.sum(jk * B * C * cosx, axis=1)
        W = np.sum(jk * B * S * sinx, axis=1)
        kin = psi + Q
        dyn = 0.5 * (U**2 + W**2) + eta - R
        w = np.ones(N + 1)
        w[0] = w[-1] = 0.5
        mean = np.sum(w * eta) / N - 1.0
        hgt = eta[0] - eta[-1] - Hn
        c = 2.0 * math.pi / (k * Tn)
        cur = c - ubar - cen
        return np.concatenate([kin, dyn, [mean, hgt, cur]])

    def _solve(self, guess: np.ndarray, Hn: float, Tn: float, cen: float, N: int) -> np.ndarray:
        x = guess.copy()
        n = x.size
        for _ in range(60):
            r = self._residuals(x, Hn, Tn, cen, N)
            if np.max(np.abs(r)) < 1e-12:
                break
            J = np.empty((n, n))
            for i in range(n):
                dx = 1e-7 * max(1.0, abs(x[i]))
                xp = x.copy()
                xp[i] += dx
                J[:, i] = (self._residuals(xp, Hn, Tn, cen, N) - r) / dx
            try:
                step = np.linalg.solve(J, -r)
            except np.linalg.LinAlgError as exc:  # singular Jacobian near breaking (#6377)
                raise RuntimeError(f"stream function did not converge (H/d={Hn:.4g}, "
                                   f"T*sqrt(g/d)={Tn:.4g}): singular Jacobian") from exc
            # damp large steps
            scale = min(1.0, 0.5 / max(1e-30, float(np.max(np.abs(step[1:N + 2])))))
            x = x + scale * step
        return x

    # ------------------------------------------------------------ kinematics
    @property
    def wavelength(self) -> float:
        return 2.0 * math.pi / self.k

    @property
    def omega(self) -> float:
        return 2.0 * math.pi / self.period

    def surface(self, theta: np.ndarray | float) -> np.ndarray:
        j = np.arange(self._E.size)
        th = np.asarray(theta, dtype=float)
        return np.sum(self._E * np.cos(np.multiply.outer(th, j)), axis=-1) - self.depth

    def top(self, theta: float) -> float:
        return float(self.surface(theta))

    def _terms(self, Y: np.ndarray) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        d, k = self.depth, self.k
        j = np.arange(1, self._B.size + 1)
        jk = j * k
        a = np.exp(np.multiply.outer(Y - d, jk))
        b = np.exp(-np.multiply.outer(Y + d, jk))
        den = 1.0 + np.exp(-2.0 * jk * d)
        return jk, (a - b) / den, (a + b) / den

    def kinematics(self, theta: float, z: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        """(u, du/dt) in the fixed frame at elevations ``z`` and phase ``theta = k X``."""
        Y = np.asarray(z, dtype=float) + self.depth
        jk, S, C = self._terms(Y)
        j = np.arange(1, self._B.size + 1)
        cos_, sin_ = np.cos(j * theta), np.sin(j * theta)
        U = -self.ubar + np.sum(jk * self._B * C * cos_, axis=-1)
        dU_dX = -np.sum(jk**2 * self._B * C * sin_, axis=-1)
        u = self.celerity + U
        dudt = -self.celerity * dU_dX  # local acceleration of a steady progressive wave
        return u, dudt

    def kinematics_full(self, theta: float, z: np.ndarray) -> dict[str, np.ndarray]:
        """u, w, local and total horizontal acceleration."""
        Y = np.asarray(z, dtype=float) + self.depth
        jk, S, C = self._terms(Y)
        j = np.arange(1, self._B.size + 1)
        cos_, sin_ = np.cos(j * theta), np.sin(j * theta)
        U = -self.ubar + np.sum(jk * self._B * C * cos_, axis=-1)
        W = np.sum(jk * self._B * S * sin_, axis=-1)
        dU_dX = -np.sum(jk**2 * self._B * C * sin_, axis=-1)
        dU_dY = np.sum(jk**2 * self._B * S * cos_, axis=-1)
        return {"u": self.celerity + U, "w": W, "dudt": -self.celerity * dU_dX,
                "Dudt": U * dU_dX + W * dU_dY}


def make_wave(method: str, height: float, period: float, depth: float, order: int = 18,
              stretching: str = "wheeler") -> AiryWave | StreamFunctionWave:
    if method == "airy":
        return AiryWave(height, period, depth, stretching)
    if method == "stream_function":
        return StreamFunctionWave(height, period, depth, order)
    raise ValueError(f"no wave method for {method!r}")
