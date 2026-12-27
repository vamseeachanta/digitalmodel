"""Dry-gas well flowing bottom-hole pressure: average T-z and Cullender-Smith.

Single-phase gas in a tubing string of constant diameter, linear temperature
profile between wellhead and bottom (issue #7836). US field units:

* ``sg`` gas specific gravity (air = 1); ``d`` tubing ID, in; ``e_d`` relative
  roughness; ``L`` measured depth, ft; ``theta`` inclination **from vertical**,
  deg; ``p_hf`` flowing wellhead pressure, psia; ``T_hf``, ``T_wf`` wellhead
  and bottom-hole temperature, degF (degR = degF + 460 in the formulas);
* ``q`` gas rate in **MMscf/d**. The average T-z formula uses Mscf/d
  (``1000*q``); the Cullender-Smith integrand uses MMscf/d.

Common relations: Standing pseudo-criticals ``Ppc = 677 + 15 sg - 37.5 sg^2``
psia and ``Tpc = 168 + 325 sg - 12.5 sg^2`` degR; Brill-Beggs z-factor (its
``A`` term ends in ``-0.101``, which the golden cases require); fully rough
Moody factor ``f = [1/(1.74 - 2 log10(2 e_d))]^2``.

Average T-z: ``s = 0.0375 sg L cos(theta)/(T z)`` and
``p_wf^2 = e^s p_hf^2 + 6.67e-4 (e^s - 1) f q_M^2 z^2 T^2/(d^5 cos(theta))``
with ``T``, ``z`` at the mean temperature and mean pressure; implicit in
``p_wf`` through ``z``.

Cullender-Smith, two steps with a mid-depth node:
``I(p, T) = (p/(zT))/(0.001 cos(theta) (p/(zT))^2 + 0.6666 f q^2/d^5)`` and
``p_lo - p_up = 18.75 sg L/(I_lo + I_up)`` per step (trapezoid over L/2).

Each implicit pressure is found by bisection on ``[p_upper, 10 p_hf + 5000]``.
The average T-z residual uses ``expm1(s)`` for ``e^s - 1`` so the friction
term survives near horizontal (issue #8753).

Accepted inputs (each checked with ``digitalmodel.common.validate``; booleans,
None, complex, time values, masked values and text raise TypeError): ``sg``,
``d``, ``e_d``, ``L``, ``p_hf`` real, finite and positive, ``e_d < 0.5``; ``q``
real, finite and non-negative; ``theta`` finite with ``|theta| < 90``;
``T_hf``, ``T_wf`` finite with Tpr > 0.92 at the colder end (the refusal names
it; a Tpr within 1e-9 of 0.92 counts as on the limit and is refused);
``degrees_per_radian`` None or real, finite and positive. A result is refused
(ValueError) when Brill-Beggs z is not positive at a node the answer uses (the
mean state for average T-z; wellhead, mid-depth and bottom for
Cullender-Smith), or when the answer does not satisfy its own equation: the
average T-z residual within ``1e-9 p_wf^2``, each Cullender-Smith step within
``1e-9 * 18.75 sg L + 1e-11 p_lo |I_lo + I_up|``. Bisection may probe
pressures where z <= 0 on its way.
The legacy workbook converts degrees with ``theta/57.3``; the default here is
exact radians. Pass ``degrees_per_radian=57.3`` to reproduce the workbook to
the last digit (for theta = 20 deg the bottom pressure moves by about 2e-6
relative).

References (not confirmed in this round): Cullender and Smith (1956), Trans.
AIME 207; Katz et al. (1959), Handbook of Natural Gas Engineering; Guo, Lyons
and Ghalambor (2007), Petroleum Production Engineering, ch. 4; Standing
(1977); Brill and Beggs (1974). The Standing and Brill-Beggs helpers are
private here until the gas PVT port (#7824) merges.
"""

from __future__ import annotations

from dataclasses import dataclass
import math

from digitalmodel.common.validate import finite, positive

__all__ = [
    "AverageTzResult",
    "CullenderSmithResult",
    "gas_bhp_average_tz",
    "gas_bhp_cullender_smith",
]

_RANKINE = 460.0
_TPR_MIN = 0.92


def _tpr_ok(t: float) -> bool:
    """Brill-Beggs range ``Tpr > 0.92``; a value within 1e-9 of 0.92 counts as on it."""
    return t > _TPR_MIN and not math.isclose(t, _TPR_MIN, rel_tol=1e-9)


def _standing_pseudo_criticals(sg: float) -> tuple[float, float]:
    """Return (Ppc psia, Tpc degR), Standing (1977)."""
    return 677.0 + 15.0 * sg - 37.5 * sg * sg, 168.0 + 325.0 * sg - 12.5 * sg * sg


def _z_brill_beggs(T_R: float, p_psia: float, Tpc: float, Ppc: float) -> float:
    """Brill-Beggs (1974) explicit z-factor; refuses ``Tpr <= 0.92``."""
    t = T_R / Tpc
    pr = p_psia / Ppc
    if not _tpr_ok(t):
        raise ValueError(f"Brill-Beggs z needs Tpr > 0.92, got {t:.4f}")
    a = 1.39 * math.sqrt(t - 0.92) - 0.36 * t - 0.101
    b = ((0.62 - 0.23 * t) * pr + (0.066 / (t - 0.86) - 0.037) * pr * pr
         + 0.32 * pr ** 6 / 10.0 ** (9.0 * (t - 1.0)))
    c = 0.132 - 0.32 * math.log10(t)
    d = 10.0 ** (0.3106 - 0.49 * t + 0.1824 * t * t)
    return a + (1.0 - a) * math.exp(-b) + c * pr ** d


def _moody_fully_rough(e_d: float) -> float:
    return (1.0 / (1.74 - 2.0 * math.log10(2.0 * e_d))) ** 2


def _bisect(fn, lo: float, hi: float) -> float:
    f_lo = fn(lo)
    if f_lo == 0.0:
        return lo
    if (f_lo > 0.0) == (fn(hi) > 0.0):
        raise ValueError("no root in the pressure bracket [p_upper, 10 p_hf + 5000]")
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        f_mid = fn(mid)
        if (f_mid > 0.0) == (f_lo > 0.0):
            lo, f_lo = mid, f_mid
        else:
            hi = mid
        if hi - lo <= 1e-12 * hi:
            break
    return 0.5 * (lo + hi)


def _require_positive_z(where: str, z: float) -> None:
    if not z > 0.0:
        raise ValueError(f"Brill-Beggs z is {z!r} (not positive) at {where}; "
                         "the correlation is outside its range for these inputs")


def _common(sg, d, e_d, L, theta, p_hf, T_hf, T_wf, q, degrees_per_radian):
    sg, d, e_d, L = (finite(n, v) for n, v in (("sg", sg), ("d", d), ("e_d", e_d), ("L", L)))
    theta, p_hf, q = finite("theta", theta), finite("p_hf", p_hf), finite("q", q)
    T_hf, T_wf = finite("T_hf", T_hf), finite("T_wf", T_wf)
    for name, value in (("sg", sg), ("d", d), ("e_d", e_d), ("L", L), ("p_hf", p_hf)):
        if value <= 0.0:
            raise ValueError(f"{name} must be positive, got {value!r}")
    if q < 0.0:
        raise ValueError(f"q must be nonnegative, got {q!r}")
    if abs(theta) >= 90.0:
        raise ValueError(f"|theta| must be below 90 deg from vertical, got {theta!r}")
    if e_d >= 0.5:
        raise ValueError(f"e_d must be below 0.5, got {e_d!r}")
    rad = math.radians(theta) if degrees_per_radian is None else theta / positive(
        "degrees_per_radian", degrees_per_radian)
    Ppc, Tpc = _standing_pseudo_criticals(sg)
    # The linear temperature profile reaches both ends; name the colder one.
    name, T_cold = ("T_wf", T_wf) if T_wf < T_hf else ("T_hf", T_hf)
    t_cold = (T_cold + _RANKINE) / Tpc
    if not _tpr_ok(t_cold):
        raise ValueError(
            f"Brill-Beggs z needs Tpr > 0.92 along the tubing; at {name} = {T_cold!r} degF "
            f"Tpr = {t_cold:.4f} (Tpc = {Tpc:.4f} degR)")
    return sg, d, L, p_hf, q, T_hf, T_wf, math.cos(rad), Ppc, Tpc, _moody_fully_rough(e_d)


@dataclass(frozen=True)
class AverageTzResult:
    """Average T-z result: pressures psia, temperatures degR."""

    p_wf_psia: float
    Ppc_psia: float
    Tpc_R: float
    f_moody: float
    T_avg_R: float
    z_avg: float
    s: float


@dataclass(frozen=True)
class CullenderSmithResult:
    """Cullender-Smith result: pressures psia; ``I_*`` integrands at hf, mf, wf."""

    p_wf_psia: float
    p_mf_psia: float
    Ppc_psia: float
    Tpc_R: float
    f_moody: float
    I_hf: float
    I_mf: float
    I_wf: float
    z_wf: float


def gas_bhp_average_tz(
    sg: float, d: float, e_d: float, L: float, theta: float, p_hf: float,
    T_hf: float, T_wf: float, q: float, *, degrees_per_radian: float | None = None,
) -> AverageTzResult:
    """Flowing bottom-hole pressure, psia, by the average temperature and z method.

    ``q`` in MMscf/d (converted to Mscf/d inside); theta from vertical, deg.
    """
    sg, d, L, p_hf, q, T_hf, T_wf, cos_t, Ppc, Tpc, f = _common(
        sg, d, e_d, L, theta, p_hf, T_hf, T_wf, q, degrees_per_radian)
    T = 0.5 * (T_hf + T_wf) + _RANKINE
    q_m = 1000.0 * q

    def terms(p_wf: float) -> tuple[float, float]:
        z = _z_brill_beggs(T, 0.5 * (p_hf + p_wf), Tpc, Ppc)
        return z, 0.0375 * sg * L * cos_t / (T * z)

    def residual(p_wf: float) -> float:
        z, s = terms(p_wf)
        if s > 700.0:  # z -> 0+ while bisecting: the right side overflows to +inf
            return -math.inf
        # expm1 keeps the friction term when s is tiny (theta near 90 deg).
        return p_wf * p_wf - (math.exp(s) * p_hf * p_hf + 6.67e-4 * math.expm1(s) * f
                              * q_m * q_m * z * z * T * T / (d ** 5 * cos_t))

    p_wf = _bisect(residual, p_hf, 10.0 * p_hf + 5000.0)
    z, s = terms(p_wf)
    _require_positive_z("the mean pressure and temperature", z)
    if not abs(residual(p_wf)) <= 1e-9 * p_wf * p_wf:
        raise ValueError("average T-z did not converge to its equation for these inputs")
    return AverageTzResult(p_wf, Ppc, Tpc, f, T, z, s)


def gas_bhp_cullender_smith(
    sg: float, d: float, e_d: float, L: float, theta: float, p_hf: float,
    T_hf: float, T_wf: float, q: float, *, degrees_per_radian: float | None = None,
) -> CullenderSmithResult:
    """Flowing bottom-hole pressure, psia, by two-step Cullender-Smith.

    ``q`` in MMscf/d; theta from vertical, deg; mid-depth node at ``L/2``.
    """
    sg, d, L, p_hf, q, T_hf, T_wf, cos_t, Ppc, Tpc, f = _common(
        sg, d, e_d, L, theta, p_hf, T_hf, T_wf, q, degrees_per_radian)
    friction = 0.6666 * f * q * q / d ** 5
    T_mf = 0.5 * (T_hf + T_wf)

    def z_at(p: float, T_F: float) -> float:
        return _z_brill_beggs(T_F + _RANKINE, p, Tpc, Ppc)

    def integrand(p: float, T_F: float) -> float:
        T = T_F + _RANKINE
        x = p / (z_at(p, T_F) * T)
        return x / (0.001 * cos_t * x * x + friction)

    def check_step(where: str, p_up: float, i_up: float, p_lo: float, i_lo: float) -> None:
        # The bisection can land on the pole I_lo = -I_up; the step must satisfy its equation.
        s_i = i_lo + i_up
        if not abs((p_lo - p_up) * s_i - rhs) <= 1e-9 * rhs + 1e-11 * p_lo * abs(s_i):
            raise ValueError(f"Cullender-Smith step to {where} does not satisfy its equation")

    rhs = 18.75 * sg * L
    hi = 10.0 * p_hf + 5000.0
    # Bisection may probe z <= 0 pressures; only the nodes of the answer must have z > 0.
    _require_positive_z("the wellhead", z_at(p_hf, T_hf))
    i_hf = integrand(p_hf, T_hf)
    p_mf = _bisect(lambda p: p - p_hf - rhs / (integrand(p, T_mf) + i_hf), p_hf, hi)
    _require_positive_z("the mid-depth node", z_at(p_mf, T_mf))
    i_mf = integrand(p_mf, T_mf)
    check_step("the mid-depth node", p_hf, i_hf, p_mf, i_mf)
    p_wf = _bisect(lambda p: p - p_mf - rhs / (integrand(p, T_wf) + i_mf), p_mf, hi)
    z_wf = z_at(p_wf, T_wf)
    _require_positive_z("the bottom", z_wf)
    i_wf = integrand(p_wf, T_wf)
    check_step("the bottom", p_mf, i_mf, p_wf, i_wf)
    return CullenderSmithResult(p_wf, p_mf, Ppc, Tpc, f, i_hf, i_mf, i_wf, z_wf)
