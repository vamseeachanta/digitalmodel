"""Reeling cycle by stage with bilinear kinematic hardening (issue #5870).

Fourth slice of issue #5870, built on ``moment_curvature`` (EPP section) and
``reeling_cycle`` (EPP reverse bend). This module adds linear (bilinear)
kinematic hardening and traces one pipe section through the stages of the
reeling cycle: reel on, reel off, aligner, straightener and release. Each
stage reports the curvature, the moment, the outer-fibre nominal strain and
the outer-fibre plastic and accumulated plastic strain. The residual curvature
after straightening and the straightener setting for zero residual follow.

Material (bilinear, kinematic hardening)
----------------------------------------
Parameters: Young's modulus ``E``, yield stress ``sigma_y`` and the
post-yield tangent modulus ``E_t = h E`` (``0 <= h < 1``). ``h = 0`` is
elastic-perfectly-plastic. Kinematic hardening means that the elastic range
stays ``2 sigma_y`` wide and moves with the stress (Prager's rule), so a
reverse bend yields after a stress change of ``2 sigma_y``. All parameters are
caller inputs; no grade value is assumed.

Closed form (route 1)
---------------------
In one dimension the bilinear kinematic material equals two elements in
parallel: a linear spring of modulus ``h E`` and an EPP element of modulus
``(1 - h) E`` and yield stress ``(1 - h) sigma_y``. The EPP element yields at
the same strain ``sigma_y / E``. Both parts act on the same fibre strain
``kappa * y``, so the section moment is::

    M(kappa) = h E I kappa + (1 - h) M_epp(kappa)

with ``M_epp`` the EPP tube moment of ``moment_curvature.epp_moment``. The
section is a parallel set of EPP fibres plus a linear part, so Masing's rule
with the memory rules is exact. The rules are the extended Masing rules as
listed in MCEER-15-0002 (Bolisetti and Whittaker, 2015), sec. 2.1.2.2,
rules 2-4, after Kramer (1996): rule 2, after a reversal at
``(kappa_p, M_p)`` the branch is ``M_p + 2 M_mono((kappa - kappa_p) / 2)``;
rule 3, a branch that passes the past maximum curvature returns to the
monotonic curve (for the branch from the first reversal, at ``-kappa_p``);
rule 4, a branch that crosses the curve of an earlier cycle closes that inner
loop and the path continues on the earlier branch. That report states the
rules for soil hysteresis; the tube-specific justification is the
parallel-fibre form above (each fibre is bilinear kinematic, and a parallel
set of such elements obeys these rules exactly), checked against route 2.

Fibre model (route 2)
---------------------
``KinematicFibreSection`` tracks plastic strain and back stress in every fibre
of the annulus (polar midpoint grid, as ``reeling_cycle.FibreSection``). One
return-mapping step is exact for a monotone strain increment of a bilinear
material. It uses neither Masing's rule nor the ring formula.

Not represented: ovalisation, axial force (back tension), internal pressure,
non-linear (Ramberg-Osgood) hardening, girth-weld mismatch and liner.

Hand checks
-----------
- elastic limit: ``kappa_y = 2 sigma_y / (E D)``, ``M_y = sigma_y I / r_o``;
- reel strain: ``eps = D / (2 R)`` with ``R`` the bend radius to the pipe
  centreline;
- thin-walled fully plastic moment ``M_p = 4 R_m^2 t sigma_y`` with ``R_m``
  the mean radius. The exact EPP tube value is
  ``sigma_y (D^3 - D_i^3) / 6 = 4 R_m^2 t sigma_y + sigma_y t^3 / 3``.

Code thresholds (for example DNV-ST-F101 strain values) are caller inputs; this
module states no standard value.
"""

from __future__ import annotations

import math
from typing import Dict, Iterable, List, Optional, Sequence, Tuple

import numpy as np
from scipy.optimize import brentq

from digitalmodel.common import validate
from digitalmodel.pipelay.moment_curvature import TubeSection, epp_moment

__all__ = [
    "thin_tube_plastic_moment",
    "reeling_strain",
    "bilinear_moment",
    "masing_moment_history",
    "outer_fibre_strain_history",
    "KinematicFibreSection",
    "reeling_stage_curvatures",
    "straightener_curvature_for_zero_residual_cycle",
    "reeling_cycle_report",
    "reeling_cycle_eca_inputs",
]


def _finite(name: str, value: float) -> float:
    return _scalar(validate.finite, name, value)


def _positive(name: str, value: float) -> float:
    value = _finite(name, value)
    if value <= 0.0:
        raise ValueError(f"{name} must be positive; got {value!r}")
    return value


def _ratio(hardening_ratio: float) -> float:
    h = _finite("hardening_ratio", hardening_ratio)
    if not 0.0 <= h < 1.0:
        raise ValueError(f"hardening_ratio must be in [0, 1); got {h!r}")
    return h


# --------------------------------------------------------------------------
# Hand checks
# --------------------------------------------------------------------------


def thin_tube_plastic_moment(
    mean_radius_m: float, wall_thickness_m: float, yield_stress_pa: float
) -> float:
    """Thin-walled fully plastic moment ``4 R_m^2 t sigma_y`` (N m)."""
    r = _positive("mean_radius_m", mean_radius_m)
    t = _positive("wall_thickness_m", wall_thickness_m)
    s = _positive("yield_stress_pa", yield_stress_pa)
    return 4.0 * r * r * t * s


def reeling_strain(outer_diameter_m: float, bend_radius_m: float) -> float:
    """Outer-fibre nominal bending strain ``D / (2 R)``.

    ``bend_radius_m`` is the radius to the pipe centreline (for the first wrap
    on a reel, the hub radius plus ``D / 2`` and any coating).
    """
    d = _positive("outer_diameter_m", outer_diameter_m)
    r = _positive("bend_radius_m", bend_radius_m)
    return d / (2.0 * r)


# --------------------------------------------------------------------------
# Route 1: closed form with Masing memory
# --------------------------------------------------------------------------


def bilinear_moment(
    section: TubeSection, curvature_1_per_m: float, hardening_ratio: float
) -> float:
    """Monotonic moment (N m) of the bilinear kinematic tube at a curvature."""
    h = _ratio(hardening_ratio)
    k = _finite("curvature_1_per_m", curvature_1_per_m)
    ei = section.youngs_modulus_pa * section.second_moment_m4
    return h * ei * k + (1.0 - h) * epp_moment(section, k)


def masing_moment_history(
    section: TubeSection,
    curvatures: Sequence[float],
    hardening_ratio: float = 0.0,
) -> List[float]:
    """Moments (N m) along a piecewise-monotone curvature history.

    The history starts straight and stress-free; each listed curvature is
    reached monotonically from the previous one. Masing's rule with the memory
    rules (see module docstring) gives each moment in closed form.
    """
    h = _ratio(hardening_ratio)
    ks = [_finite("curvature", k) for k in curvatures]
    if not ks:
        raise ValueError("curvatures must not be empty")

    def mono(k: float) -> float:
        return bilinear_moment(section, k, h)

    stack: List[Tuple[float, float]] = []  # reversal points (kappa, M)
    k_cur, m_cur, direction = 0.0, 0.0, 0.0
    out: List[float] = []
    for kt in ks:
        step = kt - k_cur
        if step == 0.0:
            out.append(m_cur)
            continue
        d = math.copysign(1.0, step)
        if direction != 0.0 and d != direction:
            stack.append((k_cur, m_cur))
        direction = d
        # Close inner loops that the target passes.
        while stack:
            limit = stack[-2][0] if len(stack) >= 2 else -stack[0][0]
            if (kt - limit) * d >= 0.0:
                if len(stack) >= 2:
                    del stack[-2:]
                else:
                    stack.pop()
            else:
                break
        if stack:
            kp, mp = stack[-1]
            m_cur = mp + 2.0 * mono((kt - kp) / 2.0)
        else:
            m_cur = mono(kt)
        k_cur = kt
        out.append(m_cur)
    return out


def outer_fibre_strain_history(
    section: TubeSection,
    curvatures: Sequence[float],
    hardening_ratio: float = 0.0,
) -> List[Dict[str, float]]:
    """Scalar bilinear-kinematic recursion for the outer fibre (``y = r_o``).

    Independent of the section integration: the outer-fibre strain is
    ``kappa * r_o`` whatever the section moment is.
    """
    h = _ratio(hardening_ratio)
    e, sy = section.youngs_modulus_pa, section.yield_stress_pa
    hk = e * h / (1.0 - h)  # kinematic modulus: E_t = E H / (E + H)
    eps_p = alpha = accum = 0.0
    rows = []
    for k in curvatures:
        eps = _finite("curvature", k) * section.outer_radius_m
        sig_tr = e * (eps - eps_p)
        xi = sig_tr - alpha
        f = abs(xi) - sy
        if f > 0.0:
            dg = f / (e + hk)
            s = math.copysign(1.0, xi)
            eps_p += dg * s
            alpha += hk * dg * s
            accum += dg
        rows.append(
            {
                "total_strain": eps,
                "plastic_strain": eps_p,
                "accumulated_plastic_strain": accum,
                "stress_pa": e * (eps - eps_p),
            }
        )
    return rows


# --------------------------------------------------------------------------
# Route 2: fibre model with kinematic hardening
# --------------------------------------------------------------------------


class KinematicFibreSection:
    """Bilinear kinematic-hardening fibre model of a ``TubeSection``."""

    def __init__(
        self,
        section: TubeSection,
        hardening_ratio: float = 0.0,
        n_radial: int = 16,
        n_theta: int = 720,
    ):
        n_radial, n_theta = int(n_radial), int(n_theta)
        if n_radial < 1 or n_theta < 4:
            raise ValueError("n_radial must be >= 1 and n_theta >= 4")
        self.section = section
        self.hardening_ratio = _ratio(hardening_ratio)
        e = section.youngs_modulus_pa
        self._hk = e * self.hardening_ratio / (1.0 - self.hardening_ratio)
        ri, ro = section.inner_radius_m, section.outer_radius_m
        dr, dt = (ro - ri) / n_radial, 2.0 * math.pi / n_theta
        r = ri + (np.arange(n_radial) + 0.5) * dr
        th = (np.arange(n_theta) + 0.5) * dt
        rr, tt = np.meshgrid(r, th, indexing="ij")
        # Last entry: zero-area tracking fibre at the outer fibre.
        self._y = np.append((rr * np.sin(tt)).ravel(), ro)
        self._area = np.append((rr * dr * dt).ravel(), 0.0)
        self._eps_p = np.zeros_like(self._y)
        self._alpha = np.zeros_like(self._y)
        self._accum = np.zeros_like(self._y)
        self.curvature_1_per_m = 0.0
        self.bending_stiffness_nm2 = e * float(np.sum(self._area * self._y**2))

    def _trial(self, kappa: float):
        e, sy = self.section.youngs_modulus_pa, self.section.yield_stress_pa
        sig_tr = e * (kappa * self._y - self._eps_p)
        xi = sig_tr - self._alpha
        f = np.abs(xi) - sy
        dg = np.where(f > 0.0, f / (e + self._hk), 0.0)
        s = np.sign(xi)
        sigma = sig_tr - e * dg * s
        moment = float(np.sum(sigma * self._y * self._area))
        return moment, dg * s, dg

    def bend_to(self, curvature_1_per_m: float) -> dict:
        """Move monotonically to ``curvature`` and return the state there."""
        kappa = _finite("curvature_1_per_m", curvature_1_per_m)
        moment, d_eps_p, dg = self._trial(kappa)
        self._eps_p = self._eps_p + d_eps_p
        self._alpha = self._alpha + self._hk * d_eps_p
        self._accum = self._accum + dg
        self.curvature_1_per_m = kappa
        return {
            "curvature_1_per_m": kappa,
            "moment_nm": moment,
            "outer_fibre_plastic_strain": float(self._eps_p[-1]),
            "outer_fibre_accumulated_plastic_strain": float(self._accum[-1]),
            "max_accumulated_plastic_strain": float(self._accum.max()),
        }

    def release(self) -> dict:
        """Release to zero moment (elastic check enforced); return the state."""
        moment, _, _ = self._trial(self.curvature_1_per_m)
        k_res = self.curvature_1_per_m - moment / self.bending_stiffness_nm2
        check, _, dg = self._trial(k_res)
        if np.any(dg != 0.0) or abs(check) > 1e-9 * self.section.yield_moment_nm:
            raise ValueError("release is not elastic (reverse yield)")
        return self.bend_to(k_res)


# --------------------------------------------------------------------------
# Reeling cycle by stage
# --------------------------------------------------------------------------

STAGES = ("reel_on", "reel_off", "aligner", "straightener")


def reeling_stage_curvatures(
    reel_radius_m: float,
    aligner_radius_m: float,
    straightener_curvature_1_per_m: float,
    aligner_same_sense: bool = True,
    reel_off_curvature_1_per_m: float = 0.0,
) -> Dict[str, float]:
    """Signed curvature (1/m) at each stage; the reel bend is positive.

    ``reel_off`` is the curvature of the span between reel and aligner (zero
    for a straight span). Whether the aligner bends the pipe in the same sense
    as the reel depends on the vessel layout; it is an input.
    """
    kr = 1.0 / _positive("reel_radius_m", reel_radius_m)
    if not isinstance(aligner_same_sense, (bool, np.bool_)):
        raise TypeError("aligner_same_sense must be boolean")
    ka = 1.0 / _positive("aligner_radius_m", aligner_radius_m)
    return {
        "reel_on": kr,
        "reel_off": _finite("reel_off_curvature_1_per_m", reel_off_curvature_1_per_m),
        "aligner": ka if aligner_same_sense else -ka,
        "straightener": _finite(
            "straightener_curvature_1_per_m", straightener_curvature_1_per_m
        ),
    }


def _release_from(section: TubeSection, kappa: float, moment: float) -> float:
    """Curvature after an elastic release from ``(kappa, moment)``."""
    ei = section.youngs_modulus_pa * section.second_moment_m4
    return kappa - moment / ei


def _checked_release(
    section: TubeSection, history: Sequence[float], h: float
) -> Tuple[float, float]:
    """Moment at the end of ``history`` and the residual curvature on release.

    The release is checked on the same Masing path: moving on to the residual
    curvature must bring the moment to zero. If any part of the unloading
    yields, the Masing moment there differs from the elastic prediction and
    the release is refused.

    A second check covers the outer fibres: near the elastic limit only a thin
    outer layer may yield, leaving a moment inside the tolerance above. The
    outer-fibre accumulated plastic strain must not grow on release (roundoff
    tolerance ``1e-9`` of the yield strain).
    """
    m_end = masing_moment_history(section, history, h)[-1]
    k_res = _release_from(section, history[-1], m_end)
    path = list(history) + [k_res]
    m_res = masing_moment_history(section, path, h)[-1]
    if abs(m_res) > 1e-9 * section.yield_moment_nm:
        raise ValueError(
            "release is not elastic (reverse yield during unloading); "
            f"moment left at the elastic residual curvature: {m_res:.6g} N m"
        )
    fibre = outer_fibre_strain_history(section, path, h)
    key = "accumulated_plastic_strain"
    d_accum = fibre[-1][key] - fibre[-2][key]
    eps_y = section.yield_stress_pa / section.youngs_modulus_pa
    if d_accum > 1e-9 * eps_y:
        raise ValueError(
            "release is not elastic (outer-fibre reverse yield during "
            f"unloading); outer-fibre plastic strain increment: {d_accum:.6g}"
        )
    return m_end, k_res


def straightener_curvature_for_zero_residual_cycle(
    section: TubeSection,
    reel_radius_m: float,
    aligner_radius_m: float,
    hardening_ratio: float = 0.0,
    aligner_same_sense: bool = True,
    reel_off_curvature_1_per_m: float = 0.0,
) -> float:
    """Straightener curvature (1/m) that leaves zero residual after release.

    Solved on the closed-form route (Masing with memory) for
    ``g(k) = k - M(k) / (E I) = 0``. The bracket is plus and minus the largest
    earlier curvature, where the section is back on the monotonic curve and
    ``g`` has opposite signs; ``g`` does not decrease in between because no
    Masing branch is stiffer than ``E I``. Trial points are not required to
    release elastically; the elastic release is checked at the solution only.
    A cycle that stays elastic needs no straightening: the setting is zero.
    """
    h = _ratio(hardening_ratio)
    c = reeling_stage_curvatures(
        reel_radius_m, aligner_radius_m, 0.0, aligner_same_sense,
        reel_off_curvature_1_per_m,
    )
    pre = [c["reel_on"], c["reel_off"], c["aligner"]]
    kmax = max(abs(k) for k in pre)
    if kmax <= section.yield_curvature_1_per_m:
        return 0.0

    def g(ks: float) -> float:
        m = masing_moment_history(section, pre + [ks], h)[-1]
        return _release_from(section, ks, m)

    lo, hi = -kmax, kmax
    if g(lo) * g(hi) > 0.0:
        raise ValueError("no zero-residual straightener setting in the bracket")
    ks = float(brentq(g, lo, hi, xtol=1e-14 * kmax, rtol=1e-12))
    _checked_release(section, pre + [ks], h)
    return ks


def _compare(value: float, threshold: Optional[float]) -> Optional[dict]:
    if threshold is None:
        return None
    thr = _positive("threshold", threshold)
    return {
        "threshold": thr,
        "utilisation": value / thr,
        "exceeds": value > thr,
    }


def reeling_cycle_report(
    section: TubeSection,
    reel_radius_m: float,
    aligner_radius_m: float,
    hardening_ratio: float = 0.0,
    straightener_curvature_1_per_m: Optional[float] = None,
    aligner_same_sense: bool = True,
    reel_off_curvature_1_per_m: float = 0.0,
    nominal_strain_threshold: Optional[float] = None,
    accumulated_plastic_strain_threshold: Optional[float] = None,
) -> dict:
    """Moment, curvature and outer-fibre strain at each stage of the cycle.

    ``straightener_curvature_1_per_m=None`` uses the zero-residual setting.
    The two thresholds are caller inputs (for example the code strain values
    for an ECA trigger and for plastic-deformation material requirements);
    when omitted the comparison is reported as ``None``.
    """
    h = _ratio(hardening_ratio)
    ks_zero = straightener_curvature_for_zero_residual_cycle(
        section, reel_radius_m, aligner_radius_m, h, aligner_same_sense,
        reel_off_curvature_1_per_m,
    )
    ks = ks_zero if straightener_curvature_1_per_m is None else _finite(
        "straightener_curvature_1_per_m", straightener_curvature_1_per_m
    )
    c = reeling_stage_curvatures(
        reel_radius_m, aligner_radius_m, ks, aligner_same_sense,
        reel_off_curvature_1_per_m,
    )
    history = [c[s] for s in STAGES]
    moments = masing_moment_history(section, history, h)
    fibre = outer_fibre_strain_history(section, history, h)
    ro, my, ky = section.outer_radius_m, section.yield_moment_nm, section.yield_curvature_1_per_m
    rows = []
    for stage, k, m, f in zip(STAGES, history, moments, fibre):
        nominal = abs(k) * ro
        rows.append(
            {
                "stage": stage,
                "curvature_1_per_m": k,
                "curvature_ratio": k / ky,
                "moment_nm": m,
                "moment_ratio": m / my,
                "outer_fibre_nominal_strain": nominal,
                "outer_fibre_plastic_strain": f["plastic_strain"],
                "outer_fibre_accumulated_plastic_strain": f["accumulated_plastic_strain"],
                "nominal_strain_check": _compare(nominal, nominal_strain_threshold),
                "accumulated_plastic_strain_check": _compare(
                    f["accumulated_plastic_strain"], accumulated_plastic_strain_threshold
                ),
            }
        )
    _, residual = _checked_release(section, history, h)
    kr = c["reel_on"]
    return {
        "hardening_ratio": h,
        "yield_curvature_1_per_m": ky,
        "yield_moment_nm": my,
        "plastic_moment_nm": section.plastic_moment_nm,
        "stages": rows,
        "straightener_curvature_1_per_m": ks,
        "zero_residual_straightener_curvature_1_per_m": ks_zero,
        "residual_curvature_1_per_m": residual,
        "residual_radius_m": (math.inf if residual == 0.0 else 1.0 / abs(residual)),
        "equivalent_straightener_efficiency": 1.0 - residual / kr,
    }


def _scalar(check, name: str, value) -> float:
    """``validate`` check that also refuses a masked entry."""
    if value is np.ma.masked or np.ma.isMaskedArray(value):
        raise TypeError(f"{name} must be a real scalar, got a masked value")
    return check(name, value)


def reeling_cycle_eca_inputs(
    section: TubeSection,
    reel_radius_m: float,
    aligner_radius_m: float,
    span_m: float,
    hardening_ratio: float = 0.0,
    straightener_curvature_1_per_m: Optional[float] = None,
    aligner_same_sense: bool = True,
    reel_off_curvature_1_per_m: float = 0.0,
) -> dict:
    """Peak strain, ECA plastic-strain input and out-of-straightness.

    Runs ``reeling_cycle_report`` and returns the quantities that replace the
    fixed ``straightener_efficiency`` screen: the peak outer-fibre nominal
    strain and its stage, the outer-fibre accumulated plastic strain after
    the cycle (the input an ECA takes for plastic pre-strain; the release is
    elastic, so it is the value after the straightener), the residual
    curvature and the small-slope mid-span out-of-straightness
    ``|kappa_res| L^2 / 8`` over ``span_m``.

    Accepted inputs: ``section`` a ``TubeSection``; radii and ``span_m`` real,
    finite and positive; ``hardening_ratio`` in ``[0, 1)``; the two
    curvatures real and finite (``straightener_curvature_1_per_m=None``
    selects the zero-residual setting); ``aligner_same_sense`` a Python or
    NumPy boolean. Booleans (for numbers), NaN, infinities, None, text,
    complex, dates, times and masked values are refused.
    """
    if not isinstance(section, TubeSection):
        raise TypeError(f"section must be a TubeSection, got {type(section).__name__}")
    rr = _scalar(validate.positive, "reel_radius_m", reel_radius_m)
    ra = _scalar(validate.positive, "aligner_radius_m", aligner_radius_m)
    span = _scalar(validate.positive, "span_m", span_m)
    h = _scalar(
        lambda n, v: validate.in_range(n, v, 0.0, 1.0, high_inclusive=False),
        "hardening_ratio", hardening_ratio,
    )
    ks = (None if straightener_curvature_1_per_m is None else _scalar(
        validate.finite, "straightener_curvature_1_per_m", straightener_curvature_1_per_m))
    k_off = _scalar(validate.finite, "reel_off_curvature_1_per_m", reel_off_curvature_1_per_m)
    if not isinstance(aligner_same_sense, (bool, np.bool_)):
        raise TypeError(f"aligner_same_sense must be boolean, got {aligner_same_sense!r}")

    rep = reeling_cycle_report(
        section, rr, ra, h, ks, bool(aligner_same_sense), k_off,
    )
    peak = max(rep["stages"], key=lambda r: r["outer_fibre_nominal_strain"])
    k_res = rep["residual_curvature_1_per_m"]
    return {
        "peak_outer_fibre_nominal_strain": peak["outer_fibre_nominal_strain"],
        "peak_stage": peak["stage"],
        "accumulated_plastic_strain": rep["stages"][-1][
            "outer_fibre_accumulated_plastic_strain"],
        "straightener_curvature_1_per_m": rep["straightener_curvature_1_per_m"],
        "zero_residual_straightener_curvature_1_per_m": rep[
            "zero_residual_straightener_curvature_1_per_m"],
        "residual_curvature_1_per_m": k_res,
        "equivalent_straightener_efficiency": rep["equivalent_straightener_efficiency"],
        "out_of_straightness_span_m": span,
        "out_of_straightness_m": abs(k_res) * span**2 / 8.0,
    }
