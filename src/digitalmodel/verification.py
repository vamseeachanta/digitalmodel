"""Mesh independence for a scalar from a panel or CFD refinement study.

Use a representative length h, e.g. sqrt(wetted area / panel count) for
AQWA or OrcaWave, or (volume / cell count)**(1/3) for a volume mesh.
Keep geometry, operating point, refinement pattern and solver settings
fixed. Supply settled values of the same quantity on at least three meshes.

J. W. Slater (2021), NPARC Alliance, "Examining Spatial (Grid) Convergence",
sections "Order of Grid Convergence", "Richardson Extrapolation" and
"Grid Convergence Index (GCI)", and the VERIFY example (Eq. 5.10.6.1).
https://www.grc.nasa.gov/www/wind/valid/tutorial/spatconv.html

Fit f(h) = f_ext + C h**p on the three finest meshes. For equal refinement
ratio r, p = log((f3 - f2)/(f2 - f1)) / log(r), finest first. For each
adjacent pair the correction is (fine - coarse)/(r**p - 1). Add it to the
fine value to extrapolate and report 125 * abs(correction / fine) percent
as the fine-grid GCI (safety factor 1.25). For three monotone meshes the
asymptotic ratio is 1 by construction; it cannot confirm the asymptotic
range independently. Use a fourth mesh or compare with the scheme's formal
order before relying on the recommendation. An unusually high observed
order can understate uncertainty; the order is not capped here.

The diagnostic estimate for oscillatory triplets solves the alternating
error equation of Celik et al. (2008), Journal of Fluids Engineering.
The NPARC reference above covers the monotone calculation.

Example with synthetic panel loads in kN and edge lengths in metres,
checked against an independent in-house calculation. Its linear intercept
is 40 kN. Its pair percentages are converted to the fine-value basis here.

>>> study = mesh_independence([1, .5, .25, .125], [41, 40.5, 40.25, 40.125],
...                           target_gci_pct=1)
>>> study.p, study.f_ext, study.recommended_h
(1.0, 40.0, 0.25)
>>> [round(pct, 4) for pct in study.gci_pct]
[0.3894, 0.7764, 1.5432]
"""

from __future__ import annotations

import math
import sys
from dataclasses import asdict, dataclass
from itertools import pairwise
from typing import Sequence

from digitalmodel.common.validate import finite_values, positive, real

FS_THREE_MESH = 1.25
MIN_REFINEMENT_RATIO = 1.1


class GridConvergenceError(ValueError):
    pass


@dataclass(frozen=True)
class GridConvergence:
    h: tuple[float, float, float]  # fine, medium, coarse representative size
    f: tuple[float, float, float]  # coefficient on fine, medium, coarse
    r21: float
    r32: float
    p: float  # observed order of accuracy
    f_ext: float  # Richardson extrapolation from the fine pair
    e21_pct: float  # |f2 - f1| / |f1| in %
    e32_pct: float
    gci_fine_pct: float  # GCI on the fine mesh (Fs 1.25)
    gci_medium_pct: float  # GCI on the medium mesh
    asymptotic_ratio: float  # ratio of absolute error estimates
    monotone: bool  # convergence is monotone (same sign of successive differences)
    oscillatory: bool

    def to_dict(self) -> dict:
        return asdict(self)


def grid_convergence(
    h: Sequence[float],
    f: Sequence[float],
    fs: float = FS_THREE_MESH,
    max_iter: int = 100,
) -> GridConvergence:
    """Three-mesh Richardson / GCI, ordered fine, medium, coarse.

    Reject monotone divergence. Alternating values give a diagnostic order
    only when the differences shrink with refinement. For monotone inputs
    the asymptotic ratio is 1 by construction and cannot establish convergence.

    Accepted domain: ``h`` and ``f`` are three finite real values each,
    with ``0 < h1 < h2 < h3`` and each ratio h2/h1, h3/h2 at least 1.1; a
    ratio within rel_tol 1e-9 of 1.1 counts as on the limit. ``fs`` is a
    finite positive real. Booleans, NaN, None, complex, masked, time and
    text values are refused (common.validate).
    """
    h_arr, f_arr = _vectors(h, f)
    if len(h_arr) != 3 or len(f_arr) != 3:
        raise GridConvergenceError("need exactly three meshes: fine, medium, coarse")
    try:
        fs = positive("fs (safety factor)", fs)
    except ValueError as exc:
        raise GridConvergenceError(str(exc)) from exc
    h1, h2, h3 = (float(x) for x in h_arr)
    f1, f2, f3 = (float(x) for x in f_arr)
    if not (0 < h1 < h2 < h3):
        raise GridConvergenceError(f"sizes must increase fine -> coarse, got {h}")
    r21, r32 = h2 / h1, h3 / h2
    if _below_min_ratio(r21) or _below_min_ratio(r32):
        raise GridConvergenceError(
            f"refinement ratios too close to 1 for a usable estimate: r21={r21:.3f}, r32={r32:.3f}"
        )
    e21, e32 = f2 - f1, f3 - f2
    if e21 == 0 or e32 == 0:
        raise GridConvergenceError(
            "two meshes gave identical values; the order cannot be observed"
        )
    ratio = e32 / e21
    oscillatory = ratio < 0
    monotone = not oscillatory
    if oscillatory:
        p = _bisect_order(-ratio, r21, r32, max_iter, oscillatory=True)
    else:
        p = observed_order(ratio, r21, r32, max_iter)
    if not math.isfinite(p) or p <= 0:
        raise GridConvergenceError(f"observed order is not positive/finite: p={p}")
    if not min(r21, r32) ** p - 1.0 > 0:
        raise GridConvergenceError(f"r**p - 1 is not positive for p={p}; no estimate")
    f_ext = f1 - e21 / (r21**p - 1.0)
    ea21 = abs(e21 / f1) if f1 else float("nan")
    ea32 = abs(e32 / f2) if f2 else float("nan")
    # Asymptotic-range check on ABSOLUTE errors: e32/(r32^p - 1) against
    # r21^p * e21/(r21^p - 1) is exactly 1 for a pure power law; the same
    # ratio of the relative GCIs is not, because they are normalised by
    # different f's.
    asym = (abs(e32) / (r32**p - 1.0)) / (r21**p * abs(e21) / (r21**p - 1.0))
    return GridConvergence(
        h=(h1, h2, h3),
        f=(f1, f2, f3),
        r21=r21,
        r32=r32,
        p=p,
        f_ext=f_ext,
        e21_pct=100 * ea21,
        e32_pct=100 * ea32,
        gci_fine_pct=_gci_pct(ea21, r21, p, fs),
        gci_medium_pct=_gci_pct(ea32, r32, p, fs),
        asymptotic_ratio=asym,
        monotone=monotone,
        oscillatory=oscillatory,
    )


def _vectors(h: object, f: object) -> tuple:
    # ValueError (NaN, inf) becomes GridConvergenceError, which callers such
    # as openfoam.convergence_guard catch; TypeError (bool, text) passes on.
    try:
        h_arr, f_arr = finite_values("h", h), finite_values("f", f)
    except ValueError as exc:
        raise GridConvergenceError(str(exc)) from exc
    if h_arr.ndim != 1 or f_arr.ndim != 1:
        raise GridConvergenceError("h and f must be one-dimensional sequences")
    return h_arr, f_arr


def _below_min_ratio(r: float) -> bool:
    """True when r is below 1.1; a ratio within rel_tol 1e-9 counts as on it.

    Decimal sizes such as 1.1 and 1.21 give 1.21 / 1.1 = 1.0999999999999999,
    which is on the limit, not below it (#9059).
    """
    on_limit = math.isclose(r, MIN_REFINEMENT_RATIO, rel_tol=1e-9)
    return r < MIN_REFINEMENT_RATIO and not on_limit


def _gci_pct(relative_change: float, r: float, p: float, fs: float) -> float:
    return 100 * (fs * relative_change / (r**p - 1.0))


def observed_order(ratio: float, r21: float, r32: float, max_iter: int = 100) -> float:
    """Observed order of a monotone triplet, Celik et al. (2008) Eq. (3).

    ``ratio`` is e32/e21 = (f3 - f2)/(f2 - f1), finest first; ``r21`` and
    ``r32`` are the two refinement ratios, solved separately rather than
    replaced by one mean ratio. Raises GridConvergenceError when no
    positive, finite order exists.

    Accepted domain: three real scalars (common.validate.real), with finite
    ``ratio`` > 0 and finite ``r21``, ``r32`` > 1. Booleans, None, complex,
    time values and text raise TypeError; NaN raises GridConvergenceError.
    """
    ratio, r21, r32 = real("ratio", ratio), real("r21", r21), real("r32", r32)
    if not all(math.isfinite(x) for x in (ratio, r21, r32)) or min(r21, r32) <= 1:
        raise GridConvergenceError(
            f"need finite ratios and refinement ratios > 1, got {ratio}, {r21}, {r32}"
        )
    if ratio <= 0:
        raise GridConvergenceError(f"triplet is not monotone: e32/e21 = {ratio}")
    # Exact equality only: for nearly equal ratios the closed form can report
    # p > 0 below the limit ln(r32)/ln(r21).
    if r21 == r32:
        p = math.log(ratio) / math.log(r21)
    else:
        p = _bisect_order(ratio, r21, r32, max_iter)
    if not math.isfinite(p) or p <= 0:
        raise GridConvergenceError(f"observed order is not positive/finite: p={p}")
    if not _above_zero_order_limit(ratio, math.log(r21), math.log(r32)):
        raise GridConvergenceError(
            f"e32/e21 = {ratio} is within rounding of the p -> 0 limit "
            f"ln(r32)/ln(r21); p = {p} is rounding noise, not an observed order"
        )
    return p


def _above_zero_order_limit(ratio: float, a: float, b: float) -> bool:
    """True when e32/e21 exceeds the p -> 0 limit b/a beyond rounding.

    ``a`` and ``b`` are ln(r21) and ln(r32). Eq. (3) gives e32/e21 = b/a at
    p = 0 and rises with p, so a ratio at the limit has no positive order.
    Each logarithm carries a relative rounding error of about eps/ln(r), and
    the quotients about eps each, so a ratio within 8 eps (2 + 1/a + 1/b) of
    the limit cannot be told from it: an order found there is rounding noise
    of order 1e-16 and gives a meaningless GCI (#5968, round 3).
    """
    limit = b / a
    tol = 8 * sys.float_info.epsilon * (2 + 1 / a + 1 / b)
    return ratio > limit * (1 + tol)


def _bisect_order(
    ratio: float, r21: float, r32: float, max_iter: int, *, oscillatory: bool = False
) -> float:
    # |e32/e21| = (r32**p ± 1)/(1 ± r21**(-p)), plus for alternating errors.
    # Both increase with p. The alternating ratio starts at 1 and exceeds r32**p/2.
    a, b = math.log(r21), math.log(r32)
    if ratio <= (1 if oscillatory else b / a) or not math.isfinite(ratio):
        raise GridConvergenceError("no positive observed order for these spacings")
    low = 0.0
    high = (math.log(2 * ratio) if oscillatory else math.log1p(ratio)) / b
    for _ in range(max_iter):
        p = (low + high) / 2
        if oscillatory:
            below = math.exp(b * p) + 1 < ratio * (1 + math.exp(-a * p))
        else:
            below = math.expm1(b * p) < -ratio * math.expm1(-a * p)
        if below:
            low = p
        else:
            high = p
        if math.isclose(low, high, rel_tol=1e-12):
            return p
    raise GridConvergenceError("observed order did not converge")


@dataclass(frozen=True)
class MeshIndependence:
    """Sizes from fine to coarse, with one fine-grid GCI per adjacent pair."""

    h: tuple[float, ...]
    p: float
    f_ext: float
    gci_pct: tuple[float, ...]
    recommended_h: float | None


def mesh_independence(
    h: Sequence[float], f: Sequence[float], *, target_gci_pct: float
) -> MeshIndependence:
    """Select the coarsest spacing for which every finer candidate also passes.

    Supply paired sizes and values in any order, with all sizes in one unit.
    Adjacent sizes must differ by a factor of at least 1.1 (within rel_tol
    1e-9 counts as on the limit). Sizes are finite and positive, values finite
    and nonzero, the target finite and positive; booleans, NaN, None, complex,
    masked, time and text values are refused (common.validate). Reject oscillatory
    or nonconvergent data. The target is a study decision (1 means 1%). Each
    candidate needs a coarser comparison, so the coarsest input is ineligible.
    Walk from the finest candidate and stop at the first GCI above the target.
    Return None for recommended_h if the finest candidate fails.
    """
    h_arr, f_arr = _vectors(h, f)
    if len(h_arr) < 3 or len(h_arr) != len(f_arr):
        raise GridConvergenceError("need at least three paired sizes and values")
    try:
        target_gci_pct = positive("target GCI", target_gci_pct)
    except ValueError as exc:
        raise GridConvergenceError(str(exc)) from exc
    pairs = sorted((float(x), float(y)) for x, y in zip(h_arr, f_arr, strict=True))
    sizes, values = zip(*pairs, strict=True)
    if not all(math.isfinite(x) and x > 0 for x in sizes):
        raise GridConvergenceError("sizes must be positive and finite")
    if not all(math.isfinite(y) and y != 0 for y in values):
        raise GridConvergenceError("relative GCI requires finite nonzero values")

    ratios = [b / a for a, b in pairwise(sizes)]
    if any(_below_min_ratio(r) for r in ratios):
        raise GridConvergenceError("refinement ratios must be at least 1.1")
    # Positive-order power laws have increasing absolute slopes vs log(h).
    slopes = [
        (b - a) / math.log(r)
        for (a, b), r in zip(pairwise(values), ratios, strict=True)
    ]
    if not all(0 < a < b or 0 > a > b for a, b in pairwise(slopes)):
        raise GridConvergenceError("expected monotone positive-order convergence")

    fine = grid_convergence(sizes[:3], values[:3])
    gci = [fine.gci_fine_pct, fine.gci_medium_pct]
    for i in range(2, len(ratios)):
        relative_change = abs((values[i + 1] - values[i]) / values[i])
        gci.append(_gci_pct(relative_change, ratios[i], fine.p, FS_THREE_MESH))
    if not math.isfinite(fine.f_ext) or not all(math.isfinite(pct) for pct in gci):
        raise GridConvergenceError("non-finite extrapolation or GCI")
    recommended = None
    for size, pct in zip(sizes[:-1], gci, strict=True):
        if pct > target_gci_pct:
            break
        recommended = size
    return MeshIndependence(sizes, fine.p, fine.f_ext, tuple(gci), recommended)
