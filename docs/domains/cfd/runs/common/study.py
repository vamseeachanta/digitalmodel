"""Grid uncertainty for the run studies (ITTC 7.5-03-01-01 and Celik/Roache GCI)."""

from __future__ import annotations

import math
import sys


def _order(ratio, r_fine, r_coarse, max_iter=200):
    """Order p > 0 with (r_coarse**p - 1) / (1 - r_fine**-p) == ratio, or None.

    Celik et al. (2008) Eq. (3) with both refinement ratios; ``ratio`` is
    e32/e21 = 1/R. With equal ratios this is ln(ratio)/ln(r). Otherwise the
    left side rises from ln(r_coarse)/ln(r_fine) at p -> 0 to infinity, so a
    positive order exists only above that limit and bisection finds it.
    """
    a, b = math.log(r_fine), math.log(r_coarse)
    # The p -> 0 limit is b/a. A ratio within rounding of it (each logarithm
    # carries about eps/ln(r), each quotient about eps) has no order that the
    # inputs can resolve, so it is refused rather than given p ~ 1e-16.
    if not ratio > (b / a) * (1 + 8 * sys.float_info.epsilon * (2 + 1 / a + 1 / b)):
        return None
    if r_fine == r_coarse:
        p = math.log(ratio) / a
        return p if p > 0 else None
    low, high = 0.0, math.log1p(ratio) / b
    for _ in range(max_iter):
        p = (low + high) / 2
        if math.expm1(b * p) < -ratio * math.expm1(-a * p):
            low = p
        else:
            high = p
        if math.isclose(low, high, rel_tol=1e-13):
            break
    return (low + high) / 2


def uncertainty(h, f, p_theory=2.0, fs=1.25):
    """``h`` and ``f`` ordered coarse, medium, fine (h strictly decreasing).

    Follows the ITTC classification by R = e21/e32 (fine-medium over medium-coarse):
    monotonic convergence gives the observed order and the fine-grid GCI;
    oscillatory convergence (-1 < R < 0) gives half the range; otherwise the
    triplet does not converge and no uncertainty is claimed. The observed order
    solves Celik et al. (2008) Eq. (3) with the two refinement ratios kept
    separate (#5968). With equal ratios that is ITTC's 0 < R < 1; with unequal
    ratios a same-sign triplet converges when a positive order exists, which
    can happen for R >= 1. Zero uncertainty ("no change") is returned only
    when all three values are equal; equal coarse and medium values with a
    different fine value, or a non-finite value, leave R undefined, and no
    uncertainty is claimed ("undefined"). When the observed order exceeds the
    scheme's order, the order used for the GCI is capped at ``p_theory`` so
    that the uncertainty is not understated. A fine value of 0 leaves the
    percentages (``change_fine_pct``, ``U_fine_pct``) as None, except "no
    change", which gives ``U_fine_pct`` 0.0.

    Raises ``ValueError`` unless the spacings are finite with
    h_coarse > h_medium > h_fine > 0 and both refinement ratios are finite.
    """
    f3, f2, f1 = (float(x) for x in f)
    h3, h2, h1 = (float(x) for x in h)
    if not (all(math.isfinite(x) for x in (h3, h2, h1)) and h3 > h2 > h1 > 0):
        raise ValueError(
            f"spacing must be finite with coarse > medium > fine > 0: got {h3}, {h2}, {h1}"
        )
    r_coarse, r_fine = h3 / h2, h2 / h1
    if not (r_coarse > 1 and r_fine > 1 and math.isfinite(r_coarse) and math.isfinite(r_fine)):
        raise ValueError(
            f"spacing gives refinement ratios that are not finite and > 1: "
            f"coarse/medium {r_coarse}, medium/fine {r_fine}"
        )
    r = math.sqrt(h3 / h1)
    e21, e32 = f2 - f1, f3 - f2
    scale = abs(f1)

    def pct(x):  # percent of the fine value; undefined when the fine value is 0 (#6339)
        return 100 * x / scale if scale != 0 else None

    out = {"coarse": f3, "medium": f2, "fine": f1, "ratio": r, "ratio_fine": r_fine,
           "ratio_coarse": r_coarse, "change_fine_pct": pct(abs(e21))}
    if not all(math.isfinite(x) for x in (f1, f2, f3)):
        return {**out, "state": "undefined", "U_fine_pct": None}
    if e32 == 0:
        if e21 == 0:
            return {**out, "state": "no change", "U_fine_pct": 0.0}
        return {**out, "state": "undefined", "U_fine_pct": None}
    big_r = e21 / e32
    out["R"] = big_r
    p = _order(1 / big_r, r_fine, r_coarse) if big_r > 0 else None
    denom = r_fine ** min(p, p_theory) - 1 if p is not None else 0.0
    if p is not None and denom > 0 and math.isfinite(denom):
        used = min(p, p_theory)
        d = e21 / denom
        return {**out, "state": "monotonic", "order": p, "order_used": used, "extrapolated": f1 - d,
                "U_fine_pct": pct(fs * abs(d))}
    if -1 < big_r < 0:
        return {**out, "state": "oscillatory", "U_fine_pct": pct((max(f1, f2, f3) - min(f1, f2, f3)) / 2)}
    return {**out, "state": "divergent", "U_fine_pct": None}
