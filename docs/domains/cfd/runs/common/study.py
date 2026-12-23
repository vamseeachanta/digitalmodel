"""Grid uncertainty for the run studies (ITTC 7.5-03-01-01 and Celik/Roache GCI)."""

from __future__ import annotations

import math


def _order(ratio, r_fine, r_coarse, max_iter=200):
    """Order p > 0 with (r_coarse**p - 1) / (1 - r_fine**-p) == ratio, or None.

    Celik et al. (2008) Eq. (3) with both refinement ratios; ``ratio`` is
    e32/e21 = 1/R. With equal ratios this is ln(ratio)/ln(r). Otherwise the
    left side rises from ln(r_coarse)/ln(r_fine) at p -> 0 to infinity, so a
    positive order exists only above that limit and bisection finds it.
    """
    if r_fine == r_coarse:
        p = math.log(ratio) / math.log(r_fine)
        return p if p > 0 else None
    a, b = math.log(r_fine), math.log(r_coarse)
    if not ratio > b / a:
        return None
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
    that the uncertainty is not understated.

    Raises ``ValueError`` unless both refinement ratios are finite and > 1.
    """
    f3, f2, f1 = (float(x) for x in f)
    h3, h2, h1 = (float(x) for x in h)
    r_coarse, r_fine = h3 / h2, h2 / h1
    if not (r_coarse > 1 and r_fine > 1 and math.isfinite(r_coarse) and math.isfinite(r_fine)):
        raise ValueError(
            f"refinement ratios must be finite and > 1 (h ordered coarse, medium, fine): "
            f"coarse/medium {r_coarse}, medium/fine {r_fine}"
        )
    r = math.sqrt(h3 / h1)
    e21, e32 = f2 - f1, f3 - f2
    scale = abs(f1)
    out = {"coarse": f3, "medium": f2, "fine": f1, "ratio": r, "ratio_fine": r_fine,
           "ratio_coarse": r_coarse, "change_fine_pct": 100 * abs(e21) / scale}
    if not all(math.isfinite(x) for x in (f1, f2, f3)):
        return {**out, "state": "undefined", "U_fine_pct": None}
    if e32 == 0:
        if e21 == 0:
            return {**out, "state": "no change", "U_fine_pct": 0.0}
        return {**out, "state": "undefined", "U_fine_pct": None}
    big_r = e21 / e32
    out["R"] = big_r
    p = _order(1 / big_r, r_fine, r_coarse) if big_r > 0 else None
    if p is not None:
        used = min(p, p_theory)
        d = e21 / (r_fine**used - 1)
        return {**out, "state": "monotonic", "order": p, "order_used": used, "extrapolated": f1 - d,
                "U_fine_pct": 100 * fs * abs(d) / scale}
    if -1 < big_r < 0:
        return {**out, "state": "oscillatory", "U_fine_pct": 100 * (max(f1, f2, f3) - min(f1, f2, f3)) / 2 / scale}
    return {**out, "state": "divergent", "U_fine_pct": None}
