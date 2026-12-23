"""Grid uncertainty for the run studies (ITTC 7.5-03-01-01 and Celik/Roache GCI)."""

from __future__ import annotations

import math

RATIO_TOL = 0.01


def uncertainty(h, f, p_theory=2.0, fs=1.25):
    """``h`` and ``f`` ordered coarse, medium, fine, with one refinement ratio.

    Follows the ITTC classification by R = e21/e32 (fine-medium over medium-coarse):
    monotonic convergence (0 < R < 1) gives the observed order and the fine-grid
    GCI; oscillatory convergence (-1 < R < 0) gives half the range; otherwise the
    triplet does not converge and no uncertainty is claimed. Zero uncertainty
    ("no change") is returned only when all three values are equal; equal coarse
    and medium values with a different fine value leave R undefined, and no
    uncertainty is claimed ("undefined"). When the observed
    order exceeds the scheme's order, the order used for the GCI is capped at
    ``p_theory`` so that the uncertainty is not understated.

    Raises ``ValueError`` when the two ratios differ by more than
    ``RATIO_TOL`` (relative): a single ratio would give the wrong order and
    GCI (#5968). Use ``digitalmodel.verification.grid_convergence`` for
    unequal ratios.
    """
    f3, f2, f1 = (float(x) for x in f)
    r_coarse, r_fine = float(h[0]) / float(h[1]), float(h[1]) / float(h[2])
    if not abs(r_coarse - r_fine) <= RATIO_TOL * r_fine:
        raise ValueError(
            f"refinement ratios differ: coarse/medium {r_coarse:.4f}, medium/fine "
            f"{r_fine:.4f}; use digitalmodel.verification.grid_convergence"
        )
    r = math.sqrt(h[0] / h[2])
    e21, e32 = f2 - f1, f3 - f2
    scale = abs(f1)
    out = {"coarse": f3, "medium": f2, "fine": f1, "ratio": r, "change_fine_pct": 100 * abs(e21) / scale}
    if e32 == 0:
        if e21 == 0:
            return {**out, "state": "no change", "U_fine_pct": 0.0}
        return {**out, "state": "undefined", "U_fine_pct": None}
    big_r = e21 / e32
    out["R"] = big_r
    if 0 < big_r < 1:
        p = math.log(1 / big_r) / math.log(r)
        used = min(p, p_theory)
        d = e21 / (r**used - 1)
        return {**out, "state": "monotonic", "order": p, "order_used": used, "extrapolated": f1 - d,
                "U_fine_pct": 100 * fs * abs(d) / scale}
    if -1 < big_r < 0:
        return {**out, "state": "oscillatory", "U_fine_pct": 100 * (max(f1, f2, f3) - min(f1, f2, f3)) / 2 / scale}
    return {**out, "state": "divergent", "U_fine_pct": None}
