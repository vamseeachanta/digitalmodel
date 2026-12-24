"""Solver-neutral summary of a pushover (collapse) load-factor curve.

#3840 item 4, first step: peak load factor and reserve strength ratio (RSR)
from load factor against step. Member and joint UCs, pile FOS and the energy
balance are later steps.

RSR definition: API RP 2A-WSD 21st edition (2000), Section 17 (assessment of
existing platforms), commentary C17.6.2: the ratio of the platform's ultimate
lateral load-carrying capacity to its 100-year environmental condition
lateral loading. The commentary sub-clause number is quoted from the public
literature and is not yet confirmed against the licensed text.

A pushover applies gravity at full value, then scales a reference lateral
load P_ref (base shear) by a load factor lambda. At collapse the lateral load
is lambda_peak * P_ref, so::

    RSR = lambda_peak * P_ref / P_100

P_100 is the 100-year design base shear. When P_ref = P_100, RSR equals the
peak load factor.

If the peak is the last step the curve never unloads; the analysis may have
stopped before collapse. The RSR is then a lower bound and the status says
so. No acceptance against an RSR target is made here.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Sequence

from digitalmodel.common._screening import require_finite, require_positive

CITATION = (
    "API RP 2A-WSD 21st ed. (2000), Sec. 17, commentary C17.6.2 "
    "(RSR definition; sub-clause not confirmed against the licensed text)"
)


@dataclass(frozen=True)
class LoadFactorSummary:
    peak_load_factor: float
    peak_step: float
    peak_index: int
    final_load_factor: float
    reserve_strength_ratio: float
    collapse_reached: bool
    status: str  # "collapse_reached" or "lower_bound"
    note: str
    citation: str = CITATION


def summarise_load_factor_curve(
    load_factors: Sequence[float],
    *,
    reference_base_shear_n: float,
    design_base_shear_n: float,
    steps: Sequence[float] | None = None,
) -> LoadFactorSummary:
    """Peak load factor and RSR from a pushover load-factor curve.

    load_factors: lambda at each step (at least two values, finite).
    reference_base_shear_n: P_ref [N], the lateral load that lambda scales.
    design_base_shear_n: P_100 [N], the 100-year design base shear.
    steps: step labels, strictly increasing; defaults to 0, 1, 2, ...

    The first occurrence of the maximum is the peak. ``collapse_reached`` is
    True only when a later step falls below the peak.
    """
    lam = [require_finite(f"load_factors[{i}]", v) for i, v in enumerate(load_factors)]
    if len(lam) < 2:
        raise ValueError("load_factors needs at least 2 values")
    if steps is None:
        st = [float(i) for i in range(len(lam))]
    else:
        st = [require_finite(f"steps[{i}]", v) for i, v in enumerate(steps)]
        if len(st) != len(lam):
            raise ValueError("steps and load_factors must have the same length")
        if any(b <= a for a, b in zip(st, st[1:])):
            raise ValueError("steps must be strictly increasing")
    p_ref = require_positive("reference_base_shear_n", reference_base_shear_n)
    p_100 = require_positive("design_base_shear_n", design_base_shear_n)

    peak = max(lam)
    if not peak > 0.0:
        raise ValueError(f"peak load factor must be > 0, got {peak!r}")
    i_peak = lam.index(peak)
    collapse = any(v < peak for v in lam[i_peak + 1:])
    rsr = peak * p_ref / p_100
    if collapse:
        status = "collapse_reached"
        note = (
            f"Load factor falls from {peak:.4g} after step {st[i_peak]:g}: "
            f"RSR = {peak:.4g} x {p_ref:.6g} N / {p_100:.6g} N = {rsr:.4g}."
        )
    else:
        status = "lower_bound"
        note = (
            f"Peak load factor {peak:.4g} is at the last step "
            f"{st[i_peak]:g}: collapse is not established, the curve does "
            f"not unload, and RSR >= {rsr:.4g} is a lower bound."
        )
    return LoadFactorSummary(
        peak_load_factor=peak,
        peak_step=st[i_peak],
        peak_index=i_peak,
        final_load_factor=lam[-1],
        reserve_strength_ratio=rsr,
        collapse_reached=collapse,
        status=status,
        note=note,
    )
