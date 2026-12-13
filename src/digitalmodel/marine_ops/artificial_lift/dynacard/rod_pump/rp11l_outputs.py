# ABOUTME: API RP 11L design outputs (PPRL, MPRL, PT, PRHP, CBE) from caller-supplied chart factors.
# ABOUTME: No chart lookup is performed; the dimensionless chart readings are inputs.
"""API RP 11L design outputs from caller-supplied chart factors.

RP 11L reads five dimensionless factors from its charts (``F1/Skr``,
``F2/Skr``, ``2T/S^2kr``, ``F3/Skr`` and the torque adjustment ``Ta``) and
turns them into design loads with fixed arithmetic. This module performs only
that arithmetic. **It contains no chart lookup and no digitised chart data:**
every chart factor is supplied by the caller, for example as read from the
published charts or as tabulated on a worked design sheet. The result records
this as ``chart_factor_basis = "caller-supplied"``.

Relations, as worked in the published examples (API RP 11L 4th ed. 1988 form
example as tabulated by Reddy via Basya 2021, Tabel 2.3; Gipson and Swaim 1980,
pages 268-271):

- ``PPRL = Wrf + (F1/Skr) * Skr``
- ``MPRL = Wrf - (F2/Skr) * Skr``
- ``PT = (2T/S^2kr) * Skr * (S/2) * Ta``
- ``PRHP = (F3/Skr) * Skr * S * N / (12 * 33,000)``
- ``CBE = 1.06 * (Wrf + Fo/2)``

PRHP uses the exact unit conversion 1/(12 x 33,000) = 2.5253e-6. The RP 11L
design form prints a rounded constant, ``PRHP = (F3/Skr) x Skr x S x N x
2.53 x 10^-6`` (Gipson and Swaim 1980, Exhibit 3, PDF page 59 of the public
scan, SHA-256 prefix 494eb195c7815804). The rounded constant is 0.19 % higher;
the exact conversion is retained.

``Ta`` is a multiplier. RP 11L adjusts peak torque for ``Wrf/Skr`` other than
0.3 (Gipson and Swaim 1980, nomenclature, PDF page 42). Sources that state the
adjustment as a percentage per 0.1 of ``Wrf/Skr`` convert with
:func:`torque_adjustment_from_percent`. Without ``Ta`` the peak torque is
reported as undetermined rather than assumed.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import List, Optional

from .constants import FT_LB_PER_MIN_PER_HP

# Counterbalance effect multiplier: CBE = 1.06 (Wrf + Fo/2), as worked in the
# API RP 11L 1988 form example (CBE = 1.06 x (8,110 + 1,549) = 10,239 lb).
COUNTERBALANCE_FACTOR = 1.06
INCHES_PER_FOOT = 12.0
CHART_FACTOR_BASIS = "caller-supplied"
# Wrf/Skr at which the RP 11L torque chart needs no adjustment (Ta = 1).
TORQUE_REFERENCE_WRF_OVER_SKR = 0.3


@dataclass(frozen=True)
class ChartFactors:
    """Dimensionless RP 11L chart readings, supplied by the caller."""

    f1_over_skr: float           # peak polished-rod load factor
    f2_over_skr: float           # minimum polished-rod load factor
    two_t_over_s2kr: float       # peak torque factor
    f3_over_skr: float           # polished-rod horsepower factor
    ta: Optional[float] = None   # torque adjustment multiplier; None if not given


@dataclass
class RP11LDesignOutputs:
    """RP 11L design outputs computed from caller-supplied chart factors."""

    peak_polished_rod_load_lb: float      # PPRL
    minimum_polished_rod_load_lb: float   # MPRL
    peak_torque_in_lb: Optional[float]    # PT; None without Ta
    polished_rod_horsepower_hp: float     # PRHP
    counterbalance_effect_lb: float       # CBE
    chart_factor_basis: str = CHART_FACTOR_BASIS
    undetermined: List[str] = field(default_factory=list)


def _finite(name: str, value: float, positive: bool = False) -> float:
    if value is None or not math.isfinite(value):
        raise ValueError(f"{name} must be finite; got {value!r}")
    if positive and value <= 0:
        raise ValueError(f"{name} must be positive; got {value!r}")
    if not positive and value < 0:
        raise ValueError(f"{name} must not be negative; got {value!r}")
    return float(value)


def torque_adjustment_from_percent(percent_per_tenth: float, wrf_over_skr: float) -> float:
    """Convert a Ta stated as percent per 0.1 of Wrf/Skr into a multiplier.

    ``Ta = 1 + (percent / 100) * (Wrf/Skr - 0.3) / 0.1``. The reference 0.3 is
    the RP 11L chart basis (Gipson and Swaim 1980, nomenclature, PDF page 42).
    The percentage may be negative; the multiplier must be finite and positive.
    """
    # A negative percentage is consistent with the printed Ta in the secondary
    # source: Basya (2021), Tabel 2.3, printed p. 13 (PDF p. 23).
    if percent_per_tenth is None or not math.isfinite(percent_per_tenth):
        raise ValueError(f"percent_per_tenth must be finite; got {percent_per_tenth!r}")
    percent = float(percent_per_tenth)
    ratio = _finite("wrf_over_skr", wrf_over_skr, positive=True)
    ta = 1.0 + (percent / 100.0) * (ratio - TORQUE_REFERENCE_WRF_OVER_SKR) / 0.1
    return _finite("ta", ta, positive=True)


def design_outputs(
    chart_factors: ChartFactors,
    stroke_spring_product_lb: float,
    buoyant_rod_weight_lb: float,
    fluid_load_lb: float,
    surface_stroke_in: float,
    strokes_per_minute: float,
) -> RP11LDesignOutputs:
    """Compute RP 11L design outputs from caller-supplied chart factors.

    No RP 11L chart is consulted. The chart factors are inputs and the
    returned ``chart_factor_basis`` is ``"caller-supplied"``.

    Args:
        chart_factors: The dimensionless chart readings for this design.
        stroke_spring_product_lb: ``Skr``.
        buoyant_rod_weight_lb: ``Wrf``.
        fluid_load_lb: ``Fo``.
        surface_stroke_in: Polished-rod stroke ``S``.
        strokes_per_minute: Pumping speed ``N``.

    Raises:
        ValueError: For non-finite or out-of-range inputs.
    """
    skr = _finite("stroke_spring_product_lb", stroke_spring_product_lb, positive=True)
    wrf = _finite("buoyant_rod_weight_lb", buoyant_rod_weight_lb, positive=True)
    fo = _finite("fluid_load_lb", fluid_load_lb)
    stroke = _finite("surface_stroke_in", surface_stroke_in, positive=True)
    spm = _finite("strokes_per_minute", strokes_per_minute, positive=True)
    f1 = _finite("f1_over_skr", chart_factors.f1_over_skr)
    f2 = _finite("f2_over_skr", chart_factors.f2_over_skr)
    two_t = _finite("two_t_over_s2kr", chart_factors.two_t_over_s2kr)
    f3 = _finite("f3_over_skr", chart_factors.f3_over_skr)

    undetermined: List[str] = []
    if chart_factors.ta is None:
        peak_torque = None
        undetermined.append(
            "peak torque: requires the torque adjustment multiplier Ta; it is "
            "not assumed"
        )
    else:
        ta = _finite("ta", chart_factors.ta, positive=True)
        peak_torque = two_t * skr * (stroke / 2.0) * ta

    return RP11LDesignOutputs(
        peak_polished_rod_load_lb=wrf + f1 * skr,
        minimum_polished_rod_load_lb=wrf - f2 * skr,
        peak_torque_in_lb=peak_torque,
        polished_rod_horsepower_hp=(
            f3 * skr * stroke * spm / (INCHES_PER_FOOT * FT_LB_PER_MIN_PER_HP)
        ),
        counterbalance_effect_lb=COUNTERBALANCE_FACTOR * (wrf + fo / 2.0),
        undetermined=undetermined,
    )
