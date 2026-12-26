"""Vertical extent of ice-strengthened framing, Finnish-Swedish ice classes (slice of #619).

Basis: Traficom regulation TRAFICOM/68863/03.04.01.00/2021, "Ice Class
Regulations and the Application Thereof" (issued 1 July 2021), section 4.4.1,
Table 4-6, and the 15 % span rule of section 4.4.2.1. Only the numbers are
transcribed.

    upper limit = UIWL + above,  lower limit = LIWL - below     [m]

Table 4-6 (above UIWL / below LIWL, m):
    IA Super      bow 1.2/down to tank top or below top of the floors
                  midbody 1.2/2.0  stern 1.2/1.6
    IA, IB, IC    bow 1.0/1.6  midbody 1.0/1.3  stern 1.0/1.0

Where an upper bow ice belt is required (section 4.3.1: IA Super and IA at
an open-water service speed of 18 kn or more), the strengthened framing
extends at least to the top of that belt. Pass the service speed only for
frames inside that belt; the function cannot check the frame position. Section 4.4.2.1 allows ordinary
scantlings for a transverse frame with less than 15 % of its span inside
this zone. The 250 mm termination at a deck or tank top is not applied.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common.validate import non_negative, positive
from digitalmodel.naval_architecture.ice_belt_extent import fsicr_ice_belt_extent

# Table 4-6: (above UIWL [m], below LIWL [m] or None for "down to tank top").
_EXTENT = {
    "IA Super": {"bow": (1.2, None), "midbody": (1.2, 2.0), "stern": (1.2, 1.6)},
    "IA": {"bow": (1.0, 1.6), "midbody": (1.0, 1.3), "stern": (1.0, 1.0)},
}
_EXTENT["IB"] = _EXTENT["IC"] = _EXTENT["IA"]
ORDINARY_FRAME_SPAN_FRACTION = 0.15


@dataclass(frozen=True)
class FramingExtent:
    ice_class: str
    region: str
    above_uiwl_m: float
    below_liwl_m: float | None
    upper_limit_m: float
    lower_limit_m: float | None
    down_to_tank_top: bool
    upper_bow_ice_belt_top_m: float | None


def fsicr_framing_extent(
    ice_class: str,
    region: str,
    uiwl_m: float,
    liwl_m: float,
    *,
    service_speed_kn: float | None = None,
) -> FramingExtent:
    """Return the ice-strengthened framing limits [m above baseline] of FSICR 2021 section 4.4.1.

    Accepted inputs are those of ``fsicr_ice_belt_extent``: ``ice_class``
    (IA Super, IA, IB, IC) and ``region`` (bow, midbody, stern) as text;
    ``uiwl_m`` and ``liwl_m`` finite and positive real scalars with
    LIWL <= UIWL (equal within rel_tol 1e-9 counts as equal);
    ``service_speed_kn`` None or finite and non-negative, 18 kn within
    rel_tol 1e-9 counting as 18 kn. Pass the speed only for frames inside
    the upper bow ice belt (section 4.3.1: from the stem to the belt's aft
    end, at least 0.2 L abaft the forward perpendicular); for a bow or
    midbody frame aft of the belt's end, leave it None. The function cannot
    check the frame position. The belt is never reported for the stern
    region, so a stern frame is set by Table 4-6 alone. Booleans,
    NaN, infinity, complex, dates, timedeltas, masked values and numeric
    text are refused. For IA Super bow the
    lower limit is None and ``down_to_tank_top`` is True; otherwise
    ``lower_limit_m`` is negative when the framing reaches below the baseline.
    """
    belt = fsicr_ice_belt_extent(
        ice_class, region, uiwl_m, liwl_m, service_speed_kn=service_speed_kn
    )
    above, below = _EXTENT[belt.ice_class][belt.region]
    uiwl = positive("uiwl_m", uiwl_m)
    liwl = positive("liwl_m", liwl_m)
    upper = uiwl + above
    if belt.upper_bow_ice_belt_top_m is not None:
        upper = max(upper, belt.upper_bow_ice_belt_top_m)
    return FramingExtent(
        ice_class=belt.ice_class, region=belt.region, above_uiwl_m=above,
        below_liwl_m=below, upper_limit_m=upper,
        lower_limit_m=None if below is None else liwl - below,
        down_to_tank_top=below is None,
        upper_bow_ice_belt_top_m=belt.upper_bow_ice_belt_top_m,
    )


def fsicr_ordinary_frame_permitted(span_m: float, length_in_zone_m: float) -> bool:
    """Return True when FSICR 2021 section 4.4.2.1 allows ordinary transverse frame scantlings.

    That is when less than 15 % of the frame span ``span_m`` lies inside the
    ice-strengthened framing zone of section 4.4.1. ``span_m`` is a finite
    and positive real scalar; ``length_in_zone_m`` is finite, non-negative
    and not above the span (equal within rel_tol 1e-9 counts as equal).
    A fraction within rel_tol 1e-9 of 15 % counts as 15 %, so it needs ice
    scantlings. Booleans, NaN, infinity, None, complex, dates, timedeltas,
    masked values and numeric text are refused.
    """
    span = positive("span_m", span_m)
    inside = non_negative("length_in_zone_m", length_in_zone_m)
    if inside > span and not math.isclose(inside, span, rel_tol=1e-9):
        raise ValueError(
            f"length_in_zone_m must not exceed span_m, got {inside} m in a {span} m span"
        )
    fraction = inside / span
    if math.isclose(fraction, ORDINARY_FRAME_SPAN_FRACTION, rel_tol=1e-9):
        return False
    return fraction < ORDINARY_FRAME_SPAN_FRACTION
