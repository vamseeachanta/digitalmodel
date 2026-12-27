"""Ice-belt vertical extent for Finnish-Swedish ice classes (slice of #619).

Basis: Traficom regulation TRAFICOM/68863/03.04.01.00/2021, "Ice Class
Regulations and the Application Thereof" (issued 1 July 2021), section 4.3.1
and Table 4-5. Only the numbers are transcribed.

    upper limit = UIWL + above,  lower limit = LIWL - below     [m]

Table 4-5 (above UIWL / below LIWL, m):
    IA Super  bow 0.60/1.20  midbody 0.60/1.20  stern 0.60/1.0
    IA        bow 0.50/0.90  midbody 0.50/0.75  stern 0.50/0.75
    IB, IC    bow 0.40/0.70  midbody 0.40/0.60  stern 0.40/0.60

Section 4.3.1 also requires: the fore foot strengthened as the bow region for
IA Super; and, for IA Super and IA with an open-water service speed of 18 kn
or more, an upper bow ice belt from the ice-belt upper limit to 2 m above it
(stem to at least 0.2 L abaft the forward perpendicular), strengthened as the
midbody region. Pass the service speed only for frames inside that belt;
the function has no frame-position input and cannot check it. Waterlines are
heights above the baseline. Framing extents
(section 4.4.1) are not calculated.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common.validate import non_negative, positive
from digitalmodel.naval_architecture.ice_class_pressure import _ice_class, _region

# Table 4-5: (above UIWL [m], below LIWL [m]) by class and region.
_EXTENT = {
    "IA Super": {"bow": (0.60, 1.20), "midbody": (0.60, 1.20), "stern": (0.60, 1.0)},
    "IA": {"bow": (0.50, 0.90), "midbody": (0.50, 0.75), "stern": (0.50, 0.75)},
    "IB": {"bow": (0.40, 0.70), "midbody": (0.40, 0.60), "stern": (0.40, 0.60)},
    "IC": {"bow": (0.40, 0.70), "midbody": (0.40, 0.60), "stern": (0.40, 0.60)},
}
UPPER_BOW_BELT_SPEED_KN = 18.0
UPPER_BOW_BELT_HEIGHT_M = 2.0
# 4.3.1: the upper bow belt runs from the stem to at least 0.2 L abaft the FP,
# which can reach into the midbody region but never into the stern region.
# Within bow and midbody the caller decides: pass the speed only for frames
# inside the belt, as no frame position is passed in.
UPPER_BOW_BELT_REGIONS = ("bow", "midbody")


@dataclass(frozen=True)
class IceBeltExtent:
    ice_class: str
    region: str
    above_uiwl_m: float
    below_liwl_m: float
    upper_limit_m: float
    lower_limit_m: float
    fore_foot_required: bool
    upper_bow_ice_belt_top_m: float | None


def fsicr_ice_belt_extent(
    ice_class: str,
    region: str,
    uiwl_m: float,
    liwl_m: float,
    *,
    service_speed_kn: float | None = None,
) -> IceBeltExtent:
    """Return the ice-belt limits [m above baseline] of FSICR 2021 section 4.3.1.

    Accepted inputs: ``ice_class`` (IA Super, IA, IB, IC) and ``region``
    (bow, midbody, stern) as text, case and repeated spaces ignored.
    ``uiwl_m`` and ``liwl_m`` (upper and lower ice waterline heights, m) are
    finite and positive real scalars with LIWL <= UIWL (equal within
    rel_tol 1e-9 counts as equal). ``service_speed_kn`` (open-water service
    speed, kn) is None or finite and non-negative; 18 kn within rel_tol 1e-9
    counts as 18 kn. Pass the speed only for frames inside the upper bow ice
    belt (from the stem to the belt's aft end, at least 0.2 L abaft the
    forward perpendicular); for a bow or midbody frame aft of the belt's end,
    leave it None. The function cannot check the frame position. The belt is
    never reported for the stern region. Booleans, NaN, infinity,
    complex, dates, timedeltas, masked values and numeric text are refused.
    ``lower_limit_m`` is negative when the belt reaches below the baseline.
    """
    cls = _ice_class(ice_class)
    reg = _region(region)
    uiwl = positive("uiwl_m", uiwl_m)
    liwl = positive("liwl_m", liwl_m)
    if liwl > uiwl and not math.isclose(liwl, uiwl, rel_tol=1e-9):
        raise ValueError(f"LIWL must not exceed UIWL, got LIWL = {liwl} m, UIWL = {uiwl} m")

    upper_bow = False
    if service_speed_kn is not None:
        v = non_negative("service_speed_kn", service_speed_kn)
        on_limit = math.isclose(v, UPPER_BOW_BELT_SPEED_KN, rel_tol=1e-9)
        upper_bow = (
            cls in ("IA Super", "IA")
            and reg in UPPER_BOW_BELT_REGIONS
            and (on_limit or v > UPPER_BOW_BELT_SPEED_KN)
        )

    above, below = _EXTENT[cls][reg]
    upper = uiwl + above
    return IceBeltExtent(
        ice_class=cls, region=reg, above_uiwl_m=above, below_liwl_m=below,
        upper_limit_m=upper, lower_limit_m=liwl - below,
        fore_foot_required=cls == "IA Super",
        upper_bow_ice_belt_top_m=upper + UPPER_BOW_BELT_HEIGHT_M if upper_bow else None,
    )
