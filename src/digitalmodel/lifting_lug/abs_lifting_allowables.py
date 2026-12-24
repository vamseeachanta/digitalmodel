# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""ABS lifting-appliance allowables for the nominal padeye plate checks.

Source: ABS Guide for Certification of Lifting Appliances, July 2007
(consolidated August 2014), Chapter 2 Section 2. 2-2/5.5 gives F = Fy * Sc,
with Fy for steel parts other than booms taken as not greater than 0.72 Fu.
2-2/Table 1 (1 September 2012) gives Sc and, in notes 3 and 4, the pin
bearing and tear-out limits. Later editions were not read: their values are
assumed to be the same.

Mapping onto the checks of ``assessment.assess_padeye``:

- pin_bearing: note 3, 0.68 Fy.
- net_tension: pin-connected members (net area), Sc 0.33 for shipboard and
  offshore cranes, 0.45 for heavy lift cranes.
- shear_tearout: note 4, 0.23 Fu. The guide does not define the tear-out
  area; the two-plane area of ``mechanics.plate_demands_mpa`` is assumed.
- weld_direct_shear: the guide gives no weld allowable, so it stays None and
  the weld check is NOT_EVALUATED.

The design Fy (2-2/5.5) is used wherever Fy appears. Whether crane-structure
allowables apply to a given padeye is the caller's decision (2-3/9 lists eye
plates among crane primary structural members); ``abs_compliance`` stays
NOT_EVALUATED in the assessment.
"""

from __future__ import annotations

from digitalmodel.common import validate as _v
from digitalmodel.lifting_lug.assessment import PadeyeAllowables, StressLimit

GUIDE = ("ABS Guide for Certification of Lifting Appliances "
         "(July 2007, consolidated August 2014)")
_NET_TENSION_SC = {
    "shipboard_offshore": ("shipboard and offshore cranes", 0.33),
    "heavy_lift": ("heavy lift cranes", 0.45),
}
CRANE_CLASSES = tuple(_NET_TENSION_SC)


def abs_lifting_appliance_allowables(
    yield_mpa: float, tensile_mpa: float, crane_class: str,
) -> PadeyeAllowables:
    """Return 2-2/Table 1 plate allowables in MPa for ``assess_padeye``.

    Inputs: ``yield_mpa`` and ``tensile_mpa`` are real, finite and positive
    (specified minimum yield and tensile strength), with tensile >= yield;
    ``crane_class`` is exactly one of ``CRANE_CLASSES``. Booleans, None,
    text, complex, masked, NaN, infinite and date/time values are refused.
    """
    fy = _v.positive("yield_mpa", yield_mpa)
    fu = _v.positive("tensile_mpa", tensile_mpa)
    if fu < fy:
        raise ValueError(f"tensile_mpa ({fu}) must not be below yield_mpa ({fy})")
    if not isinstance(crane_class, str):
        raise TypeError(f"crane_class must be text, got {crane_class!r}")
    if crane_class not in _NET_TENSION_SC:
        raise ValueError(f"crane_class must be one of {CRANE_CLASSES}, got {crane_class!r}")
    label, sc = _NET_TENSION_SC[crane_class]
    fy_design = min(fy, 0.72 * fu)
    basis = f"{GUIDE}, design Fy = min(Fy, 0.72 Fu) per 2-2/5.5"
    return PadeyeAllowables(
        pin_bearing=StressLimit(0.68 * fy_design, f"{basis}; 2-2/Table 1, note 3: 0.68 Fy"),
        net_tension=StressLimit(
            sc * fy_design,
            f"{basis}; 2-2/Table 1, tension, pin-connected members (net area), "
            f"{label}, Sc {sc}",
        ),
        shear_tearout=StressLimit(
            0.23 * fu, f"{GUIDE}; 2-2/Table 1, note 4: 0.23 Fu (two-plane area assumed)",
        ),
        weld_direct_shear=None,
    )
