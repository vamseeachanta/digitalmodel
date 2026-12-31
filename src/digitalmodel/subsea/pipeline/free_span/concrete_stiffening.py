# ABOUTME: Concrete stiffness factor CSF of a concrete-coated free span (#7298).
# ABOUTME: DNV-RP-F105 (February 2006) Sec. 6.2.5 and 6.2.7 locators assumed, unverified.
"""Concrete stiffness factor, DNV-RP-F105 (February 2006) Sec. 6.2 (assumed).

Clause basis: every DNV-RP-F105 (February 2006) clause locator, equation,
coefficient, stress multiplier and validity limit below is assumed pending
verification against the publisher's edition. DNV's archive lists that
edition; its text has not been checked here.

Equations (values and locators only):

- Sec. 6.2.5 (assumed): ``CSF = kc (EI_conc / EI_steel)^0.75``, with
  ``kc = 0.33`` for an asphalt corrosion coating and ``0.25`` for a PP/PE
  corrosion coating (assumed). ``(1 + CSF)`` is taken as the stress
  concentration factor of the coating and localised bending (assumed).
- Sec. 6.2.7 (assumed): ``E_conc = 10000 fcn^0.3``, both in N/mm2, with ``fcn``
  the construction strength of the concrete. ``EI_conc`` is taken as the
  initial, uncracked bending stiffness of the concrete ring (assumed).
- Validity (Sec. 6.2.5 assumed): pipe joint length over 12 m, field joint
  length 0.5 to 1.0 m and concrete thickness at most 150 mm.

Where CSF enters F105: the approximate natural frequency and critical buckling
load of Sec. 6.7.2 and the unit stress amplitude of Sec. 6.7.4 and 6.7.5
(clause locators assumed). This
module only computes CSF. ``PipeSpanInput.concrete_stiffness_factor`` applies it
as an opt-in (default 0). Check field-joint bending when taking credit for
concrete stiffness (Sec. 6.2.5 assumed pending verification).

Units: SI (m, Pa, N m2). Every input is a caller input; nothing is defaulted.

Accepted input domain (checked with ``digitalmodel.common.validate``): every
number is a finite real scalar above zero (``validate.positive``): a Python
int, float, Fraction or Decimal, or a NumPy integer or floating scalar or a
zero-dimensional numeric array. Booleans, NumPy booleans, masked entries,
None, text, complex, datetime and timedelta (including ``np.timedelta64``)
raise TypeError; NaN, infinity, zero and negative values raise ValueError.
The optional joint lengths may also be None (not checked).
``corrosion_coating`` is the exact text ``"asphalt"`` or ``"pp_pe"``.
"""

from __future__ import annotations

import math
from typing import Any

from digitalmodel.common import validate

STANDARD = "DNV-RP-F105 (February 2006)"
#: Every F105 clause attribution of this module carries this qualifier.
ASSUMED = "assumed pending verification against the publisher's edition"

KC_BY_CORROSION_COATING: dict[str, dict[str, Any]] = {
    "asphalt": {"value": 0.33, "source": f"{STANDARD} Sec. 6.2.5 ({ASSUMED})"},
    "pp_pe": {"value": 0.25, "source": f"{STANDARD} Sec. 6.2.5 ({ASSUMED})"},
}
CSF_EXPONENT = 0.75  # Sec. 6.2.5 (assumed)
MAX_CONCRETE_THICKNESS_M = 0.150  # Sec. 6.2.5 validity (assumed)
MIN_PIPE_JOINT_LENGTH_M = 12.0  # Sec. 6.2.5 validity, joint length exceeds 12 m (assumed)
FIELD_JOINT_LENGTH_RANGE_M = (0.5, 1.0)  # Sec. 6.2.5 validity (assumed)

NOTES = (
    f"{STANDARD} Sec. 6.2.3 ({ASSUMED}): the positive effect of the coating on "
    "stiffness and strength is normally disregarded",
    f"{STANDARD} Sec. 6.2.5 ({ASSUMED}): check increased bending stresses at the "
    "field joints when using stiffening",
    f"{STANDARD} Sec. 6.2.7 ({ASSUMED}): EI_conc is the initial, uncracked stiffness",
)


def concrete_young_modulus_pa(concrete_strength_pa: float) -> float:
    """Young's modulus of concrete [Pa] from its construction strength fcn [Pa].

    Sec. 6.2.7 (assumed): ``E_conc = 10000 fcn^0.3`` in N/mm2.
    ``concrete_strength_pa`` must pass ``validate.positive`` (see the module).
    """
    fcn_mpa = validate.positive("concrete_strength_pa", concrete_strength_pa) / 1e6
    return 10000.0 * fcn_mpa**0.3 * 1e6


def _ring_inertia(outer_m: float, inner_m: float) -> float:
    return math.pi / 64.0 * (outer_m**4 - inner_m**4)


def concrete_stiffness_factor(
    *,
    steel_od_m: float,
    steel_wt_m: float,
    steel_e_modulus_pa: float,
    concrete_inner_diameter_m: float,
    concrete_thickness_m: float,
    concrete_strength_pa: float,
    corrosion_coating: str,
    pipe_joint_length_m: float | None = None,
    field_joint_length_m: float | None = None,
) -> dict[str, Any]:
    """Concrete stiffness factor CSF, Sec. 6.2.5 (assumed), with its validity checks.

    ``concrete_inner_diameter_m`` is the diameter the concrete sits on (steel OD
    plus any corrosion coating). ``corrosion_coating`` is ``"asphalt"`` or
    ``"pp_pe"``. Joint lengths are optional; when omitted, those validity
    conditions are reported as not checked. ``within_validity`` is None for an
    incomplete check unless a known violation makes it False.

    Domain (module docstring): every number passes ``validate.positive``;
    ``steel_wt_m`` is below half of ``steel_od_m`` and
    ``concrete_inner_diameter_m`` is at least ``steel_od_m``.
    """
    od = validate.positive("steel_od_m", steel_od_m)
    wt = validate.positive("steel_wt_m", steel_wt_m)
    if 2 * wt >= od:
        raise ValueError("steel_wt_m must be less than half of steel_od_m")
    e_steel = validate.positive("steel_e_modulus_pa", steel_e_modulus_pa)
    d_inner = validate.positive("concrete_inner_diameter_m", concrete_inner_diameter_m)
    if d_inner < od:
        raise ValueError("concrete_inner_diameter_m must not be less than steel_od_m")
    t_conc = validate.positive("concrete_thickness_m", concrete_thickness_m)
    pipe_joint = (None if pipe_joint_length_m is None
                  else validate.positive("pipe_joint_length_m", pipe_joint_length_m))
    field_joint = (None if field_joint_length_m is None
                   else validate.positive("field_joint_length_m", field_joint_length_m))
    if not isinstance(corrosion_coating, str):
        raise TypeError(f"corrosion_coating must be text, got {corrosion_coating!r}")
    if corrosion_coating not in KC_BY_CORROSION_COATING:
        raise ValueError(f"corrosion_coating must be one of "
                         f"{sorted(KC_BY_CORROSION_COATING)}, got {corrosion_coating!r}")
    kc = KC_BY_CORROSION_COATING[corrosion_coating]["value"]

    e_conc = concrete_young_modulus_pa(concrete_strength_pa)
    ei_steel = e_steel * _ring_inertia(od, od - 2 * wt)
    ei_conc = e_conc * _ring_inertia(d_inner + 2 * t_conc, d_inner)
    csf = kc * (ei_conc / ei_steel) ** CSF_EXPONENT

    basis = f"{STANDARD} Sec. 6.2.5 validity ({ASSUMED})"
    warnings: list[str] = []
    valid = None if pipe_joint is None or field_joint is None else True
    if t_conc > MAX_CONCRETE_THICKNESS_M:
        valid = False
        warnings.append(f"concrete thickness {t_conc * 1000:.3f} mm exceeds 150 mm: "
                        f"outside {basis}")
    if pipe_joint is None:
        warnings.append(f"pipe joint length over 12 m ({basis}): not checked")
    elif pipe_joint <= MIN_PIPE_JOINT_LENGTH_M:
        valid = False
        warnings.append(f"pipe joint length {pipe_joint} m does not exceed 12 m: "
                        f"outside {basis}")
    low, high = FIELD_JOINT_LENGTH_RANGE_M
    if field_joint is None:
        warnings.append(f"field joint length 0.5 to 1.0 m ({basis}): not checked")
    elif not low <= field_joint <= high:
        valid = False
        warnings.append(f"field joint length {field_joint} m is outside 0.5 to "
                        f"1.0 m: outside {basis}")

    return {
        "csf": csf,
        "stress_concentration_factor": 1.0 + csf,
        "kc": kc,
        "corrosion_coating": corrosion_coating,
        "concrete_e_modulus_pa": e_conc,
        "concrete_inner_diameter_m": d_inner,
        "ei_steel_nm2": ei_steel,
        "ei_concrete_nm2": ei_conc,
        "within_validity": valid,
        "warnings": warnings,
        "notes": list(NOTES),
        "references": [f"{STANDARD} Sec. 6.2.5 (CSF, kc, validity; {ASSUMED})",
                       f"{STANDARD} Sec. 6.2.7 (concrete Young's modulus; {ASSUMED})"],
    }
