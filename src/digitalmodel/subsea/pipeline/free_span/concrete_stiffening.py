# ABOUTME: Concrete stiffness factor CSF of a concrete-coated free span (#7298).
# ABOUTME: DNV-RP-F105 (February 2006) Sec. 6.2.5 (CSF, kc) and Sec. 6.2.7 (Econc).
"""Concrete stiffness factor, DNV-RP-F105 (February 2006) Sec. 6.2.

Equations (values and locators only):

- Sec. 6.2.5: ``CSF = kc (EI_conc / EI_steel)^0.75``, with ``kc = 0.33`` for an
  asphalt corrosion coating and ``0.25`` for a PP/PE corrosion coating.
  ``(1 + CSF)`` is the stress concentration factor of the coating and localised
  bending.
- Sec. 6.2.7: ``E_conc = 10000 fcn^0.3``, both in N/mm2, with ``fcn`` the
  construction strength of the concrete. ``EI_conc`` is the initial, uncracked
  bending stiffness of the concrete ring.
- Validity (Sec. 6.2.5): pipe joint length over 12 m, field joint length 0.5 to
  1.0 m and concrete thickness at most 150 mm.

Where CSF enters F105: the approximate natural frequency and critical buckling
load of Sec. 6.7.2 and the unit stress amplitude of Sec. 6.7.4 and 6.7.5. This
module only computes CSF. ``PipeSpanInput.concrete_stiffness_factor`` applies it
as an opt-in (default 0). Sec. 6.2.3 states that the positive effect
of the coating on stiffness is normally disregarded, and Sec. 6.2.5 requires the
field-joint bending stresses to be accounted for when it is used.

Units: SI (m, Pa, N m2). Every input is a caller input; nothing is defaulted.
"""

from __future__ import annotations

import math
from typing import Any

STANDARD = "DNV-RP-F105 (February 2006)"

KC_BY_CORROSION_COATING: dict[str, dict[str, Any]] = {
    "asphalt": {"value": 0.33, "source": f"{STANDARD} Sec. 6.2.5"},
    "pp_pe": {"value": 0.25, "source": f"{STANDARD} Sec. 6.2.5"},
}
CSF_EXPONENT = 0.75  # Sec. 6.2.5
MAX_CONCRETE_THICKNESS_M = 0.150  # Sec. 6.2.5 validity
MIN_PIPE_JOINT_LENGTH_M = 12.0  # Sec. 6.2.5 validity (joint length exceeds 12 m)
FIELD_JOINT_LENGTH_RANGE_M = (0.5, 1.0)  # Sec. 6.2.5 validity

NOTES = (
    f"{STANDARD} Sec. 6.2.3: the positive effect of the coating on stiffness and "
    "strength is normally disregarded",
    f"{STANDARD} Sec. 6.2.5: when the stiffening is used, the increased bending "
    "stresses at the field joints must also be accounted for",
    f"{STANDARD} Sec. 6.2.7: EI_conc is the initial, uncracked stiffness",
)


def _positive(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) \
            or not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be a finite number above zero, got {value!r}")
    return float(value)


def concrete_young_modulus_pa(concrete_strength_pa: float) -> float:
    """Young's modulus of concrete [Pa] from its construction strength fcn [Pa].

    Sec. 6.2.7: ``E_conc = 10000 fcn^0.3`` in N/mm2.
    """
    fcn_mpa = _positive("concrete_strength_pa", concrete_strength_pa) / 1e6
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
    """Concrete stiffness factor CSF, Sec. 6.2.5, with its validity checks.

    ``concrete_inner_diameter_m`` is the diameter the concrete sits on (steel OD
    plus any corrosion coating). ``corrosion_coating`` is ``"asphalt"`` or
    ``"pp_pe"``. Joint lengths are optional; when omitted, those validity
    conditions are reported as not checked. ``within_validity`` is None for an
    incomplete check unless a known violation makes it False.
    """
    od = _positive("steel_od_m", steel_od_m)
    wt = _positive("steel_wt_m", steel_wt_m)
    if 2 * wt >= od:
        raise ValueError("steel_wt_m must be less than half of steel_od_m")
    e_steel = _positive("steel_e_modulus_pa", steel_e_modulus_pa)
    d_inner = _positive("concrete_inner_diameter_m", concrete_inner_diameter_m)
    if d_inner < od:
        raise ValueError("concrete_inner_diameter_m must not be less than steel_od_m")
    t_conc = _positive("concrete_thickness_m", concrete_thickness_m)
    if corrosion_coating not in KC_BY_CORROSION_COATING:
        raise ValueError(f"corrosion_coating must be one of "
                         f"{sorted(KC_BY_CORROSION_COATING)}, got {corrosion_coating!r}")
    kc = KC_BY_CORROSION_COATING[corrosion_coating]["value"]

    e_conc = concrete_young_modulus_pa(concrete_strength_pa)
    ei_steel = e_steel * _ring_inertia(od, od - 2 * wt)
    ei_conc = e_conc * _ring_inertia(d_inner + 2 * t_conc, d_inner)
    csf = kc * (ei_conc / ei_steel) ** CSF_EXPONENT

    warnings: list[str] = []
    valid = None if pipe_joint_length_m is None or field_joint_length_m is None else True
    if t_conc > MAX_CONCRETE_THICKNESS_M:
        valid = False
        warnings.append(f"concrete thickness {t_conc * 1000:.3f} mm exceeds 150 mm: "
                        f"outside the validity of {STANDARD} Sec. 6.2.5")
    if pipe_joint_length_m is None:
        warnings.append("pipe joint length over 12 m (Sec. 6.2.5 validity): not checked")
    elif _positive("pipe_joint_length_m", pipe_joint_length_m) <= MIN_PIPE_JOINT_LENGTH_M:
        valid = False
        warnings.append(f"pipe joint length {pipe_joint_length_m} m does not exceed 12 m: "
                        f"outside the validity of {STANDARD} Sec. 6.2.5")
    low, high = FIELD_JOINT_LENGTH_RANGE_M
    if field_joint_length_m is None:
        warnings.append("field joint length 0.5 to 1.0 m (Sec. 6.2.5 validity): not checked")
    elif not low <= _positive("field_joint_length_m", field_joint_length_m) <= high:
        valid = False
        warnings.append(f"field joint length {field_joint_length_m} m is outside 0.5 to "
                        f"1.0 m: outside the validity of {STANDARD} Sec. 6.2.5")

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
        "references": [f"{STANDARD} Sec. 6.2.5 (CSF, kc, validity)",
                       f"{STANDARD} Sec. 6.2.7 (concrete Young's modulus)"],
    }
