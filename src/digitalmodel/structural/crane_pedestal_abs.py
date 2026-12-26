"""ABS allowable stresses and pedestal factor for the pedestal checks (W2 step 5, #6733).

Values and clause numbers from the ABS Guide for Certification of Lifting
Appliances, May 2025 edition (checked against the eagle.org PDF on 24 Dec 2026):

* 2-2/5.3 Table 1: allowable stress coefficient ``Sc`` by type of stress
  (:data:`STRESS_COEFFICIENTS`);
* 2-2/5.5: allowable stress ``F = Fy Sc``; for steel parts other than booms,
  a yield strength above 355 MPa is taken as at most 0.8 times the ultimate
  strength (:func:`design_yield`); for steel booms ``Fy`` is the specified
  minimum yield, so pass ``boom=True``;
* 2-2/5.15: pedestal factor ``PF = 1.56 - LL / C`` with ``C = 4000 kN``, at most
  1.5 for every crane type and at least 1.2 for offshore and 1.0 for heavy lift
  cranes (:func:`pedestal_factor`). The live-load reactions on the pedestal,
  foundation and supporting structure are multiplied by ``PF``, and the 33 %
  increase for extreme conditions does not apply to them. ``PF`` is not
  applied to the hold-down bolts: 2-2/5.13.3 takes their ``M`` and ``V`` from
  the loads of 2-2/5.1 with 3.75 times the vertical design load.

Shipboard cranes are refused by :func:`pedestal_factor`: 2-2/5.15 states no
lower bound for them, so their factor is not established here.

Inputs are SI (Pa, N). Accepted domain: ``stress_type`` is a key of
:data:`STRESS_COEFFICIENTS`; strengths are real, finite and positive scalars
(Python or NumPy, not boolean) with ``Fu >= Fy``; the live load is real, finite
and non-negative; ``crane_type`` is ``"offshore"`` or ``"heavy_lift"``.
"""

from __future__ import annotations

from types import MappingProxyType

from digitalmodel.common.validate import non_negative, positive

__all__ = ["STRESS_COEFFICIENTS", "allowable_stress", "design_yield", "pedestal_factor"]

STRESS_COEFFICIENTS = MappingProxyType({
    "tension": 0.60,             # non-pin connected members, gross area
    "tension_pin": 0.45,         # pin connected members, net area
    "shear": 0.40,               # area effective in resisting shear
    "bending_round_bar": 0.75,   # solid round and square bars
    "bending_compact": 0.66,
    "bending_non_compact": 0.60,
    "bearing": 0.90,
    "von_mises": 0.75,
    "von_mises_fem_fine": 0.85,  # FEM fine mesh analysis with all loads
})
YIELD_LIMIT = 355.0e6        # Pa, 2-2/5.5
ULTIMATE_RATIO = 0.80        # 2-2/5.5
PF_C = 4.0e6                 # N (4000 kN), 2-2/5.15
PF_MAX = 1.5
PF_MIN = MappingProxyType({"offshore": 1.2, "heavy_lift": 1.0})


def design_yield(yield_strength: float, ultimate_strength: float, *, boom: bool = False) -> float:
    """Yield strength for design to 2-2/5.5 (Pa)."""
    fy = positive("yield_strength", yield_strength)
    fu = positive("ultimate_strength", ultimate_strength)
    if fu < fy:
        raise ValueError(f"ultimate_strength must be at least yield_strength, got {fu!r} < {fy!r}")
    if not isinstance(boom, bool):
        raise TypeError(f"boom must be a bool, got {boom!r}")
    if boom or fy <= YIELD_LIMIT:
        return fy
    return min(fy, ULTIMATE_RATIO * fu)


def allowable_stress(
    stress_type: str, yield_strength: float, ultimate_strength: float, *, boom: bool = False,
) -> float:
    """Allowable stress ``F = Fy Sc`` to 2-2/5.5 and 2-2/5.3 Table 1 (Pa)."""
    if not isinstance(stress_type, str) or stress_type not in STRESS_COEFFICIENTS:
        raise ValueError(
            f"stress_type must be one of {sorted(STRESS_COEFFICIENTS)}, got {stress_type!r}"
        )
    return design_yield(yield_strength, ultimate_strength, boom=boom) * STRESS_COEFFICIENTS[stress_type]


def pedestal_factor(live_load: float, crane_type: str) -> float:
    """Pedestal factor ``PF`` to 2-2/5.15; ``live_load`` in N."""
    ll = non_negative("live_load", live_load)
    if not isinstance(crane_type, str) or crane_type not in PF_MIN:
        raise ValueError(f"crane_type must be one of {sorted(PF_MIN)}, got {crane_type!r}")
    return min(PF_MAX, max(PF_MIN[crane_type], 1.56 - ll / PF_C))
