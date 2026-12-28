"""Discrete rigging selection for a symmetric, two-leg towing bridle."""

import math
from collections.abc import Iterable
from dataclasses import dataclass

from digitalmodel.common.limits import within_limit

from ._validation import nonnegative, number, positive
from .bollard_pull import check_bollard_pull
from .design_checks import TowEquipment, check_towing_gear
from .towline_analysis import Towline, solve_towline


@dataclass(frozen=True)
class TowConfiguration:
    towline: Towline
    apex_angle_deg: float
    leg_length_m: float
    design_leg_tension_n: float
    design_line_tension_n: float
    leg_safety_factor: float
    line_safety_factor: float

    @property
    def total_length_m(self) -> float:
        return self.towline.length_m + 2 * self.leg_length_m


def assess_configuration(
    *,
    equipment: TowEquipment,
    towline: Towline,
    padeye_spacing_m: float,
    apex_angle_deg: float,
    dynamic_factor: float = 1.0,
) -> TowConfiguration:
    """Resolve the apex load and report strength ratios, even for overloads."""
    positive(padeye_spacing_m=padeye_spacing_m, dynamic_factor=dynamic_factor)
    positive(
        **{
            "towline.length_m": towline.length_m,
            "towline.weight_n_m": towline.weight_n_m,
            "towline.horizontal_pull_n": towline.horizontal_pull_n,
        }
    )
    nonnegative(**{"towline.span_m": towline.span_m, "towline.sag_m": towline.sag_m})
    # End reactions are signed (positive upward) and enter by magnitude.
    for name in ("apex_vertical_n", "tug_vertical_n"):
        if not math.isfinite(getattr(towline, name)):
            raise ValueError(f"towline.{name} must be finite")
    if dynamic_factor < 1:
        raise ValueError("dynamic_factor must be at least one")
    if not 0 < apex_angle_deg < 180:
        raise ValueError("apex angle must be between 0 and 180 degrees")
    half = math.radians(apex_angle_deg / 2)
    design_leg = towline.apex_tension_n * dynamic_factor / (2 * math.cos(half))
    design_line = towline.max_tension_n * dynamic_factor
    return TowConfiguration(
        towline=towline,
        apex_angle_deg=apex_angle_deg,
        leg_length_m=padeye_spacing_m / (2 * math.sin(half)),
        design_leg_tension_n=design_leg,
        design_line_tension_n=design_line,
        leg_safety_factor=equipment.bridle_leg_ulc_n / design_leg,
        line_safety_factor=equipment.towline_mbl_n / design_line,
    )


def optimize_tow(
    *,
    equipment: TowEquipment,
    horizontal_pull_n: float,
    weight_n_m: float,
    lengths_m: Iterable[float],
    apex_angles_deg: Iterable[float],
    padeye_spacing_m: float,
    min_span_m: float,
    max_sag_m: float,
    minimum_safety_factor: float,
    dynamic_factor: float = 1.0,
    rise_m: float = 0.0,
    benign_area: bool = False,
    short_line_rtbl_n: float = 0.0,
) -> TowConfiguration:
    """Minimize total rigged length subject to clearance and strength limits.

    Span runs from apex to tug. The two weightless legs resolve the full
    apex tension in the bridle plane. Restrict the search to the normal
    45–60 degree included angles of DNV-ST-N001 (2023) §11.13.6.2.
    """
    positive(
        horizontal_pull_n=horizontal_pull_n,
        weight_n_m=weight_n_m,
        minimum_safety_factor=minimum_safety_factor,
    )
    nonnegative(min_span_m=min_span_m, max_sag_m=max_sag_m)
    if minimum_safety_factor < 1:
        raise ValueError("minimum_safety_factor must be at least one")
    rise_m = number("rise_m", rise_m)
    if not math.isfinite(rise_m):
        raise ValueError("rise_m must be finite")
    capacity = check_bollard_pull(
        continuous_bp_n=equipment.continuous_bp_n,
        efficiency=equipment.efficiency,
        required_pull_n=horizontal_pull_n,
    )
    if not capacity.adequate:
        raise ValueError("insufficient effective bollard pull")
    gear = check_towing_gear(
        equipment, benign_area=benign_area, short_line_rtbl_n=short_line_rtbl_n
    )
    if not gear.towline_ok or not gear.bridle_ok:
        raise ValueError("insufficient towline or bridle strength under DNV-ST-N001")

    angles = tuple(apex_angles_deg)
    if any(not 0 < angle < 180 for angle in angles):
        raise ValueError("apex angles must be between 0 and 180 degrees")
    normal_angles = [angle for angle in angles if 45 <= angle <= 60]
    best = None
    for length in lengths_m:
        positive(length_m=length)
        if length <= abs(rise_m):
            continue
        line = solve_towline(
            length_m=length,
            weight_n_m=weight_n_m,
            rise_m=rise_m,
            horizontal_pull_n=horizontal_pull_n,
        )
        if not within_limit(min_span_m, line.span_m) or not within_limit(line.sag_m, max_sag_m):
            continue
        for angle in normal_angles:
            candidate = assess_configuration(
                equipment=equipment,
                towline=line,
                padeye_spacing_m=padeye_spacing_m,
                apex_angle_deg=angle,
                dynamic_factor=dynamic_factor,
            )
            if not within_limit(
                minimum_safety_factor,
                min(candidate.line_safety_factor, candidate.leg_safety_factor),
            ):
                continue
            if best is None or candidate.total_length_m < best.total_length_m:
                best = candidate
    if best is None:
        raise ValueError("no feasible tow configuration in the supplied grid")
    return best
