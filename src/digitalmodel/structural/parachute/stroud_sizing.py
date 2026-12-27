"""
ABOUTME: Stroud parachute sizing chart — single vs dual recommendation
ABOUTME: WRK-1362 — lookup tables from Stroud Safety catalog
"""

from dataclasses import dataclass
from digitalmodel.common.inputs import require_inputs


@dataclass
class StroudRecommendation:
    """Stroud sizing chart recommendation."""

    vehicle_weight_lbs: float
    speed_mph: float
    config: str  # "single" or "dual"
    model: str  # e.g. "430 Std. 32", "430-28", "450"


# 2026 NHRA Heritage Series rulebook, p. 78 (quarter mile).
DUAL_CHUTE_SPEED_THRESHOLD_MPH = 200.0

# Single canopy screen, lb and mph. The 420 speed ceiling is about
# 180 mph. Only the 430-32 selection is substantiated for the heavier
# vehicle here. Do not extrapolate the smaller models from weight alone.
# https://stroudsafety.com/parachutes/drag-parachutes/
SINGLE_CHUTE_TABLE = [
    (2900, 4000, 200, "430-32"),
]

# Stroud dual chute models by weight + speed range
DUAL_CHUTE_TABLE = [
    (2800, 260, "430-24 Pro Stock"),
    (3200, 280, "430-24 Pro Stock / 430-30 Pro-Mod"),
    (3800, 300, "430-28 / 430-30 Pro-Mod"),
    (4000, 320, "430-26"),
    (4000, 999, "450 / 470"),
]


def recommend_stroud_chute(
    vehicle_weight_lbs: float, speed_mph: float
) -> StroudRecommendation:
    """Recommend single vs dual chute config per Stroud sizing charts."""
    require_inputs(  # #5364
        vehicle_weight_lbs=(vehicle_weight_lbs, 'positive'),
        speed_mph=(speed_mph, 'nonnegative'),
    )
    if speed_mph >= DUAL_CHUTE_SPEED_THRESHOLD_MPH:
        model = _lookup_dual_model(vehicle_weight_lbs, speed_mph)
        return StroudRecommendation(
            vehicle_weight_lbs=vehicle_weight_lbs,
            speed_mph=speed_mph,
            config="dual",
            model=model,
        )

    model = _lookup_single_model(vehicle_weight_lbs, speed_mph)
    return StroudRecommendation(
        vehicle_weight_lbs=vehicle_weight_lbs,
        speed_mph=speed_mph,
        config="single",
        model=model,
    )


def _lookup_single_model(weight_lbs: float, speed_mph: float) -> str:
    for min_weight, max_weight, max_speed, model in SINGLE_CHUTE_TABLE:
        if min_weight <= weight_lbs <= max_weight and speed_mph <= max_speed:
            return model
    raise ValueError("single chute selection not established for this weight and speed")


def _lookup_dual_model(weight_lbs: float, speed_mph: float) -> str:
    for max_weight, max_speed, model in DUAL_CHUTE_TABLE:
        if weight_lbs <= max_weight and speed_mph <= max_speed:
            return model
    raise ValueError("weight or speed exceeds dual chute chart")
