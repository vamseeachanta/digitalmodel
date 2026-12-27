"""
ABOUTME: Stroud parachute sizing chart — single vs dual recommendation
ABOUTME: WRK-1362 — lookup tables from Stroud Safety catalog
"""

from dataclasses import dataclass

import numpy as np

from digitalmodel.common import validate


@dataclass
class StroudRecommendation:
    """Stroud sizing chart recommendation."""

    vehicle_weight_lbs: float
    speed_mph: float
    config: str  # "single" or "dual"
    model: str  # e.g. "430 Std. 32", "430-28", "450 / 470"


# 2026 NHRA Heritage Series rulebook, p. 78 (quarter mile).
DUAL_CHUTE_SPEED_THRESHOLD_MPH = 200.0

# Regions of the Stroud Safety drag chute sizing chart (2013), read from the
# vector outlines of the published PDF to about +/-10 lb and +/-0.5 mph
# (the 430-24 Pro Stock edge is drawn at 215.4 mph); the 2017 catalogue,
# p. 6, prints the same chart. Weight in lb, speed in mph. Each boundary is a straight line
# through the listed (mph, lb) points. A point on a shared edge takes the
# region the chart draws on top.
# https://quartermax.com/content/StroudSizingChart-Chute-2013.pdf
# https://www.msprodimages.com/PDFCatalogs/PGPCatalog/STR_Stroud_2017.pdf#page=6
CHART_MIN_WEIGHT_LBS = 1000.0
CHART_MAX_WEIGHT_LBS = 4000.0
SINGLE_CHART_MIN_SPEED_MPH = 130.0
DUAL_CHART_MAX_SPEED_MPH = 320.0

# (model, (min mph, max mph), upper weight boundary), topmost region first.
SINGLE_CHUTE_REGIONS = [
    ("400", (130, 170), ((130, 1700), (170, 1300))),
    ("410", (130, 170), ((130, 2900), (160, 2300), (170, 2200))),
    ("420", (130, 180), ((130, 3400), (170, 2600), (180, 2500))),
    ("430 Std. 32", (130, 200), ((130, 4000), (200, 4000))),
]

DUAL_CHUTE_REGIONS = [
    ("430-24 Pro Stock", (200, 215), ((200, 2500), (215, 2500))),
    ("430-30 Pro-Mod", (200, 230), ((200, 4000), (230, 3400))),
    ("430-28", (230, 250), ((230, 3400), (250, 3000))),
    # The 430-26 colour also fills the wedge above the 430-30 and 430-28
    # regions below 250 mph, without a label there; that wedge is withheld.
    ("430-26", (250, 270), ((250, 3000 + 2000 / 7), (270, 3000))),
    ("450 / 470", (270, 320), ((270, 2500), (320, 2500))),
]


def recommend_stroud_chute(
    vehicle_weight_lbs: float, speed_mph: float
) -> StroudRecommendation:
    """Recommend single vs dual chute config per the Stroud sizing chart.

    Accepted domain: real, finite ``vehicle_weight_lbs`` in [1000, 4000] lb and
    ``speed_mph`` in [130, 320] mph (no Booleans, NaN, None, text, complex or
    time values). Dual chutes apply at or above 200 mph. A weight and speed
    outside every labelled chart region raises ``ValueError``.
    """
    weight = validate.in_range(
        "vehicle_weight_lbs", vehicle_weight_lbs, CHART_MIN_WEIGHT_LBS, CHART_MAX_WEIGHT_LBS
    )
    speed = validate.in_range(
        "speed_mph", speed_mph, SINGLE_CHART_MIN_SPEED_MPH, DUAL_CHART_MAX_SPEED_MPH
    )
    dual = speed >= DUAL_CHUTE_SPEED_THRESHOLD_MPH
    regions = DUAL_CHUTE_REGIONS if dual else SINGLE_CHUTE_REGIONS
    return StroudRecommendation(
        vehicle_weight_lbs=vehicle_weight_lbs,
        speed_mph=speed_mph,
        config="dual" if dual else "single",
        model=_lookup_model(regions, weight, speed),
    )


def _lookup_model(regions, weight_lbs: float, speed_mph: float) -> str:
    for model, (low, high), boundary in regions:
        if low <= speed_mph <= high:
            speeds, weights = zip(*boundary)
            if weight_lbs <= float(np.interp(speed_mph, speeds, weights)):
                return model
    raise ValueError(
        f"Stroud chart selection not established for {weight_lbs} lb at {speed_mph} mph"
    )
