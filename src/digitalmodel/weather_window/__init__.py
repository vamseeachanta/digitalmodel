"""Weather-window (workability) screening for marine operations.

Persistence analysis of a metocean Hs series against an operational Hs limit:
workability, weather-window durations, and whether a continuous window long
enough for the operation exists.
"""

from digitalmodel.weather_window import persistence
from digitalmodel.weather_window.persistence import (
    hs_persistence,
    kh_calm_duration_cdf,
    kh_mean_calm_duration,
    weibull_from_binned_histogram,
)

__all__ = [
    "hs_persistence",
    "kh_calm_duration_cdf",
    "kh_mean_calm_duration",
    "persistence",
    "weibull_from_binned_histogram",
]
