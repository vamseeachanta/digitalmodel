"""Reviewed calculation values, separate from the generated WRK-5054 extracts.

USNA EN400, Principles of Ship Performance (Summer 2020). Keep the existing
conversion precision for model/ship round trips. Lab 7 rounds to 1.688 ft/s.
"""

from typing import Final

KNOTS_TO_FPS: Final[float] = 1.6878  # ft/s per knot
FT_LBF_PER_SECOND_PER_HP: Final[float] = 550.0  # mechanical hp, EN400 §7.4

# EN400 Ch. 1 and Example 4.4, customary units.
GRAVITY_FT_S2: Final[float] = 32.17
LT_TO_LB: Final[float] = 2240.0

# Conventional salt water used by the SI hydrostatics and flooding models.
RHO_SEAWATER_KG_M3: Final[float] = 1025.0
RHO_SEAWATER_T_M3: Final[float] = RHO_SEAWATER_KG_M3 / 1000.0

# IMO MSC.267(85), 2008 IS Code, Part A §2.2.1. The upper integration
# limit is the lesser of 40 degrees and the angle of downflooding.
IMO_AREA_30_MIN: Final[float] = 0.055  # m·rad
IMO_AREA_40_MIN: Final[float] = 0.09  # m·rad
IMO_AREA_30_40_MIN: Final[float] = 0.03  # m·rad
IMO_GZ_30_MIN: Final[float] = 0.20  # m at or beyond 30°, §2.2.2
IMO_MAX_GZ_ANGLE_MIN: Final[float] = 25.0  # degrees, §2.2.3
IMO_GM_MIN: Final[float] = 0.15  # m, §2.2.4
