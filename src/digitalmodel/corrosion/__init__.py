"""Corrosion screening tools — galvanic (dissimilar-metal) compatibility.

Preliminary anodic-index heuristic with environmental screening limits.
For passive stainless, use the maximum separation across assumed ranges.
"""

from digitalmodel.corrosion.galvanic_screening import (
    ANODIC_INDEX_V,
    ENVIRONMENTS,
    GalvanicScreenResult,
    compatibility_matrix,
    screen_couple,
)

__all__ = [
    "ANODIC_INDEX_V",
    "ENVIRONMENTS",
    "GalvanicScreenResult",
    "compatibility_matrix",
    "screen_couple",
]
