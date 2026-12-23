"""Reduced-velocity lock-in bands shared by every VIV screening module.

One definition, so that ``orcaflex.viv_screening``, ``viv_screening.workflow`` and
``subsea.viv_analysis`` cannot screen against different bands again (#5287).

Cross-flow bands: DNV-RP-C205 (October 2010) Sec. 9.1.7, p. 88. The clause gives one band
for low mass ratios (e.g. risers and pipelines) and one for wind exposed structures,
and no mass ratio that divides them. Submerged members are screened with the low mass
ratio band.

In-line band: steady current, Sec. 9.6.3.2, p. 94, with its stability-parameter limit
(#5718). The wave-induced band of Sec. 9.7.3.3 is kept separately.
"""

from typing import Tuple

Band = Tuple[float, float]

CF_LOCK_IN_VR_LOW_MASS_RATIO: Band = (3.0, 16.0)  # risers, pipelines, submerged members
CF_LOCK_IN_VR_HIGH_MASS_RATIO: Band = (4.0, 8.0)  # wind exposed structures
IL_LOCK_IN_VR: Band = (1.0, 4.5)
# In-line band for steady current, DNV-RP-C205 (October 2010) Sec. 9.6.3.2, p. 94:
# pure in-line lock-in may occur for 1.0 <= V_R <= 4.5 when K_S <= 1.8 (#5718).
# The three modules screen current, so the steady-current band governs. The earlier
# upper bound 3.5 is the wave-induced value of Sec. 9.7.3.3, p. 97 (KC > 40), kept
# below for a caller that screens wave-induced in-line VIV. That clause's limits are
# STRICT: 1 < V_R < 3.5 with K_S < 1.8. No caller uses this tuple yet; a wave screen
# must not reuse the inclusive steady-current comparisons with it.
IL_LOCK_IN_VR_WAVE_KC_GT_40: Band = (1.0, 3.5)
#: Stability-parameter limit of Sec. 9.6.3.2: in-line lock-in in steady current is
#: screened only for K_S <= 1.8, with K_S = pi^2 m* zeta (Sec. 9.1.8). Above it the
#: clause gives no pure in-line lock-in band. Compare only that K_S definition with it.
IL_LOCK_IN_KS_MAX: float = 1.8

__all__ = [
    "Band",
    "CF_LOCK_IN_VR_LOW_MASS_RATIO",
    "CF_LOCK_IN_VR_HIGH_MASS_RATIO",
    "IL_LOCK_IN_VR",
    "IL_LOCK_IN_VR_WAVE_KC_GT_40",
    "IL_LOCK_IN_KS_MAX",
]
