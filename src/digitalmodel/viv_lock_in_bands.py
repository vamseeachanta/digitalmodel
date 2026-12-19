"""Reduced-velocity lock-in bands shared by every VIV screening module.

One definition, so that ``orcaflex.viv_screening``, ``viv_screening.workflow`` and
``subsea.viv_analysis`` cannot screen against different bands again (#5287).

Cross-flow bands: DNV-RP-C205 (October 2010) Sec. 9.1.7. The clause gives one band
for low mass ratios (e.g. risers and pipelines) and one for wind exposed structures,
and no mass ratio that divides them. Submerged members are screened with the low mass
ratio band.

In-line band: the 1.0 to 3.5 interval the three modules already carried. No clause is
cited for its upper limit here.
"""

from typing import Tuple

Band = Tuple[float, float]

CF_LOCK_IN_VR_LOW_MASS_RATIO: Band = (3.0, 16.0)  # risers, pipelines, submerged members
CF_LOCK_IN_VR_HIGH_MASS_RATIO: Band = (4.0, 8.0)  # wind exposed structures
IL_LOCK_IN_VR: Band = (1.0, 3.5)

__all__ = [
    "Band",
    "CF_LOCK_IN_VR_LOW_MASS_RATIO",
    "CF_LOCK_IN_VR_HIGH_MASS_RATIO",
    "IL_LOCK_IN_VR",
]
