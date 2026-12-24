# ABOUTME: Weld fatigue coefficients for AWS D1.1 and EN 1993-1-9, as data with
# ABOUTME: clause references and the check each value has had.
# The table helpers accept a finite real scalar > 0 (mm) and raise otherwise.
"""AWS D1.1 and EN 1993-1-9 weld fatigue data.

Nothing here is recalled from memory. Each entry names the public document it
was read from. A value that could not be read from a public source is absent,
and the calculation takes it as an input marked "to verify".
"""

from __future__ import annotations

import math
from typing import Final, Mapping, NamedTuple

import numpy as np

from digitalmodel.common import validate

KSI_TO_MPA: Final[float] = 6.894757

AWS_VALUE_SOURCE: Final[str] = (
    "AASHTO LRFD Tables 6.6.1.2.5-1 and 6.6.1.2.5-3 as listed under 'Current' in "
    "the SHRP 2 R19B presentation 'Service Limit State Design for Bridges' "
    "(Wassef, 2015), slides 18 and 19"
)
AWS_VALUE_STATUS: Final[str] = (
    "assumed: AASHTO values for the same category letters, not checked against "
    "any AWS D1.1 edition (the held D1.1:2010 copy could not be read); to verify "
    "against the fatigue table of the project edition of AWS D1.1"
)


class AwsCategory(NamedTuple):
    """N = cf_1e8 * 1e8 / S**3 with S in ksi; threshold in ksi."""

    cf_1e8_ksi3: float
    threshold_ksi: float

    @property
    def log_a_mpa(self) -> float:
        """log10(a) of N = a * S**-3 with S in MPa."""
        return math.log10(self.cf_1e8_ksi3 * 1e8 * KSI_TO_MPA**3)

    @property
    def threshold_mpa(self) -> float:
        return self.threshold_ksi * KSI_TO_MPA


#: Categories with slope m = 3. Category F (shear on the weld throat) has another
#: slope; its constant was not found in a readable public source, so it is absent.
AWS_CATEGORIES: Final[Mapping[str, AwsCategory]] = {
    "A": AwsCategory(250.0, 24.0),
    "B": AwsCategory(120.0, 16.0),
    "B'": AwsCategory(61.0, 12.0),
    "C": AwsCategory(44.0, 10.0),
    "C'": AwsCategory(44.0, 12.0),
    "D": AwsCategory(22.0, 7.0),
    "E": AwsCategory(11.0, 4.5),
    "E'": AwsCategory(3.9, 2.6),
}

EN_SOURCE: Final[str] = "EN 1993-1-9:2005"
EN_STATUS: Final[str] = (
    f"checked against {EN_SOURCE}; to verify against the project edition and "
    "National Annex"
)

#: EN 1993-1-9 clause 7.1 and Figure 7.1: direct stress detail categories (MPa).
EN_DIRECT_CATEGORIES: Final[tuple[int, ...]] = (
    160, 140, 125, 112, 100, 90, 80, 71, 63, 56, 50, 45, 40, 36,
)
#: EN 1993-1-9 clause 7.1(2) and (3): cycles at the reference strength, at the
#: constant amplitude fatigue limit and at the cut-off limit.
EN_N_C: Final[float] = 2e6
EN_N_D: Final[float] = 5e6
EN_N_L: Final[float] = 1e8

#: EN 1993-1-9 Table 3.1, recommended gamma_Mf: (method, consequence) -> value.
EN_GAMMA_MF: Final[Mapping[tuple[str, str], float]] = {
    ("damage_tolerant", "low"): 1.00,
    ("damage_tolerant", "high"): 1.15,
    ("safe_life", "low"): 1.15,
    ("safe_life", "high"): 1.35,
}


def positive_scalar(name: str, value: object) -> float:
    """Return ``value`` as a finite float > 0.

    Raises TypeError for a ``bool``, ``np.bool_``, an array of any shape
    (including 0-d) or a non-real value, and ValueError for NaN, inf or a
    value <= 0. Python and NumPy integers and floats are accepted.
    """
    if isinstance(value, np.ndarray):
        raise TypeError(f"{name} must be a real scalar, not an array")
    return validate.positive(name, value)


def _banded(value: float, bands: tuple[tuple[float, int], ...], last: int | None):
    for upper, category in bands:
        if value <= upper:
            return category
    return last


def en_longitudinal_attachment(length_mm: float) -> int:
    """EN 1993-1-9 Table 8.4, detail 1: category by attachment length L."""
    length_mm = positive_scalar("length_mm", length_mm)
    return _banded(length_mm, ((50, 80), (80, 71), (100, 63)), 56)


def en_transverse_attachment(length_mm: float) -> int | None:
    """EN 1993-1-9 Table 8.4, details 6 to 8; ``None`` above 80 mm."""
    length_mm = positive_scalar("length_mm", length_mm)
    return _banded(length_mm, ((50, 80), (80, 71)), None)


def en_cruciform_toe(length_mm: float, thickness_mm: float) -> int:
    """EN 1993-1-9 Table 8.5, detail 1: toe failure by length l and plate t."""
    length_mm = positive_scalar("length_mm", length_mm)
    thickness_mm = positive_scalar("thickness_mm", thickness_mm)
    if length_mm <= 120:
        return _banded(length_mm, ((50, 80), (80, 71), (100, 63)), 56)
    by_thickness = _banded(thickness_mm, ((20, 56), (30, 50), (50, 45)), 40)
    # Above 20 mm the row for a shorter attachment limits the reduction.
    floor = 50 if length_mm <= 200 else 45 if length_mm <= 300 else 40
    return max(by_thickness, floor)


def en_butt_size_effect(thickness_mm: float) -> float:
    """EN 1993-1-9 Table 8.3, details 1 to 11: k_s = (25/t)**0.2 for t > 25 mm."""
    thickness_mm = positive_scalar("thickness_mm", thickness_mm)
    return (25.0 / thickness_mm) ** 0.2 if thickness_mm > 25.0 else 1.0


def aws_longitudinal_attachment(length_mm: float) -> str:
    """AWS D1.1:2000 Table 2.4, transition radius below 50 mm: by length L."""
    length_mm = positive_scalar("length_mm", length_mm)
    return "C" if length_mm < 50.0 else "D" if length_mm < 100.0 else "E"
