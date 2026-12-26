"""One thickness factor across every copy of the welded-joint thickness effect (#5433, D3).

Each copy returns the stress multiplier max(1, (t / t_ref)^k): the shared
default, with no automatic credit below the reference thickness. DNV-RP-C203
(2011) Sec. 2.4.3 applies the effect only above t_ref. BS 7608 (combined
thickness and bending correction) and IIW (thin-section credit backed by
tests) can credit thinner sections, but these helpers take no bending ratio
or test-evidence input, so none of them gives that credit.
"""

import numpy as np
import pytest

from digitalmodel.ansys.fatigue_postprocessor import FatiguePostprocessor
from digitalmodel.fatigue.damage import thickness_correction
from digitalmodel.fatigue.sn_curve_algebra import thickness_factor
from digitalmodel.structural.fatigue.sn_curves import StandardSNCurves, ThicknessCorrection
from digitalmodel.structural.fatigue.sn_definitions import (
    ThicknessDefinition,
    thickness_stress_factor,
)

T_REF = 25.0
K = 0.25


def _curve_factor(standard: str, curve_class: str, t: float) -> float:
    """Stress multiplier implied by the corrected curve, (A / A')^(1/m)."""
    base = StandardSNCurves.get_curve(standard, curve_class)
    corrected = ThicknessCorrection.apply_thickness_effect(base, t, T_REF, K)
    return (base.A / corrected.A) ** (1.0 / base.m)


@pytest.mark.parametrize("t", [10.0, 25.0, 40.0])
@pytest.mark.parametrize("standard, curve_class", [("DNV", "D"), ("API", "X"), ("BS", "D")])
def test_all_thickness_copies_give_one_factor(standard, curve_class, t):
    expected = max(1.0, (t / T_REF) ** K)
    members = {
        "fatigue.damage.thickness_correction": float(thickness_correction(np.array([1.0]), t, T_REF, K)[0]),
        "fatigue.sn_curve_algebra.thickness_factor": thickness_factor(t, T_REF, K),
        "structural.sn_definitions.thickness_stress_factor": thickness_stress_factor(
            ThicknessDefinition(t / 1000.0, T_REF / 1000.0, K)),
        "ansys.calculate_thickness_correction":
            FatiguePostprocessor().calculate_thickness_correction(1.0, t, T_REF, K),
        "structural.ThicknessCorrection.apply_thickness_effect":
            _curve_factor(standard, curve_class, t),
    }
    assert members == pytest.approx({name: expected for name in members}, rel=1e-12)


@pytest.mark.parametrize(
    "t, t_ref, expected",
    [
        (np.int32(10), np.int32(25), 1.0),  # below t_ref: max(1, 0.4^0.25) = 1
        (np.int32(40), 25.0, 1.6**0.25),  # 1.6^0.25 = 1.124682650381
        (np.int64(40), np.int64(25), 1.124682650381),
    ],
)
def test_numpy_integer_thicknesses(t, t_ref, expected):
    base = StandardSNCurves.get_curve("API", "X")
    corrected = ThicknessCorrection.apply_thickness_effect(base, t, t_ref, np.float32(K))
    assert (base.A / corrected.A) ** (1.0 / base.m) == pytest.approx(expected, rel=1e-6)


@pytest.mark.parametrize("t, t_ref", [(np.nan, 25.0), (10.0, np.nan), (np.float32("nan"), 25.0)])
def test_nan_thickness_is_rejected(t, t_ref):
    base = StandardSNCurves.get_curve("API", "X")
    with pytest.raises(ValueError, match="finite"):
        ThicknessCorrection.apply_thickness_effect(base, t, t_ref, K)
