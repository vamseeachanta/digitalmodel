"""Issue #6032: check_ffs_level1 MAWP must carry the design factor.

Source (values only): 49 CFR 192.105, P = (2 S t / D) x F x E x T, and
49 CFR 192.111, F = 0.72 / 0.60 / 0.50 / 0.40 for class locations 1-4.
ASME B31.8 para. 841.1.1 uses the same relation and factors.

Case ``ffs-level1-mawp-design-factor``: OD 20 in, X52 (SMYS 52,000 psi),
t = 0.30 in, E = 1, F = 0.72 (class 1):
P = 2 x 52000 x 0.30 / 20 x 0.72 = 1560 x 0.72 = 1123.2 psi.
Before the fix the helper returned 1560 psi and accepted 1200 psi.
"""

import math

import numpy as np
import pytest

from digitalmodel.asset_integrity.rsf_calculations import check_ffs_level1

CASE = dict(t_measured=0.30, t_required=0.25, t_nominal=0.312,
            smys_psi=52000.0, outer_diameter_in=20.0)


def test_published_case_mawp_and_rejection():
    r = check_ffs_level1(**CASE, design_pressure_psi=1200.0, design_factor=0.72)
    assert r["mawp_psi"] == pytest.approx(1123.2, rel=1e-9)
    assert r["remaining_pressure_fraction"] == pytest.approx(1123.2 / 1200.0)
    assert r["mawp_reduced"] is True
    assert r["acceptable"] is False


@pytest.mark.parametrize("factor", [0.72, 0.60, 0.50, 0.40])
def test_class_location_factors_scale_mawp(factor):
    r = check_ffs_level1(**CASE, design_pressure_psi=400.0, design_factor=factor)
    assert r["mawp_psi"] == pytest.approx(1560.0 * factor, rel=1e-9)
    assert r["acceptable"] is True


def test_design_factor_is_required():
    with pytest.raises(TypeError, match="design_factor"):
        check_ffs_level1(**CASE, design_pressure_psi=1200.0)


@pytest.mark.parametrize(
    "factor", [0.0, -0.72, 1.5, math.nan, math.inf, True, None, "0.72"])
def test_invalid_design_factor_rejected(factor):
    with pytest.raises(ValueError, match="design_factor"):
        check_ffs_level1(**CASE, design_pressure_psi=1000.0, design_factor=factor)


def test_numpy_scalar_inputs():
    r = check_ffs_level1(
        t_measured=np.float32(0.30), t_required=np.float64(0.25),
        t_nominal=np.float64(0.312), design_pressure_psi=np.int32(1200),
        smys_psi=np.int32(52000), outer_diameter_in=np.int64(20),
        weld_efficiency=np.int32(1), design_factor=np.float64(0.72))
    assert r["mawp_psi"] == pytest.approx(1123.2, rel=1e-6)
    assert r["acceptable"] is False
