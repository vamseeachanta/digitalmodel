"""Issue #6032: check_ffs_level1 MAWP must carry the design factor.

Basis (values only): 49 CFR 192.105(a), P = (2 S t / D) x F x E x T, and
49 CFR 192.111(a), F = 0.72 / 0.60 / 0.50 / 0.40 for class locations 1-4.
192.105 uses nominal wall (here 2 x 52000 x 0.312 x 0.72 / 20 = 1168.128
psi). The helper is an adapted screen that uses measured wall instead; it
is not a corroded-pipe MAWP (see 192.485(c) and 192.712(b)). ASME B31.8
factors are not claimed here: its Class 1 Division 1 and 2 factors differ.

Case ``ffs-level1-mawp-design-factor`` is a constructed regression, not a
published example: OD 20 in, X52 (SMYS 52,000 psi), t = 0.30 in, E = 1,
F = 0.72 (class 1): P = 2 x 52000 x 0.30 / 20 x 0.72 = 1560 x 0.72 =
1123.2 psi. Its t_required of 0.25 in passes, so only the pressure check
fails. Before the fix the helper returned 1560 psi and accepted 1200 psi.
"""

import math

import numpy as np
import pytest

from digitalmodel.asset_integrity.rsf_calculations import check_ffs_level1

CASE = dict(t_measured=0.30, t_required=0.25, t_nominal=0.312,
            smys_psi=52000.0, outer_diameter_in=20.0)


def test_constructed_case_mawp_and_rejection():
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
    "factor", [0.0, -0.72, 1.5, math.nan, math.inf, True, np.bool_(True),
               np.bool_(False), None, "0.72"])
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


def test_numpy_bool_weld_efficiency_rejected():
    with pytest.raises(ValueError, match="weld_efficiency"):
        check_ffs_level1(**CASE, design_pressure_psi=1000.0,
                         weld_efficiency=np.bool_(True), design_factor=0.72)


@pytest.mark.parametrize("factor", [1.0, 1, np.float64(1.0), np.int32(1)])
def test_numeric_unit_design_factor_valid(factor):
    r = check_ffs_level1(**CASE, design_pressure_psi=1200.0, design_factor=factor)
    assert r["mawp_psi"] == pytest.approx(1560.0, rel=1e-9)
    assert r["acceptable"] is True


# Round 3: a zero-dimensional array is an ndarray, not np.bool_, so it used
# to pass the Boolean guard and set F or E to 1 (1560 psi, accepted).
@pytest.mark.parametrize(
    "factor", [np.array(True), np.array(False), np.array(1, dtype=bool),
               np.array(True, dtype=object), np.array([0.72]),
               np.array([0.72, 0.60]), np.array([]), np.array(np.nan)])
def test_array_design_factor_rejected(factor):
    with pytest.raises(ValueError, match="design_factor"):
        check_ffs_level1(**CASE, design_pressure_psi=1200.0, design_factor=factor)


@pytest.mark.parametrize(
    "efficiency", [np.array(True), np.array([1.0]), np.array([0.85, 1.0])])
def test_array_weld_efficiency_rejected(efficiency):
    with pytest.raises(ValueError, match="weld_efficiency"):
        check_ffs_level1(**CASE, design_pressure_psi=1000.0,
                         weld_efficiency=efficiency, design_factor=0.72)


@pytest.mark.parametrize("thickness", [np.array(True), np.array([0.30])])
def test_array_thickness_rejected(thickness):
    with pytest.raises(ValueError, match="t_measured"):
        check_ffs_level1(**{**CASE, "t_measured": thickness},
                         design_pressure_psi=1200.0, design_factor=0.72)


def test_zero_dim_numeric_arrays_still_valid():
    # 0-d numeric arrays are unwrapped, not rejected: same 1123.2 psi result.
    r = check_ffs_level1(**CASE, design_pressure_psi=np.array(1200),
                         weld_efficiency=np.array(1.0, dtype=np.float32),
                         design_factor=np.array(0.72))
    assert r["mawp_psi"] == pytest.approx(1123.2, rel=1e-6)
    assert r["acceptable"] is False
    assert r["mawp_reduced"] is True


def test_zero_dim_weld_efficiency_085():
    # 1560 x 0.72 x 0.85 = 954.72 psi, below the 1000 psi demand.
    r = check_ffs_level1(**CASE, design_pressure_psi=1000.0,
                         weld_efficiency=np.array(0.85), design_factor=0.72)
    assert r["mawp_psi"] == pytest.approx(954.72, rel=1e-9)
    assert r["acceptable"] is False
