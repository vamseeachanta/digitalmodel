"""Round-trip fidelity comparison of two STEP checks (issue #1016).

Tolerances are the suggested values of docs/cad-inventory/cad-portability-plan.md
section 4: solid count exact, volume within 0.1 % (1e-3 relative) and each
bounding-box dimension within 0.1 mm (1e-4 m). Hand values:
- source box 0.010 x 0.020 x 0.030 m, volume 6.0e-6 m3.
- 6.006e-6 m3 differs by 6e-9 / 6e-6 = 1e-3 (9.99999999999934e-4 after
  binary64 storage of the inputs): passes.
- 6.0061e-6 m3 differs by 1.0167e-3: fails.
- x extent 0.0101 m differs by 1e-4 m: passes; 0.01011 m differs by
  1.1e-4 m: fails.
"""

import math

import numpy as np
import pytest

from digitalmodel.cad.roundtrip import RoundTripCheck, compare_step_checks
from digitalmodel.cad.step_check import StepCheck

SOURCE = StepCheck(True, 1, (0.0, 0.0, 0.0), (0.010, 0.020, 0.030), 6.0e-6)


def _out(**changes) -> StepCheck:
    fields = dict(
        valid=True,
        solid_count=1,
        bbox_min_m=(0.0, 0.0, 0.0),
        bbox_max_m=(0.010, 0.020, 0.030),
        volume_m3=6.0e-6,
    )
    fields.update(changes)
    return StepCheck(**fields)


def test_identical_checks_pass():
    result = compare_step_checks(SOURCE, _out())
    assert isinstance(result, RoundTripCheck)
    assert result.passed
    assert result.failures == ()
    assert result.volume_rel_diff == 0.0
    assert result.bbox_dim_diff_m == (0.0, 0.0, 0.0)


def test_volume_at_limit_passes_and_above_fails():
    assert compare_step_checks(SOURCE, _out(volume_m3=6.006e-6)).passed
    above = compare_step_checks(SOURCE, _out(volume_m3=6.0061e-6))
    assert not above.passed
    assert above.failures == ("volume",)
    assert above.volume_rel_diff == pytest.approx(1.0167e-3, rel=1e-3)


def test_bbox_dimension_at_limit_passes_and_above_fails():
    assert compare_step_checks(SOURCE, _out(bbox_max_m=(0.0101, 0.020, 0.030))).passed
    above = compare_step_checks(SOURCE, _out(bbox_max_m=(0.01011, 0.020, 0.030)))
    assert above.failures == ("bbox",)
    assert above.bbox_dim_diff_m[0] == pytest.approx(1.1e-4)


def test_limits_are_inclusive():
    # Binary-exact values: volume 1.25 vs 1.0 is 0.25 relative; extent
    # 0.625 m vs 0.5 m is 0.125 m. Each equals its tolerance and passes.
    src = _out(bbox_max_m=(0.5, 0.5, 0.5), volume_m3=1.0)
    out = _out(bbox_max_m=(0.625, 0.5, 0.5), volume_m3=1.25)
    assert compare_step_checks(src, out, volume_rel_tol=0.25, bbox_abs_tol_m=0.125).passed
    assert compare_step_checks(src, out, volume_rel_tol=0.25, bbox_abs_tol_m=0.12).failures == ("bbox",)
    assert compare_step_checks(src, out, volume_rel_tol=0.24, bbox_abs_tol_m=0.125).failures == ("volume",)


def test_translation_alone_is_not_a_dimension_change():
    moved = _out(bbox_min_m=(1.0, 1.0, 1.0), bbox_max_m=(1.010, 1.020, 1.030))
    assert compare_step_checks(SOURCE, moved).passed


def test_solid_count_is_exact_and_validity_required():
    result = compare_step_checks(SOURCE, _out(solid_count=2, valid=False))
    assert result.failures == ("valid", "solid_count")
    # Counts are never toleranced, whatever their integer type.
    assert not compare_step_checks(SOURCE, _out(solid_count=np.int32(2))).passed


def test_numpy_scalars_accepted():
    out = _out(solid_count=np.int64(1), volume_m3=np.float32(6.0e-6), valid=np.bool_(True))
    assert compare_step_checks(SOURCE, out, volume_rel_tol=np.float64(1e-6)).passed


@pytest.mark.parametrize("bad", [None, True, "x", 1.0, (1, 2)])
def test_non_step_check_refused(bad):
    with pytest.raises(TypeError, match="StepCheck"):
        compare_step_checks(SOURCE, bad)
    with pytest.raises(TypeError, match="StepCheck"):
        compare_step_checks(bad, SOURCE)


@pytest.mark.parametrize(
    "field, value, error",
    [
        ("volume_m3", math.nan, ValueError),
        ("volume_m3", math.inf, ValueError),
        ("volume_m3", None, TypeError),
        ("volume_m3", True, TypeError),
        ("volume_m3", 1 + 2j, TypeError),
        ("volume_m3", "6e-6", TypeError),
        ("volume_m3", np.ma.masked, TypeError),
        ("solid_count", 1.0, TypeError),
        ("solid_count", True, TypeError),
        ("solid_count", -1, ValueError),
        ("solid_count", math.nan, TypeError),
        ("valid", 1, TypeError),
        ("valid", None, TypeError),
        ("bbox_max_m", (0.01, math.nan, 0.03), ValueError),
        ("bbox_max_m", (0.01, 0.02), ValueError),
        ("bbox_max_m", (-1.0, 0.02, 0.03), ValueError),
        ("bbox_max_m", None, TypeError),
    ],
)
def test_malformed_fields_refused(field, value, error):
    with pytest.raises(error):
        compare_step_checks(SOURCE, _out(**{field: value}))
    with pytest.raises(error):
        compare_step_checks(_out(**{field: value}), SOURCE)


def test_source_volume_must_be_positive():
    with pytest.raises(ValueError, match="volume"):
        compare_step_checks(_out(volume_m3=0.0), SOURCE)


@pytest.mark.parametrize("tol", [-1e-3, math.nan, math.inf, None, True, "1e-3", np.bool_(False)])
def test_bad_tolerances_refused(tol):
    with pytest.raises((TypeError, ValueError)):
        compare_step_checks(SOURCE, _out(), volume_rel_tol=tol)
    with pytest.raises((TypeError, ValueError)):
        compare_step_checks(SOURCE, _out(), bbox_abs_tol_m=tol)


@pytest.mark.parametrize(
    "src_changes, out_changes, failure",
    [
        # Extent 1e308 - (-1e308) = 2e308, above float max (about 1.8e308).
        ({}, dict(bbox_min_m=(-1e308, 0.0, 0.0), bbox_max_m=(1e308, 0.020, 0.030)), "bbox"),
        # (1e10 - 1e-300) / 1e-300 is about 1e310.
        (dict(volume_m3=1e-300), dict(volume_m3=1e10), "volume"),
        # Smallest subnormal source: 6e-6 / 4.94e-324 is about 1.2e318.
        (dict(volume_m3=np.float64(5e-324)), dict(volume_m3=6.0e-6), "volume"),
    ],
)
def test_overflowing_difference_reported_as_infinite(src_changes, out_changes, failure):
    result = compare_step_checks(_out(**src_changes), _out(**out_changes))
    assert not result.passed
    assert result.failures == (failure,)
    if failure == "volume":
        assert result.volume_rel_diff == math.inf
        assert result.bbox_dim_diff_m == (0.0, 0.0, 0.0)
    else:
        assert result.bbox_dim_diff_m == (math.inf, 0.0, 0.0)
        assert result.volume_rel_diff == 0.0


def test_large_finite_difference_reported_exactly():
    # Extent 1e308 - 0 = 1e308 against 0.01: the difference rounds to the
    # binary64 value of 1e308 - 0.01, which is 1e308 (no overflow).
    result = compare_step_checks(SOURCE, _out(bbox_max_m=(1e308, 0.020, 0.030)))
    assert result.failures == ("bbox",)
    assert result.bbox_dim_diff_m == (1e308, 0.0, 0.0)
