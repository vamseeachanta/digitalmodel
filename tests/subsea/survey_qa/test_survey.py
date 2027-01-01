"""Hand calculations for the synthetic coupled patch test, issue #2955."""

from dataclasses import replace
from math import atan, degrees, sqrt

import pytest

from digitalmodel.subsea.survey_qa import (
    Acquisition,
    calibrate,
    estimate_pitch,
    synthetic_survey,
)


@pytest.fixture
def metadata():
    return Acquisition((0, 0, 1), (1500,), (0, 1, 2), (0, 1, 2), 0.25, 0)


def example(metadata, **changes):
    # With unit tenth tangents, 20 m gives 2 m pitch shift and the outer
    # beams see +/-1 m of roll. Timing moves the two passes by 1 and 0.5 m.
    angle = degrees(atan(0.1))
    inputs = dict(
        depth_m=20,
        speeds_m_s=(4, 2),
        across_m=(-10, 0, 10),
        roll_deg=angle,
        pitch_deg=angle,
        yaw_deg=angle,
        latency_s=0.25,
    )
    return synthetic_survey(metadata, **(inputs | changes))


def test_observations_and_order_dependence(metadata):
    survey = example(metadata)
    start, middle, end = survey.slope_samples
    assert (start.fast_x_m, start.slow_x_m, start.reverse_x_m) == pytest.approx(
        (3, 2.5, -3)
    )
    assert (middle.depth_m, end.depth_m) == (21, 22)
    # Parallel passes at y=-10 and +10. Yaw adds +1 and -1 to x=3 m.
    left, right = survey.targets
    assert (left.x_m, right.x_m, left.depth_m, right.depth_m) == pytest.approx(
        (4, 2, 19, 21)
    )
    result = calibrate(survey, order="Special")
    assert result.latency_s == pytest.approx(0.25)
    expected = degrees(atan(0.1))
    for angle in (result.pitch_deg, result.roll_deg, result.yaw_deg):
        assert angle == pytest.approx(expected)
    wrong = estimate_pitch(start.fast_x_m - start.reverse_x_m, depth_m=20)
    # Timing left in the shift gives atan(6/40) instead of atan(4/40).
    assert wrong == pytest.approx(degrees(atan(0.15)))
    assert abs(wrong - expected) > abs(result.pitch_deg - expected)
    assert result.feature_mismatch_m == pytest.approx(0, abs=1e-12)
    assert result.max_overlap_m == pytest.approx(0, abs=1e-12)


@pytest.mark.parametrize(
    "order,square",
    [
        ("Exclusive", 0.045),
        ("Special", 0.085),
        ("1a", 0.3176),
        ("1b", 0.3176),
        ("2", 1.2116),
    ],
)
def test_overlap_margin_at_20_m(metadata, order, square):
    # IHO S-44 6.2.0 Table 1. E.g. Special: 0.25² + (20*0.0075)² = 0.085.
    # A centre-only 0.3 m vertical error has zero leverage on the roll slope.
    result = calibrate(example(metadata, noise_m=(0, 0.3, 0)), order=order)
    assert result.max_overlap_m == pytest.approx(0.3)
    assert result.tvu_limit_m == pytest.approx(sqrt(square))
    assert result.overlap_margin_m == pytest.approx(sqrt(square) - 0.3)


@pytest.mark.parametrize(
    "field,value,error",
    [
        ("sensor_offset_m", (), "sensor"),
        ("sensor_offset_m", (0, 0, float("nan")), "sensor"),
        ("sound_speed_m_s", (), "sound speed"),
        ("sound_speed_m_s", (-1,), "sound speed"),
        ("ping_s", (0, 0, 1), "increase"),
        ("navigation_s", (0, 1, 3), "synchronised"),
        ("slope", 0, "slope"),
        ("roll_site_slope", 1, "flat"),
    ],
)
def test_reject_bad_acquisition_at_generation_and_replay(metadata, field, value, error):
    bad = replace(metadata, **{field: value})
    with pytest.raises(ValueError, match=error):
        example(bad)
    with pytest.raises(ValueError, match=error):
        calibrate(replace(example(metadata), acquisition=bad), order="1a")


def test_no_implicit_order_or_unsuitable_geometry(metadata):
    with pytest.raises(ValueError, match="order"):
        calibrate(example(metadata), order="default")
    with pytest.raises(ValueError, match="straddle"):
        example(metadata, across_m=(0, 1))
    with pytest.raises(ValueError, match="speeds"):
        example(metadata, speeds_m_s=(4, 4))


@pytest.mark.parametrize("bad", [True, "1"])
def test_observations_must_be_numbers(metadata, bad):
    with pytest.raises(ValueError, match="sound speed"):
        replace(metadata, sound_speed_m_s=(bad,)).validate()
    with pytest.raises(ValueError, match="pitch"):
        example(metadata, pitch_deg=bad)
    with pytest.raises(ValueError, match="noise"):
        example(metadata, noise_m=(0, bad, 0))
    with pytest.raises(ValueError, match="across"):
        example(metadata, across_m=(-10, bad, 10))


@pytest.mark.parametrize("field", ["fast_x_m", "slow_x_m", "reverse_x_m"])
def test_replay_checks_coordinates_before_subtraction(metadata, field):
    survey = example(metadata)
    row, *rest = survey.slope_samples
    rows = (replace(row, **{field: True}), *rest)
    with pytest.raises(ValueError, match=field):
        calibrate(replace(survey, slope_samples=rows), order="2")


def test_replay_requires_the_generation_geometry(metadata):
    survey = example(metadata)
    left, right = survey.targets
    for changes in (
        dict(speeds_m_s=(2, 4)),
        dict(targets=(replace(left, y_m=1), right)),
        dict(targets=(replace(left, depth_m=0), right)),
        dict(targets=(replace(left, x_m=True), right)),
    ):
        with pytest.raises(ValueError):
            calibrate(replace(survey, **changes), order="2")


def test_survey_rejects_unrepresentable_observations(metadata):
    with pytest.raises(ValueError, match="finite"):
        example(metadata, latency_s=1e308)
    with pytest.raises(ValueError, match="distinct depths"):
        example(metadata, depth_m=1e308)


def test_replay_refuses_singular_fitted_angles(metadata):
    survey = example(metadata)
    first, second = survey.targets
    with pytest.raises(ValueError, match="yaw"):
        calibrate(replace(survey, targets=(replace(first, x_m=1e308), second)), order="1a")


def test_replay_subtracts_unsigned_observations_as_signed_distances(metadata):
    import numpy as np

    from digitalmodel.subsea.survey_qa.survey import SlopeSample

    survey = example(metadata, roll_deg=0, pitch_deg=0, yaw_deg=0, latency_s=-0.5)
    # At x=10,14,18 m, t=-0.5 s shifts the three tracks by -2,-1,+2 m.
    rows = tuple(
        SlopeSample(20 + k, np.uint16(x - 2), np.uint16(x - 1), np.uint16(x + 2))
        for k, x in enumerate((10, 14, 18))
    )
    result = calibrate(replace(survey, slope_samples=rows), order="Special")
    assert result.latency_s == -0.5  # (8 - 9) / (4 - 2)
    assert result.pitch_deg == 0  # 8 - 12 - 2 * 4 * (-0.5) = 0
    assert result.max_overlap_m == 0


def test_replay_uses_validated_decimal_observations(metadata):
    from decimal import Decimal

    survey = example(replace(metadata, slope=Decimal("0.25")))
    left, right = survey.targets
    # Corrected x = 4 - 3 and 2 - 3 m at y = -10 and 10 m.
    targets = (replace(left, x_m=Decimal("4")), replace(right, depth_m=Decimal("21")))
    result = calibrate(replace(survey, targets=targets), order="Special")
    assert result.yaw_deg == pytest.approx(degrees(atan(2 / 20)))
    assert result.max_overlap_m == pytest.approx(0, abs=1e-12)
