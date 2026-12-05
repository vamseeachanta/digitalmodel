"""Regression tests for issue 4275 items 32 and 44 (OrcaWave result labels)."""

import math

import numpy as np
import pytest

from digitalmodel.orcawave.motion_statistics import (
    ResponseSpectrum,
    ShortTermStatistics,
    short_term_statistics,
)
from digitalmodel.orcawave.wave_spectrum import (
    SpectrumResult,
    compute_spectral_moments,
    spectral_periods,
)


def test_t01_description_matches_angular_moment_formula():
    description = SpectrumResult.model_fields["t01"].description
    assert "2*pi*m0/m1" in description
    # omega = [1, 2] rad/s, equal densities: m0 = 1, m1 = 1.5 by trapezoid.
    moments = compute_spectral_moments(np.array([1.0, 2.0]), np.array([1.0, 1.0]))
    t01 = spectral_periods(moments)["T01"]
    assert t01 == pytest.approx(2 * math.pi / 1.5, rel=1e-12)  # 4.188790 s


def _unit_response():
    # sigma = 1 and Tz = 10 s.
    return ResponseSpectrum(
        frequencies=[], spectral_density=[], m0=1, m2=(2 * np.pi / 10) ** 2, m4=1
    )


def test_maxima_report_their_exposure_duration():
    stats = short_term_statistics(_unit_response(), duration_s=3600.0)
    # N = 3600 / 10 = 360; most probable maximum = sqrt(2 ln 360).
    assert stats.duration_s == 3600.0
    assert stats.most_probable_maximum == pytest.approx(
        math.sqrt(2 * math.log(360)), rel=1e-12
    )
    assert stats.most_probable_maximum == pytest.approx(3.431065, rel=1e-6)
    with pytest.raises(ValueError, match="3-hour"):
        stats.most_probable_maximum_3hr
    with pytest.raises(ValueError, match="3-hour"):
        stats.expected_maximum_3hr


def test_three_hour_aliases_remain_for_three_hour_exposure():
    stats = short_term_statistics(_unit_response())
    assert stats.duration_s == 10800.0
    # N = 1080; sqrt(2 ln 1080) = 3.737570.
    assert stats.most_probable_maximum_3hr == pytest.approx(3.737570, rel=1e-6)
    assert stats.expected_maximum_3hr == stats.expected_maximum


def test_three_hour_dump_keeps_legacy_keys():
    dumped = short_term_statistics(_unit_response()).model_dump()
    assert dumped["duration_s"] == 10800.0
    assert dumped["most_probable_maximum_3hr"] == dumped["most_probable_maximum"]
    assert dumped["expected_maximum_3hr"] == dumped["expected_maximum"]


def test_other_duration_dump_has_no_three_hour_keys():
    dumped = short_term_statistics(_unit_response(), duration_s=3600.0).model_dump()
    assert "most_probable_maximum_3hr" not in dumped
    assert "expected_maximum_3hr" not in dumped


def test_legacy_three_hour_record_validates():
    # Record written before duration_s existed: only the _3hr maxima keys.
    legacy = {
        "significant_single_amplitude": 2.0,
        "significant_double_amplitude": 4.0,
        "rms": 1.0,
        "mean_zero_crossing_period": 10.0,
        "most_probable_maximum_3hr": 3.73757,
        "expected_maximum_3hr": 3.89201,
        "spectral_bandwidth": 0.5,
    }
    stats = ShortTermStatistics.model_validate(legacy)
    assert stats.duration_s == 10800.0
    assert stats.most_probable_maximum == 3.73757
    assert stats.expected_maximum == 3.89201
    assert stats.expected_maximum_3hr == 3.89201
