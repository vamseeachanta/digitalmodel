"""Regression tests for issue 4275 items 32 and 44 (OrcaWave result labels)."""

import json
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


def _legacy_record(**extra):
    # Record written before duration_s existed: the old writer stored the maxima
    # under the _3hr names whatever the exposure, so the names do not fix it.
    record = {
        "significant_single_amplitude": 2.0,
        "significant_double_amplitude": 4.0,
        "rms": 1.0,
        "mean_zero_crossing_period": 10.0,
        "most_probable_maximum_3hr": 3.431065,
        "expected_maximum_3hr": 3.599,
        "spectral_bandwidth": 0.5,
    }
    record.update(extra)
    return record


def test_legacy_record_without_duration_is_refused():
    # A one-hour maximum (3.431065 for sigma 1, Tz 10 s) must not load as the
    # three-hour value (3.737570); the caller confirms the exposure.
    with pytest.raises(ValueError, match="duration_s"):
        ShortTermStatistics.model_validate(_legacy_record())


def test_legacy_record_with_supplied_one_hour_duration():
    stats = ShortTermStatistics.model_validate(_legacy_record(duration_s=3600.0))
    assert stats.duration_s == 3600.0
    assert stats.most_probable_maximum == 3.431065
    assert stats.expected_maximum == 3.599
    with pytest.raises(ValueError, match="3-hour"):
        stats.most_probable_maximum_3hr


def test_legacy_record_with_supplied_three_hour_duration():
    record = _legacy_record(
        duration_s=10800.0, most_probable_maximum_3hr=3.73757, expected_maximum_3hr=3.89201
    )
    stats = ShortTermStatistics.model_validate(record)
    assert stats.duration_s == 10800.0
    assert stats.most_probable_maximum == 3.73757
    assert stats.expected_maximum == 3.89201
    assert stats.expected_maximum_3hr == 3.89201


def test_three_hour_dump_honours_include():
    stats = short_term_statistics(_unit_response())
    assert stats.model_dump(include={"rms"}) == {"rms": 1.0}
    assert json.loads(stats.model_dump_json(include={"rms"})) == {"rms": 1.0}
    assert stats.model_dump(include={"expected_maximum_3hr"}) == {
        "expected_maximum_3hr": stats.expected_maximum
    }


def test_three_hour_dump_honours_exclude():
    stats = short_term_statistics(_unit_response())
    dumped = stats.model_dump(exclude={"expected_maximum_3hr"})
    assert "expected_maximum_3hr" not in dumped
    assert dumped["most_probable_maximum_3hr"] == stats.most_probable_maximum
    assert dumped["expected_maximum"] == stats.expected_maximum


def test_three_hour_dump_honours_wildcard_exclude():
    stats = short_term_statistics(_unit_response())
    for dumped in (stats.model_dump(exclude={"__all__"}),
                   json.loads(stats.model_dump_json(exclude={"__all__"}))):
        assert not any(name.endswith("_3hr") for name in dumped)


@pytest.mark.parametrize("duration", [0.0, -10800.0])
def test_nonpositive_duration_is_rejected(duration):
    record = short_term_statistics(_unit_response()).model_dump()
    with pytest.raises(ValueError, match="duration_s"):
        ShortTermStatistics(**{**record, "duration_s": duration})
