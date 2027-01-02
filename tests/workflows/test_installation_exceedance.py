"""Causal probability-of-exceedance forecast calibrated only on data before NOW."""
import numpy as np
import pytest

from digitalmodel.workflows.installation_forecast import exceedance_forecast


def trace(amplitude=10.0, seconds=600, dt=0.5, seed=3):
    times = np.arange(0, seconds + dt / 2, dt)
    rng = np.random.default_rng(seed)
    values = 100 + amplitude * np.sin(2 * np.pi * times / 10) + rng.normal(0, 1, len(times))
    return times, values


def origin(times, now):
    return int(np.flatnonzero(np.isclose(times, now))[0])


def test_future_samples_never_change_the_result():
    times, values = trace()
    index = origin(times, 360)
    first = exceedance_forecast(times, values, index, limit=108.0)
    changed = values.copy()
    changed[index + 1:] += 500
    second = exceedance_forecast(times, changed, index, limit=108.0)
    assert first == second
    assert first['calibration_last_index'] <= index


def test_probability_tracks_the_limit():
    times, values = trace()
    index = origin(times, 360)
    near = exceedance_forecast(times, values, index, limit=105.0)
    far = exceedance_forecast(times, values, index, limit=200.0)
    assert near['status'] == far['status'] == 'calibrated'
    assert near['window_probability'] > 0.9 and far['window_probability'] == 0.0
    assert near['alert'] is True and far['alert'] is False
    assert len(near['upper_band']['values']) == len(near['upper_band']['times']) == 240
    assert all(t > 360 for t in near['upper_band']['times'])


def test_short_history_is_reported_not_guessed():
    times, values = trace()
    result = exceedance_forecast(times, values, origin(times, 90), limit=105.0)
    assert result['status'] == 'insufficient_calibration'
    assert result['window_probability'] is None and result['alert'] is None


def test_scoring_uses_withheld_truth_only_after_prediction():
    times, values = trace()
    index = origin(times, 360)
    result = exceedance_forecast(times, values, index, limit=105.0, score=True)
    assert result['observed_exceedance'] is True
    assert result['outcome'] == 'hit'
    none = exceedance_forecast(times, values, index, limit=105.0)
    assert 'observed_exceedance' not in none


@pytest.mark.parametrize('kwargs', [dict(limit=float('nan')), dict(limit=105.0, quantile=1.5),
                                    dict(limit=105.0, alert_probability=0.0),
                                    dict(limit=105.0, stride=0)])
def test_invalid_settings_rejected(kwargs):
    times, values = trace()
    with pytest.raises(ValueError):
        exceedance_forecast(times, values, origin(times, 360), **kwargs)


def test_two_minute_forecast_ignores_unrequested_future_samples():
    # NOW at 240 s. The one calibration window spans (120, 240].
    settings = dict(origin_index=np.int32(4), limit=10, order=np.int32(1),
                    min_calibration=np.int32(1))
    expected = exceedance_forecast(np.arange(5) * 60, [10] * 5, **settings)
    assert expected['calibration_last_index'] == 4
    assert expected['upper_band']['times'] == [300, 360]
    times = [0, 60, 120, 180, 240, 300, 360, np.nan]
    assert exceedance_forecast(times, [10] * 5 + [np.nan] * 3, **settings) == expected
    scored = exceedance_forecast(times, [10] * 6 + [11, np.nan], score=True, **settings)
    assert scored.pop('outcome') == 'miss'
    assert scored.pop('observed_exceedance') is True
    assert scored == expected


def test_two_minute_forecast_and_score_agree_at_decimal_limit():
    # Both future samples and both calibrated loads equal the illustrative limit.
    result = exceedance_forecast(np.arange(7) * 60, [0.1 + 0.2] * 7, 4, 0.3,
                                 order=1, min_calibration=1, score=True)
    assert result['window_probability'] == 0
    assert result['alert'] is False
    assert result['first_band_crossing_s'] is None
    assert result['observed_exceedance'] is False
    assert result['outcome'] == 'correct_negative'


def test_alert_at_decimal_probability_cutoff():
    # Seven zero errors, then three positive errors that lift the forecast above 1.
    result = exceedance_forecast(np.arange(13) * 120, [0] * 10 + [1] * 3, 12, 1,
                                 order=1, stride=1, alert_probability=0.1 + 0.2)
    assert result['calibration_windows'] == 10
    assert result['window_probability'] == 3 / 10
    assert result['alert'] is True


@pytest.mark.parametrize('field, bad', [
    ('times', [0, True, 2, 3, 4]),
    ('values', np.ma.masked_all(5)),
    ('values', [1, 2, 3, 4, '5']),
    ('limit', np.bool_(True)),
    ('ridge', True),
    ('alert_probability', True),
    ('min_calibration', np.nan),
    ('min_calibration', 1.5),
    ('score', 'False'),
])
def test_exceedance_rejects_coerced_inputs(field, bad):
    args = dict(times=np.arange(5), values=np.ones(5), origin_index=4, limit=1,
                order=1, horizon_s=1, min_calibration=1)
    args[field] = bad
    with pytest.raises((TypeError, ValueError)):
        exceedance_forecast(**args)
