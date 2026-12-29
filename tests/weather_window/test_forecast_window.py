"""Weather window from a wave forecast, on synthetic hourly records."""
from datetime import datetime, timedelta, timezone

import pytest

from digitalmodel.weather_window.forecast import assess_forecast_window

START = datetime(2026, 1, 1, 6)
LOCATION = {"lat": 29.0, "lon": -88.0}


class FakeClient:
    """Return hourly records from midnight, as the provider does."""

    def __init__(self, heights, step=timedelta(hours=1), first=datetime(2026, 1, 1)):
        self.records = [{"timestamp": first + i * step, "latitude": 29.04, "longitude": -88.04,
                         "wave_height": height} for i, height in enumerate(heights)]
        self.calls = []

    def query_by_date(self, start, end, location, parameters):
        self.calls.append((start, end, location, parameters))
        return iter(self.records)


def assess(client, hours, **changes):
    options = {"hs_limit": 1.5, "required_duration_hours": 4.0, **changes}
    return assess_forecast_window(
        client, LOCATION, START, START + timedelta(hours=hours), **options)


def test_first_long_enough_window_is_reported():
    """Six calm hours before the start do not count.

    From 06:00: 3 h calm, 2 h rough, 5 h calm, 1 h rough. Only the second calm
    spell, from 11:00, lasts the 4 h needed. Calm hours = 8 of 11; workability
    (hours in spells of at least 4 h) = 5 of 11.
    """
    client = FakeClient([1.0] * 6 + [1.0] * 3 + [2.0] * 2 + [1.5] * 5 + [3.0] * 3)
    result = assess(client, hours=10)
    assert result["first_viable_window_start"] == "2026-01-01T11:00:00"
    assert result["longest_window_hours"] == 5.0
    assert result["num_windows"] == 2 and result["num_viable_windows"] == 1
    assert result["workability_pct"] == pytest.approx(100.0 * 5 / 11)
    assert result["calm_hours_pct"] == pytest.approx(100.0 * 8 / 11)
    assert result["screening_status"] == "pass"
    assert result["forecast"] == {
        "latitude": 29.04, "longitude": -88.04,
        "first_time_utc": "2026-01-01T06:00:00", "last_time_utc": "2026-01-01T16:00:00"}
    assert client.calls == [(START, START + timedelta(hours=10), LOCATION, ["wave_height"])]


def test_no_window_is_long_enough():
    result = assess(FakeClient([1.0, 1.0, 1.0, 2.0] * 6), hours=12)
    assert result["first_viable_window_start"] is None
    assert result["screening_status"] == "fail"


def test_three_hourly_forecast_uses_its_own_step():
    client = FakeClient([2.0, 2.0, 1.0, 1.0, 2.0], step=timedelta(hours=3))
    result = assess(client, hours=6)
    assert result["time_step_hours"] == 3.0
    assert result["longest_window_hours"] == 6.0
    assert result["first_viable_window_start"] == "2026-01-01T06:00:00"


def test_times_with_a_zone_are_converted_to_utc():
    zone = timezone(timedelta(hours=-6))
    client = FakeClient([1.0] * 24)
    assess_forecast_window(client, LOCATION, datetime(2026, 1, 1, 0, tzinfo=zone),
                           datetime(2026, 1, 1, 6, tzinfo=zone),
                           hs_limit=1.5, required_duration_hours=4.0)
    assert client.calls[0][:2] == (datetime(2026, 1, 1, 6), datetime(2026, 1, 1, 12))


def test_gap_in_the_forecast_is_rejected():
    client = FakeClient([1.0] * 24)
    del client.records[9]
    with pytest.raises(ValueError, match="constant step"):
        assess(client, hours=12)


def test_empty_or_reversed_period_is_rejected():
    with pytest.raises(ValueError, match="fewer than two"):
        assess(FakeClient([1.0] * 3), hours=12)
    with pytest.raises(ValueError, match="end must be after start"):
        assess(FakeClient([1.0] * 24), hours=-1)


def test_missing_wave_height_breaks_forecast_window():
    result = assess(FakeClient([1, -99, 1, 1, 1, 1], first=START), hours=5)
    assert result["first_viable_window_start"] == "2026-01-01T08:00:00"
    assert result["workability_pct"] == pytest.approx(400 / 6)


@pytest.mark.parametrize("bad", [True, "1.0", None])
def test_non_number_wave_height_is_refused(bad):
    """A boolean, text or empty forecast sample is refused as in ``window_spans`` (#6414),
    not converted by ``float()`` into a calm hour (#7123)."""
    with pytest.raises(ValueError, match="Hs readings must be real numbers"):
        assess(FakeClient([1.0, bad, 1.0, 1.0, 1.0, 1.0], first=START), hours=5)


@pytest.mark.parametrize("offset", [0, 21])
def test_incomplete_forecast_boundaries(offset):
    client = FakeClient([1] * 3, first=START + timedelta(hours=offset))
    with pytest.raises(ValueError, match="coverage"):
        assess(client, 23, required_duration_hours=3, required_workability_pct=90)


def test_aware_forecast_records():
    first = START.replace(tzinfo=timezone.utc)
    result = assess(FakeClient([1] * 3, first=first), 2, required_duration_hours=2)
    assert result["first_viable_window_start"] == START.isoformat()
    assert result["longest_window_hours"] == 3
