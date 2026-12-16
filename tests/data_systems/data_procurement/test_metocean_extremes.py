"""Calendar-year Gumbel MLE, metocean-stats return_levels_annual_max (GUM)."""

from datetime import datetime, timedelta

import pytest
from scipy.stats import gumbel_r

from digitalmodel.data_systems.data_procurement import MetoceanClient


def records():
    for year, peak in enumerate([5, 7, 6, 9, 8], 2015):
        for step, value in enumerate([1, 2, peak, 1]):
            yield {"timestamp": datetime(year, 1, 1) + timedelta(hours=3 * step), "hs": value}


def test_gumbel_uses_one_maximum_per_year():
    client = MetoceanClient({"apis": {}})
    levels = client.calculate_extremes(records(), "hs")
    fit = gumbel_r.fit([5, 7, 6, 9, 8])
    assert levels[50] == pytest.approx(gumbel_r.ppf(0.98, *fit))
    assert set(levels) == {10, 50, 100}


@pytest.mark.parametrize("period", [0, 0.5, 1])
def test_period_must_exceed_one_year(period):
    with pytest.raises(ValueError, match="year"):
        MetoceanClient({"apis": {}}).calculate_extremes(records(), "hs", [period])


def test_undated_observations_cannot_define_years():
    with pytest.raises(ValueError, match="timestamp"):
        MetoceanClient({"apis": {}}).calculate_extremes(iter([{"hs": 1}, {"hs": 3}]), "hs")
