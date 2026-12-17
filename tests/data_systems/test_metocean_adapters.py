# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Adapters that delegate extreme-value statistics to metocean-stats 1.2.0.

Synthetic, seeded 3-hourly record; test data, not design criteria.
Independent comparator for the annual-maxima rows: scipy ``gumbel_r`` and
``genextreme`` maximum likelihood on calendar-year maxima, level at annual
exceedance probability 1/T (NIST/SEMATECH e-Handbook, section 1.3.6.6.16,
https://www.itl.nist.gov/div898/handbook/eda/section3/eda366g.htm).
"""

import builtins
import warnings
from datetime import datetime

import numpy as np
import pandas as pd
import pytest
from scipy import stats

from digitalmodel.data_systems.data_procurement.metocean.client import MetoceanClient
from digitalmodel.data_systems.metocean_statistics import (
    annual_maxima_return_levels,
    pot_return_levels,
)


@pytest.fixture(scope="module")
def record():
    rng = np.random.default_rng(20261216)
    index = pd.date_range("1990-01-01", "2019-12-31 21:00", freq="3h")
    values = rng.gumbel(2.0, 0.6, size=index.size).clip(min=0.1)
    return pd.Series(values, index=index, name="hs")


@pytest.fixture
def client():
    # calculate_extremes uses no provider state; skip API client set-up.
    return MetoceanClient.__new__(MetoceanClient)


def _stream(series, parameter="wave_height"):
    for t, v in series.items():
        yield {"timestamp": t.to_pydatetime(), parameter: float(v)}


def _maxima(series):
    return series.groupby(series.index.year).max().to_numpy()


@pytest.mark.parametrize("dist,family", [("GUM", stats.gumbel_r), ("GEV", stats.genextreme)])
def test_annual_maxima_matches_independent_mle(record, dist, family):
    params = family.fit(_maxima(record))
    levels = annual_maxima_return_levels(record, [50, 100], distribution=dist)
    assert set(levels) == {50.0, 100.0}
    for t, level in levels.items():
        assert level == pytest.approx(family.isf(1 / t, *params), rel=1e-9)


@pytest.mark.parametrize("periods", [[1], [0.5], [float("nan")], [], [True]])
def test_annual_maxima_rejects_period_backend_would_alter(record, periods):
    """metocean-stats 1.2.0 silently replaces T = 1 with 1.6 years."""
    with pytest.raises(ValueError, match="return period"):
        annual_maxima_return_levels(record, periods)


@pytest.mark.parametrize("dist", ["gev", "Gumbel", "GP"])
def test_annual_maxima_rejects_unknown_distribution(record, dist):
    """metocean-stats 1.2.0 prints a message and then raises UnboundLocalError."""
    with pytest.raises(ValueError, match="distribution"):
        annual_maxima_return_levels(record, distribution=dist)


def test_annual_maxima_rejects_bad_series(record):
    with pytest.raises(ValueError, match="three calendar years"):
        annual_maxima_return_levels(record.loc["2018":"2019"])
    with pytest.raises(ValueError, match="DatetimeIndex"):
        annual_maxima_return_levels(pd.Series([1.0, 2.0, 3.0]))
    with pytest.raises(ValueError, match="finite"):
        annual_maxima_return_levels(record.where(record.index.year != 1995))
    with pytest.raises(ValueError, match="increasing"):
        annual_maxima_return_levels(record.iloc[::-1])
    flat = pd.Series(1.0, index=record.index)
    with pytest.raises(ValueError, match="variation"):
        annual_maxima_return_levels(flat)


def test_pot_matches_backend_and_orders_levels(record):
    from metocean_stats.stats.extreme import return_levels_pot

    threshold = float(record.quantile(0.98))
    levels = pot_return_levels(record, threshold, [10, 50, 100], declustering="72h")
    frame = pd.DataFrame({"value": record.to_numpy()}, index=record.index)
    direct = return_levels_pot(frame, "value", dist="GP", periods=[10, 50, 100],
                               threshold=threshold, r="72h")
    assert list(levels.values()) == pytest.approx(direct["return_levels"].tolist(), rel=1e-12)
    assert threshold < levels[10.0] < levels[50.0] < levels[100.0]


def test_pot_rejects_invalid_inputs(record):
    with pytest.raises(ValueError, match="below the series maximum"):
        pot_return_levels(record, float(record.max()))
    with pytest.raises(ValueError, match="threshold"):
        pot_return_levels(record, float("nan"))
    with pytest.raises(ValueError, match="distribution"):
        pot_return_levels(record, 3.0, distribution="Weibull_3P")
    with pytest.raises(ValueError, match="declustering"):
        pot_return_levels(record, 3.0, declustering="two days")
    with pytest.raises(ValueError, match="declustering"):
        pot_return_levels(record, 3.0, declustering="0h")
    with pytest.raises(ValueError, match="return period"):
        pot_return_levels(record, 3.0, [1])


def test_calculate_extremes_is_annual_maxima_gumbel(record, client):
    params = stats.gumbel_r.fit(_maxima(record))
    levels = client.calculate_extremes(_stream(record), "wave_height", [50, 100])
    assert set(levels) == {50, 100}
    for t, level in levels.items():
        assert level == pytest.approx(stats.gumbel_r.isf(1 / t, *params), rel=1e-9)


def test_calculate_extremes_skips_missing_values_and_sorts(record, client):
    records = list(_stream(record))
    records.reverse()
    records.insert(5, {"timestamp": datetime(2000, 6, 1), "wave_height": None})
    expected = client.calculate_extremes(_stream(record), "wave_height", [50])
    assert client.calculate_extremes(iter(records), "wave_height", [50]) == pytest.approx(expected)


def test_calculate_extremes_requires_timestamps_and_years(record, client):
    with pytest.raises(ValueError, match="timestamp"):
        client.calculate_extremes(iter([{"wave_height": 1.0}]), "wave_height")
    with pytest.raises(ValueError, match="three calendar years"):
        client.calculate_extremes(_stream(record.loc["2019"]), "wave_height")
    with pytest.raises(ValueError, match="return period"):
        client.calculate_extremes(_stream(record), "wave_height", [1, 10])


def test_legacy_all_records_fit_is_deprecated_and_low(record, client):
    """The replaced fit treats T as a record count: far below annual maxima."""
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        legacy = client.calculate_extremes_all_records(_stream(record), "wave_height", [50])
    assert any(issubclass(w.category, DeprecationWarning) for w in caught)
    adopted = client.calculate_extremes(_stream(record), "wave_height", [50])
    assert legacy[50] < 0.75 * adopted[50]


def test_missing_backend_explains_optional_extra(record, client, monkeypatch):
    original_import = builtins.__import__

    def without_backend(name, *args, **kwargs):
        if name.startswith("metocean_stats"):
            raise ModuleNotFoundError("unavailable", name="metocean_stats")
        return original_import(name, *args, **kwargs)

    monkeypatch.setattr(builtins, "__import__", without_backend)
    for call in (
        lambda: annual_maxima_return_levels(record),
        lambda: pot_return_levels(record, 3.0),
        lambda: client.calculate_extremes(_stream(record), "wave_height"),
    ):
        with pytest.raises(ImportError, match=r"digitalmodel\[metocean\]"):
            call()


@pytest.fixture
def literal_record():
    """Twelve independent peaks in twelve UTC years; all other samples are 1."""
    index = pd.date_range('2001-01-01', '2012-12-31 18:00', freq='6h')
    series = pd.Series(1.0, index=index, name='hs')
    for year, maximum in enumerate([7.1, 8.4, 6.9, 9.3, 7.7, 8.0,
                                    10.2, 7.4, 8.8, 7.9, 9.0, 8.2], 2001):
        series.loc[f'{year}-06-01'] = maximum
    return series


@pytest.mark.parametrize('zone', [None, 'UTC', 'America/Chicago'])
def test_literal_gumbel_levels_and_client_generator(literal_record, client, zone):
    series = literal_record
    if zone:
        series = series.tz_localize('UTC').tz_convert(zone)
    expected = {50: 10.79207, 100: 11.32658}
    assert annual_maxima_return_levels(series, [50, 100]) == pytest.approx(expected, abs=0.000005)
    assert client.calculate_extremes(_stream(series), 'wave_height', iter([50, 100])) == pytest.approx(expected, abs=0.000005)


def test_exponential_pot_closed_form(literal_record):
    # u=6, excess min=0.9, mean=2.241666..., rate=12/12=1 per year.
    # level = 6 + 0.9 + (mean - 0.9) * ln(T).
    expected = {50: 12.148630865616697, 100: 13.078603332867958}
    assert pot_return_levels(literal_record, 6, [50, 100], distribution='EXP') == pytest.approx(expected, rel=1e-10)


@pytest.mark.parametrize('dist', ['GP', 'EXP', 'Weibull_2P'])
def test_sparse_declustered_peaks_rejected(literal_record, dist):
    with pytest.raises(ValueError, match='at least three declustered peaks'):
        pot_return_levels(literal_record, 10, [10], distribution=dist)


@pytest.mark.parametrize('mode', ['annual', 'pot'])
def test_nonfinite_backend_levels_rejected(literal_record, monkeypatch, mode):
    from metocean_stats.stats import extreme

    def invalid(*args, **kwargs):
        return pd.DataFrame({'return_levels': [float('nan')]})

    monkeypatch.setattr(extreme, 'return_levels_annual_max' if mode == 'annual' else 'return_levels_pot', invalid)
    with pytest.raises(ValueError, match='finite'):
        if mode == 'annual':
            annual_maxima_return_levels(literal_record, [50])
        else:
            pot_return_levels(literal_record, 6, [50])


def test_short_gev_record_warns(literal_record):
    with pytest.warns(UserWarning, match='ten UTC calendar years'):
        annual_maxima_return_levels(literal_record.loc['2001':'2003'], [100], distribution='GEV')


def test_utc_year_boundary_grouping():
    # Local New Year's Eve samples belong to the next UTC calendar year.
    index = pd.to_datetime(['2000-12-31 23:00', '2001-12-31 23:00',
                            '2002-12-31 23:00', '2003-12-31 23:00']).tz_localize('America/Chicago')
    from digitalmodel.data_systems.metocean_statistics import _dated_frame
    frame = _dated_frame(pd.Series([1, 2, 3, 4], index=index), 'value')
    assert frame.index.tz is None
    assert frame.index.year.tolist() == [2001, 2002, 2003, 2004]
