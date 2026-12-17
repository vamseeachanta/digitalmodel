# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Cross-check of in-house annual-maxima EVA against metocean-stats 1.2.0.

Synthetic, seeded 3-hourly record; test data, not design criteria.
Gumbel method of moments and quantile: NIST/SEMATECH e-Handbook, section
1.3.6.6.16 (https://www.itl.nist.gov/div898/handbook/eda/section3/eda366g.htm).
"""

import builtins
import math
import statistics

import numpy as np
import pandas as pd
import pytest
from scipy import stats

from digitalmodel.data_systems.metocean_eva_crosscheck import crosscheck_annual_maxima_eva


@pytest.fixture(scope="module")
def record():
    rng = np.random.default_rng(20261216)
    index = pd.date_range("1990-01-01", "2019-12-31 21:00", freq="3h")
    values = rng.gumbel(2.0, 0.6, size=index.size).clip(min=0.1)
    return pd.Series(values, index=index, name="hs")


def _rows(rows, method):
    return {r["return_period"]: r for r in rows if r["method"] == method}


def test_gev_mle_matches_backend(record):
    """Both sides fit scipy genextreme by MLE to the same calendar-year maxima."""
    rows = _rows(crosscheck_annual_maxima_eva(record), "AM GEV MLE vs AM GEV MLE")
    assert set(rows) == {50.0, 100.0}
    for row in rows.values():
        assert row["relative_difference"] == pytest.approx(0.0, abs=1e-6)


def test_gumbel_rows_match_independent_formulas(record):
    """Ours: NIST method of moments. Reference: scipy gumbel_r MLE, isf(1/T)."""
    maxima = record.groupby(record.index.year).max().tolist()
    scale = statistics.stdev(maxima) * math.sqrt(6) / math.pi
    loc = statistics.mean(maxima) - 0.5772156649015329 * scale
    mle = stats.gumbel_r.fit(maxima)
    rows = _rows(crosscheck_annual_maxima_eva(record, [50]), "AM Gumbel MoM vs AM Gumbel MLE")
    row = rows[50.0]
    assert row["digitalmodel"] == pytest.approx(loc - scale * math.log(-math.log1p(-1 / 50)))
    assert row["metocean_stats"] == pytest.approx(stats.gumbel_r.isf(1 / 50, *mle))
    assert row["relative_difference"] == pytest.approx(
        (row["digitalmodel"] - row["metocean_stats"]) / row["metocean_stats"])


def test_pot_row_is_reference_only(record):
    rows = _rows(crosscheck_annual_maxima_eva(record, [100], pot_threshold=float(record.quantile(0.98))),
                 "POT GPD (reference only)")
    assert rows[100.0]["digitalmodel"] is None
    assert rows[100.0]["relative_difference"] is None
    assert rows[100.0]["metocean_stats"] > record.quantile(0.98)


@pytest.mark.parametrize("periods", [[1], [0.5], [float("nan")], []])
def test_rejects_invalid_return_periods(record, periods):
    with pytest.raises(ValueError, match="return period"):
        crosscheck_annual_maxima_eva(record, periods)


def test_rejects_short_or_unindexed_input(record):
    with pytest.raises(ValueError, match="three calendar years"):
        crosscheck_annual_maxima_eva(record.loc["2019"])
    with pytest.raises(ValueError, match="DatetimeIndex"):
        crosscheck_annual_maxima_eva(pd.Series([1.0, 2.0, 3.0]))
    with pytest.raises(ValueError, match="finite"):
        crosscheck_annual_maxima_eva(record.where(record.index.year != 1995))


def test_missing_backend_explains_optional_extra(record, monkeypatch):
    original_import = builtins.__import__

    def without_backend(name, *args, **kwargs):
        if name.startswith("metocean_stats"):
            raise ModuleNotFoundError("unavailable", name="metocean_stats")
        return original_import(name, *args, **kwargs)

    monkeypatch.setattr(builtins, "__import__", without_backend)
    with pytest.raises(ImportError, match=r"digitalmodel\[metocean\]"):
        crosscheck_annual_maxima_eva(record)


@pytest.mark.parametrize('zone', ['UTC', 'America/Chicago'])
def test_timezone_crosscheck(record, zone):
    aware = record.tz_localize('UTC').tz_convert(zone)
    assert crosscheck_annual_maxima_eva(aware) == crosscheck_annual_maxima_eva(record)


@pytest.mark.parametrize('kind', ['duplicate', 'missing', 'reverse', 'shuffle'])
def test_timestamp_validation(record, kind):
    if kind == 'duplicate':
        series = pd.concat([record.iloc[:1], record])
    elif kind == 'missing':
        series = record.copy()
        index = list(series.index)
        index[0] = pd.NaT
        series.index = pd.DatetimeIndex(index)
    elif kind == 'reverse':
        series = record.iloc[::-1]
    else:
        series = record.sample(frac=1, random_state=1)
    with pytest.raises(ValueError, match='timestamp'):
        crosscheck_annual_maxima_eva(series, pot_threshold=4)


@pytest.mark.parametrize('threshold', [10.0, 11.0])
def test_sparse_or_empty_pot_crosscheck(threshold):
    series = pd.Series(1.0, index=pd.date_range('2001', '2013', freq='6h'))
    series.iloc[100] = 10.2
    with pytest.raises(ValueError, match='declustered peaks|below the series maximum'):
        crosscheck_annual_maxima_eva(series, [10], pot_threshold=threshold)


def test_literal_gumbel_crosscheck():
    maxima = [7.1, 8.4, 6.9, 9.3, 7.7, 8.0, 10.2, 7.4, 8.8, 7.9, 9.0, 8.2]
    series = pd.Series(maxima, index=pd.date_range('2001-06-01', periods=12, freq='365D'))
    rows = _rows(crosscheck_annual_maxima_eva(series), 'AM Gumbel MoM vs AM Gumbel MLE')
    assert [rows[t]['metocean_stats'] for t in [50, 100]] == pytest.approx([10.79207, 11.32658], abs=0.000005)
