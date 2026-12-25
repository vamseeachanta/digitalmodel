"""Seasonal (calendar-month) Hs-Tp joint-model fits of the held buoy rows (#7287).

Comparators are each season's own empirical Hs quantiles, read from the same
held hourly series. No published seasonal coefficient set for these buoys and
years is held. Misfits are reported as they are: the 1 % quantile and the
99.9 % quantile of the 44008 summer fits, where the 5 % criterion is not met.
"""
import numpy as np
import pytest

from digitalmodel.data_systems import wave_scatter
from digitalmodel.parametrics.case_spec import CaseSpecError
from digitalmodel.parametrics.hs_tp_fit import HELD_SERIES, fit_wave_scatter_row

HS, TP = "environment.wave.hs_m", "environment.wave.tp_s"
WINTER, SUMMER = (12, 1, 2), (6, 7, 8)


def _fit(row, months):
    return fit_wave_scatter_row(row, hs_path=HS, tp_path=TP, months=months)


def _q(fit):
    return {q["probability"]: q for q in fit["diagnostics"]["hs_quantiles"]}


def _season_hs(row, months):
    rows = wave_scatter.read_hourly(getattr(wave_scatter, HELD_SERIES[row]))
    return np.array([r["hs_m"] for r in rows if r["hs_m"] is not None and r["tp_s"] is not None
                     and r["time_utc"].month in months])


@pytest.fixture(scope="module")
def winter_44008():
    return _fit("ndbc-44008-2019-2023", WINTER)


def test_season_uses_only_its_months_and_names_them(winter_44008):
    diag = winter_44008["diagnostics"]
    assert diag["months"] == [1, 2, 12]
    assert diag["n_pairs"] == 9383 == _season_hs("ndbc-44008-2019-2023", WINTER).size
    # The row check still holds on the whole record.
    row = wave_scatter.scatter_row("ndbc-44008-2019-2023")
    assert diag["n_pairs_all_months"] == row["record"]["valid_hours"]
    assert any(s.startswith("season: months 1, 2, 12 only") for s in diag["not_established"])
    assert not any(s.startswith("wave direction and season") for s in diag["not_established"])


def test_winter_record_median_is_twice_the_summer_median(winter_44008):
    summer = _fit("ndbc-44008-2019-2023", SUMMER)
    assert _q(winter_44008)[0.5]["record_m"] == pytest.approx(2.00)
    assert _q(summer)[0.5]["record_m"] == pytest.approx(1.02)


@pytest.mark.parametrize("row,months", [
    ("ndbc-44008-2019-2023", WINTER), ("ndbc-44008-2019-2023", SUMMER),
    ("ndbc-42002-2019-2023", WINTER), ("ndbc-42002-2019-2023", SUMMER),
    ("ndbc-44008-2015-2018", WINTER), ("ndbc-44008-2015-2018", SUMMER),
])
def test_seasonal_hs_quantiles_match_their_season_from_median_to_99(row, months):
    q = _q(_fit(row, months))
    hs = _season_hs(row, months)
    for u in (0.5, 0.9, 0.99):
        assert q[u]["record_m"] == pytest.approx(float(np.quantile(hs, u)))
        assert q[u]["model_m"] == pytest.approx(q[u]["record_m"], rel=0.05), (row, months, u)


def test_pooled_fit_misses_the_winter_median_the_seasonal_fit_holds(winter_44008):
    pooled = fit_wave_scatter_row("ndbc-44008-2019-2023", hs_path=HS, tp_path=TP)
    winter_record = _q(winter_44008)[0.5]["record_m"]
    assert _q(winter_44008)[0.5]["model_m"] / winter_record - 1 == pytest.approx(-0.005, abs=0.001)
    assert _q(pooled)[0.5]["model_m"] / winter_record - 1 < -0.25


def test_summer_99_9_percent_misfit_is_reported():
    q = _q(_fit("ndbc-44008-2015-2018", SUMMER))[0.999]
    assert q["model_m"] / q["record_m"] - 1 == pytest.approx(-0.138, abs=0.002)


@pytest.mark.parametrize("months", [(), (0,), (13,), (1, 1), (1.0,), (True,), "12"])
def test_bad_months_are_refused(months):
    with pytest.raises(CaseSpecError, match="months"):
        _fit("ndbc-44008-2019-2023", months)
