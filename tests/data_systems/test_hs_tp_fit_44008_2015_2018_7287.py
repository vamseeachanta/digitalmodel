"""Hs-Tp joint-model fit to the held NDBC 44008 2015-2018 row (#7287, after #7757).

Comparators are the record's own empirical Hs quantiles and binned mean ln Tp,
as for the 2019-2023 rows in ``test_hs_tp_fit_catalogue_rows_7287.py``. No
published coefficient set for this buoy and these years is held. Misfits are
reported as they are: the 1 % quantile, the lowest (swell) bin and the 3.0 m
bin, where the 3 % criterion met by the 2019-2023 fits is not met.
"""
import math

import pytest

from digitalmodel.data_systems import wave_scatter
from digitalmodel.parametrics import hs_tp_fit
from digitalmodel.parametrics.hs_tp_fit import HELD_SERIES, fit_wave_scatter_row

HS, TP = "environment.wave.hs_m", "environment.wave.tp_s"
ROW = "ndbc-44008-2015-2018"


@pytest.fixture(scope="module")
def fit():
    return fit_wave_scatter_row(ROW, hs_path=HS, tp_path=TP)


def _quantiles(fit):
    return {q["probability"]: q for q in fit["diagnostics"]["hs_quantiles"]}


def test_row_is_held_and_every_valid_hour_is_used(fit):
    assert HELD_SERIES[ROW] == "NDBC_44008_2015_2018"
    diag, row = fit["diagnostics"], wave_scatter.scatter_row(ROW)
    assert diag["n_pairs"] == row["record"]["valid_hours"] == 27250
    assert diag["hours_in_file"] == row["record"]["record_hours"] == 35064
    assert diag["citation_id"] == row["citation_id"]
    assert diag["period_basis"] == "dominant_wave_period_dpd"


def test_hs_quantiles_match_the_record_from_the_median_up(fit):
    q = _quantiles(fit)
    for u in (0.5, 0.9, 0.99, 0.999):
        assert q[u]["model_m"] == pytest.approx(q[u]["record_m"], rel=0.05), u


def test_lower_tail_misfit_is_reported(fit):
    q = _quantiles(fit)[0.01]
    assert q["record_m"] == pytest.approx(0.46)
    assert q["model_m"] / q["record_m"] - 1 == pytest.approx(0.248, abs=0.005)


def test_conditional_tp_in_bins_of_1000_hours(fit):
    mu = fit["model"]["tp_given_hs"]["mu"]
    big = [b for b in fit["diagnostics"]["bins"] if b["count"] >= 1000]
    assert [b["hs_low_m"] for b in big] == [0.5, 1.0, 1.5, 2.0, 2.5, 3.0]
    err = {b["hs_low_m"]: math.exp(mu[0] + mu[1] * b["hs_mean_m"] ** mu[2])
           / math.exp(b["ln_tp_mean"]) - 1 for b in big}
    assert all(abs(e) <= 0.03 for k, e in err.items() if k != 3.0)
    # In the 3.0-3.5 m bin the fitted median is 3.05 % below the geometric mean.
    periods = sorted(r["tp_s"] for r in wave_scatter.read_hourly(wave_scatter.NDBC_44008_2015_2018)
                     if r["tp_s"] is not None and r["hs_m"] is not None and 3 <= r["hs_m"] < 3.5)
    assert len(periods) == 1119 and periods[559] == 9.09
    assert math.exp(big[-1]["ln_tp_mean"]) == pytest.approx(9.357, abs=0.0001)
    assert err[3.0] == pytest.approx(-0.030545, abs=0.00001)
    assert "3.05 % below the geometric mean" in hs_tp_fit.__doc__


def test_lowest_bin_swell_residual_is_reported(fit):
    low = fit["diagnostics"]["bins"][0]
    assert (low["hs_low_m"], low["count"]) == (0.0, 435)
    assert low["ln_tp_mean_residual"] == pytest.approx(-0.178, abs=0.002)
