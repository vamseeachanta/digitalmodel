"""Hs-Tp joint-model fits to the held free buoy records, by catalogue row (#7287).

``fit_wave_scatter_row`` fits the model of ``parametric_joint_sample`` to the
hourly series behind a ``data/wave_scatter`` row. Comparators are each
record's own empirical Hs quantiles and binned mean ln Tp, not a published
fit: no published coefficient set for these buoys and years is held. The
lower tail (1 % quantile) is reported as it is, not asserted to fit.
"""
import math

import pytest

from digitalmodel.data_systems import wave_scatter
from digitalmodel.parametrics.case_spec import CaseSpecError, parametric_joint_sample
from digitalmodel.parametrics.hs_tp_fit import HELD_SERIES, fit_wave_scatter_row

HS, TP = "environment.wave.hs_m", "environment.wave.tp_s"
NDBC = ("ndbc-44008-2019-2023", "ndbc-42002-2019-2023")
BASE = {
    "case_id": "fit-row-base",
    "basis": {"status": "synthetic", "statement": "generic example, not a project"},
    "structure": {"type": "steel_catenary_riser", "water_depth_m": 1000.0},
    "line_types": [{"name": "riser-pipe", "outer_diameter_m": 0.3239}],
    "environment": {"wave": {"hs_m": 2.0, "tp_s": 8.0, "heading_deg": 0.0}},
    "soil": {"type": "clay", "status": "synthetic"},
    "load_case": {"name": "fatigue", "type": "dynamic"},
    "analysis": {"solver": "neutral", "duration_s": 10800.0},
}


def _quantiles(fit):
    return {q["probability"]: q for q in fit["diagnostics"]["hs_quantiles"]}


@pytest.mark.parametrize("row_id, pairs", [("ndbc-44008-2019-2023", 40104),
                                           ("ndbc-42002-2019-2023", 42789)])
def test_ndbc_fit_uses_every_valid_hour_of_its_row(row_id, pairs):
    fit = fit_wave_scatter_row(row_id, hs_path=HS, tp_path=TP)
    diag = fit["diagnostics"]
    row = wave_scatter.scatter_row(row_id)
    assert diag["n_pairs"] == row["record"]["valid_hours"] == pairs
    assert diag["hours_in_file"] == row["record"]["record_hours"] == 43824
    assert diag["row_id"] == row_id
    assert diag["citation_id"] == row["citation_id"]
    assert diag["period_basis"] == "dominant_wave_period_dpd"


@pytest.mark.parametrize("row_id", NDBC)
def test_ndbc_fit_matches_its_record_from_the_median_up(row_id):
    q = _quantiles(fit_wave_scatter_row(row_id, hs_path=HS, tp_path=TP))
    for u in (0.5, 0.9, 0.99, 0.999):
        assert q[u]["model_m"] == pytest.approx(q[u]["record_m"], rel=0.05), u


def test_ndbc_lower_tail_misfit_is_reported_not_hidden():
    # The 3-parameter method-of-moments Weibull puts its location above the
    # smallest hours: the 1 % model quantile exceeds the record's by 25 % (44008)
    # and 47 % (42002), and those hours lie below the fitted location.
    q44 = _quantiles(fit_wave_scatter_row("ndbc-44008-2019-2023", hs_path=HS, tp_path=TP))
    q42 = _quantiles(fit_wave_scatter_row("ndbc-42002-2019-2023", hs_path=HS, tp_path=TP))
    assert q44[0.01]["record_m"] == pytest.approx(0.51)
    assert q44[0.01]["model_m"] / q44[0.01]["record_m"] - 1 == pytest.approx(0.255, abs=0.005)
    assert q42[0.01]["record_m"] == pytest.approx(0.30)
    assert q42[0.01]["model_m"] / q42[0.01]["record_m"] - 1 == pytest.approx(0.470, abs=0.005)


@pytest.mark.parametrize("row_id", NDBC)
def test_ndbc_conditional_tp_matches_binned_record(row_id):
    fit = fit_wave_scatter_row(row_id, hs_path=HS, tp_path=TP)
    mu = fit["model"]["tp_given_hs"]["mu"]
    bins = fit["diagnostics"]["bins"]
    # Every bin with at least 1,000 hours: fitted median Tp within 3 % of the
    # record's geometric-mean Tp in that bin.
    big = [b for b in bins if b["count"] >= 1000]
    assert len(big) >= 5
    for b in big:
        model = math.exp(mu[0] + mu[1] * b["hs_mean_m"] ** mu[2])
        assert model == pytest.approx(math.exp(b["ln_tp_mean"]), rel=0.03), b["hs_mean_m"]


def test_ndbc_dpd_at_spectral_peak():
    # NDBC Measurement Descriptions and Units (DPD). A peak at 0.14 Hz
    # gives the period held for 44008 on 2019-05-11 at 05:00 UTC.
    rows = wave_scatter.read_hourly(wave_scatter.NDBC_44008_2019_2023)
    dpd = next(r["tp_s"] for r in rows if r["time_utc"].isoformat() == "2019-05-11T05:00:00+00:00")
    assert dpd == round(1 / 0.14, 2) == 7.14


def test_ndbc_44008_lowest_bin_residual_is_reported():
    rows = wave_scatter.read_hourly(wave_scatter.NDBC_44008_2019_2023)
    periods = [r["tp_s"] for r in rows if r["hs_m"] is not None and r["hs_m"] < 0.5
               and r["tp_s"] is not None]
    arithmetic_mean = math.fsum(periods) / len(periods)
    assert arithmetic_mean == pytest.approx(8.9205, abs=0.00005)
    bins = fit_wave_scatter_row("ndbc-44008-2019-2023", hs_path=HS, tp_path=TP)["diagnostics"]["bins"]
    low = bins[0]
    assert (low["hs_low_m"], low["count"]) == (0.0, 310)
    geometric_mean = math.exp(low["ln_tp_mean"])
    fitted_median = math.exp(low["ln_tp_mean"] + low["ln_tp_mean_residual"])
    assert geometric_mean == pytest.approx(8.58, abs=0.005)
    assert fitted_median == pytest.approx(7.11, abs=0.005)
    assert low["ln_tp_mean_residual"] == pytest.approx(-0.188, abs=0.002)


def test_exmouth_fit_is_refused_with_its_reason():
    # Preserved invalid outcome: the conditional sigma(h) fit of the 2.9-year
    # Exmouth record is not positive at its smallest Hs, so no model is returned.
    with pytest.raises(CaseSpecError, match="sigma is not positive at Hs 0.45 m"):
        fit_wave_scatter_row("dotwa-exmouth-2006-2009", hs_path=HS, tp_path=TP)


def test_fitted_ndbc_model_drives_the_parametric_sampler():
    model = fit_wave_scatter_row("ndbc-42002-2019-2023", hs_path=HS, tp_path=TP)["model"]
    cases = parametric_joint_sample(BASE, model, n_samples=20, seed=7)
    assert len(cases) == 20
    assert all(c["parameters"][HS] > model["hs"]["location"] for c in cases)
    assert all(c["parameters"][TP] > 0 for c in cases)


def test_held_series_names_catalogue_rows_only():
    ids = {r["id"] for r in wave_scatter.load_wave_scatter()}
    assert set(HELD_SERIES) <= ids
    assert set(NDBC) <= set(HELD_SERIES)


def test_unknown_row_is_refused():
    with pytest.raises(CaseSpecError, match="no held hourly series"):
        fit_wave_scatter_row("ndbc-00000-1900", hs_path=HS, tp_path=TP)
