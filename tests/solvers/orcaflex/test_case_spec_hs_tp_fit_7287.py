"""Hs-Tp joint-model coefficients fitted to a record (#7287).

Synthetic recovery: Hs and Tp are drawn from a stated model (test fixture,
not a site fit); the fit must return it. Record fit: the WA DoT Cape
Naturaliste 02 hourly extract held in ``data/wave_scatter/series``; the
comparator is the record's own empirical quantiles, not a published fit.
"""
import math

import numpy as np
import pytest

from digitalmodel.data_systems import wave_scatter
from digitalmodel.parametrics.case_spec import (
    CaseSpecError,
    hs_tp_conditional_quantile,
    parametric_joint_sample,
)
from digitalmodel.parametrics.hs_tp_fit import fit_hs_tp_joint_model, fit_hs_tp_record

HS, TP = "environment.wave.hs_m", "environment.wave.tp_s"
TRUE = {"scale": 1.5, "shape": 1.4, "location": 0.2,
        "mu": [0.8, 1.0, 0.3], "sigma": [0.05, 0.15, -0.4]}
BASE = {
    "case_id": "fit-base",
    "basis": {"status": "synthetic", "statement": "generic example, not a project"},
    "structure": {"type": "steel_catenary_riser", "water_depth_m": 1000.0},
    "line_types": [{"name": "riser-pipe", "outer_diameter_m": 0.3239}],
    "environment": {"wave": {"hs_m": 2.0, "tp_s": 8.0, "heading_deg": 0.0}},
    "soil": {"type": "clay", "status": "synthetic"},
    "load_case": {"name": "fatigue", "type": "dynamic"},
    "analysis": {"solver": "neutral", "duration_s": 10800.0},
}


def _synthetic(n=60000, seed=3):
    rng = np.random.default_rng(seed)
    hs = TRUE["location"] + TRUE["scale"] * rng.weibull(TRUE["shape"], n)
    a, b = TRUE["mu"], TRUE["sigma"]
    mu = a[0] + a[1] * hs ** a[2]
    sigma = b[0] + b[1] * np.exp(b[2] * hs)
    return hs, np.exp(rng.normal(mu, sigma))


def test_fit_recovers_the_generating_model():
    hs, tp = _synthetic()
    fit = fit_hs_tp_joint_model(hs, tp, hs_path=HS, tp_path=TP)
    model = fit["model"]
    w = model["hs"]
    assert w["scale"] == pytest.approx(TRUE["scale"], rel=0.03)
    assert w["shape"] == pytest.approx(TRUE["shape"], rel=0.03)
    assert w["location"] == pytest.approx(TRUE["location"], abs=0.03)
    a, b = TRUE["mu"], TRUE["sigma"]
    for h in (0.8, 1.5, 3.0):
        mu_fit = sum([model["tp_given_hs"]["mu"][0],
                      model["tp_given_hs"]["mu"][1] * h ** model["tp_given_hs"]["mu"][2]])
        s = model["tp_given_hs"]["sigma"]
        sigma_fit = s[0] + s[1] * math.exp(s[2] * h)
        assert math.exp(mu_fit) == pytest.approx(math.exp(a[0] + a[1] * h ** a[2]), rel=0.01)
        assert sigma_fit == pytest.approx(b[0] + b[1] * math.exp(b[2] * h), rel=0.08)
    assert fit["diagnostics"]["n_pairs"] == len(hs)


def test_fitted_model_drives_the_parametric_sampler():
    hs, tp = _synthetic(n=20000)
    model = fit_hs_tp_joint_model(hs, tp, hs_path=HS, tp_path=TP)["model"]
    cases = parametric_joint_sample(BASE, model, n_samples=10, seed=1)
    assert len(cases) == 10
    assert all(c["parameters"][TP] > 0 for c in cases)


def test_cape_naturaliste_fit_matches_its_own_record():
    fit = fit_hs_tp_record(wave_scatter.DOTWA_CAPE_NATURALISTE_02, hs_path=HS, tp_path=TP)
    diag = fit["diagnostics"]
    # 81,384 good hourly pairs of 87,672 hours (catalogue row of #7602).
    assert diag["n_pairs"] == 81384
    assert diag["source"].endswith("dotwa_cape_naturaliste_02_2011_2020_hourly.csv")
    rows = wave_scatter.read_hourly(wave_scatter.DOTWA_CAPE_NATURALISTE_02)
    hs = np.array([r["hs_m"] for r in rows if r["hs_m"] is not None and r["tp_s"] is not None])
    tp = np.array([r["tp_s"] for r in rows if r["hs_m"] is not None and r["tp_s"] is not None])
    model = fit["model"]
    for u in (0.1, 0.5, 0.9, 0.99):
        h_model, _ = hs_tp_conditional_quantile(model, u, 0.5)
        assert h_model == pytest.approx(float(np.quantile(hs, u)), rel=0.05)
    # Median Tp in a populated Hs bin against the model median at the bin mean.
    band = (hs >= 2.0) & (hs < 2.5)
    h_mean = float(hs[band].mean())
    s = model["tp_given_hs"]["mu"]
    assert math.exp(s[0] + s[1] * h_mean ** s[2]) == pytest.approx(
        float(np.median(tp[band])), rel=0.05)


@pytest.mark.parametrize("hs, tp", [
    ([1.0, 2.0], [8.0]),
    ([1.0, -2.0] * 300, [8.0, 9.0] * 300),
    ([1.0, float("nan")] * 300, [8.0, 9.0] * 300),
    ([1.0, 2.0] * 10, [8.0, 9.0] * 10),
])
def test_bad_records_are_refused(hs, tp):
    with pytest.raises(CaseSpecError):
        fit_hs_tp_joint_model(hs, tp, hs_path=HS, tp_path=TP)


def test_maximum_likelihood_option_recovers_the_generating_weibull():
    hs, tp = _synthetic()
    fit = fit_hs_tp_joint_model(hs, tp, hs_path=HS, tp_path=TP, hs_method="mle")
    assert fit["diagnostics"]["hs_method"] == "mle"
    assert fit["model"]["hs"]["shape"] == pytest.approx(TRUE["shape"], rel=0.03)


def test_record_diagnostics_report_hours_below_the_fitted_location():
    fit = fit_hs_tp_record(wave_scatter.DOTWA_CAPE_NATURALISTE_02, hs_path=HS, tp_path=TP)
    diag = fit["diagnostics"]
    rows = wave_scatter.read_hourly(wave_scatter.DOTWA_CAPE_NATURALISTE_02)
    hs = np.array([r["hs_m"] for r in rows if r["hs_m"] is not None and r["tp_s"] is not None])
    location = fit["model"]["hs"]["location"]
    assert diag["fraction_below_location"] == pytest.approx(float(np.mean(hs < location)))
    assert diag["hours_in_file"] == 87672
    assert [q["probability"] for q in diag["hs_quantiles"]] == [0.01, 0.1, 0.5, 0.9, 0.99, 0.999]
    assert all(abs(b["ln_tp_mean_residual"]) < 0.05 for b in diag["bins"])


def test_unknown_hs_method_is_refused():
    hs, tp = _synthetic(n=5000)
    with pytest.raises(CaseSpecError):
        fit_hs_tp_joint_model(hs, tp, hs_path=HS, tp_path=TP, hs_method="lsq")


def test_record_fit_flags_the_mu_exponent_on_its_bound():
    fit = fit_hs_tp_record(wave_scatter.DOTWA_CAPE_NATURALISTE_02, hs_path=HS, tp_path=TP)
    assert fit["diagnostics"]["mu_exponent_at_lower_bound"] is True
    hs, tp = _synthetic(n=20000)
    synthetic = fit_hs_tp_joint_model(hs, tp, hs_path=HS, tp_path=TP)
    assert synthetic["diagnostics"]["mu_exponent_at_lower_bound"] is False


def test_decimal_boundary_belongs_to_upper_bin():
    h = np.repeat([.21, .30, .31, .41, .51, .61], 60)
    fit = fit_hs_tp_joint_model(h, [5, 7] * 180, hs_path=HS, tp_path=TP, bin_width_m=.1)
    bins = fit["diagnostics"]["bins"]
    assert [b["count"] for b in bins[:2]] == [60, 120]
    assert [b["hs_mean_m"] for b in bins[:2]] == pytest.approx([.21, .305])


@pytest.mark.parametrize("height,width", [(True, 1), (1, True)])
def test_boolean_measurement_or_bin_width(height, width):
    with pytest.raises(CaseSpecError):
        fit_hs_tp_joint_model([height, 2, 3, 4] * 60, [5, 7, 5, 7, 7, 5, 7, 5] * 30,
                              hs_path=HS, tp_path=TP, bin_width_m=width)
