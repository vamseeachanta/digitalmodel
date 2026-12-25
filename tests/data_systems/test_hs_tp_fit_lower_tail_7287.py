"""Lognormal lower tail of the Hs marginal in the Hs-Tp joint-model fit (#7287).

The 3-parameter Weibull fit of Hs misfits the 1 % quantile of every held
record by 20 % or more. ``lower_tail="lognormal"`` replaces the Weibull below
the Hs where the two distribution functions cross with a lognormal fitted to
the lower half of the record on probability paper.

Comparators: each record's own empirical Hs quantiles, read from the same
held hourly series, and the lognormal and Weibull quantile functions written
out here with ``math`` and ``statistics`` only. No published coefficient set
for these buoys and years is held.
"""
import math
from statistics import NormalDist

import numpy as np
import pytest

from digitalmodel.data_systems import wave_scatter
from digitalmodel.parametrics.case_spec import (
    CaseSpecError,
    hs_tp_conditional_quantile,
    parametric_joint_sample,
)
from digitalmodel.parametrics.hs_tp_fit import (
    HELD_SERIES,
    fit_hs_tp_joint_model,
    fit_wave_scatter_row,
)

HS, TP = "environment.wave.hs_m", "environment.wave.tp_s"
BASE = {
    "case_id": "lower-tail-base",
    "basis": {"status": "synthetic", "statement": "generic example, not a project"},
    "structure": {"type": "steel_catenary_riser", "water_depth_m": 1000.0},
    "line_types": [{"name": "riser-pipe", "outer_diameter_m": 0.3239}],
    "environment": {"wave": {"hs_m": 2.0, "tp_s": 8.0, "heading_deg": 0.0}},
    "soil": {"type": "clay", "status": "synthetic"},
    "load_case": {"name": "fatigue", "type": "dynamic"},
    "analysis": {"solver": "neutral", "duration_s": 10800.0},
}
NDBC = ("ndbc-44008-2019-2023", "ndbc-42002-2019-2023", "ndbc-44008-2015-2018")


def _fit(row, **kwargs):
    return fit_wave_scatter_row(row, hs_path=HS, tp_path=TP, **kwargs)


def _q(fit):
    return {q["probability"]: q for q in fit["diagnostics"]["hs_quantiles"]}


def _error(item):
    return item["model_m"] / item["record_m"] - 1.0


@pytest.fixture(scope="module")
def fits():
    return {row: (_fit(row), _fit(row, lower_tail="lognormal")) for row in NDBC}


@pytest.mark.parametrize("row", NDBC)
def test_lognormal_lower_tail_holds_the_1_percent_quantile_within_7_percent(fits, row):
    weibull, hybrid = fits[row]
    # The Weibull lower tail is 25 % to 47 % over the record at 1 %.
    assert _error(_q(weibull)[0.01]) > 0.2
    assert abs(_error(_q(hybrid)[0.01])) < 0.07
    assert abs(_error(_q(hybrid)[0.1])) < 0.05


@pytest.mark.parametrize("row", NDBC)
def test_upper_quantiles_are_the_weibull_fit_unchanged(fits, row):
    weibull, hybrid = fits[row]
    for u in (0.5, 0.9, 0.99, 0.999):
        assert _q(hybrid)[u]["model_m"] == pytest.approx(_q(weibull)[u]["model_m"], rel=1e-12)
        assert abs(_error(_q(hybrid)[u])) < 0.05
    hs = hybrid["model"]["hs"]
    assert hs["distribution"] == "lognormal_weibull_3p"
    for key in ("scale", "shape", "location"):
        assert hs[key] == weibull["model"]["hs"][key]
    # The join lies above the Weibull location and below the median.
    assert hs["location"] < hs["join_m"] < _q(hybrid)[0.5]["record_m"]
    assert hybrid["model"]["tp_given_hs"] == weibull["model"]["tp_given_hs"]


def test_body_coefficients_are_the_probability_paper_line_of_the_lower_half(fits):
    row = "ndbc-44008-2019-2023"
    rows = wave_scatter.read_hourly(getattr(wave_scatter, HELD_SERIES[row]))
    h = np.sort([r["hs_m"] for r in rows if r["hs_m"] is not None and r["tp_s"] is not None])
    p = (np.arange(1, h.size + 1) - 0.5) / h.size
    lower = p <= 0.5
    z = np.array([NormalDist().inv_cdf(v) for v in p[lower]])
    sigma, mu = np.polyfit(z, np.log(h[lower]), 1)
    hs = fits[row][1]["model"]["hs"]
    assert hs["ln_mu"] == pytest.approx(mu, rel=1e-9)
    assert hs["ln_sigma"] == pytest.approx(sigma, rel=1e-9)
    diag = fits[row][1]["diagnostics"]
    assert diag["lower_tail"] == "lognormal"
    assert 0.0 < diag["join_probability"] < 0.5
    assert any(s.startswith("lower tail: lognormal") for s in diag["not_established"])


def test_quantile_function_is_lognormal_below_the_join_and_weibull_above(fits):
    model = fits["ndbc-42002-2019-2023"][1]["model"]
    hs = model["hs"]
    f0 = NormalDist().cdf((math.log(hs["join_m"]) - hs["ln_mu"]) / hs["ln_sigma"])
    for u in (0.001, 0.01, 0.5 * f0):
        expected = math.exp(hs["ln_mu"] + hs["ln_sigma"] * NormalDist().inv_cdf(u))
        assert hs_tp_conditional_quantile(model, u, 0.5)[0] == pytest.approx(expected, rel=1e-12)
    for u in (0.5, 0.99):
        expected = hs["location"] + hs["scale"] * (-math.log1p(-u)) ** (1.0 / hs["shape"])
        assert hs_tp_conditional_quantile(model, u, 0.5)[0] == pytest.approx(expected, rel=1e-12)
    # The distribution function is continuous at the join (the density is not).
    below = hs_tp_conditional_quantile(model, f0 * (1 - 1e-9), 0.5)[0]
    above = hs_tp_conditional_quantile(model, f0 * (1 + 1e-9), 0.5)[0]
    assert below == pytest.approx(hs["join_m"], rel=1e-6)
    assert above == pytest.approx(hs["join_m"], rel=1e-6)


def test_sampler_accepts_the_hybrid_model_and_records_it(fits):
    model = fits["ndbc-44008-2015-2018"][1]["model"]
    cases = parametric_joint_sample(BASE, model, n_samples=20, seed=7)
    assert len(cases) == 20
    assert cases[0]["parameters"]["joint_model"]["hs"]["distribution"] == "lognormal_weibull_3p"
    hs_values = sorted(c["environment"]["wave"]["hs_m"] for c in cases)
    assert hs_values[0] > 0


def test_inconsistent_join_and_unknown_lower_tail_are_refused(fits):
    model = fits["ndbc-44008-2019-2023"][1]["model"]
    broken = {**model, "hs": {**model["hs"], "join_m": model["hs"]["join_m"] * 1.2}}
    with pytest.raises(CaseSpecError, match="join"):
        hs_tp_conditional_quantile(broken, 0.5, 0.5)
    for key in ("ln_mu", "ln_sigma", "join_m"):
        missing = {**model, "hs": {k: v for k, v in model["hs"].items() if k != key}}
        with pytest.raises(CaseSpecError, match=key):
            hs_tp_conditional_quantile(missing, 0.5, 0.5)
    with pytest.raises(CaseSpecError, match="lower_tail"):
        fit_hs_tp_joint_model([1.0, 2.0], [8.0, 9.0], hs_path=HS, tp_path=TP,
                              lower_tail="gamma")
