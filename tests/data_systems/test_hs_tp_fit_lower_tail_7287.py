"""Lower-tail treatment of the Hs fit: a log-normal tail joined to the Weibull (#7287).

Below the join probability p the model Hs is
``Hs(u) = eta exp(s (Phi^-1(u) - Phi^-1(p)))``, with eta the fitted Weibull
quantile at p, so the distribution function is continuous at eta. Density
continuity is not guaranteed. Comparators are the empirical Hs quantiles and a
``math``-only recomputation of the tail; no published lower-tail coefficient
set for these buoys and years is held. Without the tail the 1 % model quantile
misfits by 25.5 % (44008) and 47.0 % (42002).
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
from digitalmodel.parametrics.hs_tp_fit import HELD_SERIES, fit_wave_scatter_row

HS, TP = "environment.wave.hs_m", "environment.wave.tp_s"
ROWS = ("ndbc-44008-2019-2023", "ndbc-42002-2019-2023", "ndbc-44008-2015-2018")


def _fit(row, join=0.5, **kw):
    return fit_wave_scatter_row(row, hs_path=HS, tp_path=TP,
                                lower_tail_join_probability=join, **kw)


def _record_hs(row):
    rows = wave_scatter.read_hourly(getattr(wave_scatter, HELD_SERIES[row]))
    return np.array([r["hs_m"] for r in rows if r["hs_m"] is not None and r["tp_s"] is not None])


def _q(fit):
    return {q["probability"]: q for q in fit["diagnostics"]["hs_quantiles"]}


@pytest.fixture(scope="module")
def fits():
    return {row: _fit(row) for row in ROWS}


@pytest.mark.parametrize("row", ROWS)
def test_lower_tail_brings_the_one_percent_quantile_within_ten_percent(fits, row):
    q = _q(fits[row])
    assert abs(q[0.01]["model_m"] / q[0.01]["record_m"] - 1) < 0.10


def test_lower_tail_misfit_values_are_reported(fits):
    q44, q42 = _q(fits["ndbc-44008-2019-2023"]), _q(fits["ndbc-42002-2019-2023"])
    assert q44[0.01]["model_m"] / q44[0.01]["record_m"] - 1 == pytest.approx(-0.075, abs=0.005)
    assert q42[0.01]["model_m"] / q42[0.01]["record_m"] - 1 == pytest.approx(-0.054, abs=0.005)


@pytest.mark.parametrize("row", ROWS)
def test_upper_body_is_the_unchanged_weibull(fits, row):
    plain = _q(fit_wave_scatter_row(row, hs_path=HS, tp_path=TP))
    tail = _q(fits[row])
    for u in (0.5, 0.9, 0.99, 0.999):
        assert tail[u]["model_m"] == pytest.approx(plain[u]["model_m"], rel=1e-12)


def test_tail_recomputed_with_math_only(fits):
    row = "ndbc-44008-2019-2023"
    model = fits[row]["model"]
    w, tail = model["hs"], model["hs"]["lower_tail"]
    p = tail["join_probability"]
    eta = w["location"] + w["scale"] * (-math.log1p(-p)) ** (1.0 / w["shape"])
    assert tail["join_hs_m"] == pytest.approx(eta, rel=1e-12)
    h = _record_hs(row)
    nd = NormalDist()
    us = [0.005 * k for k in range(1, 100)]  # 0.005 .. 0.495
    z = [nd.inv_cdf(u) - nd.inv_cdf(p) for u in us]
    y = [math.log(float(np.quantile(h, u)) / eta) for u in us]
    s = sum(a * b for a, b in zip(z, y)) / sum(a * a for a in z)
    assert tail["sigma_ln"] == pytest.approx(s, rel=1e-10)
    expected = eta * math.exp(s * (nd.inv_cdf(0.01) - nd.inv_cdf(p)))
    assert hs_tp_conditional_quantile(model, 0.01, 0.5)[0] == pytest.approx(expected, rel=1e-12)


def test_distribution_function_is_continuous_at_the_join(fits):
    model = fits["ndbc-44008-2019-2023"]["model"]
    eta = model["hs"]["lower_tail"]["join_hs_m"]
    below = hs_tp_conditional_quantile(model, 0.5 - 1e-9, 0.5)[0]
    above = hs_tp_conditional_quantile(model, 0.5 + 1e-9, 0.5)[0]
    assert below == pytest.approx(eta, rel=1e-6)
    assert above == pytest.approx(eta, rel=1e-6)


def test_diagnostics_name_the_tail_and_the_density_at_the_join(fits):
    diag = fits["ndbc-44008-2019-2023"]["diagnostics"]
    assert diag["lower_tail_join_probability"] == 0.5
    assert any("density" in item and "join" in item for item in diag["not_established"])


def test_sampler_uses_the_tail():
    fit = _fit("ndbc-44008-2019-2023")
    base = {
        "case_id": "tail-base",
        "basis": {"status": "synthetic", "statement": "generic example, not a project"},
        "structure": {"type": "steel_catenary_riser", "water_depth_m": 1000.0},
        "line_types": [{"name": "riser-pipe", "outer_diameter_m": 0.3239}],
        "environment": {"wave": {"hs_m": 2.0, "tp_s": 8.0, "heading_deg": 0.0}},
        "soil": {"type": "clay", "status": "synthetic"},
        "load_case": {"name": "fatigue", "type": "dynamic"},
        "analysis": {"solver": "neutral", "duration_s": 10800.0},
    }
    cases = parametric_joint_sample(base, fit["model"], n_samples=20, seed=3)
    tail = fit["model"]["hs"]["lower_tail"]
    # Strata below u = 0.5 come from the tail, so the smallest is below the join.
    assert min(c["parameters"][HS] for c in cases) < tail["join_hs_m"]
    assert all(c["parameters"]["joint_model"]["hs"]["lower_tail"] == tail for c in cases)


@pytest.mark.parametrize("join", [0.0, 1.0, -0.1, 1.5, float("nan"), True, "0.5"])
def test_bad_join_probability_is_refused(join):
    with pytest.raises(CaseSpecError):
        _fit("ndbc-44008-2019-2023", join=join)


def test_model_with_inconsistent_join_is_refused(fits):
    model = {**fits["ndbc-44008-2019-2023"]["model"]}
    model["hs"] = {**model["hs"], "lower_tail": {**model["hs"]["lower_tail"], "join_hs_m": 9.0}}
    with pytest.raises(CaseSpecError, match="join_hs_m"):
        hs_tp_conditional_quantile(model, 0.01, 0.5)
