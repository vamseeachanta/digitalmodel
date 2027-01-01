"""Parametric Hs-Tp joint model as a sampler input (#7287, slice 6).

The model coefficients below are synthetic (a test fixture, not a site fit).
The values asserted are closed-form inverses of the stated distributions:
3-parameter Weibull F(h) = 1 - exp(-((h - gamma) / alpha) ** beta) and a
log-normal Tp given Hs with mu(h) = a0 + a1 h ** a2 and
sigma(h) = b0 + b1 exp(b2 h) (form attributed to Bitner-Gregersen and Haver
(1991), Proceedings of the First International Offshore and Polar Engineering
Conference, Edinburgh; assumed: the publisher's text was not seen).
Stratification follows McKay, Beckman and Conover (1979).
"""
import copy
import math
from statistics import NormalDist

import numpy as np
import pytest
import yaml

from digitalmodel.parametrics.case_spec import (
    CaseSpecError,
    dump_yaml,
    hs_tp_conditional_quantile,
    parametric_joint_sample,
    validate_case_spec,
)

BASE = {
    "case_id": "scr-base",
    "basis": {"status": "synthetic", "statement": "generic example, not a project"},
    "structure": {"type": "steel_catenary_riser", "water_depth_m": 1000.0},
    "line_types": [{"name": "riser-pipe", "outer_diameter_m": 0.3239}],
    "environment": {"wave": {"hs_m": 2.0, "tp_s": 8.0, "heading_deg": 0.0}},
    "soil": {"type": "clay", "status": "synthetic"},
    "load_case": {"name": "fatigue", "type": "dynamic"},
    "analysis": {"solver": "neutral", "duration_s": 10800.0},
}
HS, TP = "environment.wave.hs_m", "environment.wave.tp_s"
# Synthetic coefficients (not fitted to any record).
MODEL = {
    "hs_path": HS,
    "tp_path": TP,
    "hs": {"distribution": "weibull_3p", "scale": 2.0, "shape": 1.5, "location": 0.5},
    "tp_given_hs": {"distribution": "lognormal", "mu": [1.0, 0.5, 0.5],
                    "sigma": [0.05, 0.2, -0.3]},
}


def _weibull_cdf(h):
    hs = MODEL["hs"]
    return 1.0 - math.exp(-(((h - hs["location"]) / hs["scale"]) ** hs["shape"]))


def _mu_sigma(h):
    a, b = MODEL["tp_given_hs"]["mu"], MODEL["tp_given_hs"]["sigma"]
    return a[0] + a[1] * h ** a[2], b[0] + b[1] * math.exp(b[2] * h)


def test_quantile_matches_closed_form_inverse():
    # u_hs = 1 - e^-1 gives (h - 0.5) / 2 = 1, so h = 2.5 m.
    hs, tp = hs_tp_conditional_quantile(MODEL, 1.0 - math.exp(-1.0), 0.5)
    assert hs == pytest.approx(2.5)
    # Median of the log-normal: exp(mu(2.5)) = exp(1 + 0.5 * sqrt(2.5)).
    assert tp == pytest.approx(math.exp(1.0 + 0.5 * math.sqrt(2.5)))
    # Upper tail: ln Tp = mu + sigma * Phi^-1(0.9).
    mu, sigma = _mu_sigma(2.5)
    _, tp90 = hs_tp_conditional_quantile(MODEL, 1.0 - math.exp(-1.0), 0.9)
    assert tp90 == pytest.approx(math.exp(mu + sigma * NormalDist().inv_cdf(0.9)))


def test_sample_is_stratified_in_probability_and_reproducible():
    n = 40
    cases = parametric_joint_sample(BASE, MODEL, n_samples=n, seed=7)
    assert len(cases) == n
    for case in cases:
        validate_case_spec(case)
    strata_hs = sorted(int(_weibull_cdf(c["parameters"][HS]) * n) for c in cases)
    assert strata_hs == list(range(n))
    z = []
    for c in cases:
        h, t = c["parameters"][HS], c["parameters"][TP]
        mu, sigma = _mu_sigma(h)
        z.append(NormalDist().cdf((math.log(t) - mu) / sigma))
    assert sorted(int(p * n) for p in z) == list(range(n))
    again = parametric_joint_sample(BASE, MODEL, n_samples=n, seed=7)
    assert [c["case_id"] for c in again] == [c["case_id"] for c in cases]
    assert len({c["case_id"] for c in cases}) == n
    first = cases[0]
    assert first["environment"]["wave"]["hs_m"] == first["parameters"][HS]
    assert first["parameters"]["seed"] == 7 and first["parameters"]["sample"] == 0
    assert first["parameters"]["joint_model"] == MODEL


def test_positive_tail_draw_keeps_its_quantile():
    case, = parametric_joint_sample(BASE, MODEL, n_samples=1, seed=1118768)
    # Invert the two seed draws with the fixture's Weibull and conditional normal.
    hs = 0.5 + 2 * (-math.log1p(-0.9505912566577687)) ** (2 / 3)
    mu, sigma = _mu_sigma(hs)
    tp = math.exp(mu + sigma * NormalDist().inv_cdf(7.419857916968198e-8))
    assert case["parameters"][HS] == pytest.approx(hs)
    assert case["parameters"][TP] == pytest.approx(tp)


@pytest.mark.parametrize("path", ["hs_path", "tp_path"])
def test_joint_paths_cannot_overlap(path):
    with pytest.raises(CaseSpecError, match="overlap"):
        parametric_joint_sample(BASE, {**MODEL, path: "environment.wave"}, n_samples=1, seed=0)


def test_fitted_coefficients_round_trip_yaml(tmp_path):
    model = copy.deepcopy(MODEL)
    model["hs"]["scale"] = np.float64(2.0)
    for key in ("mu", "sigma"):
        model["tp_given_hs"][key] = list(np.array(model["tp_given_hs"][key]))
    cases = parametric_joint_sample(BASE, model, n_samples=1, seed=0)
    saved = yaml.safe_load(dump_yaml(cases, tmp_path / "cases.yml").read_text())
    assert saved[0]["parameters"]["joint_model"] == MODEL


def test_base_spec_is_not_changed():
    before = copy.deepcopy(BASE)
    parametric_joint_sample(BASE, MODEL, n_samples=5, seed=1)
    assert BASE == before


@pytest.mark.parametrize("change, message", [
    (lambda m: m["hs"].update(scale=0.0), "scale"),
    (lambda m: m["hs"].update(shape=float("nan")), "shape"),
    (lambda m: m["hs"].update(distribution="gumbel"), "weibull_3p"),
    (lambda m: m["tp_given_hs"].update(mu=[1.0, 0.5]), "mu"),
    (lambda m: m["tp_given_hs"].update(sigma=[True, 0.2, -0.3]), "sigma"),
    (lambda m: m.update(tp_path=HS), "distinct"),
])
def test_invalid_model_is_refused(change, message):
    model = copy.deepcopy(MODEL)
    change(model)
    with pytest.raises(CaseSpecError, match=message):
        parametric_joint_sample(BASE, model, n_samples=5, seed=1)


def test_non_positive_sigma_at_a_sample_is_refused():
    # sigma(h) = -0.5 + 0.2 exp(-0.3 h) is negative for every h >= 0.5.
    model = copy.deepcopy(MODEL)
    model["tp_given_hs"]["sigma"] = [-0.5, 0.2, -0.3]
    with pytest.raises(CaseSpecError, match="sigma"):
        parametric_joint_sample(BASE, model, n_samples=5, seed=1)


@pytest.mark.parametrize("u_hs, u_tp", [(0.0, 0.5), (1.0, 0.5), (0.5, 0.0), (0.5, float("nan"))])
def test_quantile_refuses_probabilities_outside_open_interval(u_hs, u_tp):
    with pytest.raises(CaseSpecError, match="probabilit"):
        hs_tp_conditional_quantile(MODEL, u_hs, u_tp)


def test_unread_source_attribution_is_marked_assumed():
    # After-merge read of #7478: the 1991 paper was not seen, so every place
    # that names it must say the attribution is assumed, not state it as fact.
    import re
    import sys

    from digitalmodel.parametrics import case_spec, hs_tp_fit

    texts = {
        "case_spec docstring": case_spec.__doc__,
        "hs_tp_fit docstring": hs_tp_fit.__doc__,
        "hs_tp_fit.METHOD": hs_tp_fit.METHOD,
        "test docstring": sys.modules[__name__].__doc__,
    }
    for name, text in texts.items():
        flat = " ".join(text.split())
        hits = [m.start() for m in re.finditer("Bitner-Gregersen and Haver", flat)]
        assert hits, name
        for start in hits:
            window = flat[max(0, start - 40):start + 220]
            assert "attributed" in window and "assumed" in window, (name, window)
