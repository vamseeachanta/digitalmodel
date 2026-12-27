"""Study runner, worked example and figures (#1427).

The example inputs are synthetic. The exponential case (b = 0) is checked
against the closed form N(t) = qi/D * (1 - exp(-D t)) (Arps 1945), which is
linear in qi, so the sample mean of N follows from the prior mean of qi.
"""

from __future__ import annotations

import math
from pathlib import Path

import numpy as np
import pandas as pd
import pytest
from matplotlib.figure import Figure

from digitalmodel.uncertainty import load_study, resolve_evaluator, run_study
from digitalmodel.uncertainty.analytics import fan
from digitalmodel.uncertainty.config import UncertaintyStudy
from digitalmodel.uncertainty.plots import plot_fan, plot_tornado
from digitalmodel.uncertainty.study import BUILTIN_EVALUATORS, arps_decline_evaluator

EXAMPLE = Path(__file__).resolve().parents[2] / "examples/uncertainty/arps_decline_study.yml"


def _study(**evaluator):
    return UncertaintyStudy.model_validate({
        "priors": [{"name": "qi", "dist": "uniform", "low": 1000.0, "high": 2000.0}],
        "doe": {"method": "lhs", "n_samples": 400, "seed": 7},
        "evaluator": evaluator,
        "outputs": {"primary": "cumulative"},
    })


def test_exponential_mean_matches_closed_form():
    decline, days = 0.002, 3650.0
    study = _study(builtin="arps_decline", constants={"decline": decline, "b": 0.0, "days": days})
    result = run_study(study)
    factor = (1.0 - math.exp(-decline * days)) / decline
    # E[qi] = 1500 for U(1000, 2000); N is linear in qi.
    assert result.runs["cumulative"].mean() == pytest.approx(1500.0 * factor, rel=1e-3)
    assert list(result.runs.columns) == ["qi", "cumulative", "rate"]
    # One input, perfectly monotonic: coefficient and rank correlation are 1.
    assert result.tornado.loc[0, "coefficient"] == pytest.approx(1.0)
    assert result.spearman.loc[0, "coefficient"] == pytest.approx(1.0)
    assert result.screening_fraction is None


def test_worked_example_runs_from_yaml():
    result = run_study(load_study(EXAMPLE))
    assert len(result.runs) == 500
    p = result.percentiles
    assert p["p10"] < p["p50"] < p["p90"]
    signs = dict(zip(result.spearman["input"], np.sign(result.spearman["coefficient"])))
    # Cumulative rises with qi and b and falls with decline.
    assert signs == {"qi": 1.0, "decline": -1.0, "b": 1.0}
    assert set(result.tornado["input"]) == {"qi", "decline", "b"}
    assert 0.0 < result.screening_fraction < 1.0
    expected = float((result.runs["cumulative"] >= 1.5e6).mean())
    assert result.screening_fraction == expected


def test_dotted_path_resolves_the_same_callable():
    study = _study(dotted_path="digitalmodel.uncertainty.study:arps_decline_evaluator")
    assert resolve_evaluator(study) is arps_decline_evaluator
    study = _study(dotted_path="digitalmodel.uncertainty.study.arps_decline_evaluator")
    assert resolve_evaluator(study) is arps_decline_evaluator


def test_unknown_builtin_and_constant_clash_are_refused():
    with pytest.raises(ValueError, match="unknown builtin"):
        resolve_evaluator(_study(builtin="nope"))
    with pytest.raises(ValueError, match="repeat prior names"):
        run_study(_study(builtin="arps_decline", constants={"qi": 1.0, "decline": 0.001, "b": 0.5, "days": 1.0}))


def test_missing_primary_output_is_reported():
    study = _study(builtin="arps_decline", constants={"decline": 0.001, "b": 0.5, "days": 10.0})
    study.outputs.primary = "eur"
    with pytest.raises(KeyError, match="eur"):
        run_study(study)


def test_primary_naming_a_sampled_input_is_refused():
    # Arps returns cumulative and rate only; qi is the prior, not an output.
    study = _study(builtin="arps_decline", constants={"decline": 0.002, "b": 0, "days": 3650})
    study.outputs.primary = "qi"
    with pytest.raises(ValueError, match="names a sampled input"):
        run_study(study)


def test_same_named_output_must_be_asked_for_explicitly(monkeypatch):
    monkeypatch.setitem(
        BUILTIN_EVALUATORS, "echo", lambda s: {"qi": 2.0 * s["qi"], "cumulative": s["qi"]}
    )
    study = _study(builtin="echo")
    study.outputs.primary = "qi"
    with pytest.raises(ValueError, match="output_qi"):
        run_study(study)
    study.outputs.primary = "output_qi"
    result = run_study(study)
    # output_qi = 2 qi, so its P50 is twice the sampled median of qi.
    assert result.percentiles["p50"] == pytest.approx(2.0 * result.runs["qi"].median())


def _partial_score(sample):
    out = {"cumulative": 2.0 * sample["qi"]}
    if sample["qi"] >= 1500.0:
        out["score"] = 1.0
    return out


def test_screening_metric_missing_on_some_rows_is_refused(monkeypatch):
    # 400 stratified U(1000, 2000) draws: exactly 200 fall below 1500.
    monkeypatch.setitem(BUILTIN_EVALUATORS, "partial", _partial_score)
    study = UncertaintyStudy.model_validate({
        "priors": [{"name": "qi", "dist": "uniform", "low": 1000.0, "high": 2000.0}],
        "doe": {"method": "lhs", "n_samples": 400, "seed": 7},
        "evaluator": {"builtin": "partial"},
        "outputs": {
            "primary": "cumulative",
            "screening": {"metric": "score", "operator": ">=", "threshold": 1.0},
        },
    })
    with pytest.raises(ValueError, match="missing on 200 of 400 rows"):
        run_study(study)


def test_primary_missing_on_some_rows_is_refused(monkeypatch):
    monkeypatch.setitem(BUILTIN_EVALUATORS, "partial", _partial_score)
    study = _study(builtin="partial")
    study.outputs.primary = "score"
    with pytest.raises(ValueError, match="missing on 200 of 400 rows"):
        run_study(study)


def test_evaluator_rejects_b_outside_unit_interval():
    with pytest.raises(ValueError, match="b must lie"):
        arps_decline_evaluator({"qi": 1.0, "decline": 0.001, "b": 1.5, "days": 1.0})


def test_figures_render(tmp_path):
    result = run_study(load_study(EXAMPLE))
    fig = plot_tornado(result.tornado, "cumulative")
    assert isinstance(fig, Figure)
    assert len(fig.axes[0].patches) == 3
    fig.savefig(tmp_path / "tornado.png")

    runs = pd.DataFrame({f"y{i}": np.arange(10.0) * i for i in range(1, 4)})
    fan_df = fan(runs, ["y1", "y2", "y3"])
    fig = plot_fan(fan_df, "volume")
    assert len(fig.axes[0].lines) == 1
    fig.savefig(tmp_path / "fan.png")
    assert (tmp_path / "tornado.png").stat().st_size > 0
    assert (tmp_path / "fan.png").stat().st_size > 0


def _qi_study(builtin):
    return UncertaintyStudy.model_validate({
        "priors": [{"name": "qi", "dist": "uniform", "low": 1000.0, "high": 2000.0}],
        "doe": {"method": "lhs", "n_samples": 400, "seed": 7},
        "evaluator": {"builtin": builtin},
        "outputs": {
            "primary": "cumulative",
            "screening": {"metric": "output_qi", "operator": ">=", "threshold": 1500.0},
        },
    })


@pytest.mark.parametrize("reverse", [False, True])
def test_two_keys_for_one_column_are_refused(monkeypatch, reverse):
    # Review R2.3: qi and output_qi both map to column output_qi; the last
    # key won, so the screening share was 0% or 100% by key order.
    def both(s):
        q = s["qi"]
        items = [("cumulative", q), ("qi", 2.0 * q), ("output_qi", q / 2.0)]
        if reverse:
            items[1], items[2] = items[2], items[1]
        return dict(items)

    monkeypatch.setitem(BUILTIN_EVALUATORS, "both", both)
    # run_matrix reports the row: "Evaluator failed at row 0: ...".
    with pytest.raises(RuntimeError, match="both map to column 'output_qi'"):
        run_study(_qi_study("both"))


def test_one_column_fed_by_different_keys_is_refused(monkeypatch):
    # Review R2.3: qi on rows below 1500, output_qi above it; column
    # output_qi is full, yet neither key is returned on every row.
    def split(s):
        q = s["qi"]
        key = "qi" if q < 1500.0 else "output_qi"
        return {"cumulative": q, key: q}

    monkeypatch.setitem(BUILTIN_EVALUATORS, "split", split)
    with pytest.raises(RuntimeError, match="column 'output_qi' comes from evaluator key"):
        run_study(_qi_study("split"))


def test_renamed_output_landing_on_a_prior_is_refused(monkeypatch):
    # Review R3.1: priors qi and output_qi; output key qi maps to column
    # output_qi, which overwrote the second input, so cumulative (equal to
    # that input) got slope and Spearman -1 instead of +1.
    from digitalmodel.uncertainty import Prior

    study = _study(builtin="overwrite")
    study.priors.append(Prior(name="output_qi", dist="uniform", low=0.0, high=1.0))
    monkeypatch.setitem(BUILTIN_EVALUATORS, "overwrite", lambda s: {
        "cumulative": s["output_qi"], "qi": 1.0 - s["output_qi"],
    })
    with pytest.raises(RuntimeError, match="maps to column 'output_qi', which is a sampled input"):
        run_study(study)


def test_zero_day_cumulative_has_no_sensitivity():
    study = _study(builtin="arps_decline", constants={"days": 0, "decline": .01, "b": 0})
    data = study.model_dump()
    data["outputs"]["screening"] = dict(metric="cumulative", operator=">=", threshold=500)
    result = run_study(UncertaintyStudy.model_validate(data))
    assert result.percentiles == {"p10": 0, "p50": 0, "p90": 0}
    assert result.screening_fraction == 0
    for frame in (result.spearman, result.tornado):
        assert frame["input"].tolist() == ["qi"]
        assert frame["coefficient"].isna().all()
