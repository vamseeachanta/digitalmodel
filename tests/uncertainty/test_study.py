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
from digitalmodel.uncertainty.study import arps_decline_evaluator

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
