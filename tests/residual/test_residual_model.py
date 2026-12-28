"""twin B #1374: the domain-neutral residual spine (no wiki, pure math)."""
from __future__ import annotations

import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.residual import (
    ACTIVE,
    Correction,
    correlation,
    ResidualModel,
    is_significant,
    rmse,
    skill_gain,
)

_FIXTURE = Path(__file__).resolve().parents[1] / "drilling_riser" / "fixtures" / "response_residual_pairs.json"


def _fixture():
    return json.loads(_FIXTURE.read_text())


def _pairs(joint):
    rows = _fixture()["pairs"][joint]
    return [r["measured_deg"] for r in rows], [r["predicted_deg"] for r in rows]


# -- fit + skill ---------------------------------------------------------------


def test_fit_recovers_known_scale_bias():
    fx = _fixture()
    measured, predicted = _pairs("upper")
    model = ResidualModel.fit(measured, predicted, lo=0.0, hi=30.0)
    assert model.active and model.status == ACTIVE
    assert model.scale == pytest.approx(fx["true_model"]["upper"]["scale"], abs=0.05)
    assert model.bias == pytest.approx(fx["true_model"]["upper"]["bias"], abs=0.05)


def test_held_out_rmse_reduction_is_significant():
    """Fit on a wide-domain subset; the held-out interior points' RMSE must fall
    by more than the fixture noise floor — not merely > 0 (T2 correctness #5)."""
    fx = _fixture()
    noise = fx["true_model"]["noise_sigma_deg"]
    measured, predicted = _pairs("lower")
    held = [3, 6]  # interior indices; min/max stay in train so held-out is in-domain
    tr_m = [measured[i] for i in range(len(measured)) if i not in held]
    tr_p = [predicted[i] for i in range(len(predicted)) if i not in held]
    ho_m = [measured[i] for i in held]
    ho_p = [predicted[i] for i in held]
    model = ResidualModel.fit(tr_m, tr_p, lo=0.0, hi=30.0)
    assert model.active
    corrected = [model.apply(p).value for p in ho_p]
    rmse_before = rmse(ho_m, ho_p)
    rmse_after = rmse(ho_m, corrected)
    assert skill_gain(rmse_before, rmse_after) > 0
    assert is_significant(rmse_before, rmse_after, noise)


# -- bounds + fail-closed ------------------------------------------------------


def test_fit_out_of_bounds_escalates_and_applies_identity():
    predicted = [0.5, 1.0, 1.5, 2.0, 2.5, 3.0, 3.5, 4.0]
    measured = [5.0 * p for p in predicted]  # scale ~5 >> SCALE_MAX
    model = ResidualModel.fit(measured, predicted, lo=0.0, hi=30.0)
    assert not model.active and model.status.startswith("escalate:fit_out_of_bounds")
    c = model.apply(2.0)
    assert c.escalated and c.value == 2.0  # falls back to raw, never the wild fit


def test_insufficient_pairs_escalates():
    model = ResidualModel.fit([1.0, 2.0, 3.0], [0.9, 1.9, 2.9], lo=0.0, hi=30.0)
    assert not model.active and model.status.startswith("escalate:insufficient_pairs")
    assert model.apply(1.5).escalated


def test_out_of_domain_query_escalates():
    measured, predicted = _pairs("upper")  # domain ~[0.40, 3.00]
    model = ResidualModel.fit(measured, predicted, lo=0.0, hi=30.0)
    assert model.active
    inside = model.apply(1.0)
    assert not inside.escalated
    outside = model.apply(10.0)
    assert outside.escalated and outside.value == 10.0 and "out_of_domain" in outside.status


def test_apply_active_clips_to_output_bounds():
    # scale 1.8 within bounds; the hi clip caps the output
    predicted = [1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0]
    measured = [1.8 * p for p in predicted]
    model = ResidualModel.fit(measured, predicted, lo=0.0, hi=10.0)
    assert model.active
    assert model.apply(8.0).value == pytest.approx(10.0)  # 1.8*8=14.4 clipped to hi


# -- transparency / not-a-standard ---------------------------------------------


def test_provenance_marks_data_driven_not_cited():
    measured, predicted = _pairs("upper")
    prov = ResidualModel.fit(measured, predicted, lo=0.0, hi=30.0).provenance()
    assert prov["data_driven"] is True
    assert prov["not_a_standard"] is True
    assert prov["not_cited"] is True
    assert "scale" in prov and "bias" in prov and "status" in prov
    assert "not a" in prov["note"].lower() and "cited" in prov["note"].lower()


def test_correction_is_a_plain_value_not_a_cited_value():
    from digitalmodel.citations.schema import CitedValue

    c = Correction(1.23)
    assert not isinstance(c, CitedValue)
    assert isinstance(c.value, float)


# -- structural wedge guard (governance #4) ------------------------------------


def test_residual_package_imports_no_citations():
    """The spine must never IMPORT the citations layer — the empirical correction
    can never become or masquerade as a cited standard value (T2 governance #4).
    Inspect the import graph (AST), not prose (the docstrings explain the rule)."""
    import ast

    import digitalmodel.residual as pkg

    pkg_dir = Path(pkg.__file__).parent
    for src in pkg_dir.glob("*.py"):
        tree = ast.parse(src.read_text())
        for node in ast.walk(tree):
            names = []
            if isinstance(node, ast.Import):
                names = [a.name for a in node.names]
            elif isinstance(node, ast.ImportFrom):
                names = [node.module or ""]
            for name in names:
                assert "citations" not in name, f"{src.name} imports {name}"


# -- cross-domain reuse (for motion_forecast #1360) ----------------------------


def test_model_is_domain_neutral_on_arbitrary_arrays():
    predicted = [10.0, 12.0, 14.0, 16.0, 18.0, 20.0, 22.0, 24.0]
    measured = [1.3 * p + 2.0 for p in predicted]  # any float channel, not riser
    # a non-riser domain sets its own bounds (bias 2.0 is fine here, not degrees)
    model = ResidualModel.fit(measured, predicted, lo=0.0, hi=1000.0, bias_max=5.0)
    assert model.active
    assert model.scale == pytest.approx(1.3, abs=0.05)
    assert model.apply(15.0).value == pytest.approx(1.3 * 15.0 + 2.0, abs=0.1)


def test_unsigned_loss_is_not_gain():
    before, after = np.uint16(1), np.uint16(2)
    assert skill_gain(before, after) == -1
    assert not is_significant(before, after, 0.1)


def test_masked_pair_excluded_from_skill_and_fit():
    p = np.arange(8)
    m = np.ma.array([0, 1, 2, 3, 0, 5, 6, 7], mask=p == 4)
    result = ResidualModel.fit(m, p).apply(4)
    assert result.escalated and result.value == 4
    assert rmse(m, p) == 0
    assert correlation(p, m) == pytest.approx(1)


def test_decimal_constant_has_zero_range():
    p = [0.3] * 10
    result = ResidualModel.fit([0.6] * 10, p).apply(0.3)
    assert result.escalated and result.value == 0.3
    assert np.isnan(correlation(p, p))


def test_correlation_uses_corresponding_cells():
    a = np.array([[1, 2], [3, 4]])
    assert correlation(a, 5 - a) == pytest.approx(-1)
    with pytest.raises(ValueError, match="shape"):
        correlation(a, a.ravel())


@pytest.mark.parametrize("limits", [
    {"lo": 5, "hi": 1}, {"hi": np.nan}, {"lo": np.nan},
    {"min_pairs": np.nan}, {"min_pairs": 1.5}, {"bias_max": np.nan},
    {"bias_max": -1}, {"scale_bounds": (0.5, np.nan)},
])
def test_invalid_fit_limits(limits):
    with pytest.raises(ValueError):
        ResidualModel.fit(range(8), range(8), **limits)


def test_boolean_observation_is_not_a_pair():
    m = [0, 1, 2, 3, False, 5, 6, 7]
    result = ResidualModel.fit(m, range(8)).apply(4)
    assert result.escalated and result.value == 4


def test_boolean_query_refused():
    model = ResidualModel.fit(np.arange(8) + 0.5, range(8))
    with pytest.raises(ValueError, match="predicted"):
        model.apply(True)


def test_boolean_rmse_refused():
    with pytest.raises(ValueError, match="rmse"):
        is_significant(1.0, False, 0.2)


def test_boolean_noise_cannot_establish_significance():
    assert not is_significant(1.0, 0.9, False)


@pytest.mark.parametrize("dtype", ["Float64", "Int32"])
def test_nullable_observations_fit_only_complete_pairs(dtype):
    import pandas as pd

    p = range(9)
    for values in ([0, 1, 2, 3, None, 5, 6, 7, 8], [None] * 9):
        column = pd.Series(values, dtype=dtype)
        for a, b in ((column, p), (p, column)):
            fit = ResidualModel.fit(a, b, min_pairs=np.int32(8))
            if values[0] is None:
                assert fit.status == "escalate:insufficient_pairs(0<8)"
            else:
                assert fit.active and fit.n_pairs == 8
                assert (fit.scale, fit.bias) == pytest.approx((1, 0))
            assert np.isnan(rmse(a, b))
            assert np.isnan(correlation(a, b))


def test_non_numeric_observations_cannot_become_real_pairs():
    for bad in ("1", "bad", 1j, np.timedelta64(1, "ns"), np.datetime64("2026-01-01")):
        for metric in (rmse, correlation, ResidualModel.fit):
            with pytest.raises((TypeError, ValueError), match="observation"):
                metric([0, bad], [0, 1])
            with pytest.raises((TypeError, ValueError), match="observation"):
                metric([0, 1], np.array([bad, bad]))


@pytest.mark.parametrize("dtype", ["timedelta64[ns]", "datetime64[ns]"])
@pytest.mark.parametrize("metric", [ResidualModel.fit, rmse, correlation])
def test_time_arrays_refused_before_stacking(dtype, metric):
    samples = np.arange(1, 9, dtype=np.int32)
    times = samples.astype("timedelta64[s]").astype(dtype)
    for numeric, invalid in (
        (samples, times), ([samples], [times]), ([(samples,)], [(times,)]),
    ):
        for a, b in ((invalid, numeric), (numeric, invalid)):
            with pytest.raises(TypeError, match="observation"):
                metric(a, b)


def test_nested_observations_keep_masks_and_missing_values():
    samples = np.arange(9, dtype=np.int32)
    measured = np.ma.array(samples.copy(), mask=samples == 4)
    measured.data[4] = -100
    predicted = [(samples,)]
    fit = ResidualModel.fit([(measured,)], predicted)
    assert fit.active and fit.n_pairs == 8
    assert (fit.scale, fit.bias) == pytest.approx((1, 0))
    assert rmse([(measured,)], predicted) == 0
    missing = [(np.full(samples.shape, np.nan),)]
    assert ResidualModel.fit(missing, predicted).status == "escalate:insufficient_pairs(0<8)"
    assert np.isnan(rmse(missing, predicted))
