"""Held-out validation error is a magnitude (#2122).

The relative error divided by the signed reference, so every sample of a
negative response scored a negative error and the atlas passed whatever the
interpolation error. A zero reference was scored as zero error.
"""

from __future__ import annotations

import pytest

from digitalmodel.parametric import generate as gen
from digitalmodel.parametric.atlas import Axis


def _atlas(monkeypatch, fn, grid):
    monkeypatch.setitem(gen.RESPONSE_FUNCS, "signed_fake", lambda p, **_: fn(p["x"]))
    return gen.generate_atlas(
        basename="signed_fake", physics="test", response="y",
        axes=[Axis(name="x", scale="linear", grid=grid)], tolerance=0.10,
    )


def test_negative_response_error_is_scored_by_magnitude(monkeypatch):
    # y = -x^2 on knots 0..3. Hold-out x = 0.5: truth -0.25, linear -0.5,
    # |error| / |truth| = 0.25 / 0.25 = 1.0 (worked by hand).
    atlas = _atlas(monkeypatch, lambda x: -x * x, [0.0, 1.0, 2.0, 3.0])
    v = atlas.validation
    assert v["max_rel_error"] == pytest.approx(1.0)
    assert [s["rel_error"] for s in v["worst_samples"]] == pytest.approx(
        [1.0, 0.25 / 2.25, 0.25 / 6.25])
    assert v["passes"] is False


def test_mirrored_responses_score_the_same_error(monkeypatch):
    up = _atlas(monkeypatch, lambda x: x * x + 1.0, [0.0, 1.0, 2.0])
    down = _atlas(monkeypatch, lambda x: -(x * x + 1.0), [0.0, 1.0, 2.0])
    assert down.validation["max_rel_error"] == pytest.approx(up.validation["max_rel_error"])
    assert down.validation["passes"] is up.validation["passes"]


def test_mispredicted_zero_reference_fails(monkeypatch):
    # y = (x - 0.5)^2 on knots 0, 1. Hold-out x = 0.5: truth 0, linear 0.25.
    atlas = _atlas(monkeypatch, lambda x: (x - 0.5) ** 2, [0.0, 1.0])
    assert atlas.validation["zero_reference_misses"] == 1
    assert atlas.validation["passes"] is False


def test_exact_zero_reference_passes(monkeypatch):
    atlas = _atlas(monkeypatch, lambda x: 0.0, [0.0, 1.0, 2.0])
    assert atlas.validation["zero_reference_misses"] == 0
    assert atlas.validation["max_rel_error"] == 0.0
    assert atlas.validation["passes"] is True


@pytest.mark.parametrize("bad", [float("inf"), float("nan")])
def test_nonfinite_reference_fails_the_gate(monkeypatch, bad):
    # Review round 2, point 3: knots 0 and 1 are both 1, so the midpoint
    # prediction is 1; inf/inf and nan gave rel NaN, and max(0.0, nan) kept 0.
    atlas = _atlas(monkeypatch, lambda x: bad if x == 0.5 else 1.0, [0.0, 1.0])
    v = atlas.validation
    assert v["passes"] is False
    assert v["undefined_errors"] == 1
    assert v["worst_samples"][0]["rel_error"] is None
    assert v["worst_samples"][0]["undefined"].startswith("reference not finite")


def test_unsuccessful_prediction_fails_the_gate(monkeypatch):
    from digitalmodel.parametric.atlas import Prediction

    monkeypatch.setattr(gen.Atlas, "predict",
                        lambda self, point: Prediction(float("nan"), False, "no rows"))
    v = _atlas(monkeypatch, lambda x: 1.0, [0.0, 1.0]).validation
    assert v["passes"] is False and v["undefined_errors"] == 1
    assert v["worst_samples"][0]["undefined"] == "prediction failed: no rows"


def test_missed_zero_ranks_first_and_refinement_targets_it(monkeypatch):
    # Review round 2, point 4: y = |x - 1.5| on knots 0, 1, 2, tolerance 0.10.
    # x = 0.5: truth 1, linear (1.5 + 0.5) / 2 = 1, error 0.
    # x = 1.5: truth 0, linear (0.5 + 0.5) / 2 = 0.5, a missed zero.
    # The miss was stored as 0, tied with the exact sample, so refinement
    # halved [0, 1] eight times. Inserting 1.5 alone fits exactly: hold-outs
    # 0.5, 1.25 and 1.75 give 1, 0.25 and 0.25 against truth 1, 0.25, 0.25.
    fn = lambda x: abs(x - 1.5)  # noqa: E731
    first = _atlas(monkeypatch, fn, [0.0, 1.0, 2.0]).validation
    assert first["worst_samples"][0]["point"]["x"] == 1.5
    assert first["worst_samples"][0]["rel_error"] is None
    assert first["local_error_map"][""]["x"] == [0.0, None]

    atlas = gen.generate_atlas_adaptive(
        basename="signed_fake", physics="test", response="y",
        axes=[Axis(name="x", scale="linear", grid=[0.0, 1.0, 2.0])], tolerance=0.10)
    v = atlas.validation
    assert [r["added_knot"] for r in v["densification_log"]] == [1.5]
    assert v["passes"] is True and v["undefined_errors"] == 0
    assert v["max_rel_error"] == pytest.approx(0.0, abs=1e-12)


def test_undefined_interval_has_unbounded_local_error(monkeypatch):
    atlas = _atlas(monkeypatch, lambda x: abs(x - 1.5), [0.0, 1.0, 2.0])
    assert atlas.local_error({"x": 1.6}) == float("inf")
    assert atlas.local_error({"x": 0.4}) == 0.0
