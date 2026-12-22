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
