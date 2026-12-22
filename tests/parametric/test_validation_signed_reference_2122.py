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


# -- review round 3 ----------------------------------------------------------


def _missed_zero(monkeypatch):
    # y = (x - 0.5)^2 on knots 0, 1: both knots give 0.25, truth at 0.5 is 0,
    # so the only hold-out is a missed zero and its interval error is undefined.
    return _atlas(monkeypatch, lambda x: (x - 0.5) ** 2, [0.0, 1.0])


def test_undefined_local_error_escalates_capacity_query(monkeypatch):
    # r3 point 1: capacity 0.25, utilisation 0.125 x 1 / 0.25 = 0.5, but the
    # band was [0.0, -0.0] (e = inf) and the verdict PASS.
    from digitalmodel.parametric import query

    a = _missed_zero(monkeypatch)
    assert a.local_error({"x": 0.5}) == float("inf")
    r = query._handle_capacity_demand(a, {"x": 0.5, "demand_kN": 0.125})
    assert r["in_range"] is False and r["action"] == "escalate"
    assert "screening_status" not in r
    assert "undefined" in r["reason"]


@pytest.mark.parametrize("handler", ["_handle_utilisation", "_handle_value"])
def test_undefined_local_error_escalates_direct_handlers(monkeypatch, handler):
    from digitalmodel.parametric import query

    r = getattr(query, handler)(_missed_zero(monkeypatch), {"x": 0.5})
    assert r["in_range"] is False and r["action"] == "escalate"


@pytest.mark.parametrize("e", [1.0, 1.5])
def test_inverse_band_with_error_of_one_or_more_escalates(monkeypatch, e):
    # capacity x (1 - e) <= 0: e = 1 divided by zero, e = 1.5 gave a negative
    # upper bound, so the band never straddled 1 and the verdict was issued.
    from digitalmodel.parametric import query

    a = _atlas(monkeypatch, lambda x: 2.0, [0.0, 1.0])
    monkeypatch.setattr(type(a), "local_error", lambda self, point: e)
    r = query._handle_capacity_demand(a, {"x": 0.5, "demand_kN": 1.0})
    assert r["in_range"] is False and r["action"] == "escalate"


def test_router_escalates_undefined_local_error(monkeypatch, tmp_path):
    pytest.importorskip("pyarrow")
    from digitalmodel.parametric import query

    a = _missed_zero(monkeypatch)
    a.save(tmp_path / "atlases")
    monkeypatch.setitem(query._HANDLERS, "signed_fake", query._handle_capacity_demand)
    cfg = {"parametric_query": {"atlas": "signed_fake", "atlas_root": str(tmp_path / "atlases"),
                                "point": {"x": 0.5, "demand_kN": 0.125},
                                "output_dir": str(tmp_path / "out")}}
    r = query.router(cfg)["parametric_query"]["result"]
    assert r["in_range"] is False and r["action"] == "escalate"


def test_failed_manual_build_does_not_become_default(monkeypatch, tmp_path):
    pytest.importorskip("pyarrow")
    from digitalmodel.parametric.build import FAILED_BUILDS, _save_gated

    root = tmp_path / "atlases"
    failed = _missed_zero(monkeypatch)
    _save_gated(failed, root)
    assert not (root / "signed_fake").exists()  # no live directory or pointer
    assert (root / FAILED_BUILDS / "signed_fake" / failed.atlas_id / "validation.json").exists()

    good = _atlas(monkeypatch, lambda x: 0.0, [0.0, 1.0, 2.0])
    assert good.validation["passes"] is True
    _save_gated(good, root)
    pointer = root / "signed_fake" / "default.txt"
    assert pointer.read_text() == good.atlas_id
    _save_gated(failed, root)
    assert pointer.read_text() == good.atlas_id  # previous default kept


# -- review round 4 ----------------------------------------------------------


def test_failed_rebuild_with_the_live_id_leaves_live_files(monkeypatch, tmp_path):
    # r4 point 1: the id hashes the inputs, not the response code, so both
    # builds get the same id. Saving before the gate overwrote knots [2, 2]
    # with [0.25, 0.25] and validation true with false.
    pytest.importorskip("pyarrow")
    from digitalmodel.parametric.atlas import Atlas
    from digitalmodel.parametric.build import FAILED_BUILDS, _save_gated

    good = _atlas(monkeypatch, lambda x: 2.0, [0.0, 1.0])
    bad = _missed_zero(monkeypatch)
    assert good.atlas_id == bad.atlas_id
    _save_gated(good, tmp_path)
    _save_gated(bad, tmp_path)
    live = Atlas.load(tmp_path, "signed_fake")
    assert live.validation["passes"] is True
    assert list(live.grid["y"]) == [2.0, 2.0]
    evidence = Atlas.load(tmp_path / FAILED_BUILDS, "signed_fake", bad.atlas_id)
    assert evidence.validation["passes"] is False
    assert list(evidence.grid["y"]) == [0.25, 0.25]


@pytest.mark.parametrize("order", ["xz", "zx"])
def test_one_knot_axis_keeps_the_undefined_interval(monkeypatch, order):
    # r4 point 2: z has one knot and no interval; x's only interval is a missed
    # zero. The z miss returned the global 0, so u = 0.125 / 0.25 = 0.5 passed.
    from digitalmodel.parametric import query

    monkeypatch.setitem(gen.RESPONSE_FUNCS, "signed_fake",
                        lambda p, **_: (p["x"] - 0.5) ** 2)
    axes = {"x": Axis("x", grid=[0.0, 1.0]), "z": Axis("z", grid=[0.0])}
    a = gen.generate_atlas("signed_fake", "linear", "y", [axes[c] for c in order])
    p = {"x": 0.5, "z": 0.0, "demand_kN": 0.125}
    assert a.validation["local_error_map"] == {"": {"x": [None]}}
    assert a.local_error(p) == float("inf")
    r = query._handle_capacity_demand(a, p)
    assert r["action"] == "escalate" and "screening_status" not in r


def test_fallback_without_a_measured_error_is_unbounded(monkeypatch):
    # r4 point 2: no interval for x at all and no scored sample: the global 0
    # is not a measurement.
    a = _missed_zero(monkeypatch)
    a.validation["local_error_map"] = {}
    assert a.max_rel_error == 0.0
    assert a.local_error({"x": 0.5}) == float("inf")


def _hold_out_just_inside(monkeypatch):
    # r4 point 3: knots give 1.005 - 0.4 x 0.25 = 0.905, truth at 0.5 is 1.005,
    # e = 0.100 / 1.005 = 0.0995025 < 0.10, so the atlas passes.
    return _atlas(monkeypatch, lambda x: 1.005 - 0.4 * (x - 0.5) ** 2, [0.0, 1.0])


def test_utilisation_band_is_relative_to_the_reference(monkeypatch):
    from digitalmodel.parametric import query

    a = _hold_out_just_inside(monkeypatch)
    e = a.local_error({"x": 0.5})
    assert a.validation["passes"] is True and e == pytest.approx(0.1 / 1.005)
    # truth in 0.905 / (1 +/- e) = [0.823100, 1.005000]; the old band
    # 0.905 (1 -/+ e) = [0.814950, 0.995050] missed the hold-out's 1.005.
    assert query._truth_band(0.905, e) == pytest.approx([0.823100, 1.005], abs=1e-6)
    r = query._handle_utilisation(a, {"x": 0.5})
    assert r["action"] == "escalate" and "straddles 1.0" in r["reason"]


def test_fatigue_bins_band_spanning_required_life_escalates(monkeypatch):
    # r4 point 4: damage 0.905 per year, life 1 / 0.905 = 1.10497 yr, truth
    # 1 / 1.005 = 0.99502 yr; required 1 x 1 = 1 yr lies in
    # 1.10497 (1 -/+ 0.0995025) = [0.99502, 1.21493].
    from digitalmodel.parametric import query

    a = _hold_out_just_inside(monkeypatch)
    p = {"x": 0.5, "design_life_years": 1, "dff": 1, "tension_range_kN": 1, "n_cycles": 1}
    r = query._handle_fatigue_bins(a, p)
    assert r["action"] == "escalate" and "straddles required life" in r["reason"]


def test_riser_annual_damage_band_spanning_required_life_escalates():
    # r4 point 4, committed riser atlas: prediction 1 / 0.0012090854981660136 =
    # 827.0714 yr, reference 1 / 0.0012107992375845699 = 825.9008 yr; required
    # 82.65 x 10 = 826.5 yr lies in 827.0714 (1 -/+ 0.01002255) =
    # [818.7820, 835.3608]. The central life alone gave PASS.
    pytest.importorskip("pyarrow")
    from digitalmodel.parametric import query, refresh
    from digitalmodel.parametric.atlas import Atlas

    a = Atlas.load(refresh.DEFAULT_ATLAS_ROOT, "riser_fatigue", "049d42aa9366")
    p = dict(scf=1.35, viv_stress_scale=1.2, design_life_years=82.65, dff=10)
    assert a.local_error(p) == pytest.approx(0.01002255, abs=1e-8)
    r = query._handle_annual_damage(a, p)
    assert r["action"] == "escalate" and "straddles required life" in r["reason"]
    p["dff"] = 9  # 743.85 yr is below the band: the verdict stands
    assert query._handle_annual_damage(a, p)["screening_status"] == "pass"


def test_catalog_unavailable_when_no_sample_scored(monkeypatch):
    # r3 point 2: the only hold-out is undefined, so max_rel_error 0 is unmeasured.
    from digitalmodel.parametric import catalog

    a = _missed_zero(monkeypatch)
    assert a.validation_available is False
    assert "no held-out sample has a defined error" in a.validation_unavailable_reason
    row = catalog._summarize(a)
    assert row["validation_available"] is False and row["max_err"] == "unavailable"


def test_catalog_exact_zero_against_zero_is_measured(monkeypatch):
    from digitalmodel.parametric import catalog

    row = catalog._summarize(_atlas(monkeypatch, lambda x: 0.0, [0.0, 1.0, 2.0]))
    assert row["validation_available"] is True and row["max_err"] == "0.000"


def test_catalog_flags_undefined_alongside_scored(monkeypatch):
    # |x - 1.5| on 0, 1, 2: x = 0.5 scores 0, x = 1.5 is a missed zero.
    from digitalmodel.parametric import catalog

    row = catalog._summarize(_atlas(monkeypatch, lambda x: abs(x - 1.5), [0.0, 1.0, 2.0]))
    assert row["validation_available"] is True
    assert row["max_err"] == "0.000 (+1 undefined)"


def test_empty_holdout_set_fails_the_gate(monkeypatch):
    # r3 point 3: one knot gives 1 - 1 = 0 intervals and no hold-out.
    a = _atlas(monkeypatch, lambda x: 1.0, [0.0])
    v = a.validation
    assert v["n_holdout"] == 0 and v["passes"] is False
    adaptive = gen.generate_atlas_adaptive(
        basename="signed_fake", physics="test", response="y",
        axes=[Axis(name="x", scale="linear", grid=[0.0])], tolerance=0.10)
    assert adaptive.validation["passes"] is False
    assert adaptive.validation["densification_log"] == []


def test_undefined_samples_serialise_as_strict_json(monkeypatch):
    # r3 note: raw inf/NaN wrote non-standard JSON tokens (RFC 8259 §6).
    import json

    v = _atlas(monkeypatch, lambda x: float("inf") if x == 0.5 else 1.0, [0.0, 1.0]).validation
    json.dumps(v, allow_nan=False)
    s = v["worst_samples"][0]
    assert s["actual"] is None and s["predicted"] == 1.0
    assert s["undefined"] == "reference not finite: inf"
