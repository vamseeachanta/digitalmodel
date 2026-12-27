"""Held-out validation error is a magnitude (#2122).

The relative error divided by the signed reference, so every sample of a
negative response scored a negative error and the atlas passed whatever the
interpolation error. A zero reference was scored as zero error.
"""

from __future__ import annotations

import math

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
    r = query._handle_capacity_demand(a, {"x": 0.5, "demand_kN": 0.125, "factor_of_safety": 1.0})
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
    r = query._handle_capacity_demand(a, {"x": 0.5, "demand_kN": 1.0, "factor_of_safety": 1.0})
    assert r["in_range"] is False and r["action"] == "escalate"


def test_router_escalates_undefined_local_error(monkeypatch, tmp_path):
    pytest.importorskip("pyarrow")
    from digitalmodel.parametric import query

    a = _missed_zero(monkeypatch)
    a.save(tmp_path / "atlases")
    monkeypatch.setitem(query._HANDLERS, "signed_fake", query._handle_capacity_demand)
    monkeypatch.setattr(query, "_staleness", lambda atlas: None)  # unfingerprinted fixture (#2746)
    cfg = {"parametric_query": {"atlas": "signed_fake", "atlas_root": str(tmp_path / "atlases"),
                                "point": {"x": 0.5, "demand_kN": 0.125, "factor_of_safety": 1.0},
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
    p = {"x": 0.5, "z": 0.0, "demand_kN": 0.125, "factor_of_safety": 1.0}
    assert a.validation["local_error_map"] == {"": {"x": [None]}}
    assert a.local_error(p) == float("inf")
    r = query._handle_capacity_demand(a, p)
    assert r["action"] == "escalate" and "screening_status" not in r


def test_fallback_without_a_measured_error_is_unbounded(monkeypatch):
    # r4 point 2: no interval for x at all and no scored sample: the global 0
    # is not a measurement.
    a = _missed_zero(monkeypatch)
    a.validation["local_error_map"] = {}
    assert math.isnan(a.max_rel_error)  # #2118: unmeasured reads as unknown, not 0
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
    # 1.10497 (1 -/+ 0.0995025) = [0.99502, 1.21492], and in the r5 verdict
    # band 1.10497 (1 -/+ 0.10) = [0.99448, 1.21547] (gate threshold 0.10).
    from digitalmodel.parametric import query

    a = _hold_out_just_inside(monkeypatch)
    p = {"x": 0.5, "design_life_years": 1, "dff": 1, "tension_range_kN": 1, "n_cycles": 1}
    r = query._handle_fatigue_bins(a, p)
    assert r["action"] == "escalate" and "straddles required life" in r["reason"]


def test_riser_annual_damage_band_spanning_required_life_escalates():
    # r4 point 4, committed riser atlas: prediction 1 / 0.0012090854981660136 =
    # 827.0714 yr, reference 1 / 0.0012107992375845699 = 825.9008 yr; required
    # 82.65 x 10 = 826.5 yr lies in 827.0714 (1 -/+ 0.01002255) =
    # [818.7820, 835.3607]. The central life alone gave PASS. r5: the verdict
    # error is max(0.01002255, gate 0.10) = 0.10, band [744.3642, 909.7785];
    # 82.65 x 9 = 743.85 yr is still below it.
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


# -- review round 5 ----------------------------------------------------------


def _committed(basename, atlas_id):
    pytest.importorskip("pyarrow")
    from digitalmodel.parametric import refresh
    from digitalmodel.parametric.atlas import Atlas

    return Atlas.load(refresh.DEFAULT_ATLAS_ROOT, basename, atlas_id)


def test_anchor_capacity_off_slice_error_escalates():
    # r5 point 1: direct plug uplift pi x 60 x (0.65 x 2.75 x 15 + 9 x 2.75^2 / 4)
    # = pi x 60 x 43.828125 = 8261.406931 kN < 5508 x 1.5 = 8262 kN: the truth
    # FAILS (u = 1.0000718). The true atlas error 0.028877 exceeds the local and
    # global 0.028705, so the local band [0.944102, 0.999904] gave PASS. With the
    # gate threshold 0.10: u (1 -/+ 0.10) spans 1.0, so it escalates.
    from digitalmodel.parametric import query

    a = _committed("anchor_capacity", "0f16f3a82530")
    p = dict(diameter_m=2.75, length_m=15, su_kpa=60, demand_kN=5508, factor_of_safety=1.5)
    direct = gen.RESPONSE_FUNCS["anchor_capacity"](p, **a.provenance["response_kwargs"])
    assert direct == pytest.approx(8261.406931, abs=1e-5)
    assert a.local_error(p) < a.validation["threshold"]
    r = query._handle_capacity_demand(a, p)
    assert r["action"] == "escalate" and "straddles 1.0" in r["reason"]


def test_code_check_off_slice_error_escalates():
    from digitalmodel.parametric import query

    # Keep the published atlas boundary case reproducible by ID.
    old = _committed("code_check", "0260ed6d68ca")
    p = dict(outer_diameter=.22, wall_thickness=.0175, effective_tension_kN=900,
             bending_moment_kNm=160, smys=359e6)
    assert query._handle_utilisation(old, p)["action"] == "escalate"

    a = _committed("code_check", "a79057cd64ef")
    # Elastic extreme fibre. The old 160 kN m case now fails outright.
    assert query._handle_utilisation(a, p)["screening_status"] == "fail"
    p["bending_moment_kNm"] = 83
    area = math.pi * (.22**2 - .185**2) / 4
    modulus = math.pi * (.22**4 - .185**4) / (32 * .22)
    direct = gen.RESPONSE_FUNCS["code_check"](p, **a.provenance["response_kwargs"])
    assert direct == pytest.approx((900 / area + 83 / modulus) / (359000 * .67))
    # The local error alone would report failure despite a direct pass.
    assert direct < 1 < a.predict(p).value / (1 + a.local_error(p))
    r = query._handle_utilisation(a, p)
    assert r["action"] == "escalate" and "straddles 1.0" in r["reason"]


@pytest.mark.parametrize("handler", ["_handle_utilisation", "_handle_annual_damage",
                                     "_handle_fatigue_bins"])
def test_band_end_at_the_limit_is_judged_like_the_verdict(monkeypatch, handler):
    # r5 point 3: truth 1 + 0.25 (x - 0.5)^2 is 1 at x = 0.5, the knots give
    # 17/16, e = 1/16. Utilisation band 17/16 / (1 +/- 1/16) = [1, 17/15]; life
    # 16/17 (1 -/+ 1/16) = [15/17, 1] yr against 1 yr. The lower (life: upper)
    # end passes at equality, the other end fails: escalate, not FAIL. The gate
    # threshold is set to 0 so only the band-end rule decides.
    from digitalmodel.parametric import query

    a = _atlas(monkeypatch, lambda x: 1 + 0.25 * (x - 0.5) ** 2, [0.0, 1.0])
    a.validation["threshold"] = 0.0
    p = dict(x=0.5, design_life_years=1, dff=1, tension_range_kN=1, n_cycles=1)
    assert a.local_error(p) == 1 / 16
    r = getattr(query, handler)(a, p)
    assert r["action"] == "escalate" and "straddles" in r["reason"]


def test_exact_band_at_the_limit_passes():
    # r5 point 3: an exact [1, 1] band passes at both ends.
    from types import SimpleNamespace

    from digitalmodel.parametric import query

    a = SimpleNamespace(atlas_id="a", provenance={}, validation={"threshold": 0.0})
    assert query._utilisation_result(a, 1.0, [1.0, 1.0], 0.0)["screening_status"] == "pass"


def test_empty_fatigue_bins_are_rejected(monkeypatch):
    # r5 point 4: no bin means no lookup; the empty sum 0 gave infinite life and
    # PASS against 25 x 3 = 75 yr.
    from digitalmodel.parametric import query

    a = _hold_out_just_inside(monkeypatch)
    with pytest.raises(ValueError, match="tension_range_bins is empty"):
        query._handle_fatigue_bins(a, {"tension_range_bins": [],
                                       "design_life_years": 25, "dff": 3})
