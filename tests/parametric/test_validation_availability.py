"""Unavailable atlas validation is distinct from a measured zero error (#2118).

``Atlas.max_rel_error`` used to default absent validation to 0.0, so an atlas
with no held-out recomputation read exactly like one whose held-out error is
zero; it now returns NaN. ``Atlas.validation_available`` classifies the evidence instead: it is true only
when the generator's ``max_rel_error`` metric, a finite non-negative error and a
positive integer held-out count are all present. Availability means evidence
exists, not that validation passed. The catalog reports unavailable error as
``unavailable`` and keeps a measured zero numeric.
"""

from __future__ import annotations

import copy
import json
import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.parametric.atlas import Atlas, Axis
from digitalmodel.parametric.catalog import _summarize, build_catalog, render_markdown

MEASURED = {"metric": "max_rel_error", "max_rel_error": 0.0, "threshold": 0.05,
            "passes": True, "n_holdout": 8}


def _atlas(validation, provenance=None):
    return Atlas(
        basename="synthetic", atlas_id="0123456789ab", physics="linear",
        response="value", axes=[Axis(name="x", grid=[0.0, 1.0])],
        grid=pd.DataFrame({"x": [0.0, 1.0], "value": [1.0, 2.0]}),
        validation=validation,
        provenance=provenance if provenance is not None else {"kind": "computed"},
    )


def _with(**changes):
    record = dict(MEASURED)
    for key, value in changes.items():
        if value is _DROP:
            record.pop(key)
        else:
            record[key] = value
    return record


_DROP = object()


def test_measured_zero_with_holdout_evidence_is_available():
    atlas = _atlas(dict(MEASURED))
    assert atlas.validation_available is True
    assert atlas.validation_unavailable_reason is None


def test_measured_error_above_threshold_is_still_available():
    atlas = _atlas(_with(max_rel_error=0.2, passes=False))
    assert atlas.validation_available is True  # evidence exists; it failed
    assert atlas.validation["passes"] is False


def test_numpy_scalars_from_a_generator_are_accepted():
    atlas = _atlas(_with(max_rel_error=np.float64(0.01), n_holdout=np.int64(4)))
    assert atlas.validation_available is True


@pytest.mark.parametrize("validation", [
    {},  # absent validation
    {"max_rel_error": 0.0},  # bare zero, no metric, no holdout
    {"kind": "library", "note": "no held-out recomputation"},
], ids=["absent", "bare-zero", "library-note"])
def test_records_without_evidence_are_unavailable(validation):
    atlas = _atlas(validation)
    assert atlas.validation_available is False
    assert atlas.validation_unavailable_reason


@pytest.mark.parametrize("changes", [
    {"metric": None},
    {"metric": _DROP},
    {"metric": "rmse"},
    {"n_holdout": _DROP},
    {"n_holdout": None},
    {"n_holdout": 0},
    {"n_holdout": -3},
    {"n_holdout": True},
    {"n_holdout": 4.0},
    {"n_holdout": "8"},
    {"max_rel_error": _DROP},
    {"max_rel_error": None},
    {"max_rel_error": -0.01},
    {"max_rel_error": False},
    {"max_rel_error": "0.0"},
    {"max_rel_error": math.nan},
    {"max_rel_error": math.inf},
    {"status": "unavailable"},
], ids=lambda c: "-".join(f"{k}={'drop' if v is _DROP else v!r}" for k, v in c.items()))
def test_incomplete_or_invalid_evidence_is_unavailable(changes):
    atlas = _atlas(_with(**changes))
    assert atlas.validation_available is False
    assert atlas.validation_unavailable_reason


def test_explicit_unavailable_status_overrides_numeric_fields():
    atlas = _atlas(_with(status="unavailable"))
    assert atlas.validation_available is False
    assert "status" in atlas.validation_unavailable_reason


def test_getter_reports_unknown_not_zero_without_evidence():
    # #2118 serving slice: absent evidence is NaN (unknown), never 0.0.
    assert math.isnan(_atlas({}).max_rel_error)
    assert math.isnan(_atlas({"max_rel_error": 0.0}).max_rel_error)
    assert _atlas(dict(MEASURED)).max_rel_error == 0.0
    assert math.isnan(_atlas({}).local_error({"x": 0.5}))


# --- catalog -----------------------------------------------------------------

def test_catalog_does_not_display_a_bare_zero_as_measured():
    validation = {"max_rel_error": 0.0}
    row = _summarize(_atlas(validation))
    assert row["max_err"] == "unavailable"
    assert row["validation_available"] is False
    assert row["validation_reason"]
    assert validation == {"max_rel_error": 0.0}  # input not mutated


def test_catalog_keeps_a_measured_zero_numeric():
    validation = dict(MEASURED)
    original = copy.deepcopy(validation)
    row = _summarize(_atlas(validation))
    assert row["max_err"] == "0.000"
    assert row["validation_available"] is True
    assert row["validation_reason"] == ""
    assert validation == original


def test_catalog_library_reports_unavailable_and_keeps_kind_and_provenance():
    provenance = {"kind": "library",
                  "solver": {"name": "OrcaFlex", "version": "11", "licensed": False}}
    row = _summarize(_atlas({"kind": "library", "note": "x"}, provenance))
    assert row["kind"] == "library"
    assert row["max_err"] == "unavailable"
    assert "STUB" in row["provenance"]


def test_every_committed_atlas_is_classified():
    rows = build_catalog()
    for row in rows:
        assert isinstance(row["validation_available"], bool)
        if row["validation_available"]:
            assert row["validation_reason"] == ""
            assert math.isfinite(float(row["max_err"]))
        else:
            assert row["validation_reason"]
            assert row["max_err"] == "unavailable"
    # every library has no held-out recomputation; every computed atlas has it
    assert {r["atlas"] for r in rows if not r["validation_available"]} == {
        r["atlas"] for r in rows if r["kind"] == "library"}


def test_rendered_catalog_shows_unavailable():
    md = render_markdown(build_catalog())
    assert "| unavailable |" in md


@pytest.mark.parametrize("validation", [None, ["unavailable"]], ids=["null", "list"])
def test_non_mapping_validation_is_unavailable(validation):
    atlas = _atlas(validation)
    assert atlas.validation_available is False
    assert atlas.validation_unavailable_reason == "validation record is not a mapping"


@pytest.mark.parametrize("field", ["max_rel_error", "n_holdout"])
@pytest.mark.parametrize("value", [np.timedelta64(1, "D"), np.datetime64("2026-01-01")],
                         ids=["duration", "datetime"])
def test_time_scalars_are_not_validation_numbers(field, value):
    atlas = _atlas(_with(**{field: value}))
    assert atlas.validation_available is False
    assert field in atlas.validation_unavailable_reason
    assert _summarize(atlas)["max_err"] == "unavailable"


def test_error_too_large_for_float_is_unavailable():
    atlas = _atlas(_with(max_rel_error=10**309))
    assert atlas.validation_available is False
    assert "max_rel_error" in atlas.validation_unavailable_reason
    assert _summarize(atlas)["max_err"] == "unavailable"


@pytest.mark.parametrize("kind", ["computed", "library"])
@pytest.mark.parametrize("validation", [None, ["unavailable"], _with(max_rel_error=10**309)],
                         ids=["null", "list", "oversized-error"])
def test_catalog_keeps_other_rows_when_one_validation_record_is_unavailable(
    tmp_path, kind, validation,
):
    for name in ["a_valid", "b_unavailable", "c_valid"]:
        atlas = _atlas(dict(MEASURED))
        atlas.basename = name
        if name == "b_unavailable":
            atlas.provenance = {
                "kind": kind,
                "code_version": "synthetic",
                "solver": {"name": "synthetic", "version": "1", "licensed": False},
            }
        out = atlas.save(tmp_path)
        if name == "b_unavailable":
            (out / "validation.json").write_text(json.dumps(validation), encoding="utf-8")

    rows = build_catalog(tmp_path)
    assert [row["atlas"] for row in rows] == ["a_valid", "b_unavailable", "c_valid"]
    assert [row["max_err"] for row in rows] == ["0.000", "unavailable", "0.000"]
    bad = rows[1]
    assert bad["kind"] == kind
    assert bad["validation_available"] is False
    assert bad["validation_reason"]
    if kind == "library":
        assert bad["provenance"] == "synthetic 1 (STUB)"
    else:
        assert bad["provenance"].startswith("synthetic")
    md = render_markdown(rows)
    assert md.count("| unavailable |") == 1
    assert "a_valid" in md and "c_valid" in md


def test_negative_error_is_rejected_before_float_underflow():
    error = np.nextafter(np.longdouble(0), np.longdouble(-1))
    assert error < 0
    atlas = _atlas(_with(max_rel_error=error))
    assert atlas.validation_available is False
    assert "max_rel_error" in atlas.validation_unavailable_reason


# --- serving (query and screening callers) -----------------------------------

from digitalmodel.parametric import query as q  # noqa: E402


@pytest.mark.parametrize("validation", [{}, {"max_rel_error": 0.0}],
                         ids=["absent", "bare-zero"])
def test_value_query_omits_band_without_evidence(validation):
    result = q._handle_value(_atlas(validation), {"x": 0.5})
    assert result["value"] == pytest.approx(1.5)
    assert result["in_range"] is True
    assert result["confidence"]["band"] is None
    assert "validation unavailable" in result["confidence"]["basis"]
    assert result["validation_available"] is False


def test_value_query_keeps_measured_zero_band():
    result = q._handle_value(_atlas(dict(MEASURED)), {"x": 0.5})
    assert result["confidence"]["band"] == pytest.approx([1.5, 1.5])
    assert result["validation_available"] is True


@pytest.mark.parametrize("handler,point", [
    (q._handle_utilisation, {"x": 0.5}),
    (q._handle_capacity_demand, {"x": 0.5, "demand_kN": 1.0, "factor_of_safety": 1.0}),
    (q._handle_annual_damage, {"x": 0.5, "design_life_years": 20, "dff": 3}),
    (q._handle_fatigue_bins, {"x": 0.5, "design_life_years": 20, "dff": 3,
                              "tension_range_kN": 1.0, "n_cycles": 1}),
], ids=["utilisation", "capacity", "annual_damage", "fatigue_bins"])
def test_screening_verdicts_escalate_without_evidence(handler, point):
    result = handler(_atlas({}), point)
    assert result["action"] == "escalate"
    assert result["value"] is None
    assert "validation unavailable" in result["reason"]
    # Missing evidence is not missing coverage: x = 0.5 is inside the grid.
    assert result["in_range"] is True
    assert result["validation_available"] is False
    assert result["disclaimer"] == q.EVIDENCE_DISCLAIMER != q.ESCALATE_DISCLAIMER
    measured = handler(_atlas(dict(MEASURED)), point)
    assert "action" not in measured
    assert measured["screening_status"] in {"pass", "fail"}


def test_bridge_atlas_is_unavailable_and_saves_without_a_zero(tmp_path):
    from types import SimpleNamespace

    from digitalmodel.parametrics import ParameterSweep, ParametricStudy
    from digitalmodel.parametrics.atlas_bridge import atlas_from_summary

    study = ParametricStudy(name="synthetic", parameters=[
        ParameterSweep(name="x", values=[0.0, 1.0])])
    frame = pd.DataFrame({"x": [0.0, 1.0], "metric": [1.0, 2.0],
                          "status": ["completed", "completed"]})
    atlas = atlas_from_summary(
        study, SimpleNamespace(to_dataframe=lambda: frame), "metric",
        basename="synthetic", atlas_id="bridge-2118")
    assert atlas.validation_available is False
    assert math.isnan(atlas.max_rel_error)
    reloaded = Atlas.load(atlas.save(tmp_path).parent.parent, "synthetic")
    assert reloaded.validation_available is False
    assert reloaded.validation["max_rel_error"] is None


# --- router policies: missing evidence vs missing coverage -------------------


def _routed(tmp_path, monkeypatch, validation, x, policy):
    atlas = _atlas(validation)
    root = atlas.save(tmp_path / "atlases").parent.parent
    monkeypatch.setitem(q._HANDLERS, "synthetic", q._handle_utilisation)
    monkeypatch.setattr(q, "_staleness", lambda atlas: None)  # unfingerprinted fixture (#2746)
    cfg = {"parametric_query": {"atlas": "synthetic", "atlas_root": str(root),
                                "point": {"x": x}, "output_dir": str(tmp_path / "out"),
                                "policy": {"on_out_of_range": policy}}}
    return q.router(cfg)["parametric_query"]["result"]


@pytest.mark.parametrize("policy", ["escalate", "error"])
def test_router_withholds_verdict_inside_coverage_under_both_policies(tmp_path, monkeypatch, policy):
    result = _routed(tmp_path, monkeypatch, {}, 0.5, policy)
    assert result["in_range"] is True
    assert result["validation_available"] is False
    assert result["value"] is None and result["action"] == "escalate"
    assert "screening_status" not in result
    assert result["disclaimer"] == q.EVIDENCE_DISCLAIMER


def test_router_outside_coverage_keeps_its_policy(tmp_path, monkeypatch):
    result = _routed(tmp_path, monkeypatch, {}, 5.0, "escalate")
    assert result["in_range"] is False
    assert result["disclaimer"] == q.ESCALATE_DISCLAIMER
    with pytest.raises(ValueError, match="out of range"):
        _routed(tmp_path, monkeypatch, {}, 5.0, "error")


# --- drilling riser operability screen ----------------------------------------


def test_riser_screen_without_evidence_keeps_coverage(monkeypatch):
    from digitalmodel.drilling_riser import operability_atlas as oa
    from digitalmodel.drilling_riser import operability_screening as screening

    real = Atlas.load(oa.REPO_ROOT / "atlases", oa.BASENAME)
    unvalidated = copy.copy(real)
    unvalidated.validation = {}
    assert unvalidated.validation_unavailable_reason
    monkeypatch.setattr(screening, "_atlas", lambda root: unvalidated)
    s = screening.screen_operability("rsu_a__drilling", 0.0, 0.0)
    assert s.light == screening.ESCALATE
    assert s.in_range is True
    assert s.governing_utilisation is None
    assert "held-out validation unavailable" in s.reason
    # Outside the grid the coverage flag is still False.
    off = screening.screen_operability("rsu_a__drilling", 99.0, 0.5)
    assert off.in_range is False and off.light == screening.ESCALATE


# --- zero capacity at an in-grid point (#5744 review round 3) ------------------


def _capacity_atlas(validation):
    """Linear capacity sweep [0, 1] kN at x = [0, 1]: x = 0 is in the grid with zero capacity."""
    return Atlas(
        basename="synthetic_capacity", atlas_id="0123456789ac", physics="linear",
        response="capacity_kN", axes=[Axis(name="x", grid=[0.0, 1.0])],
        grid=pd.DataFrame({"x": [0.0, 1.0], "capacity_kN": [0.0, 1.0]}),
        validation=validation, provenance={"kind": "computed"},
    )


def _routed_capacity(tmp_path, monkeypatch, validation, policy):
    root = _capacity_atlas(validation).save(tmp_path / "atlases").parent.parent
    monkeypatch.setitem(q._HANDLERS, "synthetic_capacity", q._handle_capacity_demand)
    monkeypatch.setattr(q, "_staleness", lambda atlas: None)  # unfingerprinted fixture (#2746)
    cfg = {"parametric_query": {"atlas": "synthetic_capacity", "atlas_root": str(root),
                                "point": {"x": 0.0, "demand_kN": 1.0, "factor_of_safety": 1.0},
                                "output_dir": str(tmp_path / "out"),
                                "policy": {"on_out_of_range": policy}}}
    return q.router(cfg)["parametric_query"]["result"]


@pytest.mark.parametrize("policy", ["escalate", "error"])
def test_zero_capacity_without_evidence_stays_inside_coverage(tmp_path, monkeypatch, policy):
    result = _routed_capacity(tmp_path, monkeypatch, {}, policy)
    assert result["in_range"] is True
    assert result["validation_available"] is False
    assert result["value"] is None and result["action"] == "escalate"
    assert "screening_status" not in result
    assert "validation unavailable" in result["reason"]
    assert result["disclaimer"] == q.EVIDENCE_DISCLAIMER


@pytest.mark.parametrize("policy", ["escalate", "error"])
def test_zero_capacity_with_evidence_stays_inside_coverage(tmp_path, monkeypatch, policy):
    result = _routed_capacity(tmp_path, monkeypatch, dict(MEASURED), policy)
    assert result["in_range"] is True
    assert result["validation_available"] is True
    assert result["value"] is None and result["action"] == "escalate"
    assert "screening_status" not in result
    assert "not positive inside the atlas coverage" in result["reason"]
    assert result["disclaimer"] == q.WITHHELD_DISCLAIMER != q.ESCALATE_DISCLAIMER


def test_positive_capacity_in_grid_still_gives_a_verdict():
    result = q._handle_capacity_demand(_capacity_atlas(dict(MEASURED)), {"x": 1.0, "demand_kN": 0.5, "factor_of_safety": 1.0})
    assert result["in_range"] is True
    assert result["screening_status"] == "pass"
    assert result["value"] == pytest.approx(0.5)


# --- #5744 after-merge read: evidence classification before local errors -----
# Grid x = [0, 1], value = [1, 2]: the midpoint gives (1 + 2) / 2 = 1.5.

_SCREENING = [
    (q._handle_utilisation, {"x": 0.5}),
    (q._handle_capacity_demand, {"x": 0.5, "demand_kN": 1.0, "factor_of_safety": 1.0}),
    (q._handle_annual_damage, {"x": 0.5, "design_life_years": 20, "dff": 3}),
    (q._handle_fatigue_bins, {"x": 0.5, "design_life_years": 20, "dff": 3,
                              "tension_range_kN": 1.0, "n_cycles": 1}),
]
_SCREENING_IDS = ["utilisation", "capacity", "annual_damage", "fatigue_bins"]

# Records that hold no evidence and must not consult local errors (r6 points 1, 2).
_WITHHELD = {
    "null": None,
    "list": ["unavailable"],
    "status": _with(status="unavailable"),
    "status-defined-map": {**_with(status="unavailable"),
                           "local_error_map": {"": {"x": [0.0]}}},
    "status-undefined-map": {**_with(status="unavailable"),
                             "local_error_map": {"": {"x": [None]}}},
    "status-all-undefined": _with(status="unavailable", undefined_errors=8),
    "status-only-fields": {"status": "unavailable", "metric": "max_rel_error"},
    "status-nan-numpy": _with(status="unavailable", max_rel_error=math.nan,
                              n_holdout=np.int64(8)),
}


@pytest.mark.parametrize("validation", list(_WITHHELD.values()), ids=list(_WITHHELD))
def test_value_query_without_evidence_keeps_value_and_coverage(validation):
    result = q._handle_value(_atlas(copy.deepcopy(validation)), {"x": 0.5})
    assert result["value"] == pytest.approx(1.5)
    assert result["in_range"] is True
    assert result["confidence"]["band"] is None
    assert result["validation_available"] is False


@pytest.mark.parametrize("validation", list(_WITHHELD.values()), ids=list(_WITHHELD))
@pytest.mark.parametrize("handler,point", _SCREENING, ids=_SCREENING_IDS)
def test_screening_without_evidence_withholds_inside_coverage(handler, point, validation):
    result = handler(_atlas(copy.deepcopy(validation)), point)
    assert result["in_range"] is True
    assert result["validation_available"] is False
    assert result["value"] is None and result["action"] == "escalate"
    assert "screening_status" not in result
    assert result["disclaimer"] == q.EVIDENCE_DISCLAIMER


# Generator records with no scored sample keep main's unbounded fallback (#2122).
_UNSCORED = {
    "all-undefined": _with(undefined_errors=8),
    "all-undefined-numpy": _with(n_holdout=np.int64(8), undefined_errors=np.int64(8)),
    "no-holdout": _with(n_holdout=0),
    "nan-error": _with(max_rel_error=math.nan),
}


@pytest.mark.parametrize("validation", list(_UNSCORED.values()), ids=list(_UNSCORED))
@pytest.mark.parametrize("handler,point", [(q._handle_value, {"x": 0.5}), *_SCREENING],
                         ids=["value", *_SCREENING_IDS])
def test_unscored_generator_record_still_escalates(handler, point, validation):
    atlas = _atlas(copy.deepcopy(validation))
    assert atlas.local_error({"x": 0.5}) == math.inf
    result = handler(atlas, point)
    assert result["in_range"] is False and result["action"] == "escalate"
    assert "undefined" in result["reason"]
    assert "screening_status" not in result


def _routed_record(tmp_path, monkeypatch, record, handler, point, policy):
    """Route a query through an atlas whose validation.json holds ``record``."""
    atlas = _atlas(dict(MEASURED))
    out = atlas.save(tmp_path / "atlases")
    (out / "validation.json").write_text(json.dumps(record), encoding="utf-8")
    monkeypatch.setitem(q._HANDLERS, "synthetic", handler)
    monkeypatch.setattr(q, "_staleness", lambda atlas: None)  # unfingerprinted fixture (#2746)
    cfg = {"parametric_query": {"atlas": "synthetic", "atlas_root": str(out.parent.parent),
                                "point": point, "output_dir": str(tmp_path / "out"),
                                "policy": {"on_out_of_range": policy}}}
    return q.router(cfg)["parametric_query"]["result"]


_ROUTED = {"null": None, "list": ["unavailable"], "status": _with(status="unavailable"),
           "status-defined-map": {**_with(status="unavailable"),
                                  "local_error_map": {"": {"x": [0.0]}}}}


@pytest.mark.parametrize("policy", ["escalate", "error"])
@pytest.mark.parametrize("record", list(_ROUTED.values()), ids=list(_ROUTED))
@pytest.mark.parametrize("handler,point", [(q._handle_value, {"x": 0.5}), *_SCREENING],
                         ids=["value", *_SCREENING_IDS])
def test_router_keeps_coverage_for_records_without_evidence(
    tmp_path, monkeypatch, handler, point, record, policy,
):
    result = _routed_record(tmp_path, monkeypatch, record, handler, point, policy)
    assert result["in_range"] is True
    assert result["validation_available"] is False
    if handler is q._handle_value:
        assert result["value"] == pytest.approx(1.5)
        assert result["confidence"]["band"] is None
    else:
        assert result["value"] is None and "screening_status" not in result
        assert result["disclaimer"] == q.EVIDENCE_DISCLAIMER


@pytest.mark.parametrize("handler,point", [(q._handle_value, {"x": 0.5}), *_SCREENING],
                         ids=["value", *_SCREENING_IDS])
def test_router_still_escalates_unscored_generator_record(tmp_path, monkeypatch, handler, point):
    record = _with(undefined_errors=8)
    result = _routed_record(tmp_path, monkeypatch, record, handler, point, "escalate")
    assert result["in_range"] is False and "undefined" in result["reason"]
    with pytest.raises(ValueError, match="out of range"):
        _routed_record(tmp_path, monkeypatch, record, handler, point, "error")