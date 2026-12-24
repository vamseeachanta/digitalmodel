"""#2746 item 13: a staleness check that cannot run escalates; it never serves.

``query._staleness`` used to return None (serve) when library drift raised,
when an atlas had no content fingerprint or workflow id, or when the
fingerprint could not be recomputed. Each path now returns a named reason, and
the router escalates with ``stale: True``.
"""

from __future__ import annotations

import math

import pandas as pd
import pytest

from digitalmodel.parametric import query, refresh
from digitalmodel.parametric.atlas import Atlas, Axis

MEASURED = {"metric": "max_rel_error", "max_rel_error": 0.0, "threshold": 0.05,
            "passes": True, "n_holdout": 8}


def _atlas(provenance, basename="synthetic"):
    return Atlas(
        basename=basename, atlas_id="0123456789ab", physics="linear",
        response="utilisation", axes=[Axis(name="x", grid=[0.0, 1.0])],
        grid=pd.DataFrame({"x": [0.0, 1.0], "utilisation": [0.1, 0.2]}),
        validation=dict(MEASURED), provenance=provenance,
    )


def _boom(*_args, **_kwargs):
    raise RuntimeError("registry unreadable")


@pytest.mark.parametrize("stored", [None, "", True, 1.5, math.nan, 0, b"ab"])
def test_missing_or_malformed_fingerprint_is_a_stale_reason(stored):
    prov = {"kind": "computed", "workflow_id": "rao-tabulation"}
    if stored is not None:
        prov["content_fingerprint"] = stored
    reason = query._staleness(_atlas(prov))
    assert reason is not None and "content fingerprint" in reason


def test_missing_workflow_id_is_a_stale_reason():
    reason = query._staleness(_atlas({"kind": "computed", "content_fingerprint": "ab" * 32}))
    assert reason is not None and "workflow id" in reason


def test_fingerprint_recompute_failure_is_a_stale_reason(monkeypatch):
    monkeypatch.setattr(refresh, "content_fingerprint", _boom)
    prov = {"kind": "computed", "workflow_id": "rao-tabulation",
            "content_fingerprint": "ab" * 32}
    reason = query._staleness(_atlas(prov))
    assert reason is not None and "registry unreadable" in reason


def test_library_drift_failure_is_a_stale_reason(monkeypatch):
    monkeypatch.setattr(refresh, "library_drift", _boom)
    reason = query._staleness(_atlas({"kind": "library"}))
    assert reason is not None and "registry unreadable" in reason


def test_operability_atlas_uses_its_own_fingerprint(monkeypatch):
    pytest.importorskip("pyarrow")
    from digitalmodel.drilling_riser import operability_atlas as oa

    atlas = Atlas.load(refresh.DEFAULT_ATLAS_ROOT, "drilling_riser_operability")
    assert "workflow_id" not in atlas.provenance
    assert query._staleness(atlas) is None  # committed atlas matches its basis
    atlas.provenance["content_fingerprint"] = "deadbeef" * 8
    assert "stale" in query._staleness(atlas)
    monkeypatch.setattr(oa, "content_fingerprint", _boom)
    assert "registry unreadable" in query._staleness(atlas)


def _derived_atlas(monkeypatch, fn):
    from digitalmodel.parametric import atlas as atlas_mod

    monkeypatch.setitem(atlas_mod.DERIVED_TRANSFORMS, "probe_2746", fn)
    axis = Axis(name="x", grid=[0.0, 1.0], derived={"fn": "probe_2746", "inputs": ["a"]})
    validation = {**MEASURED, "max_rel_error": 0.01,
                  "local_error_map": {"": {"x": [0.002]}}}
    return Atlas(
        basename="synthetic", atlas_id="0123456789ab", physics="linear",
        response="utilisation", axes=[axis],
        grid=pd.DataFrame({"x": [0.0, 1.0], "utilisation": [0.1, 0.2]}),
        validation=validation, provenance={},
    )


def _divide(a):
    return 1.0 / a


def test_local_error_raises_when_the_derived_transform_fails(monkeypatch):
    atlas = _derived_atlas(monkeypatch, _divide)
    assert atlas.local_error({"a": 2.0}) == 0.002
    with pytest.raises(ZeroDivisionError):
        atlas.local_error({"a": 0.0})  # a bug, not a miss: never the global error


def test_local_error_missing_derived_input_falls_back_to_global(monkeypatch):
    atlas = _derived_atlas(monkeypatch, _divide)
    assert atlas.local_error({}) == 0.01


def _routed(tmp_path, monkeypatch, provenance):
    pytest.importorskip("pyarrow")
    root = _atlas(provenance).save(tmp_path / "atlases").parent.parent
    monkeypatch.setitem(query._HANDLERS, "synthetic", query._handle_utilisation)
    cfg = {"parametric_query": {"atlas": "synthetic", "atlas_root": str(root),
                                "point": {"x": 0.5}, "output_dir": str(tmp_path / "out")}}
    result = query.router(cfg)["parametric_query"]["result"]
    assert result.get("stale") is True, result
    assert result["action"] == "escalate"
    assert result["in_range"] is False and result["value"] is None
    assert "screening_status" not in result
    return result


def test_router_escalates_an_atlas_without_fingerprint(tmp_path, monkeypatch):
    result = _routed(tmp_path, monkeypatch, {"kind": "computed"})
    assert "content fingerprint" in result["reason"]


def test_router_escalates_when_the_recompute_raises(tmp_path, monkeypatch):
    monkeypatch.setattr(refresh, "content_fingerprint", _boom)
    result = _routed(tmp_path, monkeypatch, {"kind": "computed", "workflow_id": "rao-tabulation",
                                             "content_fingerprint": "ab" * 32})
    assert "registry unreadable" in result["reason"]
