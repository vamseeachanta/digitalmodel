"""Serve a sweep-built atlas via the parametric_query workflow (parametrics #975).

End-to-end, offline: parametrics FOWT sweep -> atlas_from_summary -> Atlas.save
-> parametric_query router. Without held-out validation the in-range verdict
escalates (#2118); out-of-range points escalate on coverage.

``atlas_from_summary`` writes no ``content_fingerprint``, so since #2746 item 13
the router refuses to serve a bridge atlas at all (stale: True). The coverage and
evidence tests stub ``_staleness`` to keep testing what they were written for;
``test_unfingerprinted_bridge_atlas_escalates_as_stale`` pins the real gate.
"""

from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.parametric import query as query_mod
from digitalmodel.parametric.query import router as parametric_query
from digitalmodel.parametrics import ParameterSweep, ParametricStudy
from digitalmodel.parametrics.atlas_bridge import atlas_from_summary
from digitalmodel.parametrics.pilots import orcaflex_fowt_watch_circle_sweep

RADII = (10.0, 15.0, 20.0)  # the cable folds from 30 m
MBR = (4.0, 5.0, 6.0)


def _save_fowt_atlas(atlas_root: Path) -> None:
    summary = orcaflex_fowt_watch_circle_sweep(
        watch_circle_radii_m=RADII, mbr_limits_m=MBR
    )
    study = ParametricStudy(
        name="orcaflex-fowt-watch-circle",
        parameters=[
            ParameterSweep(name="watch_circle_radius", values=list(RADII)),
            ParameterSweep(name="mbr_limit_m", values=list(MBR)),
        ],
    )
    atlas = atlas_from_summary(
        study,
        summary,
        "max_utilisation",
        basename="fowt_mooring",
        atlas_id="fowt-mbr-uc-test",
    )
    atlas.save(atlas_root)


def _query(atlas_root: Path, point: dict, out_dir: Path) -> dict:
    cfg = {
        "basename": "parametric_query",
        "parametric_query": {
            "atlas": "fowt_mooring",
            "atlas_root": str(atlas_root),
            "point": point,
            "policy": {"on_out_of_range": "escalate"},
            "output_dir": str(out_dir),
        },
    }
    return parametric_query(cfg)["parametric_query"]["result"]


@pytest.fixture
def no_staleness_gate(monkeypatch):
    monkeypatch.setattr(query_mod, "_staleness", lambda atlas: None)


def test_unfingerprinted_bridge_atlas_escalates_as_stale(tmp_path: Path):
    """#2746 item 13: a bridge atlas has no content fingerprint, so its build
    basis cannot be checked and the router escalates before any handler runs."""
    _save_fowt_atlas(tmp_path / "atlases")
    result = _query(
        tmp_path / "atlases",
        {"watch_circle_radius": 12.5, "mbr_limit_m": 4.5},
        tmp_path / "out",
    )
    assert result["stale"] is True
    assert result["action"] == "escalate"
    assert result["value"] is None
    assert "no content fingerprint" in result["reason"]


def test_in_range_query_without_holdout_validation_escalates(
    tmp_path: Path, no_staleness_gate
):
    """#2118: a sweep grid has no held-out validation, so its interpolation
    error is unknown and the pass/fail verdict escalates rather than reading a
    zero-width band as certainty. The interior point stays inside coverage
    (in_range True); only the evidence is missing."""
    _save_fowt_atlas(tmp_path / "atlases")
    result = _query(
        tmp_path / "atlases",
        {"watch_circle_radius": 12.5, "mbr_limit_m": 4.5},  # interpolated interior
        tmp_path / "out",
    )
    assert result["in_range"] is True
    assert result["validation_available"] is False
    assert result["action"] == "escalate"
    assert result["value"] is None
    assert "validation unavailable" in result["reason"]


def test_out_of_range_query_escalates(tmp_path: Path, no_staleness_gate):
    _save_fowt_atlas(tmp_path / "atlases")
    result = _query(
        tmp_path / "atlases",
        {"watch_circle_radius": 80.0, "mbr_limit_m": 5.0},  # beyond [10, 20]
        tmp_path / "out",
    )
    assert result["in_range"] is False
    assert "watch_circle_radius" in str(result.get("reason", ""))
