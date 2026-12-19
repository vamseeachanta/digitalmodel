"""The current FOWT atlas records the wind-cable standard it is built against (#3286)."""

from pathlib import Path

from digitalmodel.parametric import refresh
from digitalmodel.parametric.atlas import Atlas

ROOT = Path(__file__).resolve().parents[2]


def test_current_fowt_atlas_uses_wind_cable_scope_reference():
    expected = [{"id": "DNV-ST-0359", "edition": "2025-12"}]
    assert refresh.STANDARDS["fowt_mooring"] == expected
    atlas = Atlas.load(ROOT / "atlases", "fowt_mooring")
    assert atlas.provenance["standards"] == expected
    assert not refresh.refresh_status("fowt-mooring")["stale"]
