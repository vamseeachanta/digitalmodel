"""The FPSO mooring atlas cites no standard it does not apply (#4253).

The atlas response is the peak static catenary line tension under OCIMF wind
and current loads plus a mean wave-drift force. The workflow applies no
DNV-OS-E301 clause, factor or curve, so the atlas provenance names none.
The two mooring fatigue atlases do use their cited curves and keep them.
"""

from pathlib import Path

import yaml

from digitalmodel.parametric import refresh
from digitalmodel.parametric.atlas import Atlas

ROOT = Path(__file__).resolve().parents[2]
FPSO_WORKFLOW = (
    ROOT / "src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/fpso_full_workflow.py"
)


def test_fpso_workflow_applies_no_dnv_os_e301_clause():
    # The basis for an empty standards list: the response code names no E301 clause.
    assert "E301" not in FPSO_WORKFLOW.read_text(encoding="utf-8")


def test_current_fpso_atlas_cites_no_standard():
    assert refresh.STANDARDS["fpso_mooring_full"] == []
    atlas = Atlas.load(ROOT / "atlases", "fpso_mooring_full")
    assert atlas.provenance["standards"] == []
    assert not refresh.refresh_status("fpso-mooring-full")["stale"]


def test_mooring_fatigue_atlas_keeps_the_curves_it_grids():
    atlas_id = (ROOT / "atlases/mooring_fatigue/default.txt").read_text().strip()
    manifest = yaml.safe_load(
        (ROOT / "atlases/mooring_fatigue" / atlas_id / "manifest.yaml").read_text()
    )
    curves = next(axis for axis in manifest["axes"] if axis["name"] == "sn_curve")["values"]
    assert curves and all(str(c).startswith("DNVGL-OS-E301:") for c in curves)
    assert manifest["provenance"]["standards"] == [{"id": "DNVGL-OS-E301", "edition": "2018-07"}]
