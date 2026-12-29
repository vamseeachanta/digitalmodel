"""Previously published atlas versions stay loadable by explicit ID (PR #2164 r1)."""

from hashlib import sha256
from pathlib import Path

import pytest

from digitalmodel.parametric.atlas import Atlas

ROOT = Path(__file__).resolve().parents[2] / "atlases"


@pytest.mark.parametrize("atlas_id", ["229487678a1a", "bcc370f46b9c", "5088068026b4", "23440a4a34b0", "3a9ccd6af6ff",
                                      "39a6b4fd6ec8", "a7739652198d", "dd1501725780", "b7a99ac18d24",
                                      "f73ddf45c883", "4975e1e8ebec", "65585be43470", "50874776b1cd", "52cce70ba717",
                                      "8311a131e044"])
def test_drilling_riser_operability_versions_load(atlas_id):
    atlas = Atlas.load(ROOT, "drilling_riser_operability", atlas_id)
    assert atlas.atlas_id == atlas_id


def test_default_points_at_current_version():
    atlas = Atlas.load(ROOT, "drilling_riser_operability")
    assert atlas.atlas_id == "f6477a8788c1"  # Full-precision station utilisation (FIX 059).


def test_riser_fatigue_grid_bytes_unchanged():
    """Compare both published payloads independently of the provenance index."""
    directory = ROOT / "riser_fatigue"
    previous = (directory / "691ba19d5142/grid.parquet").read_bytes()
    rebuilt = (directory / "8c59f41db2ce/grid.parquet").read_bytes()
    assert rebuilt == previous
    assert sha256(rebuilt).hexdigest() == "c96e6cc7c319e772f3625636a484f9eb092231d269affb6b26ac9319b1d28438"
    assert len(Atlas.load(ROOT, "riser_fatigue", "8c59f41db2ce").grid) == 25
