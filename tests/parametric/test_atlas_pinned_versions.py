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
    assert atlas.atlas_id == "0e7fc0b61a6f"  # envelope rejects missing Hs, grid unchanged


def test_riser_fatigue_grid_bytes_unchanged():
    """Compare both published payloads independently of the provenance index."""
    directory = ROOT / "riser_fatigue"
    previous = (directory / "691ba19d5142/grid.parquet").read_bytes()
    rebuilt = (directory / "8c59f41db2ce/grid.parquet").read_bytes()
    assert rebuilt == previous
    assert sha256(rebuilt).hexdigest() == "c96e6cc7c319e772f3625636a484f9eb092231d269affb6b26ac9319b1d28438"
    assert len(Atlas.load(ROOT, "riser_fatigue", "8c59f41db2ce").grid) == 25


def test_free_span_grid_delivery():
    """The refreshed Parquet file preserves all 7 × 5 × 4 × 5 points."""
    payload = (ROOT / "free_span/1ddb4237a416/grid.parquet").read_bytes()
    assert sha256(payload).hexdigest() == "89045c81f0d4a5f24412adaaa6c26754565123f13cce0e4d4d5e04ca189d6480"
    grid = Atlas.load(ROOT, "free_span", "1ddb4237a416").grid
    assert len(grid) == 700
    assert grid.equals(Atlas.load(ROOT, "free_span", "4e3627c10c91").grid)


def test_span_rectification_grid_delivery():
    """The refreshed Parquet file preserves all 5 × 5 points."""
    payload = (ROOT / "span_rectification/fcb6c74f8626/grid.parquet").read_bytes()
    assert sha256(payload).hexdigest() == "a4c3b7b02e82a46d7ebbc23b4305288109e80f4c4ad8f221602b3679630c3773"
    grid = Atlas.load(ROOT, "span_rectification", "fcb6c74f8626").grid
    assert len(grid) == 25
    assert grid.equals(Atlas.load(ROOT, "span_rectification", "4fe598404439").grid)
