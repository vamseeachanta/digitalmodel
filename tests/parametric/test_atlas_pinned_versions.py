"""Previously published atlas versions stay loadable by explicit ID (PR #2164 r1)."""

from hashlib import sha256
from itertools import product
from pathlib import Path

import pandas as pd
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


def test_rope_fatigue_stored_grid():
    """Check the published Parquet directly against the manifest's T-N law."""
    grid = pd.read_parquet(ROOT / "synthetic_rope_mooring_fatigue/84ad61c4c80f/grid.parquet")
    coordinates = set(product(
        (200, 400, 700, 1200, 2000, 3000),
        (10_000, 100_000, 1_000_000, 10_000_000),
        (5000, 10_000, 20_000, 35_000, 50_000),
    ))
    assert len(grid) == len(coordinates) == 120
    assert set(zip(grid.tension_range_kN, grid.n_cycles, grid.MBL_kN)) == coordinates
    for row in grid.itertuples(index=False):
        expected = row.n_cycles * (row.tension_range_kN / row.MBL_kN) ** 13.46 / 0.259
        assert row.damage == pytest.approx(expected, rel=1e-13, abs=0), row
