"""Panel inventory scanner tests.

ABOUTME: Tests for panel_inventory.py — the scanner functions that discover hull
panel meshes across GDF directories, AQWA .dat files, OrcaFlex vessel YAMLs,
and metadata-only hull directories, then assembles them into a unified
PanelCatalog. The GDF tests write five small box meshes to tmp_path, so every
panel count, vertex count and dimension is known by hand.

The GDF tests used to read specs/modules/orcawave/test-configs/geometry, which
is not in the repository, so all seven skipped on every run.
"""

from pathlib import Path

import pytest

from digitalmodel.hydrodynamics.hull_library.panel_catalog import (
    PanelCatalog,
    PanelCatalogEntry,
    PanelFormat,
)
from digitalmodel.hydrodynamics.hull_library.panel_inventory import (
    build_full_catalog,
    scan_aqwa_dat_directory,
    scan_gdf_directory,
    scan_metadata_hulls,
    scan_orcaflex_vessels,
)
from digitalmodel.hydrodynamics.hull_library.profile_schema import HullType

# ---------------------------------------------------------------------------
# Fixtures
# ---------------------------------------------------------------------------

# name -> (length, beam, draft) in metres. One file sits in a subdirectory,
# because the scanner is documented to search recursively.
_BOXES = {
    "barge_100x20x5": (100.0, 20.0, 5.0),
    "ship_200x32x12": (200.0, 32.0, 12.0),
    "spar_15x15x120": (15.0, 15.0, 120.0),
    "box_10x4x2": (10.0, 4.0, 2.0),
    "nested/pontoon_60x8x3": (60.0, 8.0, 3.0),
}


def _box_gdf(length: float, beam: float, draft: float) -> str:
    """WAMIT GDF of an open-topped box: bottom and four sides, no symmetry.

    Header (WAMIT v7 manual, section 6.1): title line, ULEN GRAV, ISX ISY,
    NPAN, then four vertices per panel. The box spans x in [0, L],
    y in [-B/2, B/2] and z in [-T, 0]: 5 panels over 8 distinct corners.
    """
    x0, x1, y0, y1, z0, z1 = 0.0, length, -beam / 2, beam / 2, -draft, 0.0
    panels = [
        [(x0, y0, z0), (x0, y1, z0), (x1, y1, z0), (x1, y0, z0)],  # bottom
        [(x0, y0, z0), (x1, y0, z0), (x1, y0, z1), (x0, y0, z1)],  # side y0
        [(x0, y1, z0), (x0, y1, z1), (x1, y1, z1), (x1, y1, z0)],  # side y1
        [(x0, y0, z0), (x0, y0, z1), (x0, y1, z1), (x0, y1, z0)],  # end x0
        [(x1, y0, z0), (x1, y1, z0), (x1, y1, z1), (x1, y0, z1)],  # end x1
    ]
    lines = ["synthetic box", "1.0 9.80665", "0 0", str(len(panels))]
    lines += [f"{x} {y} {z}" for panel in panels for (x, y, z) in panel]
    return "\n".join(lines) + "\n"


@pytest.fixture
def gdf_dir(tmp_path: Path) -> Path:
    """A directory of five synthetic box GDF files."""
    root = tmp_path / "gdf"
    for name, dims in _BOXES.items():
        path = root / f"{name}.gdf"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(_box_gdf(*dims), encoding="utf-8")
    return root


@pytest.fixture
def orcaflex_vessel_dir(tmp_path: Path) -> Path:
    """Create a tmp directory with a minimal OrcaFlex vessel YAML."""
    vessel_yaml = tmp_path / "test_fpso.yml"
    vessel_yaml.write_text(
        "ObjectType: Vessel Type\n"
        "Name: TestFPSO\n"
        "Connection: Fixed\n"
        "Length: 200.0\n"
    )
    return tmp_path


@pytest.fixture
def metadata_hull_dir(tmp_path: Path) -> Path:
    """Create a tmp directory with fake metadata hull files."""
    (tmp_path / "hull_A.3dm").write_bytes(b"\x00" * 64)
    (tmp_path / "hull_B.xlsx").write_bytes(b"\x00" * 64)
    return tmp_path


# ---------------------------------------------------------------------------
# GDF scanner tests
# ---------------------------------------------------------------------------


class TestScanGdfDirectory:
    """Tests for scan_gdf_directory."""

    def test_scan_gdf_directory_with_real_file(self, gdf_dir: Path) -> None:
        """A box GDF yields its panel and distinct-vertex counts: 5 and 8."""
        entries = scan_gdf_directory(gdf_dir, source_id="test-gdf")
        barge_entries = [e for e in entries if e.name == "barge_100x20x5"]
        assert len(barge_entries) == 1
        entry = barge_entries[0]
        assert entry.panel_count == 5
        assert entry.vertex_count == 8
        assert entry.hull_type == HullType.BARGE
        assert entry.symmetry is None

    def test_scan_gdf_directory_multiple_files(self, gdf_dir: Path) -> None:
        """All five GDF files, one in a subdirectory, are discovered."""
        entries = scan_gdf_directory(gdf_dir, source_id="test-gdf")
        assert sorted(e.name for e in entries) == sorted(
            Path(name).name for name in _BOXES
        )

    def test_scan_gdf_directory_missing_dir(self) -> None:
        """A non-existent directory should return an empty list, not raise."""
        missing = Path("/tmp/does_not_exist_panel_inv_test")
        entries = scan_gdf_directory(missing, source_id="missing")
        assert entries == []

    def test_scan_gdf_entry_has_dimensions(self, gdf_dir: Path) -> None:
        """Each entry's length, beam and draft are its bounding-box extents.

        The boxes span y in [-B/2, B/2], so a beam read from one side of the
        centreline would come out as B/2.
        """
        entries = scan_gdf_directory(gdf_dir, source_id="test-gdf")
        found = {e.name: (e.length_m, e.beam_m, e.draft_m) for e in entries}
        expected = {Path(name).name: dims for name, dims in _BOXES.items()}
        assert found == expected

    def test_gdf_entry_format_is_gdf(self, gdf_dir: Path) -> None:
        """Every entry from the GDF scanner must have panel_format GDF."""
        entries = scan_gdf_directory(gdf_dir, source_id="test-gdf")
        assert len(entries) == len(_BOXES)
        for entry in entries:
            assert entry.panel_format == PanelFormat.GDF

    def test_gdf_entries_have_source_id(self, gdf_dir: Path) -> None:
        """All GDF entries should carry the provided source_id."""
        entries = scan_gdf_directory(gdf_dir, source_id="my-source")
        assert len(entries) == len(_BOXES)
        for entry in entries:
            assert entry.source == "my-source"
            assert entry.hull_id.startswith("my-source_")


# ---------------------------------------------------------------------------
# Metadata hull scanner tests
# ---------------------------------------------------------------------------


class TestScanMetadataHulls:
    """Tests for scan_metadata_hulls."""

    def test_scan_metadata_hulls(self, metadata_hull_dir: Path) -> None:
        """Fake .3dm and .xlsx files should produce entries with no panel count."""
        entries = scan_metadata_hulls(metadata_hull_dir, source_id="meta")
        assert len(entries) == 2
        for entry in entries:
            assert entry.panel_count is None

    def test_scan_metadata_hulls_empty_dir(self, tmp_path: Path) -> None:
        """An empty directory should return an empty list."""
        entries = scan_metadata_hulls(tmp_path, source_id="empty")
        assert entries == []


# ---------------------------------------------------------------------------
# OrcaFlex vessel scanner tests
# ---------------------------------------------------------------------------


class TestScanOrcaflexVessels:
    """Tests for scan_orcaflex_vessels."""

    def test_scan_orcaflex_vessels(self, orcaflex_vessel_dir: Path) -> None:
        """A minimal OrcaFlex vessel YAML should produce an entry."""
        entries = scan_orcaflex_vessels(
            orcaflex_vessel_dir, source_id="ofx"
        )
        assert len(entries) == 1
        entry = entries[0]
        assert entry.panel_format == PanelFormat.ORCAFLEX_YAML
        assert entry.length_m == pytest.approx(200.0)

    def test_scan_orcaflex_vessels_missing_dir(self) -> None:
        """A non-existent directory should return an empty list."""
        missing = Path("/tmp/does_not_exist_orcaflex_inv_test")
        entries = scan_orcaflex_vessels(missing, source_id="missing")
        assert entries == []


# ---------------------------------------------------------------------------
# AQWA .dat scanner tests
# ---------------------------------------------------------------------------


class TestScanAqwaDatDirectory:
    """Tests for scan_aqwa_dat_directory."""

    def test_scan_aqwa_dat_directory_missing_dir(self) -> None:
        """A non-existent directory should return an empty list."""
        missing = Path("/tmp/does_not_exist_aqwa_inv_test")
        entries = scan_aqwa_dat_directory(missing, source_id="missing")
        assert entries == []


# ---------------------------------------------------------------------------
# Full catalog builder tests
# ---------------------------------------------------------------------------


class TestBuildFullCatalog:
    """Tests for build_full_catalog."""

    def test_build_full_catalog(
        self, gdf_dir: Path, tmp_path: Path
    ) -> None:
        """Catalog built from real GDF dir and empty tmp dirs should work."""
        source_config = {
            "gdf_dirs": [{"path": str(gdf_dir), "source_id": "gdf-test"}],
            "aqwa_dirs": [],
            "orcaflex_dirs": [],
            "metadata_dirs": [
                {"path": str(tmp_path), "source_id": "meta-empty"}
            ],
        }
        catalog = build_full_catalog(source_config)
        assert isinstance(catalog, PanelCatalog)
        assert len(catalog.entries) == len(_BOXES)  # the empty metadata dir adds none
        assert {e.panel_count for e in catalog.entries} == {5}

        # Hull IDs must be unique (PanelCatalog validator enforces this,
        # but verify explicitly)
        hull_ids = [e.hull_id for e in catalog.entries]
        assert len(hull_ids) == len(set(hull_ids))

    def test_hull_ids_unique_across_sources(
        self, gdf_dir: Path, orcaflex_vessel_dir: Path
    ) -> None:
        """Hull IDs from different scanners must not collide.

        Both scanners must return their entries first: five GDF boxes and
        one OrcaFlex vessel. Without these counts an empty GDF list leaves
        the single OrcaFlex ID trivially unique.
        """
        gdf_entries = scan_gdf_directory(gdf_dir, source_id="gdf")
        ofx_entries = scan_orcaflex_vessels(
            orcaflex_vessel_dir, source_id="ofx"
        )
        assert len(gdf_entries) == len(_BOXES) == 5
        assert len(ofx_entries) == 1
        all_ids = [e.hull_id for e in gdf_entries + ofx_entries]
        assert len(all_ids) == len(set(all_ids)), (
            f"Duplicate hull_ids across sources: {all_ids}"
        )

    def test_build_full_catalog_empty_config(self) -> None:
        """An empty source config should produce an empty catalog."""
        source_config = {
            "gdf_dirs": [],
            "aqwa_dirs": [],
            "orcaflex_dirs": [],
            "metadata_dirs": [],
        }
        catalog = build_full_catalog(source_config)
        assert isinstance(catalog, PanelCatalog)
        assert len(catalog.entries) == 0
