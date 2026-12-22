"""HL-24 of the fail-open audit #4979: orchestration glue reported partial success.

ABOUTME: Each test reproduces one path the finding names. Before the fix a
failed mesh refinement, a raising RAO registry, a failed database save and
skipped panel files each left only a log line beside a normal result.
"""

from __future__ import annotations

from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics import capytaine as capytaine_package
from digitalmodel.hydrodynamics.hull_library import analysis_setup
from digitalmodel.hydrodynamics.hull_library import catalog as catalog_module
from digitalmodel.hydrodynamics.hull_library import mesh_refiner
from digitalmodel.hydrodynamics.hull_library import panel_inventory
from digitalmodel.hydrodynamics.hull_library import rao_database
from digitalmodel.hydrodynamics.hull_library.analysis_setup import (
    HullAnalysisInput,
    _attempt_mesh_pipeline,
    setup_hull_analysis,
)
from digitalmodel.hydrodynamics.hull_library.panel_catalog import (
    PanelCatalogEntry,
    PanelFormat,
)
from digitalmodel.hydrodynamics.hull_library.parametric_form import (
    MonohullFormParameters,
    generate_profile,
)
from digitalmodel.hydrodynamics.hull_library.parametric_hull import ParametricRange
from digitalmodel.hydrodynamics.hull_library.profile_schema import (
    HullProfile,
    HullStation,
    HullType,
)
from digitalmodel.hydrodynamics.parametric_hull_analysis.models import SweepConfig
from digitalmodel.hydrodynamics.parametric_hull_analysis.sweep import (
    run_parametric_sweep,
)


def _box() -> HullProfile:
    return HullProfile(
        name="box",
        hull_type=HullType.BARGE,
        stations=[
            HullStation(x_position=x, waterline_offsets=[(0, 5), (10, 5)])
            for x in (0, 50, 100)
        ],
        length_bp=100,
        beam=10,
        draft=5,
        depth=10,
        source="hl24 synthetic",
    )


@pytest.fixture
def panel_match(monkeypatch):
    """A match whose catalog entry carries a panel mesh and a usable profile."""

    class _Catalog:
        def get_hull(self, hull_id):
            return SimpleNamespace(profile=_box())

    monkeypatch.setattr(catalog_module, "HullCatalog", _Catalog)
    entry = PanelCatalogEntry(
        hull_id="box",
        hull_type=HullType.BARGE,
        name="box",
        source="hl24",
        panel_format=PanelFormat.GDF,
        file_path="box.gdf",
    )
    return SimpleNamespace(hull_id="box", matched_entry=entry)


def _input(levels: int) -> HullAnalysisInput:
    return HullAnalysisInput(
        loa_m=100.0, beam_m=10.0, draft_m=5.0, mesh_refinement_levels=levels
    )


def test_hl24_failed_refinement_is_reported(panel_match, monkeypatch):
    def broken(mesh, levels):
        raise RuntimeError("subdivision failed")

    monkeypatch.setattr(mesh_refiner, "refine_mesh", broken)
    quality = _attempt_mesh_pipeline(panel_match, _input(1))
    # Metrics of the unrefined mesh are still returned, but say so.
    assert quality is not None
    assert quality["refinement_levels_requested"] == 1
    assert quality["refinement_applied"] is False
    assert quality["refinement_error"] == "RuntimeError: subdivision failed"


def test_hl24_refinement_and_scale_check_reported_when_they_run(panel_match):
    refined = _attempt_mesh_pipeline(panel_match, _input(1))
    assert refined["refinement_applied"] is True
    assert refined["refinement_error"] is None
    # The scale check was computed and thrown away; it is now carried.
    assert refined["bounding_box_ok"] is refined["scale_validation"]["bounding_box_ok"]
    assert "bounding_box_ok" in refined["scale_validation"]

    unrefined = _attempt_mesh_pipeline(panel_match, _input(0))
    assert unrefined["refinement_levels_requested"] == 0
    assert unrefined["refinement_applied"] is False
    assert unrefined["refinement_error"] is None
    # One subdivision level gives four panels for each one.
    assert refined["panel_count"] == 4 * unrefined["panel_count"]


def test_hl24_registry_error_is_lookup_failed_not_not_found(tmp_path, monkeypatch):
    from digitalmodel.hydrodynamics.hull_library import rao_registry

    class _Broken:
        def __init__(self, directory):
            raise ValueError("index integrity check failed")

    monkeypatch.setattr(rao_registry, "RaoRegistry", _Broken)
    raos = tmp_path / "raos"
    raos.mkdir()
    available, data, error = analysis_setup._attempt_rao_lookup("BOX-50", 2.0, raos)
    assert (available, data) == (False, None)
    assert error == "RAO lookup failed for BOX-50: ValueError: index integrity check failed"

    result = setup_hull_analysis(
        HullAnalysisInput(loa_m=50.0, beam_m=12.0, draft_m=2.0), raos_dir=raos
    )
    assert result.rao_available is False
    assert result.rao_status == "LOOKUP_FAILED"
    assert "index integrity check failed" in result.rao_reason
    assert result.summary["rao_status"] == "LOOKUP_FAILED"


def test_hl24_empty_registry_stays_not_found(tmp_path):
    raos = tmp_path / "raos"
    raos.mkdir()
    assert analysis_setup._attempt_rao_lookup("BOX-50", 2.0, raos) == (False, None, None)
    result = setup_hull_analysis(
        HullAnalysisInput(loa_m=50.0, beam_m=12.0, draft_m=2.0), raos_dir=raos
    )
    assert result.rao_status == "NOT_FOUND"
    assert result.rao_reason is None


@pytest.fixture
def without_solver(monkeypatch):
    def rao(result):
        return SimpleNamespace(
            omegas=np.array([0.5, 1.0]), headings=np.array([np.pi]),
            rao_amplitude=np.ones((2, 1, 6)), rao_phase=np.zeros((2, 1, 6)),
            dof_names=["Surge", "Sway", "Heave", "Roll", "Pitch", "Yaw"])

    monkeypatch.setattr(capytaine_package, "run_bem_analysis", lambda *a, **k: object())
    monkeypatch.setattr(capytaine_package, "compute_rao", rao)


def _sweep_inputs():
    from digitalmodel.hydrodynamics.hull_library import HullCatalog

    catalog = HullCatalog()
    catalog.register_hull(generate_profile(MonohullFormParameters(
        length_bp=50.0, beam=7.5, draft=3.0, depth=5.0, cb=4 / 9, wigley=True,
        parallel_midbody_fraction=0, bilge_radius_fraction=0), name="wigley"))
    config = SweepConfig(
        base_hull_id="wigley", target_panels=300, water_depth=200.0,
        ranges={"length_scale": ParametricRange(min=1.0, max=1.0, steps=1)})
    return config, catalog


def test_hl24_requested_database_save_failure_raises(without_solver, tmp_path, monkeypatch):
    def broken(self, path):
        raise PermissionError("read-only file system")

    monkeypatch.setattr(rao_database.RAODatabase, "save_to_disk", broken)
    config, catalog = _sweep_inputs()
    with pytest.raises(OSError, match="Could not save the RAO database.*read-only"):
        run_parametric_sweep(config, catalog, tmp_path)


def test_hl24_requested_database_save_is_written(without_solver, tmp_path):
    config, catalog = _sweep_inputs()
    results, _ = run_parametric_sweep(config, catalog, tmp_path)
    assert len(results) == 1
    assert (tmp_path / "rao_database.parquet").is_file()


def test_hl24_scanners_report_skipped_files_and_missing_directories(tmp_path):
    (tmp_path / "bad.gdf").write_text("not a gdf\n")
    (tmp_path / "bad.yml").write_text("a: [unclosed\n")
    missing = tmp_path / "absent"

    failures: list[tuple[str, str]] = []
    assert panel_inventory.scan_gdf_directory(tmp_path, "s", failures=failures) == []
    assert panel_inventory.scan_orcaflex_vessels(tmp_path, "s", failures=failures) == []
    assert panel_inventory.scan_aqwa_dat_directory(missing, "s", failures=failures) == []
    paths = [path for path, _ in failures]
    assert paths == [
        str(tmp_path / "bad.gdf"),
        str(tmp_path / "bad.yml"),
        str(missing),
    ]
    assert failures[-1][1] == "directory does not exist"
    assert all(reason for _, reason in failures)

    # The catalog builder collects the same list across scanners.
    collected: list[tuple[str, str]] = []
    catalog = panel_inventory.build_full_catalog(
        {
            "gdf_dirs": [{"path": str(tmp_path), "source_id": "a"}],
            "metadata_dirs": [{"path": str(missing), "source_id": "b"}],
        },
        failures=collected,
    )
    assert catalog.entries == []
    assert [path for path, _ in collected] == [str(tmp_path / "bad.gdf"), str(missing)]

    # Without a list the scanners behave as before.
    assert panel_inventory.scan_gdf_directory(tmp_path, "s") == []
