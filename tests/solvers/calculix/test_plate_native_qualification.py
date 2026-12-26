"""Issue 1675: the native plate qualification receipt agrees with itself.

The receipt records one CalculiX/Gmsh run; this test reads it without a solver.
"""

import json
from pathlib import Path

RECEIPT = (
    Path(__file__).resolve().parents[3]
    / "docs/validation/calculix-plate-native-qualification.json"
)

REQUIRED_NODES = {
    "tests/solvers/calculix/test_fem_chain.py::TestFEMChain::test_plate_with_hole_kt",
    "tests/solvers/calculix/test_fem_chain.py::TestFEMChain::test_solve_returns_success",
    "tests/solvers/calculix/test_fem_chain.py::TestFEMChain::test_cantilever_beam_b31_deflection",
    "tests/visualization/design_tools/test_design_table_fem.py::TestDesignTableFEMMode::test_batch_fem_runs",
    "tests/visualization/design_tools/test_design_table_fem.py::TestDesignTableFEMMode::test_kt_monotonic_with_hole_ratio",
    "tests/visualization/design_tools/test_design_table_fem.py::TestDesignTableFEMMode::test_export_results_yaml",
    "tests/solvers/calculix/test_plate_mesh_extraction.py::test_generated_plate_exports_only_volume_elements",
}


def _receipt():
    return json.loads(RECEIPT.read_text(encoding="utf-8"))


def test_every_required_node_passed_without_skip():
    outcomes = _receipt()["test_outcomes"]
    assert set(outcomes) == REQUIRED_NODES
    assert set(outcomes.values()) == {"passed"}


def test_plate_kt_meets_its_criterion():
    plate = _receipt()["plate_validation"]
    kt = plate["hole_sxx_mpa"] / plate["sigma_applied_mpa"]
    assert abs(kt - plate["kt"]) < 1e-12
    assert abs(abs(kt - 3.0) / 3.0 - plate["kt_relative_error"]) < 1e-12
    assert plate["kt_relative_error"] < plate["criterion"] == 0.05


def test_plate_deck_is_volume_only():
    deck = _receipt()["plate_deck"]
    assert deck["element_types"] == ["C3D4"]
    assert deck["has_b31"] is False


def test_design_table_kt_rises_with_hole_radius():
    rows = _receipt()["design_table"]
    radii = [r["hole_radius_mm"] for r in rows]
    kts = [r["kt"] for r in rows]
    assert radii == sorted(radii) and len(rows) == 3
    assert all(a < b for a, b in zip(kts, kts[1:]))


def test_solver_matrix_is_the_reviewed_one():
    packages = _receipt()["environment"]["packages"]
    assert packages["calculix"]["version"] == "2.23"
    assert packages["gmsh"]["version"] == "4.15.2"
    assert packages["python-gmsh"]["version"] == "4.15.2"
