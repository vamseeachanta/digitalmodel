"""Imports repaired in PRO-32 resolve at runtime to the intended symbols.

Each repaired file's own ``digitalmodel`` import statements are executed (the
rest of the file is not run), and the repaired targets are checked to be the
same objects with the signatures the callers use.
"""

from __future__ import annotations

import ast
import inspect
from pathlib import Path
import warnings

import pytest

ROOT = Path(__file__).resolve().parents[2]

REPAIRED_FILES = [
    "src/digitalmodel/subsea/pipeline/calculations/__init__.py",
    "src/digitalmodel/specialized/api_analysis/__init__.py",
    "src/digitalmodel/specialized/api_analysis/apistd2rd.py",
    "src/digitalmodel/hydrodynamics/diffraction/benchmark_plotter.py",
    "examples/data_systems/pyintegrity/basic_usage.py",
    "examples/domains/api_standards/apistd2rd_demo.py",
    "examples/domains/reservoir/reservoir_analysis_examples.py",
    "examples/domains/stress/stress_examples/stress_strain_example.py",
    "examples/domains/workflows/02_turret_mooring.py",
    "examples/domains/workflows/03_calm_buoy.py",
    "scripts/agent_dashboard_cli.py",
    "scripts/demo_skill_resolver.py",
    "scripts/example_catalog_usage.py",
    "scripts/example_reporting.py",
    "scripts/python/digitalmodel/tools/check_process_fatigue_single.py",
    "scripts/python/digitalmodel/tools/process_fatigue_data.py",
    "scripts/python/digitalmodel/tools/process_fatigue_final.py",
    *[f"scripts/python/digitalmodel/tools/process_fatigue_single_test_v{n}.py" for n in range(2, 7)],
]


def digitalmodel_imports(relpath: str) -> list[ast.stmt]:
    """Every absolute ``digitalmodel`` import statement in the file, at any depth."""
    tree = ast.parse((ROOT / relpath).read_text(encoding="utf-8"))
    found = []
    for node in ast.walk(tree):
        if isinstance(node, ast.ImportFrom) and node.level == 0 and node.module and (
            node.module.split(".")[0] == "digitalmodel"
        ):
            found.append(node)
        elif isinstance(node, ast.Import) and any(
            a.name.split(".")[0] == "digitalmodel" for a in node.names
        ):
            found.append(node)
    return found


@pytest.mark.parametrize("relpath", REPAIRED_FILES)
def test_repaired_file_imports_resolve(relpath):
    statements = digitalmodel_imports(relpath)
    assert statements, f"{relpath} has no digitalmodel import"
    for node in statements:
        code = compile(ast.Module(body=[node], type_ignores=[]), relpath, "exec")
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", DeprecationWarning)
            exec(code, {})  # noqa: S102 - import statements read from a tracked file


def test_api_std_2rd_analyzer_has_one_definition():
    from digitalmodel.specialized.api_analysis import APISTD2RDAnalyzer
    from digitalmodel.specialized.api_analysis.apistd2rd import APISTD2RDAnalyzer as direct
    assert APISTD2RDAnalyzer is direct


def test_pipeline_calculations_package_reexports_its_own_modules():
    import digitalmodel.subsea.pipeline.calculations as package
    from digitalmodel.subsea.pipeline.calculations import pipe_properties, stress_calculations

    assert package.calculate_geometric_properties is pipe_properties.calculate_geometric_properties
    assert package.APISTD2RDCalculations is stress_calculations.APISTD2RDCalculations
    params = inspect.signature(pipe_properties.calculate_geometric_properties).parameters
    assert {"outer_diameter", "inner_diameter", "wall_thickness"} <= set(params)


def test_benchmark_plotter_panel_builders_render():
    from digitalmodel.hydrodynamics.diffraction.benchmark_plotter import BenchmarkPlotter

    panels = [
        {"objectName": "Hull", "centroid": [0.0, 0.0, -1.0], "area": 1.0,
         "vertices": [[0, 0, -1], [1, 0, -1], [1, 1, -1], [0, 1, -1]]},
    ]
    assert "Hull" in BenchmarkPlotter._build_panel_scatter_html(panels, title="Panels")
    assert isinstance(BenchmarkPlotter._build_panel_mesh3d_html(panels), str)


def test_catenary_classes_are_the_documented_reexports():
    from digitalmodel.marine_ops.marine_analysis.catenary import solver
    from digitalmodel.marine_ops.marine_engineering import mooring_analysis

    assert solver.CatenarySolver is mooring_analysis.CatenarySolver
    assert solver.CatenaryInput is mooring_analysis.CatenaryInput
    fields = set(inspect.signature(solver.CatenaryInput).parameters)
    assert {"length", "horizontal_span", "vertical_span", "weight_per_length",
            "ea_stiffness", "water_depth"} <= fields


def test_repaired_script_targets_keep_the_called_signatures():
    from digitalmodel.asset_integrity.engine import engine
    from digitalmodel.data_systems.data.catalog import DataCatalog
    from digitalmodel.signal_processing.signal_analysis.orcaflex import TimeSeriesAnalyzer
    from digitalmodel.structural.stress.stress_strain import StressStrainCurve
    from digitalmodel.visualization.agent_dashboard import generate_dashboard
    from digitalmodel.workflows.skills.skill_resolver import SkillResolver

    assert list(inspect.signature(engine).parameters) == ["inputfile"]
    assert callable(DataCatalog.load_catalog)
    assert "config" in inspect.signature(TimeSeriesAnalyzer).parameters
    assert {"strains", "stresses"} <= set(inspect.signature(StressStrainCurve).parameters)
    assert {"data_dir", "output_dir", "start_date", "end_date"} <= set(
        inspect.signature(generate_dashboard).parameters)
    assert inspect.signature(SkillResolver).bind()  # callable without arguments


def test_pyintegrity_example_points_at_a_tracked_input_file():
    text = (ROOT / "examples/data_systems/pyintegrity/basic_usage.py").read_text(encoding="utf-8")
    assert '"tests" / "asset_integrity" / "test_data" / "API579" / "16in_gas_b318.yml"' in text
    assert (ROOT / "tests/asset_integrity/test_data/API579/16in_gas_b318.yml").is_file()
