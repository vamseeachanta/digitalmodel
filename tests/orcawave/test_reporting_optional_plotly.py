"""The OrcaWave section tests run without Plotly: charts skip, all else passes."""
import os
import subprocess
import sys
from collections import defaultdict
from pathlib import Path
from xml.etree import ElementTree

ROOT = Path(__file__).resolve().parents[2]
SECTIONS = ("model_summary", "rao_plots", "hydro_matrices", "mean_drift", "panel_pressures",
            "multi_body", "qtf_heatmap", "qa_summary")
CHART_CLASSES = {"TestRAOPlotsWithPlotly", "TestHydroMatricesWithPlotly", "TestMeanDriftWithData",
                 "TestMultiBodyTwoBody", "TestQTFWithData"}
FALLBACK_CLASSES = {"TestRAOPlotsNoPlotly", "TestHydroMatricesNoPlotly", "TestMeanDriftNoPlotly",
                    "TestMultiBodyNoPlotly", "TestQTFNoPlotly"}
# Setting a module to None makes its import fail, as if it were not installed.
CHILD = """
import sys
for name in ("plotly", "plotly.graph_objects", "plotly.subplots", "OrcFxAPI"):
    sys.modules[name] = None
import pytest
sys.exit(pytest.main(sys.argv[1:]))
"""


def test_sections_run_without_plotly(tmp_path):
    junit = tmp_path / "junit.xml"
    environment = {key: value for key, value in os.environ.items()
                   if key not in {"PYTEST_ADDOPTS", "GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR"}}
    files = [f"tests/orcawave/test_section_{name}.py" for name in SECTIONS]
    child = subprocess.run(
        [sys.executable, "-c", CHILD, *files, "-q", "-m", "not solver", "-p", "no:cacheprovider",
         f"--basetemp={tmp_path / 'child'}", f"--junitxml={junit}"],
        cwd=ROOT, env=environment, capture_output=True, text=True, encoding="utf-8",
        errors="replace", timeout=300, check=False)
    assert child.returncode == 0, child.stdout[-3000:] + child.stderr[-2000:]

    outcomes = defaultdict(lambda: defaultdict(list))
    for case in ElementTree.parse(junit).iter("testcase"):
        parts = case.get("classname").split(".")
        section = next(part for part in parts if part.startswith("test_section_"))
        group = parts[-1] if parts[-1].startswith("Test") else "(module)"
        outcome = "skipped" if case.find("skipped") is not None else "passed"
        outcomes[section][group].append((case.get("name"), outcome))

    assert set(outcomes) == {f"test_section_{name}" for name in SECTIONS}
    groups = {group: cases for section in outcomes.values() for group, cases in section.items()
              if group != "(module)"}
    assert CHART_CLASSES | FALLBACK_CLASSES <= set(groups)
    for group, cases in groups.items():
        skipped = {name for name, outcome in cases if outcome == "skipped"}
        if group in CHART_CLASSES:
            assert len(skipped) == len(cases), group
        elif group == "TestHydroMatricesDataUnavailable":
            # The matrix builder checks for Plotly before it reads the data.
            assert len(skipped) == len(cases), group
        else:
            assert not skipped, (group, skipped)
