"""The OrcaWave section tests run without Plotly installed (#1710).

A fresh child interpreter blocks ``plotly``, ``plotly.graph_objects`` and
``plotly.subplots`` (and refuses any ``OrcFxAPI`` import), then runs exactly the
eight section test modules with the repository's pytest configuration and
``-m 'not solver'``. The JUnit XML is read back: no failures or errors, only the
chart-dependent tests skipped, and executed passes in every section module and
every no-Plotly fallback class. Synthetic fixtures only; no solver is used.
"""

from __future__ import annotations

import os
import subprocess
import sys
import xml.etree.ElementTree as ET
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SECTIONS = [
    "test_section_model_summary.py", "test_section_rao_plots.py",
    "test_section_hydro_matrices.py", "test_section_mean_drift.py",
    "test_section_panel_pressures.py", "test_section_multi_body.py",
    "test_section_qtf_heatmap.py", "test_section_qa_summary.py",
]
CHART_CLASSES = {"TestRAOPlotsWithPlotly", "TestHydroMatricesWithPlotly",
                 "TestMeanDriftWithData", "TestMultiBodyTwoBody", "TestQTFWithData"}
CHART_FUNCTIONS = {
    "test_hydro_matrix_trace_values_match_synthetic_data",
    "test_hydro_matrix_second_body_uses_own_dofs",
    "test_hydro_matrix_period_axis_independent",
    "test_returns_warning_when_other_data_fails",
    "test_returns_warning_when_added_mass_fails",
}
FALLBACK_CLASSES = {"TestRAOPlotsNoPlotly", "TestHydroMatricesNoPlotly",
                    "TestMeanDriftNoPlotly", "TestMultiBodyNoPlotly", "TestQTFNoPlotly"}

_CHILD = """
import sys
for name in ("plotly", "plotly.graph_objects", "plotly.subplots"):
    sys.modules[name] = None

class _RefuseSolver:
    def find_spec(self, name, path=None, target=None):
        if name == "OrcFxAPI" or name.startswith("OrcFxAPI."):
            raise ImportError("OrcFxAPI import refused in the no-Plotly regression")
        return None

sys.meta_path.insert(0, _RefuseSolver())
import pytest
sys.exit(pytest.main(sys.argv[1:]))
"""


def _cases(junit: Path):
    for case in ET.parse(junit).getroot().iter("testcase"):
        cls = case.get("classname", "").rsplit(".", 1)[-1]
        name = case.get("name", "").split("[", 1)[0]
        module = case.get("classname", "")
        outcome = ("failed" if case.find("failure") is not None
                   else "error" if case.find("error") is not None
                   else "skipped" if case.find("skipped") is not None else "passed")
        yield module, cls, name, outcome


def test_section_tests_run_with_plotly_blocked(tmp_path):
    junit = tmp_path / "sections.xml"
    env = {k: v for k, v in os.environ.items()
           if k not in {"GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR", "PYTEST_ADDOPTS"}}
    env["PYTHONPATH"] = os.pathsep.join(
        filter(None, [str(ROOT / "src"), env.get("PYTHONPATH", "")]))
    args = [sys.executable, "-c", _CHILD,
            *[str(Path("tests/orcawave") / name) for name in SECTIONS],
            "-m", "not solver", "-p", "no:cacheprovider", "-q",
            f"--junitxml={junit}", f"--basetemp={tmp_path / 'child'}"]
    run = subprocess.run(args, cwd=ROOT, env=env, capture_output=True, text=True,
                         timeout=600)
    assert run.returncode == 0, run.stdout[-4000:] + run.stderr[-2000:]

    cases = list(_cases(junit))
    assert cases, "zero tests collected"
    bad = [c for c in cases if c[3] in {"failed", "error"}]
    assert not bad, bad
    skipped = {(c[1], c[2]) for c in cases if c[3] == "skipped"}
    unexpected = {s for s in skipped if s[0] not in CHART_CLASSES and s[1] not in CHART_FUNCTIONS}
    assert not unexpected, f"non-chart tests skipped: {sorted(unexpected)}"
    for cls in CHART_CLASSES:
        assert any(s[0] == cls for s in skipped), f"{cls} was not skipped"
    for name in CHART_FUNCTIONS:
        assert any(s[1] == name for s in skipped), f"{name} was not skipped"
    passed = [c for c in cases if c[3] == "passed"]
    for cls in FALLBACK_CLASSES:
        assert any(c[1] == cls for c in passed), f"fallback {cls} did not run"
    for name in SECTIONS:
        stem = name[:-3]
        assert any(stem in c[0] for c in passed), f"no executed pass in {name}"
