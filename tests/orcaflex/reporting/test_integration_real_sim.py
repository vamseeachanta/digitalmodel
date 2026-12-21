"""Integration test: OrcaFlex report from a real simulation file.

ABOUTME: Builds a tiny model with the real OrcFxAPI in a temp directory, runs
statics, saves a .sim and renders the HTML report. Skipped when OrcFxAPI or a
licence is unavailable (e.g. CI, non-Windows machines). No binary fixture is
committed: the .sim is generated on demand, so it carries no proprietary data.

The report skeleton (section headings, order, disabled-section markers) is
compared with ``fixtures/reporting_real_sim_skeleton.json``. Numeric content is
not pinned because it depends on the installed OrcaFlex version.
"""
from __future__ import annotations

import json
import re
import sys
from pathlib import Path

import pytest

from digitalmodel.orcaflex.reporting import ReportConfig, generate_orcaflex_report
from digitalmodel.orcaflex.reporting.builder import _load_orcfxapi

pytestmark = [pytest.mark.integration, pytest.mark.solver]

SKELETON_PATH = (
    Path(__file__).resolve().parents[1] / "fixtures" / "reporting_real_sim_skeleton.json"
)


def _real_orcfxapi():
    # Earlier tests may leave a fake module in sys.modules; only accept a real one.
    mod = sys.modules.get("OrcFxAPI")
    if mod is not None and not hasattr(mod, "__file__"):
        sys.modules.pop("OrcFxAPI", None)
    _load_orcfxapi()
    try:
        import OrcFxAPI
    except ImportError:
        pytest.skip("OrcFxAPI not installed")
    return OrcFxAPI


@pytest.fixture(scope="module")
def real_sim(tmp_path_factory):
    ofx = _real_orcfxapi()
    try:
        model = ofx.Model()
        model.general.StageDuration[0] = 5.0
        model.general.StageDuration[1] = 10.0
        model.environment.WaterDepth = 100.0
        line_type = model.CreateObject(ofx.otLineType, "LT")
        line_type.OD = 0.2
        line_type.ID = 0.0
        line_type.MassPerUnitLength = 0.05
        line_type.EA = 1.0e6
        line_type.EI = [1.0, None]
        line_type.GJ = 0.0
        line = model.CreateObject(ofx.otLine, "Line1")
        line.EndAX, line.EndAY, line.EndAZ = 0.0, 0.0, 0.0
        line.EndBX, line.EndBY, line.EndBZ = 20.0, 0.0, -50.0
        line.LineType[0] = "LT"
        line.Length[0] = 60.0
        line.TargetSegmentLength[0] = 5.0
        model.CalculateStatics()
        model.RunSimulation()
    except ofx.DLLError as exc:  # licence or DLL problem
        pytest.skip(f"OrcaFlex unavailable: {exc}")
    sim = tmp_path_factory.mktemp("sim") / "minimal_line.sim"
    model.SaveSimulation(str(sim))
    assert sim.stat().st_size < 1_000_000
    return sim


def _skeleton(html: str) -> dict:
    return {
        "title": re.search(r"<title>(.*?)</title>", html).group(1),
        "headings": re.findall(r'<h2 class="h4 mb-\d">(.*?)</h2>', html),
        "disabled": html.count("section-disabled\">"),
    }


def test_real_sim_report_skeleton_matches_golden(real_sim, tmp_path):
    cfg = ReportConfig()
    cfg.qa_summary.enabled = False  # reads checkout-relative files
    out = generate_orcaflex_report(real_sim, tmp_path / "report.html", config=cfg)
    html = out.read_text(encoding="utf-8")

    assert "minimal_line.sim" in html
    assert "Error building section" not in html
    assert _skeleton(html) == json.loads(SKELETON_PATH.read_text(encoding="utf-8"))


def test_skeleton_extractor_on_fake_model(fake_orcfxapi):
    """Runs everywhere: pins the skeleton the real-sim test compares against."""
    cfg = ReportConfig()
    cfg.qa_summary.enabled = False
    from digitalmodel.orcaflex.reporting.builder import OrcaFlexReportBuilder

    html = OrcaFlexReportBuilder(sim_path=Path("x.sim"), config=cfg).build()
    assert _skeleton(html) == json.loads(SKELETON_PATH.read_text(encoding="utf-8"))
