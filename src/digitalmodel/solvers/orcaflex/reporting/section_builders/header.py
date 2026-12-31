"""
Report header and navigation builder.
"""
from ..models import OrcaFlexAnalysisReport
from .utils import _escape

_INSTALLATION_BADGES = {
    "GO": "badge-pass",
    "NO_GO": "badge-fail",
    "MARGINAL": "badge-warning",
    "not evaluated": "badge-warning",
}


def _build_header_html(report: OrcaFlexAnalysisReport) -> str:
    """Render a validated report with an optional installation adapter decision."""
    if not isinstance(report, OrcaFlexAnalysisReport):
        raise TypeError("expected an OrcaFlexAnalysisReport")
    decision = None
    if report.jumper_installation is not None:
        decision = report.jumper_installation.get("decision")
        if not isinstance(decision, str) or decision not in _INSTALLATION_BADGES:
            raise ValueError("invalid jumper installation decision")

    status = report.overall_pass
    if status is False:
        pass_badge, pass_text = "badge-fail", "FAIL"
    elif decision is not None:
        pass_badge = _INSTALLATION_BADGES[decision]
        pass_text = _escape(decision)
    elif status is True:
        pass_badge, pass_text = "badge-pass", "ALL PASS"
    else:
        pass_badge, pass_text = "badge-warning", "NO CHECKS"
    
    escaped_project = _escape(report.project_name)
    escaped_id = _escape(report.structure_id)
    escaped_ref = _escape(report.analysis_ref)
    escaped_analyst = _escape(report.analyst)
    escaped_version = _escape(report.orcaflex_version)
    escaped_type = _escape(report.structure_type.upper())
    date_str = report.date.strftime("%Y-%m-%d")
    
    return f"""
<header id="header">
  <div class="header-content">
    <div class="header-main">
      <div class="header-title">
        {escaped_project} - {escaped_id}
        <span class="badge badge-info">{escaped_type}</span>
        <span class="badge {pass_badge}">{pass_text}</span>
      </div>
      <div class="header-meta">
        Ref: {escaped_ref} | Date: {date_str} | Analyst: {escaped_analyst} | Software: OrcaFlex {escaped_version}
      </div>
    </div>
    <nav class="nav-links">
      <a href="#executive-summary">Summary</a>
      <a href="#model-overview">Overview</a>
      <a href="#geometry">Geometry</a>
      <a href="#materials">Materials</a>
      <a href="#boundary-conditions">BCs</a>
      <a href="#mesh">Mesh</a>
      <a href="#loads">Loads</a>
      <a href="#analysis-setup">Setup</a>
      <a href="#static-results">Static</a>
      <a href="#dynamic-results">Dynamic</a>
      <a href="#extreme-results">Extreme</a>
      <a href="#design-checks">Checks</a>
      <a href="#fatigue">Fatigue</a>
      <a href="#appendices">Appendices</a>
    </nav>
  </div>
</header>
"""
