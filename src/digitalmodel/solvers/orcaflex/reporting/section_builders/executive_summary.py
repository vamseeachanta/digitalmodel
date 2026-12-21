"""
Executive Summary section builder.
"""
import plotly.graph_objects as go

from digitalmodel.common.limits import within_limit
from .utils import (
    NOT_EVALUATED, NOT_EVALUATED_COLOUR, wrap_section, build_table, _escape,
    is_finite_number, number_text, uc_colour,
)
from ..models import OrcaFlexAnalysisReport


def _build_executive_summary_html(report: OrcaFlexAnalysisReport, include_plotlyjs: str = "cdn") -> str:
    """Builds the executive summary with overall verdict and worst-case UC."""
    if not report.design_checks or not report.design_checks.checks:
        return ""

    checks = report.design_checks.checks
    names = [_escape(c.name) for c in checks]
    # #5438: a non-finite utilisation is a gap in grey, not a green bar.
    ucs = [c.uc if is_finite_number(c.uc) else None for c in checks]

    # Create bar chart
    colors = [uc_colour(c.uc, within_limit) for c in checks]

    fig = go.Figure(go.Bar(
        x=ucs,
        y=names,
        orientation='h',
        marker_color=colors,
    ))
    
    fig.add_vline(x=1.0, line_dash="dash", line_color="red", annotation_text="Limit")
    
    fig.update_layout(
        title="Design Check Utilization Summary",
        xaxis_title="Utilization Ratio (UC)",
        yaxis_title="Check Category",
        height=300 + (len(names) * 30),
        margin=dict(l=200),
        template="plotly_white"
    )
    
    chart_html = fig.to_html(full_html=False, include_plotlyjs=include_plotlyjs, div_id="exec-uc-chart")

    # Worst case info: the governing check is the largest evaluated utilisation (#5438)
    evaluated = [c for c in checks if is_finite_number(c.uc)]
    worst_check = max(evaluated, key=lambda x: x.uc) if evaluated else None
    n_unevaluated = len(checks) - len(evaluated)
    if worst_check is None:
        worst_uc_html = f'<div class="stat-value" style="color: {NOT_EVALUATED_COLOUR}">{NOT_EVALUATED}</div>'
        worst_name, worst_case = "", NOT_EVALUATED
    else:
        worst_uc_html = (f'<div class="stat-value" style="color: {uc_colour(worst_check.uc, within_limit)}">'
                         f'{number_text(worst_check.uc, 3, 1.0)}</div>')
        worst_name, worst_case = _escape(worst_check.name), _escape(worst_check.load_case)
    if n_unevaluated:
        worst_name += f" ({n_unevaluated} check{'s' if n_unevaluated != 1 else ''} not evaluated)"
    status = report.overall_pass
    if status is True:
        verdict_badge, verdict_text = "badge-pass", "ALL PASS"
    elif status is False:
        verdict_badge, verdict_text = "badge-fail", "FAIL"
    else:
        verdict_badge, verdict_text = "badge-warning", "NO CHECKS"

    # Conflict detection
    has_any_conflict = any(c.has_conflict for c in checks)
    conflict_warning = ""
    if has_any_conflict:
        n_conflict = report.design_checks.conflict_count
        conflict_warning = (
            f'<div class="badge badge-warning">⚠️ CONFLICT DETECTED IN {n_conflict} '
            f'CHECK{"S" if n_conflict != 1 else ""}: OVERALL VERDICT IS FAIL</div>'
        )

    # Build recommendations list
    recs_list = "".join([f"<li>{_escape(r)}</li>" for r in report.recommendations]) if report.recommendations else "<li>No specific recommendations at this time.</li>"
    
    compliance_text = "COMPLIANT" if report.overall_pass is True else ("NON-COMPLIANT" if report.overall_pass is False else "NOT EVALUATED")
    conflict_sentence = ""
    if has_any_conflict:
        conflict_sentence = (
            " At least one check has a supplied verdict that contradicts its utilisation;"
            " the report does not show an overall pass while such a conflict exists."
        )

    body_html = f"""
    <div class="grid">
        <div class="stat-card">
            <div class="stat-label">Overall Verdict</div>
            <div class="stat-value">
                <span class="badge {verdict_badge}" style="font-size: 1.5rem;">{verdict_text}</span>
                {conflict_warning}
            </div>
        </div>
        <div class="stat-card">
            <div class="stat-label">Max Utilization</div>
            {worst_uc_html}
            <div class="stat-label">{worst_name}</div>
        </div>
        <div class="stat-card">
            <div class="stat-label">Governing Load Case</div>
            <div class="stat-value" style="font-size: 1.2rem;">{worst_case}</div>
        </div>
    </div>

    <h3 id="exec-uc-chart">UC Summary Chart</h3>
    {chart_html}
    
    <div id="exec-verdict">
        <h3>Verdict & Recommendations</h3>
        <p>The analysis indicates that the structure is <strong>{compliance_text}</strong> with the stated design codes.{conflict_sentence}</p>
        <ul>
            {recs_list}
        </ul>
    </div>
    """
    
    return wrap_section("executive-summary", "2. Executive Summary", body_html)
