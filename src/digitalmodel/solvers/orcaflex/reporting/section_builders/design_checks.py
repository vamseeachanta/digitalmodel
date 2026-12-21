"""
Design Checks section builder.
"""
import plotly.graph_objects as go

from digitalmodel.common.limits import within_limit
from .utils import (
    NOT_EVALUATED, wrap_section, build_table, _escape, is_finite_number, number_text, uc_colour,
)
from ..models import OrcaFlexAnalysisReport


def _build_design_checks_html(report: OrcaFlexAnalysisReport, include_plotlyjs: str = "cdn") -> str:
    """Builds the design check results section with UC heatmap."""
    if not report.design_checks or not report.design_checks.checks:
        return ""

    checks = report.design_checks.checks
    
    # Check Summary Table
    dc_headers = ["Check Name", "Value", "Allowable", "UC", "Load Case", "Status"]
    dc_rows = []
    for c in checks:
        # A check is shown as passed only when its verdict and UC agree (#4960)
        status_badge = "badge-pass" if c.shown_pass else "badge-fail"
        status_text = "PASS" if c.shown_pass else "FAIL"
        if not is_finite_number(c.uc):
            # #5438: a missing (non-finite) utilisation has no verdict to show.
            status_badge, status_text = "badge-warning", "NOT EVALUATED"
        
        # Conflict detection
        conflict_badge = ""
        if c.has_conflict:
            conflict_badge = '<span class="badge badge-warning" title="Supplied verdict contradicts the utilisation; shown as FAIL">⚠️ CONFLICT</span>'
        
        dc_rows.append([
            _escape(c.name), 
            number_text(c.value, 2, c.allowable),
            number_text(c.allowable, 2) if c.allowable is not None else "not supplied",
            number_text(c.uc, 3, 1.0),
            _escape(c.load_case), 
            f'<span class="badge {status_badge}">{status_text}</span> {conflict_badge}'
        ])
    dc_table_html = build_table(dc_headers, dc_rows)

    # 14a. UC Heatmap or Bar Chart
    # Determine if we have enough data for a heatmap (multiple locations per check or multiple checks across same locations)
    locations = sorted(list(set(c.location_arc_m for c in checks if c.location_arc_m is not None)))
    check_types = sorted(list(set(c.name for c in checks)))
    
    if len(locations) > 1 and len(check_types) >= 1:
        # Build UC matrix for heatmap
        z = []
        for ct in check_types:
            row = []
            for loc in locations:
                # Several load cases can share a check and location: show the worst
                ucs = [
                    c.uc for c in checks
                    if c.name == ct and c.location_arc_m == loc and is_finite_number(c.uc)
                ]
                row.append(max(ucs, default=None))
            z.append(row)

        # #5438: a cell with no utilisation is labelled, not left as an empty cell.
        text = [[NOT_EVALUATED if v is None else number_text(v, 3, 1.0) for v in row] for row in z]
        fig = go.Figure(data=go.Heatmap(
            z=z,
            x=locations,
            y=[_escape(ct) for ct in check_types],
            text=text,
            texttemplate="%{text}",
            hoverongaps=False,
            # UC 0.8 is yellow, UC 1.0 amber; any UC above 1.0 is red (#5438).
            colorscale=[[0, 'green'], [0.8 / 1.2, 'yellow'], [1.0 / 1.2, 'orange'],
                        [1.0 / 1.2 + 1e-6, 'red'], [1.0, 'red']],
            zmin=0,
            zmax=1.2,
            colorbar=dict(title="UC")
        ))
        for i, row in enumerate(z):
            for j, value in enumerate(row):
                if value is None:
                    fig.add_annotation(x=locations[j], y=_escape(check_types[i]),
                                       text=NOT_EVALUATED, showarrow=False)
        
        fig.update_layout(
            title="Design Check Utilization Heatmap",
            xaxis_title="Arc Length [m]",
            yaxis_title="Check Category",
            height=300 + (len(check_types) * 40),
            template="plotly_white"
        )
    else:
        # Fallback to bar chart for worst-case only
        fig = go.Figure(
            go.Bar(
                x=[c.uc if is_finite_number(c.uc) else None for c in checks],
                y=[_escape(c.name) for c in checks],
                orientation="h",
                marker_color=[uc_colour(c.uc, within_limit) for c in checks],
                text=[number_text(c.uc, 3, 1.0) for c in checks],
            )
        )
        
        fig.add_vline(x=1.0, line_dash="dash", line_color="red")
        
        fig.update_layout(
            title="Design Check Utilization (Worst-case)",
            xaxis_title="Utilization Ratio (UC)",
            yaxis_title="Check Category",
            height=300 + (len(checks) * 30),
            margin=dict(l=200),
            template="plotly_white"
        )
    
    chart_html = fig.to_html(full_html=False, include_plotlyjs=include_plotlyjs, div_id="dc-heatmap")

    body_html = f"""
    <div id="design-checks-code">
        <p><strong>Design Code:</strong> {_escape(report.design_checks.code)}</p>
    </div>
    
    <h3 id="dc-summary-table">14b. Summary Table</h3>
    {dc_table_html}
    
    <h3 id="dc-heatmap">14a. UC Heatmap / Worst-case Chart</h3>
    {chart_html}
    """
    
    return wrap_section("design-checks", "14. Design Checks", body_html)
