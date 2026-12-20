#!/usr/bin/env python3
"""
ABOUTME: Generate coating quality sensitivity comparison report
ABOUTME: Compares excellent, good, average, and poor coating quality results
"""

import plotly.graph_objects as go
from plotly.subplots import make_subplots
import pandas as pd
from pathlib import Path
from datetime import datetime
import json


def create_comparison_data():
    """Run the coating breakdown cases on the DNV-RP-F103 (2010) solver (#4276).

    Excellent, average and poor are config/input/cp_*_coating.yaml; good is the same input
    with a = 0.005, b = 0.002. No coating resistance is given: none is sourced. Every number
    in the dashboard, the CSV and the report comes from this run; the cost multiplier is the
    anode mass ratio, not a cost.
    """
    import copy
    import yaml
    from digitalmodel.infrastructure.base_solvers.hydrodynamics.cathodic_protection import (
        CathodicProtection)
    load = lambda n: yaml.safe_load(Path(f"config/input/cp_{n}_coating.yaml").read_text(encoding="utf-8"))["inputs"]  # noqa: E731
    good = copy.deepcopy(load("average"))
    good["pipeline"].update(coating_breakdown_a=0.005, coating_breakdown_b=0.002)
    cases = {"Excellent": load("excellent"), "Good": good, "Average": load("average"), "Poor": load("poor")}
    rows = []
    for name, inputs in cases.items():
        cfg = {"inputs": dict(copy.deepcopy(inputs), calculation_type="DNV_RP_F103_2010")}
        r = CathodicProtection().router(cfg)["results"]
        cd, ar = r["current_demand_A"], r["anode_requirements"]
        rows.append({
            'coating_quality': name, 'initial_current_A': cd["initial_current_demand_A"],
            'mean_current_A': cd["mean_current_demand_A"], 'final_current_A': cd["final_current_demand_A"],
            'anode_count': ar["anode_count"], 'total_mass_kg': ar["total_anode_mass_kg"],
            'initial_breakdown_pct': 100 * inputs["pipeline"]["coating_breakdown_a"],
            'yearly_breakdown_pct': 100 * inputs["pipeline"]["coating_breakdown_b"],
            'attenuation_length_m': r["attenuation_analysis"]["attenuation_length_m"],
        })
    df = pd.DataFrame(rows)
    base = df.loc[1]
    df['cost_multiplier'] = df['total_mass_kg'] / base['total_mass_kg']
    for col, key in (('current_change_pct', 'mean_current_A'), ('anode_change_pct', 'anode_count'),
                     ('mass_change_pct', 'total_mass_kg')):
        df[col] = 100 * (df[key] / base[key] - 1)
    return df


def generate_comparison_dashboard(df, output_html):
    """Generate interactive Plotly dashboard comparing all coating types."""

    # Create subplots with 3 rows, 2 columns
    fig = make_subplots(
        rows=3, cols=2,
        subplot_titles=(
            'Current Demand Comparison',
            'Cost Multiplier Analysis',
            'Current Demand Over Design Life',
            'Anode Requirements',
            'Coating Breakdown vs Time',
            'Attenuation Length Comparison'
        ),
        specs=[
            [{'type': 'bar'}, {'type': 'bar'}],
            [{'type': 'scatter'}, {'type': 'bar'}],
            [{'type': 'scatter'}, {'type': 'bar'}]
        ],
        vertical_spacing=0.12,
        horizontal_spacing=0.12
    )

    colors = {
        'Excellent': '#00B050',  # Green
        'Good': '#4472C4',       # Blue
        'Average': '#FFC000',    # Orange
        'Poor': '#C00000'        # Red
    }

    # 1. Current Demand Comparison (Bar Chart)
    for i, coating in enumerate(df['coating_quality']):
        fig.add_trace(
            go.Bar(
                name=coating,
                x=['Initial', 'Mean', 'Final'],
                y=[df.loc[i, 'initial_current_A'],
                   df.loc[i, 'mean_current_A'],
                   df.loc[i, 'final_current_A']],
                marker_color=colors[coating],
                text=[f"{df.loc[i, 'initial_current_A']:.0f} A",
                      f"{df.loc[i, 'mean_current_A']:.0f} A",
                      f"{df.loc[i, 'final_current_A']:.0f} A"],
                textposition='outside',
                showlegend=True,
                legendgroup=coating
            ),
            row=1, col=1
        )

    # 2. Cost Multiplier Analysis
    fig.add_trace(
        go.Bar(
            x=df['coating_quality'],
            y=df['cost_multiplier'],
            marker_color=[colors[c] for c in df['coating_quality']],
            text=[f"{x:.2f}x" for x in df['cost_multiplier']],
            textposition='outside',
            showlegend=False,
            hovertemplate='<b>%{x}</b><br>Cost: %{y:.2f}x baseline<extra></extra>'
        ),
        row=1, col=2
    )

    # 3. Current Demand Over Design Life (Line Chart)
    time_points = [0, 12.5, 25.0]  # Years
    for i, coating in enumerate(df['coating_quality']):
        fig.add_trace(
            go.Scatter(
                name=coating,
                x=time_points,
                y=[df.loc[i, 'initial_current_A'],
                   df.loc[i, 'mean_current_A'],
                   df.loc[i, 'final_current_A']],
                mode='lines+markers',
                marker=dict(size=10, color=colors[coating]),
                line=dict(width=3, color=colors[coating]),
                showlegend=False,
                legendgroup=coating,
                hovertemplate='<b>' + coating + '</b><br>Year %{x}<br>Current: %{y:.0f} A<extra></extra>'
            ),
            row=2, col=1
        )

    # 4. Anode Requirements
    fig.add_trace(
        go.Bar(
            x=df['coating_quality'],
            y=df['anode_count'],
            marker_color=[colors[c] for c in df['coating_quality']],
            text=[f"{x:.0f}" for x in df['anode_count']],
            textposition='outside',
            showlegend=False,
            hovertemplate='<b>%{x}</b><br>Anodes: %{y:.0f}<br>Mass: %{customdata:.0f} kg<extra></extra>',
            customdata=df['total_mass_kg']
        ),
        row=2, col=2
    )

    # 5. Coating Breakdown Over Time
    time_years = list(range(0, 26))
    for i, coating in enumerate(df['coating_quality']):
        initial_breakdown = df.loc[i, 'initial_breakdown_pct']
        yearly_breakdown = df.loc[i, 'yearly_breakdown_pct']

        # Calculate cumulative breakdown
        breakdown_over_time = [initial_breakdown + (year * yearly_breakdown) for year in time_years]

        fig.add_trace(
            go.Scatter(
                name=coating,
                x=time_years,
                y=breakdown_over_time,
                mode='lines',
                line=dict(width=3, color=colors[coating]),
                showlegend=False,
                legendgroup=coating,
                hovertemplate='<b>' + coating + '</b><br>Year %{x}<br>Breakdown: %{y:.2f}%<extra></extra>'
            ),
            row=3, col=1
        )

    # 6. Attenuation Length Comparison
    fig.add_trace(
        go.Bar(
            x=df['coating_quality'],
            y=df['attenuation_length_m'],
            marker_color=[colors[c] for c in df['coating_quality']],
            text=[f"{x:.1f} m" for x in df['attenuation_length_m']],
            textposition='outside',
            showlegend=False,
            hovertemplate='<b>%{x}</b><br>Attenuation: %{y:.1f} m<br>Anode spacing<extra></extra>'
        ),
        row=3, col=2
    )

    # Update axes labels
    fig.update_xaxes(title_text="Current Stage", row=1, col=1)
    fig.update_yaxes(title_text="Current (A)", row=1, col=1)

    fig.update_xaxes(title_text="Coating Quality", row=1, col=2)
    fig.update_yaxes(title_text="Cost Multiplier", row=1, col=2)

    fig.update_xaxes(title_text="Design Life (years)", row=2, col=1)
    fig.update_yaxes(title_text="Current Demand (A)", row=2, col=1)

    fig.update_xaxes(title_text="Coating Quality", row=2, col=2)
    fig.update_yaxes(title_text="Number of Anodes", row=2, col=2)

    fig.update_xaxes(title_text="Design Life (years)", row=3, col=1)
    fig.update_yaxes(title_text="Coating Breakdown (%)", row=3, col=1)

    fig.update_xaxes(title_text="Coating Quality", row=3, col=2)
    fig.update_yaxes(title_text="Attenuation Length (m)", row=3, col=2)

    # Update layout
    fig.update_layout(
        title={
            'text': '<b>Cathodic Protection: Coating Quality Sensitivity Analysis</b><br>'
                   '<sub>Complete comparison: Excellent → Good → Average → Poor | 24-inch Pipeline, 10km, 25-year Design Life</sub>',
            'x': 0.5,
            'xanchor': 'center'
        },
        height=1400,
        width=1600,
        showlegend=True,
        legend=dict(
            orientation="h",
            yanchor="bottom",
            y=1.02,
            xanchor="center",
            x=0.5
        ),
        font=dict(size=11),
        hovermode='closest',
        template='plotly_white'
    )

    # Save HTML report
    fig.write_html(
        output_html,
        include_plotlyjs='cdn',
        config={'responsive': True, 'displayModeBar': True, 'toImageButtonOptions': {'format': 'png'}}
    )

    print(f"✓ Interactive dashboard generated: {output_html}")

    return fig


def generate_summary_csv(df, output_csv):
    """Export summary data to CSV."""

    # Create comprehensive summary with all metrics
    summary_df = df.copy()

    # Add additional calculated fields
    summary_df['anode_spacing_m'] = 10000 / summary_df['anode_count']  # 10km pipeline
    summary_df['cost_per_km'] = summary_df['total_mass_kg'] / 10  # Per kilometer

    # Save to CSV
    summary_df.to_csv(output_csv, index=False, float_format='%.2f')

    print(f"✓ Summary CSV exported: {output_csv}")

    return summary_df


def generate_analysis_report(df, output_md):
    """Write the comparison as Markdown, every number from the solver run in ``df``."""
    rows = "\n".join(
        f"| {r.coating_quality} | {r.initial_breakdown_pct:.1f} | {r.yearly_breakdown_pct:.2f} "
        f"| {r.mean_current_A:.2f} | {r.current_change_pct:+.1f} % | {r.anode_count:.0f} "
        f"| {r.total_mass_kg:,.0f} | {r.mass_change_pct:+.1f} % | {r.attenuation_length_m:.1f} |"
        for r in df.itertuples())
    report = f"""# Coating breakdown sensitivity (DNV-RP-F103 2010 solver)

Generated {datetime.now():%Y-%m-%d %H:%M} by `scripts/generate_coating_comparison_report.py` from
`config/input/cp_*_coating.yaml` (#4276). The cases differ only in the coating breakdown
constants a and b of DNV-RP-F103 (2010) Annex 1. These are illustrative inputs: they are not
rows of Table A.1, and no source for them is held in this repository. No coating resistance is
given, so the attenuation length is the same in all cases. Costs are not evaluated; the anode
mass ratio is not a cost.

| Coating | a (%) | b (%/year) | Mean current (A) | Change | Anodes | Anode mass (kg) | Change | Attenuation length (m) |
|---|---|---|---|---|---|---|---|---|
{rows}

Table 1. Solver results for the four cases; changes are against good (a = 0.5 %, b = 0.2 %/year).

The mean current demand is proportional to the mean breakdown factor f_cm = a + 0.5 b t_f
(t_f = 25 years), so it follows a and b directly.
"""
    with open(output_md, 'w') as f:
        f.write(report)

    print(f"✓ Analysis report generated: {output_md}")



def main():
    """Main execution function."""

    print("=" * 80)
    print("Coating Quality Sensitivity Analysis Report Generator")
    print("=" * 80)
    print()

    # Create output directories
    reports_dir = Path("reports/cp")
    reports_dir.mkdir(parents=True, exist_ok=True)

    data_dir = Path("data/results")
    data_dir.mkdir(parents=True, exist_ok=True)

    # Generate timestamp for file naming
    timestamp = datetime.now().strftime('%Y%m%d_%H%M%S')

    # Output files
    html_file = reports_dir / f"coating_comparison_{timestamp}.html"
    csv_file = data_dir / f"coating_comparison_{timestamp}.csv"
    md_file = Path("docs/cathodic_protection") / "COATING_COMPARISON_ANALYSIS.md"

    # Ensure docs directory exists
    md_file.parent.mkdir(parents=True, exist_ok=True)

    # Step 1: Create comparison data
    print("Step 1: Creating comparison dataset...")
    df = create_comparison_data()
    print(f"✓ Dataset created: {len(df)} coating types")
    print()

    # Step 2: Generate interactive dashboard
    print("Step 2: Generating interactive Plotly dashboard...")
    generate_comparison_dashboard(df, html_file)
    print()

    # Step 3: Export summary CSV
    print("Step 3: Exporting summary data to CSV...")
    generate_summary_csv(df, csv_file)
    print()

    # Step 4: Generate analysis report
    print("Step 4: Generating analysis report...")
    generate_analysis_report(df, md_file)
    print()

    # Summary
    print("=" * 80)
    print("Report Generation Complete!")
    print("=" * 80)
    print()
    print("Generated Files:")
    print(f"  1. Interactive Dashboard: {html_file}")
    print(f"  2. Summary CSV:          {csv_file}")
    print(f"  3. Analysis Report:      {md_file}")
    print()
    print("Mean current demand against good coating:")
    for r in df.itertuples():
        print(f"  • {r.coating_quality:<9} {r.current_change_pct:+.1f} % (anode mass {r.mass_change_pct:+.1f} %)")
    print()
    print("=" * 80)


if __name__ == "__main__":
    main()
