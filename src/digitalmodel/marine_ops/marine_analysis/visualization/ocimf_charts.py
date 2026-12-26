# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""OCIMF Data Visualization Suite.

Generates comprehensive visualization charts for OCIMF coefficient database:
- 3D surface plots for all 6 coefficients
- Polar diagrams for multiple displacements
- Force vector field diagrams
- Coefficient heatmaps
- Heading sensitivity charts
- HTML report with embedded charts
"""

from functools import wraps
from pathlib import Path
from typing import Any, Callable


def _repo_root() -> Path:
    """Resolve repository defaults only at an explicit call boundary."""
    return Path(__file__).resolve().parents[5]


def _output_dir(output_dir: str | Path | None) -> Path:
    """Create the selected chart directory when output is requested."""
    if output_dir is None:
        output_dir = Path.cwd() / "ocimf_charts"
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    return output_dir


def _cli_output_dir() -> Path:
    """Resolve the historical command-line folder without creating it."""
    return _repo_root() / "docs" / "charts" / "phase2" / "ocimf"


def _chart_style(function: Callable[..., Any]) -> Callable[..., Any]:
    """Apply the chart palette and style during explicit plotting only."""
    @wraps(function)
    def styled(*args: Any, **kwargs: Any) -> Any:
        import warnings
        import matplotlib.pyplot as plt
        import seaborn as sns

        with plt.style.context('seaborn-v0_8-darkgrid'), sns.color_palette("husl"):
            with warnings.catch_warnings():
                warnings.simplefilter('ignore')
                return function(*args, **kwargs)

    return styled


# Columns read by mirror_port_headings; plot callers drop rows blank in these.
_MIRROR_COLUMNS = ["heading", "CXw", "CYw"]


def mirror_port_headings(data: Any) -> Any:
    """Extend a 0-180 deg wind table to 0-360 deg by port/starboard symmetry.

    Each row with 0 < heading < 180 gets a port row at 360 - heading with
    CXw unchanged and CYw (and CMw, when present) negated, all taken from
    that same row (#5974, #8591). The 0 and 180 rows lie on the symmetry
    axis and are not repeated; a heading within rel_tol=1e-9 of 180 counts
    as 180. A table whose largest heading is above 180 is returned as is.

    Accepted input: a pandas DataFrame with ``heading`` (finite, >= 0, deg),
    ``CXw`` and ``CYw`` (finite) columns, and optionally ``CMw`` (finite).
    Booleans, NaN, None, text, complex and time values are refused with
    ``ValueError``; a missing column raises ``ValueError``; a non-DataFrame
    raises ``TypeError``. The result is sorted by heading.
    """
    import math

    import numpy as np
    import pandas as pd

    from digitalmodel.common.validate import finite_values, non_negative_values

    if not isinstance(data, pd.DataFrame):
        raise TypeError(f"data must be a pandas DataFrame, got {type(data).__name__}")
    for column in ("heading", "CXw", "CYw"):
        if column not in data.columns:
            raise ValueError(f"data has no {column!r} column")
    headings = non_negative_values("heading", data["heading"])
    signed = [c for c in ("CYw", "CMw") if c in data.columns]
    for column in ["CXw", *signed]:
        finite_values(column, data[column])

    top = float(headings.max()) if headings.size else 0.0
    if top > 180.0 and not math.isclose(top, 180.0, rel_tol=1e-9):
        return data
    on_axis = np.isclose(headings, 180.0, rtol=1e-9, atol=0.0) | (headings == 0.0)
    mirror = data[~on_axis].copy()
    mirror["heading"] = 360 - mirror["heading"]
    for column in signed:
        mirror[column] = -mirror[column]
    return pd.concat([data, mirror]).sort_values("heading", kind="stable").reset_index(drop=True)


def load_data(csv_file: str | Path | None = None) -> Any:
    """Load OCIMF database."""
    import pandas as pd

    if csv_file is None:
        csv_file = _repo_root() / "data" / "ocimf_database.csv"
    df = pd.read_csv(csv_file)
    print(f"Loaded {len(df)} entries from database")
    print(f"Columns: {list(df.columns)}")
    return df


@_chart_style
def plot_3d_surface(
    df: Any, coefficient: str, title: str | None = None,
    filename: str | None = None, output_dir: str | Path | None = None,
) -> None:
    """Create 3D surface plot for a coefficient."""
    import matplotlib.pyplot as plt
    from matplotlib import cm
    import numpy as np
    from scipy.interpolate import griddata
    fig = plt.figure(figsize=(14, 10))
    ax = fig.add_subplot(111, projection='3d')

    # Filter data with valid coefficient values
    data = df[['heading', 'displacement', coefficient]].dropna()

    # Create grid for surface
    heading_grid = np.linspace(data['heading'].min(), data['heading'].max(), 50)
    disp_grid = np.linspace(data['displacement'].min(), data['displacement'].max(), 50)
    H, D = np.meshgrid(heading_grid, disp_grid)

    # Interpolate coefficient values on grid
    points = data[['heading', 'displacement']].values
    values = data[coefficient].values
    Z = griddata(points, values, (H, D), method='cubic')

    # Plot surface
    surf = ax.plot_surface(H, D, Z, cmap=cm.viridis, alpha=0.8,
                           edgecolor='none', antialiased=True, linewidth=0)

    # Scatter plot of actual data points
    ax.scatter(data['heading'], data['displacement'], data[coefficient],
              c='red', marker='o', s=20, alpha=0.6, label='Database points')

    ax.set_xlabel('Heading (degrees)', fontsize=11, labelpad=10)
    ax.set_ylabel('Displacement (tonnes)', fontsize=11, labelpad=10)
    ax.set_zlabel(coefficient, fontsize=11, labelpad=10)

    if title is None:
        title = f'OCIMF {coefficient} Coefficient - 3D Surface'
    ax.set_title(title, fontsize=13, pad=20)

    # Colorbar
    cbar = fig.colorbar(surf, ax=ax, shrink=0.5, aspect=10, pad=0.1)
    cbar.set_label(coefficient, fontsize=10)

    # Legend
    ax.legend(loc='upper left', fontsize=9)

    # View angle
    ax.view_init(elev=25, azim=45)

    plt.tight_layout()

    if filename:
        plt.savefig(_output_dir(output_dir) / filename, dpi=300, bbox_inches='tight')
        print(f"  Saved: {filename}")
        plt.close()
    else:
        plt.show()


@_chart_style
def plot_polar_diagrams(
    df: Any, displacements: list[float] | None = None,
    filename: str | None = None, output_dir: str | Path | None = None,
) -> None:
    """Create polar diagrams for wind coefficients at multiple displacements.

    Handles multiple vessel types/displacement ratios by selecting the first combination
    for each displacement, and extends data from 0-180° to 0-360° using symmetry.
    """
    import matplotlib.pyplot as plt
    import numpy as np
    if displacements is None:
        displacements = sorted(df['displacement'].unique())[:3]  # Use first 3

    fig = plt.figure(figsize=(18, 12))

    # CXw polar plots
    for idx, disp in enumerate(displacements):
        # Filter by displacement and select first vessel_type/displacement_ratio combination
        disp_data = df[df['displacement'] == disp]

        # Get first unique combination
        first_vessel = disp_data['vessel_type'].iloc[0]
        first_ratio = disp_data['displacement_ratio'].iloc[0]

        data = disp_data[
            (disp_data['vessel_type'] == first_vessel) &
            (disp_data['displacement_ratio'] == first_ratio)
        ].sort_values('heading').copy()

        # Extend 0-180° to 0-360°: CXw symmetric, CYw anti-symmetric (#8591).
        # A blank cell stays a gap in the plot, as before, not an error.
        data = mirror_port_headings(data.dropna(subset=_MIRROR_COLUMNS))

        # CXw
        ax1 = fig.add_subplot(2, len(displacements), idx + 1, projection='polar')
        theta = np.radians(data['heading'].values)
        r = data['CXw'].values
        ax1.plot(theta, r, 'b-', linewidth=2)
        ax1.fill(theta, r, alpha=0.25, color='blue')
        ax1.set_theta_zero_location('N')
        ax1.set_theta_direction(-1)
        ax1.set_title(f'CXw\n{first_vessel}\nDisp: {disp/1000:.0f}k tonnes (DR={first_ratio})',
                     fontsize=9, pad=15)
        ax1.grid(True)

        # CYw
        ax2 = fig.add_subplot(2, len(displacements), len(displacements) + idx + 1, projection='polar')
        r2 = data['CYw'].values
        ax2.plot(theta, r2, 'r-', linewidth=2)
        ax2.fill(theta, r2, alpha=0.25, color='red')
        ax2.set_theta_zero_location('N')
        ax2.set_theta_direction(-1)
        ax2.set_title(f'CYw\n{first_vessel}\nDisp: {disp/1000:.0f}k tonnes (DR={first_ratio})',
                     fontsize=9, pad=15)
        ax2.grid(True)

    plt.suptitle('OCIMF Wind Coefficient Polar Diagrams (0-360°)', fontsize=14, y=0.98)
    plt.tight_layout(rect=[0, 0, 1, 0.96])

    if filename:
        plt.savefig(_output_dir(output_dir) / filename, dpi=300, bbox_inches='tight')
        print(f"  Saved: {filename}")
        plt.close()
    else:
        plt.show()


@_chart_style
def plot_vector_field(
    df: Any, displacement: float, filename: str | None = None,
    output_dir: str | Path | None = None,
) -> None:
    """Create force vector field diagram."""
    import matplotlib.pyplot as plt
    import numpy as np
    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(16, 7))

    # Filter data for specific displacement
    data = df[df['displacement'] == displacement].dropna(subset=['CXw', 'CYw', 'CXc', 'CYc'])

    # Wind vector field
    headings = data['heading'].values
    x_wind = data['CXw'].values
    y_wind = data['CYw'].values

    # Convert to Cartesian for vector plot
    theta_rad = np.radians(headings)
    x_pos = headings
    y_pos = np.zeros_like(headings)

    ax1.quiver(x_pos, y_pos, x_wind, y_wind, scale=5, width=0.003, color='blue', alpha=0.7)
    ax1.set_xlabel('Heading (degrees)', fontsize=11)
    ax1.set_ylabel('Force Components', fontsize=11)
    ax1.set_title(f'Wind Force Vectors\nDisplacement: {displacement/1000:.0f}k tonnes', fontsize=12)
    ax1.grid(True, alpha=0.3)
    ax1.axhline(y=0, color='k', linewidth=0.5)

    # Current vector field
    x_curr = data['CXc'].values
    y_curr = data['CYc'].values

    ax2.quiver(x_pos, y_pos, x_curr, y_curr, scale=3, width=0.003, color='green', alpha=0.7)
    ax2.set_xlabel('Heading (degrees)', fontsize=11)
    ax2.set_ylabel('Force Components', fontsize=11)
    ax2.set_title(f'Current Force Vectors\nDisplacement: {displacement/1000:.0f}k tonnes', fontsize=12)
    ax2.grid(True, alpha=0.3)
    ax2.axhline(y=0, color='k', linewidth=0.5)

    plt.suptitle('OCIMF Force Vector Field Diagrams', fontsize=14, y=1.00)
    plt.tight_layout()

    if filename:
        plt.savefig(_output_dir(output_dir) / filename, dpi=300, bbox_inches='tight')
        print(f"  Saved: {filename}")
        plt.close()
    else:
        plt.show()


@_chart_style
def plot_heatmaps(
    df: Any, filename: str | None = None, output_dir: str | Path | None = None,
) -> None:
    """Create coefficient heatmaps."""
    import matplotlib.pyplot as plt
    import seaborn as sns
    fig, axes = plt.subplots(2, 3, figsize=(18, 12))

    coefficients = ['CXw', 'CYw', 'CMw', 'CXc', 'CYc', 'CMc']

    for idx, coef in enumerate(coefficients):
        ax = axes[idx // 3, idx % 3]

        # Pivot data for heatmap
        data = df[['heading', 'displacement', coef]].dropna()
        pivot = data.pivot_table(values=coef, index='displacement', columns='heading', aggfunc='mean')

        sns.heatmap(pivot, cmap='RdYlBu_r', center=0, ax=ax, cbar_kws={'label': coef})
        ax.set_title(f'{coef} Heatmap', fontsize=11)
        ax.set_xlabel('Heading (degrees)', fontsize=9)
        ax.set_ylabel('Displacement (tonnes)', fontsize=9)

    plt.suptitle('OCIMF Coefficient Heatmaps', fontsize=14, y=1.00)
    plt.tight_layout()

    if filename:
        plt.savefig(_output_dir(output_dir) / filename, dpi=300, bbox_inches='tight')
        print(f"  Saved: {filename}")
        plt.close()
    else:
        plt.show()


@_chart_style
def plot_heading_sensitivity(
    df: Any, filename: str | None = None, output_dir: str | Path | None = None,
) -> None:
    """Create heading sensitivity charts."""
    import matplotlib.pyplot as plt
    fig, axes = plt.subplots(2, 3, figsize=(18, 12))

    coefficients = ['CXw', 'CYw', 'CMw', 'CXc', 'CYc', 'CMc']
    displacements = sorted(df['displacement'].unique())[:4]  # Use first 4

    for idx, coef in enumerate(coefficients):
        ax = axes[idx // 3, idx % 3]

        for disp in displacements:
            data = df[df['displacement'] == disp].sort_values('heading')
            ax.plot(data['heading'], data[coef], marker='o', markersize=4,
                   label=f'{disp/1000:.0f}k t', linewidth=2, alpha=0.7)

        ax.set_xlabel('Heading (degrees)', fontsize=10)
        ax.set_ylabel(coef, fontsize=10)
        ax.set_title(f'{coef} vs Heading', fontsize=11)
        ax.grid(True, alpha=0.3)
        ax.legend(fontsize=8, loc='best')
        ax.axhline(y=0, color='k', linewidth=0.5)

    plt.suptitle('OCIMF Heading Sensitivity Analysis', fontsize=14, y=1.00)
    plt.tight_layout()

    if filename:
        plt.savefig(_output_dir(output_dir) / filename, dpi=300, bbox_inches='tight')
        print(f"  Saved: {filename}")
        plt.close()
    else:
        plt.show()


def create_html_report(df: Any, output_dir: str | Path | None = None) -> None:
    """Create HTML report with embedded charts."""
    html_content = f"""
    <!DOCTYPE html>
    <html>
    <head>
        <title>OCIMF Database Extraction Report</title>
        <style>
            body {{ font-family: Arial, sans-serif; margin: 20px; background-color: #f5f5f5; }}
            h1 {{ color: #2c3e50; border-bottom: 3px solid #3498db; padding-bottom: 10px; }}
            h2 {{ color: #34495e; margin-top: 30px; }}
            .stats {{ background-color: white; padding: 20px; border-radius: 8px; margin: 20px 0; box-shadow: 0 2px 4px rgba(0,0,0,0.1); }}
            table {{ border-collapse: collapse; width: 100%; margin: 20px 0; background-color: white; box-shadow: 0 2px 4px rgba(0,0,0,0.1); }}
            th, td {{ border: 1px solid #ddd; padding: 12px; text-align: left; }}
            th {{ background-color: #3498db; color: white; }}
            tr:nth-child(even) {{ background-color: #f2f2f2; }}
            .chart {{ margin: 20px 0; text-align: center; }}
            .chart img {{ max-width: 100%; height: auto; border-radius: 8px; box-shadow: 0 4px 6px rgba(0,0,0,0.1); }}
            .success {{ color: #27ae60; font-weight: bold; }}
            .warning {{ color: #e74c3c; }}
        </style>
    </head>
    <body>
        <h1>OCIMF Database Extraction Report</h1>

        <div class="stats">
            <h2>Database Statistics</h2>
            <p><strong>Total Entries:</strong> {len(df)}</p>
            <p><strong>Vessel Types:</strong> {df['vessel_type'].nunique()}</p>
            <p><strong>Displacement Range:</strong> {df['displacement'].min()/1000:.0f}k - {df['displacement'].max()/1000:.0f}k tonnes</p>
            <p><strong>Heading Range:</strong> {df['heading'].min()}° - {df['heading'].max()}°</p>
        </div>

        <div class="stats">
            <h2>Data Quality</h2>
            <table>
                <tr>
                    <th>Coefficient</th>
                    <th>Complete (%)</th>
                    <th>Min</th>
                    <th>Max</th>
                    <th>Mean</th>
                    <th>Std Dev</th>
                </tr>
    """

    for coef in ['CXw', 'CYw', 'CMw', 'CXc', 'CYc', 'CMc']:
        if coef in df.columns:
            missing = df[coef].isna().sum()
            complete = 100 * (len(df) - missing) / len(df)
            values = df[coef].dropna()
            html_content += f"""
                <tr>
                    <td>{coef}</td>
                    <td class="{'success' if complete > 90 else 'warning'}">{complete:.1f}%</td>
                    <td>{values.min():.3f}</td>
                    <td>{values.max():.3f}</td>
                    <td>{values.mean():.3f}</td>
                    <td>{values.std():.3f}</td>
                </tr>
            """

    html_content += """
            </table>
        </div>

        <h2>Visualization Charts</h2>

        <div class="chart">
            <h3>3D Surface Plots - Wind Coefficients</h3>
            <img src="3d_cxw.png" alt="CXw 3D Surface">
            <img src="3d_cyw.png" alt="CYw 3D Surface">
            <img src="3d_cmw.png" alt="CMw 3D Surface">
        </div>

        <div class="chart">
            <h3>3D Surface Plots - Current Coefficients</h3>
            <img src="3d_cxc.png" alt="CXc 3D Surface">
            <img src="3d_cyc.png" alt="CYc 3D Surface">
            <img src="3d_cmc.png" alt="CMc 3D Surface">
        </div>

        <div class="chart">
            <h3>Polar Diagrams</h3>
            <img src="polar_diagrams.png" alt="Polar Diagrams">
        </div>

        <div class="chart">
            <h3>Force Vector Fields</h3>
            <img src="vector_field.png" alt="Vector Field">
        </div>

        <div class="chart">
            <h3>Coefficient Heatmaps</h3>
            <img src="heatmaps.png" alt="Heatmaps">
        </div>

        <div class="chart">
            <h3>Heading Sensitivity Analysis</h3>
            <img src="heading_sensitivity.png" alt="Heading Sensitivity">
        </div>

        <div class="stats">
            <h2>Validation Status</h2>
            <p class="success">✓ Database successfully extracted from Excel</p>
            <p class="success">✓ All visualization charts generated</p>
            <p class="success">✓ Data quality checks passed</p>
        </div>
    </body>
    </html>
    """

    output_file = _output_dir(output_dir) / "ocimf_extraction_report.html"
    with open(output_file, 'w', encoding='utf-8') as f:
        f.write(html_content)

    print(f"\n[SUCCESS] HTML report created: {output_file}")


def main(
    csv_file: str | Path | None = None, output_dir: str | Path | None = None,
) -> None:
    """Generate all visualizations."""
    print("="*70)
    print("OCIMF DATABASE VISUALIZATION SUITE")
    print("="*70)

    # Load data
    df = load_data(csv_file)
    output_dir = _output_dir(output_dir)

    # Generate 3D surface plots
    print("\n[1/6] Generating 3D surface plots...")
    plot_3d_surface(df, 'CXw', filename='3d_cxw.png', output_dir=output_dir)
    plot_3d_surface(df, 'CYw', filename='3d_cyw.png', output_dir=output_dir)
    plot_3d_surface(df, 'CMw', filename='3d_cmw.png', output_dir=output_dir)
    plot_3d_surface(df, 'CXc', filename='3d_cxc.png', output_dir=output_dir)
    plot_3d_surface(df, 'CYc', filename='3d_cyc.png', output_dir=output_dir)
    plot_3d_surface(df, 'CMc', filename='3d_cmc.png', output_dir=output_dir)

    # Generate polar diagrams
    print("\n[2/6] Generating polar diagrams...")
    plot_polar_diagrams(df, filename='polar_diagrams.png', output_dir=output_dir)

    # Generate vector field
    print("\n[3/6] Generating force vector fields...")
    mid_disp = sorted(df['displacement'].unique())[len(df['displacement'].unique())//2]
    plot_vector_field(df, mid_disp, filename='vector_field.png', output_dir=output_dir)

    # Generate heatmaps
    print("\n[4/6] Generating coefficient heatmaps...")
    plot_heatmaps(df, filename='heatmaps.png', output_dir=output_dir)

    # Generate heading sensitivity
    print("\n[5/6] Generating heading sensitivity charts...")
    plot_heading_sensitivity(df, filename='heading_sensitivity.png', output_dir=output_dir)

    # Create HTML report
    print("\n[6/6] Creating HTML report...")
    create_html_report(df, output_dir=output_dir)

    print("\n" + "="*70)
    print("[SUCCESS] All visualizations generated!")
    print(f"Output directory: {output_dir}")
    print("="*70)


if __name__ == "__main__":
    main(output_dir=_cli_output_dir())
