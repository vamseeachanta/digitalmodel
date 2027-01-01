"""
Extract hydrodynamic coefficients from Excel and create visualization charts.

This script extracts frequency-dependent added mass and damping coefficients
from Excel files and generates comprehensive visualization charts.

Creates:
- Frequency-dependent added mass matrices (6x6 at each frequency)
- Damping coefficient matrices (6x6 at each frequency)
- Visualization charts (heatmaps, frequency response, coupling networks)
- Validation plots and interactive HTML reports

Author: Digital Model Team
Date: 2025-10-03
"""

import openpyxl
import pandas as pd
import matplotlib.pyplot as plt
import matplotlib.animation as animation
import seaborn as sns
import numpy as np
from pathlib import Path
import json
import sys
from typing import Dict, List, Tuple, Optional
import warnings

from digitalmodel.common import validate

warnings.filterwarnings('ignore')

# Configuration
plt.style.use('seaborn-v0_8-darkgrid')
sns.set_palette("husl")


class HydroExtractionError(ValueError):
    """The workbook gave no usable coefficients (raised only in strict mode)."""


class HydrodynamicCoefficientExtractor:
    """Extract and visualize hydrodynamic coefficients from Excel."""

    DOF_LABELS = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']

    def __init__(self, excel_path: str, output_dir: str = None,
                 strict: bool = True):
        """
        Initialize extractor.

        Args:
            excel_path: Path to Excel file containing Damping sheet
            output_dir: CSV root. Synthetic files go in its demo subdirectory.
            strict: Retained for compatibility. Workbook errors always raise
                HydroExtractionError. Use create_sample_data for demonstrations.
        """
        self.strict = strict
        self.excel_path = Path(excel_path)
        self._csv_root = Path(output_dir) if output_dir else Path('data/marine_engineering/hydrodynamic')
        self._demo = False

        # Create output directories
        self.output_dir.mkdir(parents=True, exist_ok=True)
        self.chart_dir.mkdir(parents=True, exist_ok=True)

        # Data containers
        self.frequencies = []
        self.added_mass_matrices = {}  # freq -> 6x6 array
        self.damping_matrices = {}     # freq -> 6x6 array
        self.periods = []

    @property
    def output_dir(self) -> Path:
        return self._csv_root / "demo" if self._demo else self._csv_root

    @property
    def report_dir(self) -> Path:
        return Path("docs/demo" if self._demo else "docs")

    @property
    def chart_dir(self) -> Path:
        return self.report_dir / "charts/phase2"

    def extract_from_excel(self, sheet_name: str = 'Damping'):
        """
        Extract hydrodynamic coefficients from Excel sheet.

        Args:
            sheet_name: Name of sheet containing data (default: 'Damping')
        """
        print(f"📊 Extracting data from {self.excel_path} - Sheet: {sheet_name}")

        try:
            # Load workbook
            wb = openpyxl.load_workbook(self.excel_path, data_only=True)

            if sheet_name not in wb.sheetnames:
                raise HydroExtractionError(f"Missing coefficient sheet {sheet_name!r}")

            ws = wb[sheet_name]

            rows = [row for row in ws.iter_rows(min_row=2, values_only=True)
                    if any(value is not None for value in row)]
            self.parse_coefficient_matrices(pd.DataFrame(rows, dtype=object))
        except HydroExtractionError:
            raise
        except Exception as e:
            raise HydroExtractionError(
                f"cannot read coefficients from {self.excel_path}: {e}") from e

    def create_sample_data(self):
        """Create sample hydrodynamic coefficient data for demonstration."""
        print("Generating sample hydrodynamic coefficient data...")

        self._demo = True
        self.output_dir.mkdir(parents=True, exist_ok=True)
        self.chart_dir.mkdir(parents=True, exist_ok=True)
        self.added_mass_matrices = {}
        self.damping_matrices = {}

        # Generate frequency range (0.1 to 3.0 rad/s, 84 points)
        self.frequencies = np.linspace(0.1, 3.0, 84)
        self.periods = 2 * np.pi / self.frequencies

        # Generate added mass and damping matrices for each frequency
        for omega in self.frequencies:
            # Added mass matrix (6x6) - frequency dependent
            A = np.zeros((6, 6))

            # Diagonal terms (dominant)
            A[0, 0] = 5000 + 1000 * np.exp(-omega)  # Surge
            A[1, 1] = 6000 + 1200 * np.exp(-omega)  # Sway
            A[2, 2] = 8000 + 2000 * np.exp(-omega)  # Heave
            A[3, 3] = 500 + 100 * np.exp(-omega)    # Roll
            A[4, 4] = 700 + 150 * np.exp(-omega)    # Pitch
            A[5, 5] = 600 + 120 * np.exp(-omega)    # Yaw

            # Coupling terms (smaller)
            A[0, 4] = A[4, 0] = 200 * np.exp(-omega/2)  # Surge-Pitch
            A[1, 3] = A[3, 1] = 150 * np.exp(-omega/2)  # Sway-Roll
            A[2, 4] = A[4, 2] = 300 * np.exp(-omega/2)  # Heave-Pitch

            self.added_mass_matrices[omega] = A

            # Damping matrix (6x6) - frequency dependent
            B = np.zeros((6, 6))

            # Diagonal terms (peak at resonance)
            B[0, 0] = 100 * omega * np.exp(-(omega - 0.8)**2 / 0.2)  # Surge
            B[1, 1] = 120 * omega * np.exp(-(omega - 0.9)**2 / 0.2)  # Sway
            B[2, 2] = 200 * omega * np.exp(-(omega - 1.0)**2 / 0.2)  # Heave
            B[3, 3] = 15 * omega * np.exp(-(omega - 1.1)**2 / 0.2)   # Roll
            B[4, 4] = 20 * omega * np.exp(-(omega - 1.0)**2 / 0.2)   # Pitch
            B[5, 5] = 18 * omega * np.exp(-(omega - 0.95)**2 / 0.2)  # Yaw

            # Coupling terms
            B[0, 4] = B[4, 0] = 10 * omega * np.exp(-(omega - 1.0)**2 / 0.3)
            B[1, 3] = B[3, 1] = 8 * omega * np.exp(-(omega - 1.0)**2 / 0.3)

            self.damping_matrices[omega] = B

        print(f"Generated data for {len(self.frequencies)} frequencies")
        print(f"   Frequency range: {self.frequencies[0]:.3f} - {self.frequencies[-1]:.3f} rad/s")
        print(f"   Period range: {self.periods[-1]:.2f} - {self.periods[0]:.2f} s")

    def parse_coefficient_matrices(self, df: pd.DataFrame):
        """Require a positive angular frequency and 12 or 72 finite real coefficients per row."""
        print("🔍 Parsing coefficient matrices...")

        if df.empty:
            raise HydroExtractionError("No frequency rows in coefficient sheet")
        if df.shape[1] not in (13, 73):
            raise HydroExtractionError("Expected frequency and 12 or 72 coefficients per row")

        added, damping = {}, {}
        for row_number, row in enumerate(df.itertuples(index=False, name=None), 2):
            try:
                values = validate.finite_values("frequency and coefficients", row)
                omega = validate.positive("angular frequency", values[0])
                if omega in added:
                    raise ValueError(f"Duplicate frequency {omega}")
                if len(values) == 73:
                    added[omega], damping[omega] = values[1:].reshape(2, 6, 6)
                else:
                    added[omega] = np.diag(values[1:7])
                    damping[omega] = np.diag(values[7:])
            except (ValueError, TypeError) as exc:
                raise HydroExtractionError(f"Invalid coefficient row {row_number}: {exc}") from exc

        # Commit only after both matrices are available at every frequency.
        self._demo = False
        self.added_mass_matrices, self.damping_matrices = added, damping
        self.frequencies = np.array(list(added))
        self.periods = 2 * np.pi / self.frequencies

        print(f"✅ Parsed {len(self.frequencies)} frequency points")

    def save_data_to_csv(self):
        """Save extracted data to CSV files."""
        print("\n💾 Saving data to CSV files...")

        # Save frequencies
        freq_df = pd.DataFrame({
            'Frequency_rad_s': self.frequencies,
            'Period_s': self.periods
        })
        freq_path = self.output_dir / 'frequencies.csv'
        freq_df.to_csv(freq_path, index=False)
        print(f"   ✓ {freq_path}")

        # Save added mass matrices
        for i, omega in enumerate(self.frequencies):
            A = self.added_mass_matrices[omega]
            df = pd.DataFrame(A, columns=self.DOF_LABELS, index=self.DOF_LABELS)
            path = self.output_dir / f'added_mass_omega_{omega:.4f}.csv'
            df.to_csv(path)
        print(f"   ✓ {len(self.frequencies)} added mass matrices")

        # Save damping matrices
        for i, omega in enumerate(self.frequencies):
            B = self.damping_matrices[omega]
            df = pd.DataFrame(B, columns=self.DOF_LABELS, index=self.DOF_LABELS)
            path = self.output_dir / f'damping_omega_{omega:.4f}.csv'
            df.to_csv(path)
        print(f"   ✓ {len(self.frequencies)} damping matrices")

    def plot_heatmap_at_frequency(self, omega: float, matrix_type: str = 'added_mass'):
        """
        Plot heatmap of coefficient matrix at specific frequency.

        Args:
            omega: Frequency (rad/s)
            matrix_type: 'added_mass' or 'damping'
        """
        if matrix_type == 'added_mass':
            matrix = self.added_mass_matrices[omega]
            title = f'Added Mass Matrix at ω = {omega:.3f} rad/s (T = {2*np.pi/omega:.2f} s)'
            cmap = 'YlOrRd'
        else:
            matrix = self.damping_matrices[omega]
            title = f'Damping Matrix at ω = {omega:.3f} rad/s (T = {2*np.pi/omega:.2f} s)'
            cmap = 'Blues'

        fig, ax = plt.subplots(figsize=(10, 8))

        # Create heatmap
        sns.heatmap(matrix, annot=True, fmt='.1f', cmap=cmap,
                    xticklabels=self.DOF_LABELS, yticklabels=self.DOF_LABELS,
                    cbar_kws={'label': 'Coefficient Value'}, ax=ax)

        ax.set_title(title, fontsize=14, fontweight='bold')
        ax.set_xlabel('DOF (j)', fontsize=12)
        ax.set_ylabel('DOF (i)', fontsize=12)

        plt.tight_layout()

        # Save
        filename = f'{matrix_type}_heatmap_omega_{omega:.4f}.png'
        filepath = self.chart_dir / filename
        plt.savefig(filepath, dpi=150, bbox_inches='tight')
        plt.close()

        return filepath

    def create_heatmap_animation(self, matrix_type: str = 'added_mass'):
        """
        Create animated heatmap showing matrix evolution across frequencies.

        Args:
            matrix_type: 'added_mass' or 'damping'
        """
        print(f"\n🎬 Creating {matrix_type} heatmap animation...")

        fig, ax = plt.subplots(figsize=(12, 10))

        # Select every 4th frequency for smoother animation
        freq_indices = range(0, len(self.frequencies), 4)

        def update(frame_idx):
            """Update function for animation."""
            ax.clear()

            omega = self.frequencies[frame_idx]
            period = 2 * np.pi / omega

            if matrix_type == 'added_mass':
                matrix = self.added_mass_matrices[omega]
                title = f'Added Mass Matrix\nω = {omega:.3f} rad/s (Period = {period:.2f} s)'
                cmap = 'YlOrRd'
                vmax = max([self.added_mass_matrices[w].max() for w in self.frequencies])
            else:
                matrix = self.damping_matrices[omega]
                title = f'Damping Coefficient Matrix\nω = {omega:.3f} rad/s (Period = {period:.2f} s)'
                cmap = 'Blues'
                vmax = max([self.damping_matrices[w].max() for w in self.frequencies])

            sns.heatmap(matrix, annot=True, fmt='.1f', cmap=cmap,
                       xticklabels=self.DOF_LABELS, yticklabels=self.DOF_LABELS,
                       cbar_kws={'label': 'Coefficient Value'},
                       vmin=0, vmax=vmax, ax=ax)

            ax.set_title(title, fontsize=14, fontweight='bold')
            ax.set_xlabel('DOF (j)', fontsize=12)
            ax.set_ylabel('DOF (i)', fontsize=12)

        anim = animation.FuncAnimation(fig, update, frames=freq_indices,
                                      interval=200, repeat=True)

        # Save as GIF
        filename = f'{matrix_type}_animation.gif'
        filepath = self.chart_dir / filename
        anim.save(filepath, writer='pillow', fps=5, dpi=100)
        plt.close()

        print(f"   ✓ {filepath}")
        return filepath

    def plot_frequency_response_curves(self):
        """Plot frequency response curves for all DOF pairs."""
        print("\n📈 Creating frequency response curves...")

        # Create subplots for diagonal terms
        fig, axes = plt.subplots(3, 2, figsize=(16, 12))
        axes = axes.flatten()

        for i in range(6):
            ax = axes[i]

            # Extract diagonal terms across all frequencies
            added_mass_values = [self.added_mass_matrices[w][i, i] for w in self.frequencies]
            damping_values = [self.damping_matrices[w][i, i] for w in self.frequencies]

            # Plot on twin axes
            color1 = 'tab:red'
            ax.set_xlabel('Frequency (rad/s)', fontsize=10)
            ax.set_ylabel('Added Mass', color=color1, fontsize=10)
            line1 = ax.plot(self.frequencies, added_mass_values, color=color1,
                          linewidth=2, label='Added Mass')
            ax.tick_params(axis='y', labelcolor=color1)
            ax.grid(True, alpha=0.3)

            # Second y-axis for damping
            ax2 = ax.twinx()
            color2 = 'tab:blue'
            ax2.set_ylabel('Damping', color=color2, fontsize=10)
            line2 = ax2.plot(self.frequencies, damping_values, color=color2,
                           linewidth=2, linestyle='--', label='Damping')
            ax2.tick_params(axis='y', labelcolor=color2)

            # Title
            ax.set_title(f'{self.DOF_LABELS[i]} ({i+1},{i+1})', fontsize=12, fontweight='bold')

            # Combined legend
            lines = line1 + line2
            labels = [l.get_label() for l in lines]
            ax.legend(lines, labels, loc='upper right', fontsize=8)

        plt.suptitle('Frequency Response: Added Mass and Damping Coefficients',
                    fontsize=16, fontweight='bold', y=0.995)
        plt.tight_layout()

        filepath = self.chart_dir / 'frequency_response_curves.png'
        plt.savefig(filepath, dpi=150, bbox_inches='tight')
        plt.close()

        print(f"   ✓ {filepath}")
        return filepath

    def plot_critical_damping_ratios(self):
        """Calculate and plot critical damping ratios."""
        print("\n📊 Calculating critical damping ratios...")

        # Select a reference frequency (typically around 1.0 rad/s)
        ref_omega_idx = np.argmin(np.abs(self.frequencies - 1.0))
        ref_omega = self.frequencies[ref_omega_idx]

        A = self.added_mass_matrices[ref_omega]
        B = self.damping_matrices[ref_omega]

        # Estimate mass and stiffness (simplified)
        # For demonstration: M = A + M_structure (assume M_structure ~ A)
        M = 2 * A

        # Critical damping: c_crit = 2 * sqrt(K * M)
        # Damping ratio: ζ = c / c_crit
        # Simplified: ζ = B / (2 * sqrt(K * M))
        # Assume K from natural frequencies

        K = np.diag([500, 600, 800, 50, 70, 60])  # Example stiffness

        zeta = np.zeros(6)
        for i in range(6):
            if M[i, i] > 0 and K[i, i] > 0:
                c_crit = 2 * np.sqrt(K[i, i] * M[i, i])
                zeta[i] = B[i, i] / c_crit if c_crit > 0 else 0

        # Plot
        fig, ax = plt.subplots(figsize=(12, 6))

        x = np.arange(6)
        bars = ax.bar(x, zeta, color=['red' if z < 0.05 else 'yellow' if z < 0.1 else 'green'
                                      for z in zeta], edgecolor='black', linewidth=1.5)

        # Add value labels
        for i, (bar, z) in enumerate(zip(bars, zeta)):
            height = bar.get_height()
            ax.text(bar.get_x() + bar.get_width()/2., height,
                   f'{z:.3f}', ha='center', va='bottom', fontsize=10, fontweight='bold')

        ax.set_xlabel('Degree of Freedom', fontsize=12)
        ax.set_ylabel('Damping Ratio (ζ)', fontsize=12)
        ax.set_title(f'Critical Damping Ratios at ω = {ref_omega:.3f} rad/s',
                    fontsize=14, fontweight='bold')
        ax.set_xticks(x)
        ax.set_xticklabels(self.DOF_LABELS)
        ax.axhline(y=0.05, color='r', linestyle='--', linewidth=1, label='ζ = 0.05 (Underdamped)')
        ax.axhline(y=1.0, color='b', linestyle='--', linewidth=1, label='ζ = 1.0 (Critical)')
        ax.grid(True, alpha=0.3, axis='y')
        ax.legend()

        plt.tight_layout()

        filepath = self.chart_dir / 'critical_damping_ratios.png'
        plt.savefig(filepath, dpi=150, bbox_inches='tight')
        plt.close()

        print(f"   ✓ {filepath}")
        return filepath

    def plot_coupling_network(self):
        """Visualize coupling coefficients as network diagram."""
        print("\n🕸️  Creating coupling coefficient network...")

        # Use reference frequency
        ref_omega_idx = len(self.frequencies) // 2
        ref_omega = self.frequencies[ref_omega_idx]

        A = self.added_mass_matrices[ref_omega]

        # Create network visualization
        fig, ax = plt.subplots(figsize=(12, 12))

        # Node positions (hexagonal layout)
        angles = np.linspace(0, 2*np.pi, 7)[:-1]
        radius = 3
        positions = {i: (radius * np.cos(angle), radius * np.sin(angle))
                    for i, angle in enumerate(angles)}

        # Draw nodes
        for i, (x, y) in positions.items():
            circle = plt.Circle((x, y), 0.4, color='lightblue', ec='black', linewidth=2, zorder=3)
            ax.add_patch(circle)
            ax.text(x, y, self.DOF_LABELS[i], ha='center', va='center',
                   fontsize=12, fontweight='bold', zorder=4)

        # Draw coupling edges
        max_coupling = np.max(np.abs(A - np.diag(np.diag(A))))

        for i in range(6):
            for j in range(i+1, 6):
                coupling = abs(A[i, j])
                if coupling > 0.01 * max_coupling:  # Threshold
                    x1, y1 = positions[i]
                    x2, y2 = positions[j]

                    # Line width proportional to coupling strength
                    width = 1 + 5 * (coupling / max_coupling)
                    alpha = 0.3 + 0.6 * (coupling / max_coupling)

                    ax.plot([x1, x2], [y1, y2], 'gray', linewidth=width,
                           alpha=alpha, zorder=1)

                    # Add coupling value
                    mid_x, mid_y = (x1 + x2) / 2, (y1 + y2) / 2
                    ax.text(mid_x, mid_y, f'{coupling:.0f}',
                           fontsize=8, ha='center', va='center',
                           bbox=dict(boxstyle='round,pad=0.3', facecolor='white',
                                   edgecolor='gray', alpha=0.8), zorder=2)

        ax.set_xlim(-4, 4)
        ax.set_ylim(-4, 4)
        ax.set_aspect('equal')
        ax.axis('off')
        ax.set_title(f'Coupling Coefficient Network\nω = {ref_omega:.3f} rad/s\n(Added Mass)',
                    fontsize=14, fontweight='bold', pad=20)

        # Add legend
        ax.text(0, -3.5, 'Line thickness represents coupling strength',
               ha='center', fontsize=10, style='italic',
               bbox=dict(boxstyle='round,pad=0.5', facecolor='lightyellow', alpha=0.8))

        plt.tight_layout()

        filepath = self.chart_dir / 'coupling_network.png'
        plt.savefig(filepath, dpi=150, bbox_inches='tight')
        plt.close()

        print(f"   ✓ {filepath}")
        return filepath

    def plot_natural_periods(self):
        """Calculate and plot natural periods from coefficients."""
        print("\n📐 Calculating natural periods...")

        # For each frequency, calculate effective natural period
        # T_n = 2π / ω_n where ω_n = sqrt(K/M)
        # Using added mass as effective mass

        natural_periods = []
        for omega in self.frequencies:
            A = self.added_mass_matrices[omega]
            # Estimate natural periods (simplified)
            periods = [2 * np.pi / np.sqrt(500 / max(A[i,i], 1)) for i in range(6)]
            natural_periods.append(periods)

        natural_periods = np.array(natural_periods)

        fig, ax = plt.subplots(figsize=(14, 8))

        for i in range(6):
            ax.plot(self.frequencies, natural_periods[:, i],
                   linewidth=2, label=self.DOF_LABELS[i], marker='o', markersize=3)

        ax.set_xlabel('Wave Frequency (rad/s)', fontsize=12)
        ax.set_ylabel('Estimated Natural Period (s)', fontsize=12)
        ax.set_title('Natural Period Estimation vs Wave Frequency',
                    fontsize=14, fontweight='bold')
        ax.grid(True, alpha=0.3)
        ax.legend(loc='best', fontsize=10)

        # Add secondary x-axis for period
        ax2 = ax.twiny()
        ax2.set_xlabel('Wave Period (s)', fontsize=12)
        ax2.set_xlim(ax.get_xlim())
        # Convert frequency to period for tick labels
        freq_ticks = ax.get_xticks()
        period_ticks = [2*np.pi/f if f > 0 else 0 for f in freq_ticks]
        ax2.set_xticks(freq_ticks)
        ax2.set_xticklabels([f'{p:.1f}' for p in period_ticks])

        plt.tight_layout()

        filepath = self.chart_dir / 'natural_periods.png'
        plt.savefig(filepath, dpi=150, bbox_inches='tight')
        plt.close()

        print(f"   ✓ {filepath}")
        return filepath

    def generate_html_report(self):
        """Generate comprehensive HTML report with embedded charts."""
        print("\n📝 Generating interactive HTML report...")

        # Try to generate plotly interactive plots
        try:
            import plotly.graph_objects as go
            from plotly.subplots import make_subplots
            plotly_available = True
        except ImportError:
            # Never install software from here: report the gap and go on.
            plotly_available = False
            print("   ⚠️  Plotly not available. Skipping interactive plots.")

        html_content = """
<!DOCTYPE html>
<html lang="en">
<head>
    <meta charset="UTF-8">
    <meta name="viewport" content="width=device-width, initial-scale=1.0">
    <title>{{TITLE}}</title>
    <style>
        body {
            font-family: 'Segoe UI', Tahoma, Geneva, Verdana, sans-serif;
            max-width: 1400px;
            margin: 0 auto;
            padding: 20px;
            background: linear-gradient(135deg, #f5f7fa 0%, #c3cfe2 100%);
        }
        .header {
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            color: white;
            padding: 30px;
            border-radius: 10px;
            margin-bottom: 30px;
            box-shadow: 0 10px 30px rgba(0,0,0,0.3);
        }
        h1 { margin: 0; font-size: 2.5em; }
        .subtitle { opacity: 0.9; margin-top: 10px; font-size: 1.1em; }
        .section {
            background: white;
            padding: 25px;
            margin-bottom: 25px;
            border-radius: 10px;
            box-shadow: 0 5px 15px rgba(0,0,0,0.1);
        }
        h2 {
            color: #667eea;
            border-bottom: 3px solid #667eea;
            padding-bottom: 10px;
            margin-top: 0;
        }
        .chart-grid {
            display: grid;
            grid-template-columns: repeat(auto-fit, minmax(500px, 1fr));
            gap: 20px;
            margin-top: 20px;
        }
        .chart-container {
            border: 2px solid #e0e0e0;
            border-radius: 8px;
            padding: 15px;
            background: #fafafa;
        }
        .chart-container img {
            width: 100%;
            height: auto;
            border-radius: 5px;
        }
        .chart-title {
            font-weight: bold;
            margin-bottom: 10px;
            color: #333;
            font-size: 1.1em;
        }
        .stats-grid {
            display: grid;
            grid-template-columns: repeat(auto-fit, minmax(200px, 1fr));
            gap: 15px;
            margin: 20px 0;
        }
        .stat-card {
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            color: white;
            padding: 20px;
            border-radius: 8px;
            text-align: center;
            box-shadow: 0 5px 15px rgba(0,0,0,0.2);
        }
        .stat-value {
            font-size: 2em;
            font-weight: bold;
            margin: 10px 0;
        }
        .stat-label {
            opacity: 0.9;
            font-size: 0.9em;
        }
        table {
            width: 100%;
            border-collapse: collapse;
            margin: 20px 0;
        }
        th, td {
            padding: 12px;
            text-align: left;
            border-bottom: 1px solid #ddd;
        }
        th {
            background: #667eea;
            color: white;
        }
        tr:hover { background: #f5f5f5; }
        code {
            background: #f4f4f4;
            padding: 2px 6px;
            border-radius: 3px;
            font-family: 'Courier New', monospace;
        }
        .code-block {
            background: #1e1e1e;
            color: #d4d4d4;
            padding: 20px;
            border-radius: 8px;
            overflow-x: auto;
            margin: 15px 0;
        }
        .footer {
            text-align: center;
            margin-top: 40px;
            padding: 20px;
            color: #666;
            font-size: 0.9em;
        }
    </style>
</head>
<body>
    <div class="header">
        <h1>🌊 {{TITLE}}</h1>
        <div class="subtitle">Frequency-Dependent Added Mass and Damping Analysis</div>
        <div class="subtitle">Generated: {{DATE}}</div>
    </div>
"""

        # Add summary statistics
        html_content += f"""
    <div class="section">
        <h2>📊 Extraction Summary</h2>
        <div class="stats-grid">
            <div class="stat-card">
                <div class="stat-label">Frequency Points</div>
                <div class="stat-value">{len(self.frequencies)}</div>
            </div>
            <div class="stat-card">
                <div class="stat-label">Frequency Range</div>
                <div class="stat-value">{min(self.frequencies):.2f} - {max(self.frequencies):.2f}</div>
                <div class="stat-label">rad/s</div>
            </div>
            <div class="stat-card">
                <div class="stat-label">Period Range</div>
                <div class="stat-value">{min(self.periods):.1f} - {max(self.periods):.1f}</div>
                <div class="stat-label">seconds</div>
            </div>
            <div class="stat-card">
                <div class="stat-label">DOF Analyzed</div>
                <div class="stat-value">6</div>
                <div class="stat-label">Surge/Sway/Heave/Roll/Pitch/Yaw</div>
            </div>
        </div>
    </div>
"""

        # Add chart gallery
        html_content += """
    <div class="section">
        <h2>📈 Visualization Gallery</h2>
        <div class="chart-grid">
"""

        # List all generated charts
        chart_files = [
            ('frequency_response_curves.png', 'Frequency Response Curves'),
            ('critical_damping_ratios.png', 'Critical Damping Ratios'),
            ('coupling_network.png', 'Coupling Coefficient Network'),
            ('natural_periods.png', 'Natural Period Analysis'),
            ('added_mass_animation.gif', 'Added Mass Animation'),
            ('damping_animation.gif', 'Damping Coefficient Animation'),
        ]

        for filename, title in chart_files:
            filepath = self.chart_dir / filename
            if filepath.exists():
                # Use relative path from docs directory
                rel_path = f'charts/phase2/{filename}'
                html_content += f"""
            <div class="chart-container">
                <div class="chart-title">{title}</div>
                <img src="{rel_path}" alt="{title}">
            </div>
"""

        html_content += """
        </div>
    </div>
"""

        # Add frequency table
        html_content += """
    <div class="section">
        <h2>📋 Frequency Data Table</h2>
        <table>
            <thead>
                <tr>
                    <th>Index</th>
                    <th>Frequency (rad/s)</th>
                    <th>Period (s)</th>
                    <th>Max Added Mass</th>
                    <th>Max Damping</th>
                </tr>
            </thead>
            <tbody>
"""

        # Sample first 20 frequencies
        for i, omega in enumerate(self.frequencies[:20]):
            period = 2 * np.pi / omega
            max_A = np.max(self.added_mass_matrices[omega])
            max_B = np.max(self.damping_matrices[omega])
            html_content += f"""
                <tr>
                    <td>{i+1}</td>
                    <td>{omega:.4f}</td>
                    <td>{period:.2f}</td>
                    <td>{max_A:.1f}</td>
                    <td>{max_B:.1f}</td>
                </tr>
"""

        if len(self.frequencies) > 20:
            html_content += f"""
                <tr>
                    <td colspan="5" style="text-align: center; font-style: italic;">
                        ... and {len(self.frequencies) - 20} more frequency points
                    </td>
                </tr>
"""

        html_content += """
            </tbody>
        </table>
    </div>
"""

        # Add usage example
        html_content += """
    <div class="section">
        <h2>💻 Usage Example</h2>
        <p>To extract hydrodynamic coefficients from your own Excel file:</p>
        <div class="code-block">
<pre>from scripts.extract_hydro_coefficients import HydrodynamicCoefficientExtractor

# Initialize extractor
extractor = HydrodynamicCoefficientExtractor(
    excel_path='path/to/your/file.xlsx',
    output_dir='data/marine_engineering/hydrodynamic'
)

# Extract data from 'Damping' sheet
extractor.extract_from_excel(sheet_name='Damping')

# Generate all visualizations
extractor.save_data_to_csv()
extractor.plot_frequency_response_curves()
extractor.plot_critical_damping_ratios()
extractor.plot_coupling_network()
extractor.plot_natural_periods()
extractor.create_heatmap_animation('added_mass')
extractor.create_heatmap_animation('damping')
extractor.generate_html_report()
</pre>
        </div>
    </div>
"""

        html_content += """
    <div class="footer">
        <p>🤖 Generated by Digital Model Hydrodynamic Coefficient Extractor</p>
        <p>Marine Engineering Analysis Suite | 2025</p>
    </div>
</body>
</html>
"""

        title = "Hydrodynamic Coefficient Extraction Report"
        if self._demo:
            title = "Synthetic demonstration — " + title
        html_content = html_content.replace("{{TITLE}}", title)

        # Replace date
        from datetime import datetime
        html_content = html_content.replace('{{DATE}}', datetime.now().strftime('%Y-%m-%d %H:%M:%S'))

        # Save HTML report
        report_path = self.report_dir / 'hydro_coefficients_extraction_report.html'
        report_path.parent.mkdir(parents=True, exist_ok=True)
        report_path.write_text(html_content, encoding='utf-8')

        print(f"   ✓ {report_path}")
        return report_path

    def run_complete_extraction(self, sheet_name="Damping", *, demo=False):
        """Run complete extraction and visualization pipeline."""
        print("=" * 80)
        print("🚀 HYDRODYNAMIC COEFFICIENT EXTRACTION & VISUALIZATION")
        print("=" * 80)

        if demo:
            self.create_sample_data()
        else:
            self.extract_from_excel(sheet_name=sheet_name)

        # Save data
        self.save_data_to_csv()

        # Generate all visualizations
        print("\n" + "=" * 80)
        print("🎨 GENERATING VISUALIZATIONS")
        print("=" * 80)

        self.plot_frequency_response_curves()
        self.plot_critical_damping_ratios()
        self.plot_coupling_network()
        self.plot_natural_periods()

        # Create animations
        self.create_heatmap_animation('added_mass')
        self.create_heatmap_animation('damping')

        # Generate sample heatmaps at key frequencies
        print("\n📊 Generating sample heatmaps...")
        key_freqs = [self.frequencies[0], self.frequencies[len(self.frequencies)//2], self.frequencies[-1]]
        for omega in key_freqs:
            self.plot_heatmap_at_frequency(omega, 'added_mass')
            self.plot_heatmap_at_frequency(omega, 'damping')
        print(f"   ✓ Generated {len(key_freqs) * 2} heatmaps")

        # Generate HTML report
        report_path = self.generate_html_report()

        print("\n" + "=" * 80)
        print("✅ EXTRACTION COMPLETE!")
        print("=" * 80)
        print(f"\n📂 Outputs:")
        print(f"   Data: {self.output_dir}/")
        print(f"   Charts: {self.chart_dir}/")
        print(f"   Report: {report_path}")
        print("\n" + "=" * 80)


def main(argv=None):
    """Main execution function."""
    import argparse

    parser = argparse.ArgumentParser(
        description='Extract hydrodynamic coefficients from Excel and create visualizations'
    )
    parser.add_argument('--excel', type=str, default=None,
                       help='Path to Excel file')
    parser.add_argument('--demo', action='store_true', help='Generate synthetic coefficients')
    parser.add_argument('--sheet', type=str, default='Damping',
                       help='Sheet name containing coefficient data')
    parser.add_argument('--output', type=str, default=None,
                       help='CSV root (demo files use a demo subdirectory)')
    parser.add_argument('--no-sample', action='store_true',
                       help='Require --excel (retained for compatibility)')

    args = parser.parse_args(argv)
    if bool(args.excel) == args.demo or (args.no_sample and args.demo):
        print("error: specify either --excel or --demo", file=sys.stderr)
        return 2

    # Create extractor
    extractor = HydrodynamicCoefficientExtractor(
        excel_path=args.excel if args.excel else 'sample_data.xlsx',
        output_dir=args.output,
        strict=True,
    )

    # Run complete extraction
    try:
        extractor.run_complete_extraction(sheet_name=args.sheet, demo=args.demo)
    except HydroExtractionError as e:
        print(f"error: {e}", file=sys.stderr)
        return 1
    return 0


if __name__ == '__main__':
    sys.exit(main())
