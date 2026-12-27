"""
S-N Curve Plotter Module

This module provides functionality to plot and compare fatigue S-N curves
from the database, similar to the reference Excel file capabilities.

Features:
- Log-log and linear-log plotting
- With/without stress concentration factors (SCF)
- With/without fatigue limits
- Multiple curve comparison
- Export to various formats
"""

import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
from typing import List, Dict, Optional, Tuple, Union
from pathlib import Path

from digitalmodel.common.validate import finite, finite_values, non_negative, positive
from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis import (
    _KNEE_COLUMNS,
    _has_legacy_checkpoint,
    _legacy_branch_laws,
)


def _missing(value) -> bool:
    """A blank CSV cell: None or a floating NaN, not a malformed entry."""
    return value is None or (isinstance(value, (float, np.floating)) and np.isnan(value))


def _numeric_cells(curve: Dict) -> Dict:
    """Parse numeric text cells; pandas keeps a mixed CSV column as text.

    Text that does not spell a number stays text, so the validation of an
    active field still refuses it. Other cells are returned unchanged.
    """
    parsed = {}
    for key, value in curve.items():
        if isinstance(value, str):
            try:
                value = float(value)
            except ValueError:
                pass
        parsed[key] = value
    return parsed


def _log_branch_laws(curve: Dict, num_slopes: int) -> List[Tuple[float, float]]:
    """Return [(log10 A, m), ...] with N = A * S**-m, high stress first.

    The plotter reads log10 intercepts under the "Log a~" headings. The
    first slope is used as a magnitude and later slopes must be positive,
    as in the fatigue solver. A multi-slope row with the archive's 1 MPa
    checkpoint holds a linear second intercept and a 10**m2 slope; it is
    decoded with the solver's legacy convention.
    """
    if num_slopes > 1 and _has_legacy_checkpoint(curve):
        checked = {"a1": positive("a1", curve.get("a1", np.nan)),
                   "m1": finite("m1", curve.get("m1", np.nan))}
        for i in range(2, num_slopes + 1):
            checked[f"Log a{i}~"] = positive(f"Log a{i}~", curve.get(f"Log a{i}~", np.nan))
            checked[f"m{i}"] = positive(f"m{i}", curve.get(f"m{i}", np.nan))
        laws = [(float(np.log10(a)), m) for a, m in _legacy_branch_laws(checked, num_slopes)]
        for i, (_, m) in enumerate(laws, start=1):
            positive(f"decoded m{i}", m)
        return laws
    laws = []
    for i in range(1, num_slopes + 1):
        log_a = finite(f"Log a{i}~", curve.get(f"Log a{i}~", np.nan))
        slope = finite(f"m{i}", curve.get(f"m{i}", np.nan))
        laws.append((log_a, positive(f"m{i}", abs(slope) if i == 1 else slope)))
    return laws


class SNCurvePlotter:
    """
    S-N Curve Plotter for fatigue analysis.

    Generates S-N curve plots with various options matching the reference
    Excel file functionality.
    """

    def __init__(self, data_path: Optional[str] = None):
        """
        Initialize the S-N curve plotter.

        Args:
            data_path: Path to fatigue_curves_structured.csv. If None, uses default path.

        Raises:
            FileNotFoundError: If the CSV data file is not found at the expected location.
        """
        if data_path is None:
            data_path = Path(__file__).parents[4] / "data" / "fatigue" / "fatigue_curves_structured.csv"

        data_path = Path(data_path)
        if not data_path.exists():
            raise FileNotFoundError(
                f"SN curve CSV not found at: {data_path}\n"
                f"Place fatigue_curves_structured.csv in the digitalmodel/data/fatigue/ directory."
            )

        self.df = pd.read_csv(data_path)
        self._validate_data()

    def _validate_data(self):
        """Validate that required columns exist in the dataset."""
        required_cols = ['Lookup Index', 'Curve Type', '# of Slopes']
        missing = [col for col in required_cols if col not in self.df.columns]
        if missing:
            raise ValueError(f"Missing required columns: {missing}")

    def get_curve_data(self, lookup_index: int) -> Dict:
        """
        Get S-N curve parameters for a specific lookup index.

        Args:
            lookup_index: The lookup index of the curve

        Returns:
            Dictionary containing curve parameters
        """
        if isinstance(lookup_index, (bool, np.bool_)):
            raise ValueError("lookup_index must be an integer")
        curve = self.df[self.df['Lookup Index'] == lookup_index]
        if curve.empty:
            raise ValueError(f"Lookup index {lookup_index} not found")

        return curve.iloc[0].to_dict()

    def calculate_sn_points(
        self,
        lookup_index: int,
        n_min: float = 1e3,
        n_max: float = 1e10,
        num_points: int = 1000,
        scf: float = 1.0,
        include_fatigue_limit: bool = True
    ) -> Tuple[np.ndarray, np.ndarray]:
        """
        Calculate S-N curve data points.

        Args:
            lookup_index: The lookup index of the curve
            n_min: Minimum number of cycles
            n_max: Maximum number of cycles
            num_points: Number of points to generate
            scf: Stress concentration factor (default 1.0)
            include_fatigue_limit: Whether to include fatigue limit (cut-off)

        Accepted inputs: n_min, n_max and scf are finite positive reals with
        n_min <= n_max; num_points is an integer of at least 2. The curve row
        needs finite "Log a~" intercepts, positive slopes (the first used as
        a magnitude), positive increasing knee cycles in the solver's
        columns ("Transfer Cycles 1", "Transfer Cycles 2", "Cycles at
        Fatigue Limit") and, when given and applied, a finite non-negative
        "CAFL (Mpa)". Numeric text cells are parsed. A row with the archive's
        1 MPa checkpoint is decoded as the fatigue solver decodes it.
        Booleans, NaN, None, infinity, complex, datetime and timedelta
        values and malformed text raise ValueError, as does a stress range
        that overflows.

        Returns:
            Tuple of (N_cycles, stress_range_MPa) arrays
        """
        curve = _numeric_cells(self.get_curve_data(lookup_index))
        try:
            n_min = positive("n_min", n_min)
            n_max = positive("n_max", n_max)
            scf = positive("scf", scf)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if n_max < n_min:
            raise ValueError("n_max must be at least n_min")
        if not isinstance(num_points, (int, np.integer)) or isinstance(num_points, np.timedelta64) \
                or num_points < 2:
            raise ValueError("num_points must be an integer of at least 2")

        try:
            num_slopes = positive("# of Slopes", curve.get("# of Slopes", np.nan))
            if not num_slopes.is_integer():
                raise ValueError("# of Slopes must be an integer")
            num_slopes = int(num_slopes)
            laws = _log_branch_laws(curve, num_slopes)
            # The knee after branch 1, 2 and 3 uses the solver's CSV columns.
            ends = [
                positive(column, curve.get(column, np.nan))
                for column, _ in _KNEE_COLUMNS[:num_slopes - 1]
            ] + [np.inf]
            limit = None
            # In a four-slope row CAFL marks the transition to the fourth branch.
            if include_fatigue_limit and num_slopes < 4 and not _missing(curve.get("CAFL (Mpa)")):
                limit = non_negative("CAFL (Mpa)", curve["CAFL (Mpa)"])
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

        # Sample only the requested interval. A knee separates two power
        # laws and does not imply infinite life at the transfer stress.
        cycles = np.geomspace(n_min, n_max, num_points)
        stresses = np.empty_like(cycles)
        start = 0.0
        with np.errstate(over="ignore"):
            for (log_a, m), end in zip(laws, ends):
                if end <= start:
                    raise ValueError("Transfer cycles must increase")
                active = (cycles > start) & (cycles <= end)
                stresses[active] = 10 ** ((log_a - np.log10(cycles[active])) / m)
                start = end
        if limit is not None:
            stresses = np.maximum(stresses, limit)
        # An undecoded encoding (for example a 10**m slope) overflows here.
        stresses = finite_values("stress range", stresses)
        return cycles, stresses / scf

    def plot_curves(
        self,
        lookup_indices: Union[int, List[int]],
        scf: float = 1.0,
        include_fatigue_limit: bool = True,
        plot_type: str = 'log-log',
        figsize: Tuple[int, int] = (12, 8),
        title: Optional[str] = None,
        save_path: Optional[str] = None,
        show_plot: bool = True
    ) -> plt.Figure:
        """
        Plot S-N curves for comparison.

        Args:
            lookup_indices: Single index or list of indices to plot
            scf: Stress concentration factor
            include_fatigue_limit: Whether to include fatigue limit
            plot_type: 'log-log' or 'linear-log'
            figsize: Figure size tuple
            title: Plot title (auto-generated if None)
            save_path: Path to save figure (None = don't save)
            show_plot: Whether to display the plot

        Returns:
            Matplotlib figure object
        """
        if isinstance(lookup_indices, int):
            lookup_indices = [lookup_indices]

        fig, ax = plt.subplots(figsize=figsize)

        # Plot each curve
        for idx in lookup_indices:
            try:
                N, S = self.calculate_sn_points(
                    idx,
                    scf=scf,
                    include_fatigue_limit=include_fatigue_limit
                )

                curve_info = self.get_curve_data(idx)
                label = f"{curve_info['Curve Type']} - {curve_info['In air (or) Corrosion Protected in seawater (or) Free Corrosion in seawater']}"

                ax.plot(N, S, linewidth=2, label=label)

            except Exception as e:
                print(f"Warning: Could not plot curve {idx}: {e}")
                continue

        # Set scales
        ax.set_xscale('log')
        if plot_type == 'log-log':
            ax.set_yscale('log')

        # Labels and formatting
        ax.set_xlabel('Number of Cycles (N)', fontsize=12, fontweight='bold')
        ax.set_ylabel('Stress Range (MPa)', fontsize=12, fontweight='bold')

        if title is None:
            scf_text = f"with SCF={scf}" if scf != 1.0 else "without SCF"
            limit_text = "with" if include_fatigue_limit else "without"
            title = f'S-N Curve Comparison ({plot_type}) - {scf_text}, {limit_text} fatigue limit'

        ax.set_title(title, fontsize=14, fontweight='bold', pad=20)

        # Grid
        ax.grid(True, which='both', linestyle='--', linewidth=0.5, alpha=0.7)

        # Legend
        ax.legend(loc='best', fontsize=10, framealpha=0.9)

        # Tight layout
        plt.tight_layout()

        # Save if requested
        if save_path:
            plt.savefig(save_path, dpi=300, bbox_inches='tight')
            print(f"Figure saved to: {save_path}")

        # Show if requested
        if show_plot:
            plt.show()

        return fig

    def list_curves(
        self,
        curve_type_filter: Optional[str] = None,
        environment_filter: Optional[str] = None,
        joint_type_filter: Optional[str] = None
    ) -> pd.DataFrame:
        """
        List available curves with optional filtering.

        Args:
            curve_type_filter: Filter by curve type (e.g., 'DNV', 'API')
            environment_filter: Filter by environment
            joint_type_filter: Filter by joint type

        Returns:
            Filtered dataframe of curves
        """
        df_filtered = self.df.copy()

        if curve_type_filter:
            df_filtered = df_filtered[
                df_filtered['Curve Type'].str.contains(curve_type_filter, case=False, na=False)
            ]

        if environment_filter:
            df_filtered = df_filtered[
                df_filtered['In air (or) Corrosion Protected in seawater (or) Free Corrosion in seawater'].str.contains(
                    environment_filter, case=False, na=False
                )
            ]

        if joint_type_filter:
            df_filtered = df_filtered[
                df_filtered['Joint Type'].str.contains(joint_type_filter, case=False, na=False)
            ]

        columns_to_show = [
            'Lookup Index',
            'Curve Type',
            'Joint Type',
            'In air (or) Corrosion Protected in seawater (or) Free Corrosion in seawater',
            '# of Slopes'
        ]

        return df_filtered[columns_to_show]

    def create_comparison_plot(
        self,
        reference_index: int,
        comparison_indices: List[int],
        scf: float = 1.0,
        include_fatigue_limit: bool = True,
        plot_type: str = 'log-log',
        save_path: Optional[str] = None
    ) -> plt.Figure:
        """
        Create a comparison plot highlighting a reference curve.

        Args:
            reference_index: The reference curve to highlight
            comparison_indices: List of curves to compare against
            scf: Stress concentration factor
            include_fatigue_limit: Whether to include fatigue limit
            plot_type: 'log-log' or 'linear-log'
            save_path: Path to save figure

        Returns:
            Matplotlib figure object
        """
        fig, ax = plt.subplots(figsize=(14, 9))

        # Plot comparison curves first (lighter colors)
        for idx in comparison_indices:
            try:
                N, S = self.calculate_sn_points(
                    idx,
                    scf=scf,
                    include_fatigue_limit=include_fatigue_limit
                )

                curve_info = self.get_curve_data(idx)
                label = f"{curve_info['Curve Type']}"

                ax.plot(N, S, linewidth=1.5, alpha=0.6, label=label)

            except Exception as e:
                print(f"Warning: Could not plot curve {idx}: {e}")
                continue

        # Plot reference curve last (highlighted)
        try:
            N_ref, S_ref = self.calculate_sn_points(
                reference_index,
                scf=scf,
                include_fatigue_limit=include_fatigue_limit
            )

            ref_info = self.get_curve_data(reference_index)
            ref_label = f"{ref_info['Curve Type']} (REFERENCE)"

            ax.plot(N_ref, S_ref, linewidth=3, color='red', label=ref_label, zorder=10)

        except Exception as e:
            print(f"Error: Could not plot reference curve {reference_index}: {e}")

        # Set scales
        ax.set_xscale('log')
        if plot_type == 'log-log':
            ax.set_yscale('log')

        # Labels and formatting
        ax.set_xlabel('Number of Cycles (N)', fontsize=12, fontweight='bold')
        ax.set_ylabel('Stress Range (MPa)', fontsize=12, fontweight='bold')

        scf_text = f"with SCF={scf}" if scf != 1.0 else "without SCF"
        limit_text = "with" if include_fatigue_limit else "without"
        title = f'S-N Curve Comparison ({plot_type}) - {scf_text}, {limit_text} fatigue limit'

        ax.set_title(title, fontsize=14, fontweight='bold', pad=20)

        # Grid
        ax.grid(True, which='both', linestyle='--', linewidth=0.5, alpha=0.7)

        # Legend
        ax.legend(loc='best', fontsize=9, framealpha=0.9, ncol=2)

        # Tight layout
        plt.tight_layout()

        # Save if requested
        if save_path:
            plt.savefig(save_path, dpi=300, bbox_inches='tight')
            print(f"Figure saved to: {save_path}")

        return fig


def main():
    """Example usage of SNCurvePlotter."""
    # Initialize plotter
    plotter = SNCurvePlotter()

    # List available DNV curves in air
    print("Available DNV curves in air:")
    print(plotter.list_curves(curve_type_filter='DNV', environment_filter='Air'))

    # Plot some example curves
    dnv_indices = [1, 5, 10, 15]  # Example DNV curve indices
    plotter.plot_curves(
        lookup_indices=dnv_indices,
        scf=1.0,
        include_fatigue_limit=True,
        plot_type='log-log',
        title='DNV S-N Curves Comparison',
        save_path='dnv_curves_comparison.png'
    )


if __name__ == '__main__':
    main()
