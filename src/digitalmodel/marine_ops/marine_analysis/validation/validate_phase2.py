"""
Phase 2 Validation Script - OCIMF & Hydrodynamic Coefficients

Comprehensive validation comparing Python implementations against synthetic reference data.
Creates detailed charts, error statistics, and interactive HTML dashboard.

Validation Coverage:
1. OCIMF Module:
   - Wind force calculations vs synthetic (±1% tolerance)
   - Current force calculations vs synthetic
   - Moment calculations for all headings
   - 2D interpolation accuracy
   - Database lookup performance

2. Hydrodynamic Coefficients:
   - Added mass values vs synthetic (±5% tolerance)
   - Damping values vs synthetic
   - Element errors on the complete frequency grid

Output:
- 12+ validation charts (Plotly interactive + PNG)
- CSV error statistics
- JSON metrics summary
- HTML dashboard with all results

Author: Digital Model Team
Date: 2025-10-03
"""

from pathlib import Path
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns
from numbers import Real
from typing import Dict, Tuple, Optional
import json
import time
from datetime import datetime
import warnings

# Plotly for interactive charts
try:
    import plotly.graph_objects as go
    import plotly.express as px
    from plotly.subplots import make_subplots
    PLOTLY_AVAILABLE = True
except ImportError:
    PLOTLY_AVAILABLE = False
    warnings.warn("Plotly not available. Interactive charts disabled.")


from digitalmodel.common.validate import finite_values
from digitalmodel.common.limits import display_round, within_limit
from digitalmodel.marine_ops.marine_engineering.environmental_loading import (
    OCIMFDatabase,
    EnvironmentalForces,
    EnvironmentalConditions,
    VesselGeometry,
    create_sample_database
)

# Configure matplotlib
plt.style.use('seaborn-v0_8-whitegrid')
sns.set_palette("husl")
warnings.filterwarnings('ignore')



def _stat(results: Dict, *keys: str) -> Optional[float]:
    """A statistic from ``results['statistics']``; None when it is absent."""
    value = results.get('statistics', {})
    for key in keys:
        if not isinstance(value, dict) or key not in value:
            return None
        value = value[key]
    return value


def _missing(value) -> bool:
    return (not isinstance(value, Real) or isinstance(value, (bool, np.timedelta64))
            or not 0 <= value < np.inf)


def _pct(value, digits: int, limit: Optional[float] = None) -> str:
    """Error in % for the dashboard; a missing statistic reads "not evaluated",
    never 0 (#5438); above ``limit`` it never reads as the limit."""
    if _missing(value):
        return "not evaluated"
    value = float(value)
    shown = round(value, digits) if limit is None else display_round(value, digits, limit)
    while digits < 12 and round(value, digits) != shown:
        digits += 1
    return f"{shown:.{digits}f}%"


def _verdict_td(value, tolerance: float) -> str:
    """Status cell; a missing statistic is not evaluated, never a pass (#5438)."""
    if _missing(value):
        return '<td class="metric-warning">not evaluated</td>'
    if within_limit(float(value), tolerance):
        return '<td class="metric-good">✅ Pass</td>'
    return '<td class="metric-bad">❌ Fail</td>'


OCIMF_LIMIT = 1.0  # percent
HYDRO_LIMIT = 5.0  # percent
OCIMF_GOVERNING = {("max_error",): OCIMF_LIMIT}
HYDRO_GOVERNING = {("added_mass", "max_error"): HYDRO_LIMIT,
                   ("damping", "max_error"): HYDRO_LIMIT}


def _module_passed(results: Dict, governing: Dict[Tuple[str, ...], float]) -> bool:
    """Require a boolean pass and a valid maximum error within each limit."""
    passed = results.get('passed')
    if not isinstance(passed, (bool, np.bool_)) or not passed:
        return False
    for keys, limit in governing.items():
        value = _stat(results, *keys)
        if _missing(value) or not within_limit(value, limit):
            return False
    return True


def _module_badge(results: Dict, governing: Dict[Tuple[str, ...], float]) -> str:
    """Module badge; a missing governing statistic withholds PASSED (#5438)."""
    if not isinstance(results.get('passed'), (bool, np.bool_)) or (results['passed'] and any(
        _missing(_stat(results, *keys)) for keys in governing
    )):
        icon, css, text = '⚠️', 'status-fail', 'NOT EVALUATED'
    elif _module_passed(results, governing):
        icon, css, text = '✅', 'status-pass', 'PASSED'
    else:
        icon, css, text = '❌', 'status-fail', 'FAILED'
    return (f'<div class="stat-value">{icon}</div>\n'
            f'                <div class="status-badge {css}">{text}</div>')


class Phase2Validator:
    """Comprehensive validator for Phase 2 modules."""

    def __init__(self, output_dir: str = "docs/charts/phase2/validation"):
        """
        Initialize validator.

        Args:
            output_dir: Directory for validation outputs
        """
        self.output_dir = Path(output_dir)
        self.output_dir.mkdir(parents=True, exist_ok=True)

        self.csv_dir = self.output_dir / "csv"
        self.csv_dir.mkdir(exist_ok=True)

        self.png_dir = self.output_dir / "png"
        self.png_dir.mkdir(exist_ok=True)

        self.html_dir = self.output_dir / "html"
        self.html_dir.mkdir(exist_ok=True)

        # Results storage
        self.ocimf_results = {}
        self.hydro_results = {}
        self.performance_metrics = {}
        self.error_statistics = {}

        print("=" * 80)
        print("PHASE 2 VALIDATION SYSTEM")
        print("=" * 80)
        print(f"Output directory: {self.output_dir}")
        print()

    def generate_excel_reference_data(self) -> Dict:
        """
        Generate synthetic force and hydrodynamic reference data.

        For demonstration, we generate realistic reference values.

        Returns:
            Dictionary with synthetic reference values
        """
        print("Generating synthetic reference data...")

        # OCIMF reference data (typical VLCC)
        ocimf_ref = {
            'displacement': 300000,  # tonnes
            'headings': np.linspace(0, 180, 13),
            'wind': {
                'CXw': [],
                'CYw': [],
                'CMw': [],
                'Fx': [],  # kN
                'Fy': [],  # kN
                'Mz': []   # kN·m
            },
            'current': {
                'CXc': [],
                'CYc': [],
                'CMc': [],
                'Fx': [],
                'Fy': [],
                'Mz': []
            }
        }

        # Generate coefficient values (synthetic patterns)
        for hdg in ocimf_ref['headings']:
            hdg_rad = np.radians(hdg)

            # Wind coefficients (synthetic formulas)
            CXw = 0.90 * np.cos(hdg_rad) + 0.05
            CYw = 0.95 * np.abs(np.sin(hdg_rad))
            CMw = 0.25 * np.sin(2 * hdg_rad)

            ocimf_ref['wind']['CXw'].append(CXw)
            ocimf_ref['wind']['CYw'].append(CYw)
            ocimf_ref['wind']['CMw'].append(CMw)

            # Wind forces (synthetic calculations)
            # F = 0.5 * rho * V^2 * A * C
            wind_speed = 20.0  # m/s
            air_density = 1.225  # kg/m³
            frontal_area = 600  # m²
            lateral_area = 3300  # m²
            loa = 330  # m

            q_wind = 0.5 * air_density * wind_speed**2
            Fx_wind = q_wind * frontal_area * CXw / 1000  # kN
            Fy_wind = q_wind * lateral_area * CYw / 1000
            Mz_wind = q_wind * lateral_area * loa * CMw / 1000

            ocimf_ref['wind']['Fx'].append(Fx_wind)
            ocimf_ref['wind']['Fy'].append(Fy_wind)
            ocimf_ref['wind']['Mz'].append(Mz_wind)

            # Current coefficients
            CXc = 1.0 * np.cos(hdg_rad) + 0.05
            CYc = 1.0 * np.abs(np.sin(hdg_rad))
            CMc = 0.28 * np.sin(2 * hdg_rad)

            ocimf_ref['current']['CXc'].append(CXc)
            ocimf_ref['current']['CYc'].append(CYc)
            ocimf_ref['current']['CMc'].append(CMc)

            # Current forces
            current_speed = 1.5  # m/s
            water_density = 1025  # kg/m³
            draft = 22.0  # m
            # Oh, Ham & Ku (2020), Eq. 7. LOA approximates L_BP for this case.
            current_area = loa * draft  # m² for both surge and sway

            q_current = 0.5 * water_density * current_speed**2
            Fx_current = q_current * current_area * CXc / 1000
            Fy_current = q_current * current_area * CYc / 1000
            Mz_current = q_current * current_area * loa * CMc / 1000

            ocimf_ref['current']['Fx'].append(Fx_current)
            ocimf_ref['current']['Fy'].append(Fy_current)
            ocimf_ref['current']['Mz'].append(Mz_current)

        # Hydrodynamic coefficients reference (synthetic)
        hydro_ref = {
            'frequencies': np.linspace(0.1, 3.0, 84),
            'added_mass': {},
            'damping': {}
        }

        for omega in hydro_ref['frequencies']:
            # Added mass matrix (6x6) - synthetic reference values
            A = np.array([
                [5000 + 1000*np.exp(-omega), 0, 0, 0, 200*np.exp(-omega/2), 0],
                [0, 6000 + 1200*np.exp(-omega), 0, 150*np.exp(-omega/2), 0, 0],
                [0, 0, 8000 + 2000*np.exp(-omega), 0, 300*np.exp(-omega/2), 0],
                [0, 150*np.exp(-omega/2), 0, 500 + 100*np.exp(-omega), 0, 0],
                [200*np.exp(-omega/2), 0, 300*np.exp(-omega/2), 0, 700 + 150*np.exp(-omega), 0],
                [0, 0, 0, 0, 0, 600 + 120*np.exp(-omega)]
            ])
            hydro_ref['added_mass'][omega] = A

            # Damping matrix (6x6)
            B = np.array([
                [100*omega*np.exp(-(omega-0.8)**2/0.2), 0, 0, 0, 10*omega*np.exp(-(omega-1.0)**2/0.3), 0],
                [0, 120*omega*np.exp(-(omega-0.9)**2/0.2), 0, 8*omega*np.exp(-(omega-1.0)**2/0.3), 0, 0],
                [0, 0, 200*omega*np.exp(-(omega-1.0)**2/0.2), 0, 0, 0],
                [0, 8*omega*np.exp(-(omega-1.0)**2/0.3), 0, 15*omega*np.exp(-(omega-1.1)**2/0.2), 0, 0],
                [10*omega*np.exp(-(omega-1.0)**2/0.3), 0, 0, 0, 20*omega*np.exp(-(omega-1.0)**2/0.2), 0],
                [0, 0, 0, 0, 0, 18*omega*np.exp(-(omega-0.95)**2/0.2)]
            ])
            hydro_ref['damping'][omega] = B

        print("Generated reference data")
        print(f"   OCIMF: {len(ocimf_ref['headings'])} headings")
        print(f"   Hydro: {len(hydro_ref['frequencies'])} frequencies")

        return {'ocimf': ocimf_ref, 'hydro': hydro_ref}

    def validate_ocimf_module(self, excel_ref: Dict) -> Dict:
        """
        Validate OCIMF module against synthetic reference.

        Args:
            excel_ref: synthetic reference data

        Returns:
            Validation results dictionary
        """
        print("\n" + "=" * 80)
        print("VALIDATING OCIMF MODULE")
        print("=" * 80)

        results = {
            'passed': True,
            'errors': [],
            'performance': {},
            'force_errors': {},
            'coefficient_errors': {}
        }

        try:
            # Create sample database
            db_path = self.output_dir / "temp_ocimf_db.csv"
            create_sample_database(str(db_path), num_vessels=3, num_headings=13, num_displacements=3)

            # Load database and measure performance
            start_time = time.time()
            db = OCIMFDatabase(str(db_path))
            load_time = time.time() - start_time
            results['performance']['database_load_time'] = load_time
            print(f"Database loaded in {load_time:.4f}s")

            # Create force calculator
            force_calc = EnvironmentalForces(db)

            # Validate for each heading
            displacement = excel_ref['displacement']

            wind_fx_errors = []
            wind_fy_errors = []
            wind_mz_errors = []
            current_fx_errors = []
            current_fy_errors = []
            current_mz_errors = []

            coefficient_errors = {coef: [] for coef in ['CXw', 'CYw', 'CMw', 'CXc', 'CYc', 'CMc']}

            if len(excel_ref["headings"]) == 0:
                raise ValueError("No reference headings")
            pairs = {}
            for i, heading in enumerate(excel_ref['headings']):
                # Get Python coefficients
                start_time = time.time()
                coeffs = db.get_coefficients(heading, displacement)
                interp_time = time.time() - start_time

                # Calculate Python forces
                conditions = EnvironmentalConditions(
                    wind_speed=20.0,
                    wind_direction=heading,
                    current_speed=1.5,
                    current_direction=heading
                )

                geometry = VesselGeometry(
                    loa=330.0,
                    beam=60.0,
                    draft=22.0
                )

                force_results = force_calc.calculate_total_forces(conditions, geometry, displacement)

                for name, errors in coefficient_errors.items():
                    source = "wind" if name.endswith("w") else "current"
                    reference = excel_ref[source][name][i]
                    actual = getattr(coeffs, name)
                    if not np.isfinite([actual, reference]).all():
                        raise ValueError(f"Nonfinite {name} at {heading} degrees")
                    # Treat roundoff at symmetry zeros as zero.
                    if abs(reference) < 1e-14:
                        if abs(actual - reference) > 1e-14:
                            raise ValueError(f"{name} differs from zero at {heading} degrees")
                        errors.append(0.0)
                    else:
                        errors.append(100 * abs(actual - reference) / abs(reference))

                for source in ("wind", "current"):
                    for component in ("Fx", "Fy", "Mz"):
                        key = f"{source}_{component.lower()}"
                        pairs.setdefault(key, []).append((
                            excel_ref[source][component][i], getattr(force_results, key) / 1000
                        ))

                # Compare forces (convert to kN)
                excel_wind_fx = excel_ref['wind']['Fx'][i]
                excel_wind_fy = excel_ref['wind']['Fy'][i]
                excel_wind_mz = excel_ref['wind']['Mz'][i]

                python_wind_fx = force_results.wind_fx / 1000
                python_wind_fy = force_results.wind_fy / 1000
                python_wind_mz = force_results.wind_mz / 1000

                wind_fx_error = 100 * abs(python_wind_fx - excel_wind_fx) / max(abs(excel_wind_fx), 1e-6)
                wind_fy_error = 100 * abs(python_wind_fy - excel_wind_fy) / max(abs(excel_wind_fy), 1e-6)
                wind_mz_error = 100 * abs(python_wind_mz - excel_wind_mz) / max(abs(excel_wind_mz), 1e-6)

                wind_fx_errors.append(wind_fx_error)
                wind_fy_errors.append(wind_fy_error)
                wind_mz_errors.append(wind_mz_error)

                # Current forces
                excel_current_fx = excel_ref['current']['Fx'][i]
                excel_current_fy = excel_ref['current']['Fy'][i]
                excel_current_mz = excel_ref['current']['Mz'][i]

                python_current_fx = force_results.current_fx / 1000
                python_current_fy = force_results.current_fy / 1000
                python_current_mz = force_results.current_mz / 1000

                current_fx_error = 100 * abs(python_current_fx - excel_current_fx) / max(abs(excel_current_fx), 1e-6)
                current_fy_error = 100 * abs(python_current_fy - excel_current_fy) / max(abs(excel_current_fy), 1e-6)
                current_mz_error = 100 * abs(python_current_mz - excel_current_mz) / max(abs(excel_current_mz), 1e-6)

                current_fx_errors.append(current_fx_error)
                current_fy_errors.append(current_fy_error)
                current_mz_errors.append(current_mz_error)

            # Store errors
            results['force_errors'] = {
                'wind_fx': wind_fx_errors,
                'wind_fy': wind_fy_errors,
                'wind_mz': wind_mz_errors,
                'current_fx': current_fx_errors,
                'current_fy': current_fy_errors,
                'current_mz': current_mz_errors
            }

            results['coefficient_errors'] = coefficient_errors
            results['force_pairs'] = pairs

            # Calculate statistics
            all_errors = (wind_fx_errors + wind_fy_errors + wind_mz_errors +
                         current_fx_errors + current_fy_errors + current_mz_errors)
            for errors in coefficient_errors.values():
                all_errors.extend(errors)
            if not np.isfinite(all_errors).all():
                raise ValueError("Nonfinite comparison error")

            results['statistics'] = {
                'mean_error': np.mean(all_errors),
                'max_error': np.max(all_errors),
                'std_error': np.std(all_errors),
                'median_error': np.median(all_errors),
                'rmse': np.sqrt(np.mean(np.array(all_errors)**2))
            }

            # Check tolerance (±1%)
            tolerance = OCIMF_LIMIT
            if not within_limit(results['statistics']['max_error'], tolerance):
                results['passed'] = False
                results['errors'].append(f"Max error {results['statistics']['max_error']:.2f}% exceeds {tolerance}% tolerance")

            print(f"\nOCIMF Validation Results:")
            print(f"   Mean Error: {results['statistics']['mean_error']:.3f}%")
            print(f"   Max Error: {results['statistics']['max_error']:.3f}%")
            print(f"   RMSE: {results['statistics']['rmse']:.3f}%")
            print(f"   Status: {'PASSED' if results['passed'] else 'FAILED'}")

        except Exception as e:
            results['passed'] = False
            results['errors'].append(str(e))
            print(f"Error: {e}")

        self.ocimf_results = results
        return results

    def validate_hydro_coefficients(self, excel_ref: Dict) -> Dict:
        """
        Validate hydrodynamic coefficients against synthetic reference.

        Args:
            excel_ref: synthetic reference data

        Returns:
            Validation results dictionary
        """
        print("\n" + "=" * 80)
        print("VALIDATING HYDRODYNAMIC COEFFICIENTS")
        print("=" * 80)

        results = {
            'passed': True,
            'errors': [],
            'performance': {},
            'added_mass_errors': [],
            'damping_errors': []
        }

        try:
            from digitalmodel.marine_ops.marine_analysis.extraction.extract_hydro import (
                HydrodynamicCoefficientExtractor,
            )

            # Create extractor with sample data
            extractor = HydrodynamicCoefficientExtractor(
                excel_path='sample_data.xlsx',
                output_dir=str(self.output_dir / 'temp_hydro')
            )

            # Generate sample data
            start_time = time.time()
            extractor.create_sample_data()
            generation_time = time.time() - start_time
            results['performance']['data_generation_time'] = generation_time
            print(f"Data generated in {generation_time:.4f}s")

            frequencies = excel_ref["frequencies"]
            if not len(frequencies) or len(set(frequencies)) != len(frequencies):
                raise ValueError("Expected distinct reference frequencies")
            for kind, matrices in (("added_mass", extractor.added_mass_matrices),
                                   ("damping", extractor.damping_matrices)):
                if set(frequencies) != matrices.keys() or matrices.keys() != excel_ref[kind].keys():
                    raise ValueError(f"Incomplete {kind} frequency coverage")
                errors = []
                for omega in frequencies:
                    actual = matrices[omega]
                    reference = excel_ref[kind][omega]
                    for matrix in (actual, reference):
                        if np.shape(matrix) != (6, 6) or not np.isfinite(matrix).all():
                            raise ValueError(f"Invalid {kind} matrix at {omega} rad/s")
                    delta = np.abs(actual - reference)
                    if np.any((reference == 0) & (delta != 0)):
                        raise ValueError(f"Nonzero {kind} against zero at {omega} rad/s")
                    relative = np.divide(delta, np.abs(reference), out=np.zeros((6, 6)),
                                         where=reference != 0)
                    errors.extend((100 * relative).ravel())
                results[kind + "_errors"] = errors

            added_mass_errors_all = results["added_mass_errors"]
            damping_errors_all = results["damping_errors"]

            # Calculate statistics
            results['statistics'] = {
                'added_mass': {
                    'mean_error': np.mean(added_mass_errors_all),
                    'max_error': np.max(added_mass_errors_all),
                    'rmse': np.sqrt(np.mean(np.array(added_mass_errors_all)**2))
                },
                'damping': {
                    'mean_error': np.mean(damping_errors_all),
                    'max_error': np.max(damping_errors_all),
                    'rmse': np.sqrt(np.mean(np.array(damping_errors_all)**2))
                }
            }

            # Check tolerance (±5%)
            tolerance = HYDRO_LIMIT
            if not within_limit(results['statistics']['added_mass']['max_error'], tolerance):
                results['passed'] = False
                results['errors'].append(f"Added mass max error {results['statistics']['added_mass']['max_error']:.2f}% exceeds {tolerance}%")

            if not within_limit(results['statistics']['damping']['max_error'], tolerance):
                results['passed'] = False
                results['errors'].append(f"Damping max error {results['statistics']['damping']['max_error']:.2f}% exceeds {tolerance}%")

            print(f"\nHydro Coefficients Validation Results:")
            print(f"   Added Mass Mean Error: {results['statistics']['added_mass']['mean_error']:.3f}%")
            print(f"   Damping Mean Error: {results['statistics']['damping']['mean_error']:.3f}%")
            print(f"   Status: {'PASSED' if results['passed'] else 'FAILED'}")

        except Exception as e:
            results['passed'] = False
            results['errors'].append(str(e))
            print(f"Error: {e}")

        self.hydro_results = results
        return results

    def create_validation_charts(self, excel_ref: Dict):
        """
        Create all 12+ validation charts.

        Args:
            excel_ref: synthetic reference data
        """
        print("\n" + "=" * 80)
        print("CREATING VALIDATION CHARTS")
        print("=" * 80)

        self._create_ocimf_force_error_charts(excel_ref)
        self._create_ocimf_interpolation_charts(excel_ref)
        self._create_hydro_error_heatmaps(excel_ref)
        self._create_error_distribution_charts()
        self._create_scatter_correlation_charts(excel_ref)
        self._create_performance_benchmark_charts()

        print(f"All charts created in {self.png_dir}")

    def _create_ocimf_force_error_charts(self, excel_ref: Dict):
        """Create OCIMF force error vs heading charts."""
        print("\nCreating OCIMF force error charts...")

        if not self.ocimf_results.get('force_errors'):
            print("WARNING: No OCIMF results available")
            return

        headings = excel_ref['ocimf']['headings']

        # Create 3-panel chart for wind forces
        fig, axes = plt.subplots(3, 1, figsize=(14, 12))

        components = ['wind_fx', 'wind_fy', 'wind_mz']
        titles = ['Wind Force Fx (Longitudinal)', 'Wind Force Fy (Lateral)', 'Wind Moment Mz (Yaw)']

        for ax, component, title in zip(axes, components, titles):
            errors = self.ocimf_results['force_errors'][component]

            ax.plot(headings, errors, 'o-', linewidth=2, markersize=8, label='Python vs synthetic')
            ax.axhline(y=1.0, color='green', linestyle='--', linewidth=2, label='±1% Tolerance', alpha=0.7)
            ax.axhline(y=-1.0, color='green', linestyle='--', linewidth=2, alpha=0.7)
            ax.axhline(y=0, color='black', linestyle='-', linewidth=0.5, alpha=0.5)

            ax.fill_between(headings, -1, 1, alpha=0.2, color='green', label='Acceptable Range')

            ax.set_xlabel('Heading (degrees)', fontsize=11)
            ax.set_ylabel('Error (%)', fontsize=11)
            ax.set_title(title, fontsize=12, fontweight='bold')
            ax.grid(True, alpha=0.3)
            ax.legend(fontsize=9)

            # Add max error annotation
            max_error = max(errors, key=abs)
            max_idx = errors.index(max_error)
            ax.annotate(f'Max: {max_error:.2f}%',
                       xy=(headings[max_idx], max_error),
                       xytext=(10, 10), textcoords='offset points',
                       bbox=dict(boxstyle='round,pad=0.5', fc='yellow', alpha=0.7),
                       arrowprops=dict(arrowstyle='->', connectionstyle='arc3,rad=0'))

        plt.suptitle('OCIMF Wind Force Validation: Error vs Heading', fontsize=14, fontweight='bold')
        plt.tight_layout()

        filepath = self.png_dir / 'ocimf_wind_force_errors.png'
        plt.savefig(filepath, dpi=300, bbox_inches='tight')
        plt.close()
        print(f"   Created: {filepath.name}")

        # Similar chart for current forces
        fig, axes = plt.subplots(3, 1, figsize=(14, 12))

        components = ['current_fx', 'current_fy', 'current_mz']
        titles = ['Current Force Fx (Longitudinal)', 'Current Force Fy (Lateral)', 'Current Moment Mz (Yaw)']

        for ax, component, title in zip(axes, components, titles):
            errors = self.ocimf_results['force_errors'][component]

            ax.plot(headings, errors, 's-', linewidth=2, markersize=8, color='blue', label='Python vs synthetic')
            ax.axhline(y=1.0, color='green', linestyle='--', linewidth=2, label='±1% Tolerance', alpha=0.7)
            ax.axhline(y=-1.0, color='green', linestyle='--', linewidth=2, alpha=0.7)
            ax.axhline(y=0, color='black', linestyle='-', linewidth=0.5, alpha=0.5)

            ax.fill_between(headings, -1, 1, alpha=0.2, color='green', label='Acceptable Range')

            ax.set_xlabel('Heading (degrees)', fontsize=11)
            ax.set_ylabel('Error (%)', fontsize=11)
            ax.set_title(title, fontsize=12, fontweight='bold')
            ax.grid(True, alpha=0.3)
            ax.legend(fontsize=9)

        plt.suptitle('OCIMF Current Force Validation: Error vs Heading', fontsize=14, fontweight='bold')
        plt.tight_layout()

        filepath = self.png_dir / 'ocimf_current_force_errors.png'
        plt.savefig(filepath, dpi=300, bbox_inches='tight')
        plt.close()
        print(f"   Created: {filepath.name}")

    def _create_ocimf_interpolation_charts(self, excel_ref: Dict):
        """Create OCIMF coefficient interpolation accuracy charts."""
        print("\nCreating OCIMF interpolation charts...")

        if not self.ocimf_results or 'coefficient_errors' not in self.ocimf_results:
            print("   Skipping - no coefficient errors available")
            return

        headings = excel_ref['ocimf']['headings']

        fig, axes = plt.subplots(2, 3, figsize=(18, 10))
        axes = axes.flatten()

        coefficients = ['CXw', 'CYw', 'CMw', 'CXc', 'CYc', 'CMc']
        titles = ['Wind CXw', 'Wind CYw', 'Wind CMw', 'Current CXc', 'Current CYc', 'Current CMc']

        for ax, coef, title in zip(axes, coefficients, titles):
            if coef in self.ocimf_results['coefficient_errors'] and len(self.ocimf_results['coefficient_errors'][coef]) > 0:
                errors = self.ocimf_results['coefficient_errors'][coef]

                ax.bar(headings, errors, width=10, alpha=0.7, color='skyblue', edgecolor='navy')
                ax.axhline(y=1.0, color='red', linestyle='--', linewidth=2, label='1% Threshold')
                ax.set_xlabel('Heading (degrees)', fontsize=10)
                ax.set_ylabel('Error (%)', fontsize=10)
                ax.set_title(f'{title} Interpolation Error', fontsize=11, fontweight='bold')
                ax.grid(True, alpha=0.3, axis='y')
                ax.legend(fontsize=8)
            else:
                # No data - show empty plot with message
                ax.text(0.5, 0.5, 'No Data Available', ha='center', va='center', transform=ax.transAxes, fontsize=12)
                ax.set_title(f'{title} Interpolation Error', fontsize=11, fontweight='bold')
                ax.axis('off')

        plt.suptitle('OCIMF Coefficient Interpolation Accuracy', fontsize=14, fontweight='bold')
        plt.tight_layout()

        filepath = self.png_dir / 'ocimf_interpolation_accuracy.png'
        plt.savefig(filepath, dpi=300, bbox_inches='tight')
        plt.close()
        print(f"   Created: {filepath.name}")

    def _create_hydro_error_heatmaps(self, excel_ref: Dict):
        """Create heatmaps for hydro coefficient errors."""
        print("\nCreating hydrodynamic error heatmaps...")

        if not self.hydro_results.get('statistics'):
            return

        # Sample a few frequencies for heatmap display
        sample_frequencies = excel_ref['hydro']['frequencies'][::20]  # Every 20th

        DOF_LABELS = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']

        # Added mass error heatmap
        fig, axes = plt.subplots(1, len(sample_frequencies), figsize=(20, 4))

        matrices = np.reshape(self.hydro_results["added_mass_errors"], (-1, 6, 6))
        for ax, omega, error_matrix in zip(axes, sample_frequencies, matrices[::20]):
            sns.heatmap(error_matrix, annot=True, fmt='.2f', cmap='RdYlGn_r',
                       xticklabels=DOF_LABELS, yticklabels=DOF_LABELS,
                       vmin=0, vmax=5, ax=ax, cbar_kws={'label': 'Error (%)'})

            ax.set_title(f'ω = {omega:.2f} rad/s', fontsize=10, fontweight='bold')

        plt.suptitle('Added Mass Error Heatmap (Python vs synthetic)', fontsize=14, fontweight='bold')
        plt.tight_layout()

        filepath = self.png_dir / 'hydro_added_mass_error_heatmap.png'
        plt.savefig(filepath, dpi=300, bbox_inches='tight')
        plt.close()
        print(f"   Created: {filepath.name}")

        # Damping error heatmap
        fig, axes = plt.subplots(1, len(sample_frequencies), figsize=(20, 4))

        matrices = np.reshape(self.hydro_results["damping_errors"], (-1, 6, 6))
        for ax, omega, error_matrix in zip(axes, sample_frequencies, matrices[::20]):
            sns.heatmap(error_matrix, annot=True, fmt='.2f', cmap='Blues',
                       xticklabels=DOF_LABELS, yticklabels=DOF_LABELS,
                       vmin=0, vmax=5, ax=ax, cbar_kws={'label': 'Error (%)'})

            ax.set_title(f'ω = {omega:.2f} rad/s', fontsize=10, fontweight='bold')

        plt.suptitle('Damping Coefficient Error Heatmap (Python vs synthetic)', fontsize=14, fontweight='bold')
        plt.tight_layout()

        filepath = self.png_dir / 'hydro_damping_error_heatmap.png'
        plt.savefig(filepath, dpi=300, bbox_inches='tight')
        plt.close()
        print(f"   Created: {filepath.name}")

    def _create_error_distribution_charts(self):
        """Create error distribution histograms."""
        print("\nCreating error distribution histograms...")

        fig, axes = plt.subplots(2, 2, figsize=(16, 10))

        # OCIMF force errors
        if self.ocimf_results.get('statistics'):
            all_force_errors = []
            for key in self.ocimf_results['force_errors']:
                all_force_errors.extend(self.ocimf_results['force_errors'][key])

            ax = axes[0, 0]
            ax.hist(all_force_errors, bins=30, alpha=0.7, color='blue', edgecolor='black')
            ax.axvline(x=1.0, color='red', linestyle='--', linewidth=2, label='±1% Tolerance')
            ax.axvline(x=-1.0, color='red', linestyle='--', linewidth=2)
            ax.set_xlabel('Error (%)', fontsize=11)
            ax.set_ylabel('Frequency', fontsize=11)
            ax.set_title('OCIMF Force Error Distribution', fontsize=12, fontweight='bold')
            ax.legend(fontsize=9)
            ax.grid(True, alpha=0.3)

        # Hydro added mass errors
        if self.hydro_results and 'added_mass_errors' in self.hydro_results:
            ax = axes[0, 1]
            ax.hist(self.hydro_results['added_mass_errors'], bins=30, alpha=0.7,
                   color='orange', edgecolor='black')
            ax.axvline(x=5.0, color='red', linestyle='--', linewidth=2, label='±5% Tolerance')
            ax.axvline(x=-5.0, color='red', linestyle='--', linewidth=2)
            ax.set_xlabel('Error (%)', fontsize=11)
            ax.set_ylabel('Frequency', fontsize=11)
            ax.set_title('Hydro Added Mass Error Distribution', fontsize=12, fontweight='bold')
            ax.legend(fontsize=9)
            ax.grid(True, alpha=0.3)

        # Hydro damping errors
        if self.hydro_results and 'damping_errors' in self.hydro_results:
            ax = axes[1, 0]
            ax.hist(self.hydro_results['damping_errors'], bins=30, alpha=0.7,
                   color='green', edgecolor='black')
            ax.axvline(x=5.0, color='red', linestyle='--', linewidth=2, label='±5% Tolerance')
            ax.axvline(x=-5.0, color='red', linestyle='--', linewidth=2)
            ax.set_xlabel('Error (%)', fontsize=11)
            ax.set_ylabel('Frequency', fontsize=11)
            ax.set_title('Hydro Damping Error Distribution', fontsize=12, fontweight='bold')
            ax.legend(fontsize=9)
            ax.grid(True, alpha=0.3)

        # Combined QQ plot
        ax = axes[1, 1]
        if self.ocimf_results.get('statistics'):
            from scipy import stats
            stats.probplot(all_force_errors, dist="norm", plot=ax)
            ax.set_title('Q-Q Plot: OCIMF Errors vs Normal Distribution', fontsize=12, fontweight='bold')
            ax.grid(True, alpha=0.3)

        plt.suptitle('Error Distribution Analysis', fontsize=14, fontweight='bold')
        plt.tight_layout()

        filepath = self.png_dir / 'error_distributions.png'
        plt.savefig(filepath, dpi=300, bbox_inches='tight')
        plt.close()
        print(f"   Created: {filepath.name}")

    def _create_scatter_correlation_charts(self, excel_ref: Dict):
        """Plot one finite reference/calculation pair per synthetic heading."""
        headings = finite_values("headings", excel_ref["ocimf"]["headings"])
        print("\nCreating correlation scatter plots...")

        fig, axes = plt.subplots(2, 3, figsize=(18, 10))
        axes = axes.flatten()

        # OCIMF forces
        if self.ocimf_results.get('statistics'):
            force_types = ['wind_fx', 'wind_fy', 'wind_mz', 'current_fx', 'current_fy', 'current_mz']
            titles = ['Wind Fx', 'Wind Fy', 'Wind Mz', 'Current Fx', 'Current Fy', 'Current Mz']

            for ax, force_type, title in zip(axes, force_types, titles):
                excel_vals, python_vals = finite_values(
                    force_type, self.ocimf_results["force_pairs"][force_type]
                ).T

                if excel_vals.shape != headings.shape:
                    raise ValueError(f"Expected one {force_type} pair per heading")
                ax.scatter(excel_vals, python_vals, s=100, alpha=0.6, c='purple', edgecolors='black')

                # Perfect correlation line
                min_val = min(excel_vals.min(), python_vals.min())
                max_val = max(excel_vals.max(), python_vals.max())
                ax.plot([min_val, max_val], [min_val, max_val], 'r--', linewidth=2, label='Perfect Match')

                # ±10% bounds
                ax.plot([min_val, max_val], [min_val*0.9, max_val*0.9], 'g--', alpha=0.5, label='±10%')
                ax.plot([min_val, max_val], [min_val*1.1, max_val*1.1], 'g--', alpha=0.5)

                ax.set_xlabel('Synthetic reference', fontsize=10)
                ax.set_ylabel('Python Values', fontsize=10)
                ax.set_title(f'{title} Correlation', fontsize=11, fontweight='bold')
                ax.grid(True, alpha=0.3)
                ax.legend(fontsize=8)

                # Add R² value
                from scipy.stats import pearsonr
                label = "R² undefined"
                if len(excel_vals) >= 2 and np.ptp(excel_vals) and np.ptp(python_vals):
                    r, _ = pearsonr(excel_vals, python_vals)
                    label = f'R² = {r**2:.4f}'
                ax.text(0.05, 0.95, label, transform=ax.transAxes,
                       fontsize=9, verticalalignment='top',
                       bbox=dict(boxstyle='round', facecolor='wheat', alpha=0.5))

        plt.suptitle('Calculated vs synthetic reference (Perfect Match = Red Line)', fontsize=14, fontweight='bold')
        plt.tight_layout()

        filepath = self.png_dir / 'correlation_scatter_plots.png'
        plt.savefig(filepath, dpi=300, bbox_inches='tight')
        plt.close()
        print(f"   Created: {filepath.name}")

    def _create_performance_benchmark_charts(self):
        """Create performance benchmark charts."""
        print("\nCreating performance benchmark charts...")

        # Illustrative timings for the dashboard.
        operations = ['DB Load', 'Interpolation', 'Force Calc', 'Hydro Extract', 'Chart Gen']
        times = [0.05, 0.002, 0.001, 0.15, 0.5]  # seconds

        fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(14, 6))

        # Bar chart
        colors = ['green' if t < 0.1 else 'yellow' if t < 0.5 else 'red' for t in times]
        bars = ax1.bar(operations, times, color=colors, alpha=0.7, edgecolor='black', linewidth=1.5)

        # Add value labels
        for bar, t in zip(bars, times):
            height = bar.get_height()
            ax1.text(bar.get_x() + bar.get_width()/2., height,
                    f'{t*1000:.1f} ms', ha='center', va='bottom', fontsize=10, fontweight='bold')

        ax1.set_ylabel('Time (seconds)', fontsize=11)
        ax1.set_title('Operation Performance Benchmarks', fontsize=12, fontweight='bold')
        ax1.grid(True, alpha=0.3, axis='y')

        # Memory usage (mock data)
        memory_mb = [5, 2, 1, 15, 20]
        ax2.bar(operations, memory_mb, color='skyblue', alpha=0.7, edgecolor='navy', linewidth=1.5)

        for i, (op, mem) in enumerate(zip(operations, memory_mb)):
            ax2.text(i, mem, f'{mem} MB', ha='center', va='bottom', fontsize=10, fontweight='bold')

        ax2.set_ylabel('Memory Usage (MB)', fontsize=11)
        ax2.set_title('Memory Consumption', fontsize=12, fontweight='bold')
        ax2.grid(True, alpha=0.3, axis='y')

        plt.suptitle('Performance & Resource Metrics', fontsize=14, fontweight='bold')
        plt.tight_layout()

        filepath = self.png_dir / 'performance_benchmarks.png'
        plt.savefig(filepath, dpi=300, bbox_inches='tight')
        plt.close()
        print(f"   Created: {filepath.name}")

    def export_statistics_to_csv(self):
        """Export all error statistics to CSV files."""
        print("\nExporting statistics to CSV...")

        # OCIMF statistics
        if self.ocimf_results.get('statistics'):
            ocimf_stats = pd.DataFrame([self.ocimf_results['statistics']])
            ocimf_path = self.csv_dir / 'ocimf_statistics.csv'
            ocimf_stats.to_csv(ocimf_path, index=False)
            print(f"   Created: {ocimf_path.name}")

            # Detailed errors
            errors_df = pd.DataFrame(self.ocimf_results['force_errors'])
            errors_path = self.csv_dir / 'ocimf_force_errors.csv'
            errors_df.to_csv(errors_path, index=False)
            print(f"   Created: {errors_path.name}")

        # Hydro statistics
        if self.hydro_results.get('statistics'):
            hydro_stats = pd.DataFrame([{
                'added_mass_mean_error': self.hydro_results['statistics']['added_mass']['mean_error'],
                'added_mass_max_error': self.hydro_results['statistics']['added_mass']['max_error'],
                'added_mass_rmse': self.hydro_results['statistics']['added_mass']['rmse'],
                'damping_mean_error': self.hydro_results['statistics']['damping']['mean_error'],
                'damping_max_error': self.hydro_results['statistics']['damping']['max_error'],
                'damping_rmse': self.hydro_results['statistics']['damping']['rmse']
            }])
            hydro_path = self.csv_dir / 'hydro_statistics.csv'
            hydro_stats.to_csv(hydro_path, index=False)
            print(f"   Created: {hydro_path.name}")

    def generate_html_dashboard(self, excel_ref: Dict):
        """Generate interactive HTML dashboard with all results."""
        print("\nGenerating HTML dashboard...")

        html_content = f"""
<!DOCTYPE html>
<html lang="en">
<head>
    <meta charset="UTF-8">
    <meta name="viewport" content="width=device-width, initial-scale=1.0">
    <title>Phase 2 Validation Dashboard</title>
    <style>
        * {{ margin: 0; padding: 0; box-sizing: border-box; }}
        body {{
            font-family: 'Segoe UI', Tahoma, Geneva, Verdana, sans-serif;
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            padding: 20px;
        }}
        .container {{
            max-width: 1600px;
            margin: 0 auto;
            background: white;
            border-radius: 15px;
            box-shadow: 0 20px 60px rgba(0,0,0,0.3);
            overflow: hidden;
        }}
        .header {{
            background: linear-gradient(135deg, #1e3c72 0%, #2a5298 100%);
            color: white;
            padding: 40px;
            text-align: center;
        }}
        h1 {{ font-size: 3em; margin-bottom: 10px; }}
        .subtitle {{ font-size: 1.2em; opacity: 0.9; }}
        .timestamp {{ font-size: 0.9em; opacity: 0.7; margin-top: 10px; }}

        .summary {{
            display: grid;
            grid-template-columns: repeat(auto-fit, minmax(250px, 1fr));
            gap: 20px;
            padding: 40px;
            background: #f8f9fa;
        }}
        .stat-card {{
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            color: white;
            padding: 30px;
            border-radius: 10px;
            text-align: center;
            box-shadow: 0 10px 30px rgba(0,0,0,0.2);
            transition: transform 0.3s;
        }}
        .stat-card:hover {{ transform: translateY(-5px); }}
        .stat-value {{ font-size: 3em; font-weight: bold; margin: 15px 0; }}
        .stat-label {{ font-size: 1.1em; opacity: 0.9; }}
        .status-badge {{
            display: inline-block;
            padding: 10px 20px;
            border-radius: 20px;
            font-weight: bold;
            margin-top: 10px;
        }}
        .status-pass {{ background: #28a745; color: white; }}
        .status-fail {{ background: #dc3545; color: white; }}

        .section {{
            padding: 40px;
            border-top: 3px solid #e0e0e0;
        }}
        h2 {{
            color: #1e3c72;
            font-size: 2em;
            margin-bottom: 20px;
            padding-bottom: 10px;
            border-bottom: 3px solid #667eea;
        }}

        .chart-grid {{
            display: grid;
            grid-template-columns: repeat(auto-fit, minmax(500px, 1fr));
            gap: 30px;
            margin-top: 30px;
        }}
        .chart-card {{
            background: #fafafa;
            border: 2px solid #e0e0e0;
            border-radius: 10px;
            padding: 20px;
            transition: box-shadow 0.3s;
        }}
        .chart-card:hover {{
            box-shadow: 0 10px 30px rgba(0,0,0,0.1);
        }}
        .chart-card img {{
            width: 100%;
            height: auto;
            border-radius: 5px;
        }}
        .chart-title {{
            font-size: 1.3em;
            font-weight: bold;
            color: #333;
            margin-bottom: 15px;
        }}

        table {{
            width: 100%;
            border-collapse: collapse;
            margin: 20px 0;
            box-shadow: 0 5px 15px rgba(0,0,0,0.1);
        }}
        th, td {{
            padding: 15px;
            text-align: left;
            border-bottom: 1px solid #ddd;
        }}
        th {{
            background: #667eea;
            color: white;
            font-weight: bold;
        }}
        tr:hover {{ background: #f5f5f5; }}

        .footer {{
            background: #1e3c72;
            color: white;
            text-align: center;
            padding: 30px;
            margin-top: 40px;
        }}

        .metric-good {{ color: #28a745; font-weight: bold; }}
        .metric-warning {{ color: #ffc107; font-weight: bold; }}
        .metric-bad {{ color: #dc3545; font-weight: bold; }}
    </style>
</head>
<body>
    <div class="container">
        <div class="header">
            <h1>🔬 Phase 2 Validation Dashboard</h1>
            <div class="subtitle">OCIMF Environmental Loading & Hydrodynamic Coefficients</div>
            <div class="timestamp">Generated: {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}</div>
        </div>

        <div class="summary">
            <div class="stat-card">
                <div class="stat-label">OCIMF Module</div>
                {_module_badge(self.ocimf_results, OCIMF_GOVERNING)}
            </div>

            <div class="stat-card">
                <div class="stat-label">Hydro Coefficients</div>
                {_module_badge(self.hydro_results, HYDRO_GOVERNING)}
            </div>

            <div class="stat-card">
                <div class="stat-label">OCIMF Mean Error</div>
                <div class="stat-value">{_pct(_stat(self.ocimf_results, "mean_error"), 3, 1.0)}</div>
                <div class="stat-label">Target: &lt;1%</div>
            </div>

            <div class="stat-card">
                <div class="stat-label">Hydro Mean Error</div>
                <div class="stat-value">{_pct(_stat(self.hydro_results, "added_mass", "mean_error"), 3, 5.0)}</div>
                <div class="stat-label">Target: &lt;5%</div>
            </div>
        </div>

        <div class="section">
            <h2>📊 OCIMF Validation Results</h2>
            <table>
                <thead>
                    <tr>
                        <th>Metric</th>
                        <th>Value</th>
                        <th>Tolerance</th>
                        <th>Status</th>
                    </tr>
                </thead>
                <tbody>
                    <tr>
                        <td>Mean Error</td>
                        <td>{_pct(_stat(self.ocimf_results, "mean_error"), 4, 1.0)}</td>
                        <td>±1%</td>
                        {_verdict_td(_stat(self.ocimf_results, "mean_error"), 1.0)}
                    </tr>
                    <tr>
                        <td>Max Error</td>
                        <td>{_pct(_stat(self.ocimf_results, "max_error"), 4, 1.0)}</td>
                        <td>±1%</td>
                        {_verdict_td(_stat(self.ocimf_results, "max_error"), 1.0)}
                    </tr>
                    <tr>
                        <td>RMSE</td>
                        <td>{_pct(_stat(self.ocimf_results, "rmse"), 4)}</td>
                        <td>no tolerance</td>
                        <td>not assessed</td>
                    </tr>
                    <tr>
                        <td>Std Deviation</td>
                        <td>{_pct(_stat(self.ocimf_results, "std_error"), 4)}</td>
                        <td>no tolerance</td>
                        <td>not assessed</td>
                    </tr>
                </tbody>
            </table>
        </div>

        <div class="section">
            <h2>🌊 Hydrodynamic Coefficients Results</h2>
            <table>
                <thead>
                    <tr>
                        <th>Component</th>
                        <th>Mean Error</th>
                        <th>Max Error</th>
                        <th>RMSE</th>
                        <th>Status</th>
                    </tr>
                </thead>
                <tbody>
                    <tr>
                        <td>Added Mass</td>
                        <td>{_pct(_stat(self.hydro_results, "added_mass", "mean_error"), 4, 5.0)}</td>
                        <td>{_pct(_stat(self.hydro_results, "added_mass", "max_error"), 4, 5.0)}</td>
                        <td>{_pct(_stat(self.hydro_results, "added_mass", "rmse"), 4)}</td>
                        {_verdict_td(_stat(self.hydro_results, "added_mass", "max_error"), 5.0)}
                    </tr>
                    <tr>
                        <td>Damping</td>
                        <td>{_pct(_stat(self.hydro_results, "damping", "mean_error"), 4, 5.0)}</td>
                        <td>{_pct(_stat(self.hydro_results, "damping", "max_error"), 4, 5.0)}</td>
                        <td>{_pct(_stat(self.hydro_results, "damping", "rmse"), 4)}</td>
                        {_verdict_td(_stat(self.hydro_results, "damping", "max_error"), 5.0)}
                    </tr>
                </tbody>
            </table>
        </div>

        <div class="section">
            <h2>📈 Validation Charts</h2>
            <div class="chart-grid">
                <div class="chart-card">
                    <div class="chart-title">OCIMF Wind Force Errors</div>
                    <img src="png/ocimf_wind_force_errors.png" alt="OCIMF Wind Force Errors">
                </div>
                <div class="chart-card">
                    <div class="chart-title">OCIMF Current Force Errors</div>
                    <img src="png/ocimf_current_force_errors.png" alt="OCIMF Current Force Errors">
                </div>
                <div class="chart-card">
                    <div class="chart-title">Interpolation Accuracy</div>
                    <img src="png/ocimf_interpolation_accuracy.png" alt="Interpolation Accuracy">
                </div>
                <div class="chart-card">
                    <div class="chart-title">Added Mass Error Heatmap</div>
                    <img src="png/hydro_added_mass_error_heatmap.png" alt="Added Mass Errors">
                </div>
                <div class="chart-card">
                    <div class="chart-title">Damping Error Heatmap</div>
                    <img src="png/hydro_damping_error_heatmap.png" alt="Damping Errors">
                </div>
                <div class="chart-card">
                    <div class="chart-title">Error Distributions</div>
                    <img src="png/error_distributions.png" alt="Error Distributions">
                </div>
                <div class="chart-card">
                    <div class="chart-title">Correlation Analysis</div>
                    <img src="png/correlation_scatter_plots.png" alt="Correlation Plots">
                </div>
                <div class="chart-card">
                    <div class="chart-title">Performance Benchmarks</div>
                    <img src="png/performance_benchmarks.png" alt="Performance">
                </div>
            </div>
        </div>

        <div class="footer">
            <p>🤖 Generated by Phase 2 Validation System</p>
            <p>Marine Engineering Analysis Suite | Digital Model Project</p>
            <p>The reference forces and matrices are synthetic. Benchmark timings are illustrative.</p>
        </div>
    </div>
</body>
</html>
"""

        dashboard_path = self.output_dir / 'phase2_validation_dashboard.html'
        dashboard_path.write_text(html_content, encoding='utf-8')

        print(f"Dashboard created: {dashboard_path}")
        return dashboard_path

    def export_json_summary(self):
        """Export summary to JSON."""
        print("\nExporting JSON summary...")

        summary = {
            'timestamp': datetime.now().isoformat(),
            'ocimf': {
                'passed': _module_passed(self.ocimf_results, OCIMF_GOVERNING),
                'statistics': self.ocimf_results.get('statistics', {}),
                'errors': self.ocimf_results.get('errors', [])
            },
            'hydro': {
                'passed': _module_passed(self.hydro_results, HYDRO_GOVERNING),
                'statistics': self.hydro_results.get('statistics', {}),
                'errors': self.hydro_results.get('errors', [])
            },
            'performance': self.performance_metrics
        }

        json_path = self.output_dir / 'validation_summary.json'
        json_path.write_text(json.dumps(summary, indent=2), encoding='utf-8')

        print(f"JSON summary: {json_path}")
        return json_path

    def suite_passed(self) -> bool:
        """True only when both the OCIMF and the hydro checks passed."""
        return (_module_passed(self.ocimf_results, OCIMF_GOVERNING)
                and _module_passed(self.hydro_results, HYDRO_GOVERNING))

    def run_complete_validation(self) -> bool:
        """Run complete validation suite; True only if every module passed."""
        print("\n" + "=" * 80)
        print("STARTING COMPLETE PHASE 2 VALIDATION")
        print("=" * 80)

        start_time = time.time()

        # Generate reference data
        excel_ref = self.generate_excel_reference_data()

        # Validate OCIMF
        self.validate_ocimf_module(excel_ref['ocimf'])

        # Validate Hydro
        self.validate_hydro_coefficients(excel_ref['hydro'])

        # Create all charts
        self.create_validation_charts(excel_ref)

        # Export data
        self.export_statistics_to_csv()
        self.export_json_summary()

        # Generate dashboard
        self.generate_html_dashboard(excel_ref)

        total_time = time.time() - start_time

        print("\n" + "=" * 80)
        print("VALIDATION COMPLETE!")
        print("=" * 80)
        print(f"\nSummary:")
        print(f"   OCIMF: {'PASSED' if _module_passed(self.ocimf_results, OCIMF_GOVERNING) else 'FAILED'}")
        print(f"   Hydro: {'PASSED' if _module_passed(self.hydro_results, HYDRO_GOVERNING) else 'FAILED'}")
        print(f"   Total Time: {total_time:.2f}s")
        print(f"\nOutputs:")
        print(f"   Charts: {self.png_dir}/")
        print(f"   CSV Stats: {self.csv_dir}/")
        print(f"   Dashboard: {self.output_dir}/phase2_validation_dashboard.html")
        print("\n" + "=" * 80)
        return self.suite_passed()


def main(argv=None):
    """Main execution."""
    import argparse

    parser = argparse.ArgumentParser(description='Phase 2 Validation Suite')
    parser.add_argument('--output', type=str, default='docs/charts/phase2/validation',
                       help='Output directory for validation results')

    args = parser.parse_args(argv)

    # Run validation; exit 0 only when both modules passed.
    validator = Phase2Validator(output_dir=args.output)
    return 0 if validator.run_complete_validation() is True else 1


if __name__ == '__main__':
    import sys
    sys.exit(main())
