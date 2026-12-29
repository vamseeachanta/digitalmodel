#!/usr/bin/env python
"""
Fatigue Damage Calculation Module
==================================

This module calculates fatigue damage using S-N curves and Miner's rule.
It processes stress ranges and cycle counts to determine accumulated damage
and estimate fatigue life.

Key Features:
- Multiple S-N curve standards (ABS, DNV, API, Eurocode)
- Bi-linear S-N curves with endurance limits
- Miner's rule for damage accumulation
- Design life assessment
- Mean stress correction (optional)
- Thickness correction factors

Input Files Required:
- stress_ranges/FC###_stress.csv: Stress range data from tension_stress_conversion module
- sn_curve_parameters.yml: S-N curve parameters configuration
- configuration_weights.csv: Vessel configuration operational weights
"""

import csv
import os
import pandas as pd
import numpy as np
from pathlib import Path
from typing import Dict, List, Tuple, Optional, Union
import logging
from datetime import datetime

from digitalmodel.common.validate import in_range, non_negative, non_negative_values, positive, real
import yaml
import json

from digitalmodel.fatigue import c203_sn_tables as _c203
from digitalmodel.fatigue import sn_library as _sn_library
from digitalmodel.structural.fatigue_apps.fatigue_damage_calculator import (
    FatigueDamageCalculator as CurveCalculator,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.reporting.display import NOT_EVALUATED, format_ratio, is_missing


def _dnv_air_preset(curve_class: str) -> Dict:
    """DNV-RP-C203 (October 2011) Table 2-1 class in air, both segments."""
    p = _c203.BILINEAR[curve_class]
    return {
        "log_a1": p.log_a1_air,
        "m1": p.m1,
        "log_a2": p.log_a2,
        "m2": p.m2,
        "threshold_cycles": _c203.N_KNEE_AIR,
        "endurance_limit": 0.0,
        "description": f"DNV {curve_class} curve in air, DNV-RP-C203 (October 2011) Table 2-1",
    }

def _library_air_preset(
    curve_id: str,
    endurance_limit: Optional[float] = None,
    cutoff_cycles: Optional[float] = None,
    description: str = "",
) -> Dict:
    """Bilinear preset from :mod:`digitalmodel.fatigue.sn_library` (#6317).

    The first segment defines the knee stress. Rounded catalogue intercepts
    can leave a small jump in cycles there. Preserve both intercepts. The
    infinite-life stress is given or taken on segment two at ``cutoff_cycles``.
    """
    rec = _sn_library.get_library_curve(curve_id)
    if cutoff_cycles is not None:
        endurance_limit = 10 ** ((rec.log_a2 - np.log10(cutoff_cycles)) / rec.m2)
    return {
        "log_a1": rec.log_a1,
        "m1": rec.m1,
        "log_a2": rec.log_a2,
        "m2": rec.m2,
        "threshold_cycles": rec.n_transition,
        "endurance_limit": float(endurance_limit or 0.0),
        "description": description,
    }


# Set up logging
logging.basicConfig(
    level=logging.INFO,
    format='%(asctime)s - %(levelname)s - %(message)s'
)
logger = logging.getLogger(__name__)


class SNCurve:
    """S-N curve implementation for fatigue analysis"""
    
    def __init__(self, curve_type: str = "ABS_E_in_air"):
        """
        Initialize S-N curve with specified standard
        
        Args:
            curve_type: Type of S-N curve to use
        """
        self.curve_type = curve_type
        self.parameters = self._load_sn_parameters(curve_type)
        
    def _load_sn_parameters(self, curve_type: str) -> Dict:
        """
        Load S-N curve parameters for specified type
        
        Args:
            curve_type: Type of S-N curve
        
        Returns:
            Dictionary of S-N curve parameters
        """
        # Standard S-N curve parameters
        abs_e = CurveCalculator.CURVES["ABS_E_AIR"]
        sn_curves = {
            "ABS_E_in_air": {
                "log_a1": abs_e.log_a1,
                "m1": abs_e.m1,
                "log_a2": abs_e.log_a2,
                "m2": abs_e.m2,
                "threshold_cycles": abs_e.transition_cycles,
                "endurance_limit": 0.0,  # Table 1 continues below the knee with slope 5.
                "description": "ABS E curve in air"
            },
            # DNV-RP-C203 (October 2011) Table 2-1, from the shared table
            # module; the m2 = 5 branch continues below the 1e7 knee with no
            # cut-off (2011 section 2.4), as for ABS E above (#4265 item 3).
            "DNV_C_in_air": _dnv_air_preset("C"),
            "DNV_D_in_air": _dnv_air_preset("D"),
            # From the S-N catalogue, as above (#6317). API RP 2A-WSD 21st
            # edition Table 5.5.1-1 curve WJ: no fatigue limit is stated.
            "API_WJ_in_air": _library_air_preset(
                "API-RP-2A:WJ:air", endurance_limit=0.0,
                description=(
                    "API WJ curve in air, API RP 2A-WSD 21st edition Table 5.5.1-1. "
                    "Rounded catalogue intercepts give about 9,923,541 cycles just "
                    "below the knee (67.0914 MPa), 0.76% below the 10,000,000 cycles at it."
                ),
            ),
            # EN 1993-1-9 detail category 80: m = 3 to the knee at 5e6, m = 5
            # to the cut-off limit at 1e8 cycles (clause 7.1), below which the
            # life is infinite (#6317).
            "Eurocode3_80": _library_air_preset(
                "EC3:Cat80:air", cutoff_cycles=1e8,
                description="Eurocode 3 detail category 80, EN 1993-1-9",
            ),
        }
        
        if not isinstance(curve_type, str) or curve_type not in sn_curves:
            raise ValueError(f"Unknown S-N curve type: {curve_type!r}")
        return sn_curves[curve_type]
    
    def calculate_cycles_to_failure(self, stress_range: float) -> float:
        """
        Calculate number of cycles to failure for given stress range
        
        Args:
            stress_range: Stress range in MPa
        
        Returns:
            Number of cycles to failure
        """
        stress_range = non_negative("stress_range", stress_range)
        
        # Check against endurance limit
        if stress_range <= self.parameters.get('endurance_limit', 0):
            return float('inf')
        
        # Switch at the knee stress of the first segment, retaining catalogue rounding.
        N_threshold = self.parameters['threshold_cycles']
        S_threshold = 10 ** ((self.parameters['log_a1'] - np.log10(N_threshold)) / self.parameters['m1'])
        
        # Bi-linear S-N curve
        if stress_range >= S_threshold:
            # Low cycle regime (slope m1)
            N = 10 ** ((self.parameters['log_a1'] - self.parameters['m1'] * np.log10(stress_range)))
        else:
            # High cycle regime (slope m2)
            N = 10 ** ((self.parameters['log_a2'] - self.parameters['m2'] * np.log10(stress_range)))
        
        return N


def _check_condition_ids(values):
    ids = non_negative_values("condition_id", values)
    if (ids < 1).any() or (ids != np.floor(ids)).any():
        raise ValueError("condition_id must be a positive integer")
    return ids


# Fatigue conditions CSV headings (Row, Occurrence (%), ...) and the documented
# INPUT_FILE_STRUCTURE.md names map to one field name each.
_CONDITION_ALIASES = {
    "Row": "condition_id",
    "Occurrence (%)": "occurrence_pct",
    "Wind Speed (m/s)": "wind_speed",
    "Wind Dir (°)": "wind_direction",
    "Hs (m)": "hs",
    "Tp (s)": "tp",
    "Wave Dir (°)": "wave_direction",
}


def read_csv_unique_headings(path, aliases=None):
    """Read a UTF-8 conditions or weights CSV with equal-width records.

    Optional heading aliases must map distinct columns to distinct names.
    Parse numeric fields once and preserve missing cells for domain validation.
    """
    with Path(path).open(encoding="utf-8-sig", newline="") as stream:
        reader = csv.reader(stream, strict=True)
        header = next((row for row in reader if row), None)
        if not header:
            raise ValueError(f"{path}: missing CSV header")
        headings = [aliases.get(name, name) for name in header] if aliases is not None else header
        if len(set(headings)) != len(headings):
            raise ValueError(f"Repeated CSV headings in {path}")
        records = []
        for row in reader:
            if not row:  # An empty line is [], a quoted empty field is [''].
                continue
            if len(row) != len(header):
                raise ValueError(
                    f"{path} line {reader.line_num}: expected {len(header)} fields, got {len(row)}"
                )
            records.append(row)

    frame = pd.DataFrame(records, columns=header)
    numeric = {*_CONDITION_ALIASES, *_CONDITION_ALIASES.values(), "weight_pct"}
    for column in frame.columns.intersection(numeric):
        frame[column] = pd.to_numeric(frame[column])
    return frame


def _condition_columns(frame):
    """Accept the fatigue conditions CSV headings and the Python field names.

    IDs are unique positive integers. Without IDs, unique nonnegative
    integer index labels map to file IDs by adding one. Optional occurrence
    percentages must be finite, nonnegative and total at most 100.
    """
    conditions = frame.rename(columns=_CONDITION_ALIASES)
    if not conditions.columns.is_unique:
        raise ValueError("Ambiguous fatigue condition columns")
    if "occurrence_pct" in conditions:
        percentages = non_negative_values("occurrence_pct", conditions["occurrence_pct"].to_numpy())
        if percentages.sum() > 100 + 1e-10:
            raise ValueError("Total occurrence_pct exceeds 100%")
    if "condition_id" in conditions:
        _check_condition_ids(conditions["condition_id"])
    else:
        # Filtering or sorting preserves labels but changes row positions.
        index = conditions.index
        non_negative_values("condition_id index", index)
        if len(index) and index.inferred_type != "integer":
            raise ValueError("Provide condition_id for a non-integer index")
        conditions["condition_id"] = [int(label) + 1 for label in index]
    if not conditions["condition_id"].is_unique:
        raise ValueError("condition_id values must be unique")
    return conditions


class FatigueDamageCalculator:
    """Calculates fatigue damage using Miner's rule"""
    
    def __init__(self,
                 sn_curve_type: str = "ABS_E_in_air",
                 design_life_years: float = 25.0,
                 safety_factor: float = 1.0,
                 output_dir: str = "output/fatigue_damage"):
        """
        Initialize fatigue damage calculator
        
        Args:
            sn_curve_type: Type of S-N curve to use
            design_life_years: Design life in years
            safety_factor: Safety factor for damage calculation
            output_dir: Directory for damage outputs
        """
        self.sn_curve = SNCurve(sn_curve_type)
        self.design_life_years = positive("design_life_years", design_life_years)
        self.safety_factor = positive("safety_factor", safety_factor)
        self.output_dir = Path(output_dir)
        self.output_dir.mkdir(parents=True, exist_ok=True)
        
        # Time constants
        self.seconds_per_year = 365.25 * 24 * 3600
        
        logger.info(f"Initialized with S-N curve: {sn_curve_type}")
        logger.info(f"Design life: {design_life_years} years")
        logger.info(f"Safety factor: {safety_factor}")
    
    def calculate_damage(self,
                        stress_ranges: np.ndarray,
                        cycle_counts: np.ndarray,
                        duration_seconds: float = 200.0) -> float:
        """
        Calculate fatigue damage using Miner's rule
        
        Args:
            stress_ranges: Array of stress ranges in MPa
            cycle_counts: Array of corresponding cycle counts
            duration_seconds: Duration of the time series in seconds
        
        Returns:
            Accumulated damage value
        """
        positive("duration_seconds", duration_seconds)
        return sum(self._bin_damage(stress_ranges, cycle_counts), 0.0)

    def _bin_damage(self, stress_ranges, cycle_counts):
        """Miner contributions n_i / N_i in input order."""
        ranges = non_negative_values("stress_ranges", stress_ranges)
        counts = non_negative_values("cycle_counts", cycle_counts)
        if ranges.ndim != 1 or ranges.shape != counts.shape:
            raise ValueError("stress_ranges and cycle_counts must be equal-length vectors")
        return [n / self.sn_curve.calculate_cycles_to_failure(s) for s, n in zip(ranges, counts)]

    def calculate_annual_damage(self,
                               damage: float,
                               duration_seconds: float,
                               occurrence_percentage: float = 100.0) -> float:
        """
        Convert damage to annual basis with occurrence weighting
        
        Args:
            damage: Damage for the duration
            duration_seconds: Duration of analysis in seconds
            occurrence_percentage: Percentage of time this condition occurs
        
        Returns:
            Annual damage value
        """
        damage = non_negative("damage", damage)
        duration_seconds = positive("duration_seconds", duration_seconds)
        occurrence_percentage = in_range("occurrence_percentage", occurrence_percentage, 0, 100)
        # Scale to annual basis
        repetitions_per_year = self.seconds_per_year / duration_seconds
        annual_damage = damage * repetitions_per_year
        
        # Apply occurrence weighting
        weighted_damage = annual_damage * (occurrence_percentage / 100.0)
        
        return weighted_damage
    
    def calculate_fatigue_life(self, annual_damage: float) -> float:
        """
        Calculate fatigue life based on annual damage
        
        Args:
            annual_damage: Annual damage rate
        
        Returns:
            Fatigue life in years
        """
        annual_damage = non_negative("annual_damage", annual_damage)
        if annual_damage == 0:
            return float('inf')
        
        # Apply safety factor
        factored_damage = annual_damage * self.safety_factor
        
        # Life = 1 / annual_damage (Miner's rule: failure when damage = 1)
        fatigue_life = 1.0 / factored_damage
        
        return fatigue_life
    
    def process_stress_file(self,
                           stress_file: Union[str, Path],
                           occurrence_percentage: float = 100.0,
                           duration_seconds: float = 200.0) -> Dict:
        """
        Process a stress range file to calculate fatigue damage
        
        Args:
            stress_file: Path to stress range CSV file
            occurrence_percentage: Percentage occurrence of this condition
            duration_seconds: Duration of the time series
        
        Returns:
            Dictionary with damage results
        """
        stress_file = Path(stress_file)
        
        # Read stress data
        with open(stress_file, 'r') as f:
            lines = f.readlines()
            data_start = 0
            for i, line in enumerate(lines):
                if not line.startswith('#'):
                    data_start = i
                    break
        
        df = pd.read_csv(stress_file, skiprows=data_start)
        
        if not {"stress_mpa", "cycles"}.issubset(df.columns):
            raise ValueError("Expected stress_mpa and cycles from tension_stress_conversion")

        if len(df) == 0:
            self.calculate_annual_damage(0.0, duration_seconds, occurrence_percentage)
            logger.warning(f"No stress ranges found in {stress_file}")
            return {
                'file': stress_file.name,
                'damage': 0.0,
                'annual_damage': 0.0,
                'fatigue_life': float('inf'),
                'statistics': {}
            }
        
        # Get stress ranges and cycle counts
        stress_ranges = df['stress_mpa'].values
        cycle_counts = df['cycles'].values
        contributions = self._bin_damage(stress_ranges, cycle_counts)
        damage = sum(contributions, 0.0)

        # Calculate annual damage
        annual_damage = self.calculate_annual_damage(damage, duration_seconds, occurrence_percentage)
        
        # Calculate fatigue life
        fatigue_life = self.calculate_fatigue_life(annual_damage)
        
        # Calculate statistics
        statistics = {
            'num_stress_ranges': len(stress_ranges),
            'max_stress': float(np.max(stress_ranges)) if len(stress_ranges) > 0 else 0,
            'total_cycles': float(np.sum(cycle_counts)) if len(cycle_counts) > 0 else 0,
            'damage_per_cycle': damage / np.sum(cycle_counts) if np.sum(cycle_counts) > 0 else 0,
            'critical_stress': float(stress_ranges[np.argmax(contributions)])
        }
        
        result = {
            'file': stress_file.name,
            'damage': damage,
            'annual_damage': annual_damage,
            'fatigue_life': fatigue_life,
            'occurrence_pct': occurrence_percentage,
            'statistics': statistics
        }
        
        return result
    
    def process_configuration(self,
                            stress_dir: Union[str, Path],
                            fatigue_conditions: pd.DataFrame,
                            config_name: str,
                            config_weight: float) -> pd.DataFrame:
        """
        Process all stress files for a vessel configuration
        
        Args:
            stress_dir: Directory containing stress files
            fatigue_conditions: Conditions accepted by _condition_columns.
                Omitted occurrences split exposure equally.
            config_name: Nonblank configuration name
            config_weight: Finite operational weight from 0 to 100 percent
        
        Returns:
            DataFrame with damage results for all conditions
        """
        if not isinstance(config_name, str) or not config_name.strip():
            raise ValueError("config_name must be a nonblank string")
        stress_dir = Path(stress_dir)
        results = []
        
        logger.info(f"Processing configuration: {config_name} (weight: {config_weight}%)")
        
        config_weight = in_range("config_weight", config_weight, 0, 100)
        conditions = _condition_columns(fatigue_conditions)
        for condition in conditions.to_dict("records"):
            condition_id = int(condition["condition_id"])
            occurrence = condition.get('occurrence_pct', 100.0 / len(conditions))
            
            # Process each strut
            for strut in range(1, 9):
                # Look for stress file
                pattern = f"FC{condition_id:03d}_*Strut{strut}*stress.csv"
                stress_files = list(stress_dir.glob(pattern))
                
                if not stress_files:
                    # Try alternative pattern
                    pattern = f"*FC{condition_id:03d}*S{strut}*stress.csv"
                    stress_files = list(stress_dir.glob(pattern))
                
                if stress_files:
                    # Process first matching file
                    result = self.process_stress_file(stress_files[0], occurrence)
                    
                    result['config'] = config_name
                    result['config_weight'] = config_weight
                    result['condition_id'] = condition_id
                    result['strut'] = strut
                    result['weighted_annual_damage'] = result['annual_damage'] * (config_weight / 100.0)
                    
                    results.append(result)
        
        # Create DataFrame
        results_df = pd.DataFrame(results)
        
        # Save configuration results
        config_output = self.output_dir / f"{config_name}_damage.csv"
        results_df.to_csv(config_output, index=False)
        
        return results_df
    
    def aggregate_damage(self, all_results: pd.DataFrame) -> Dict:
        """
        Aggregate damage across all conditions and configurations
        
        Args:
            all_results: DataFrame with all damage results
        
        Returns:
            Dictionary with aggregated results
        """
        aggregated = {}
        
        # Check every row before filtering and summing (pandas skips NaN).
        _check_condition_ids(all_results["condition_id"])
        struts = non_negative_values("strut", all_results["strut"])
        if not np.isin(struts, range(1, 9)).all():
            raise ValueError("strut must be an integer between 1 and 8")
        for column in ("annual_damage", "weighted_annual_damage"):
            non_negative_values(column, all_results[column])

        # Group by configuration and strut
        for config in all_results['config'].unique():
            config_data = all_results[all_results['config'] == config]
            
            aggregated[config] = {}
            
            for strut in range(1, 9):
                strut_data = config_data[config_data['strut'] == strut]
                
                if len(strut_data) > 0:
                    total_damage = strut_data['weighted_annual_damage'].sum()
                    fatigue_life = self.calculate_fatigue_life(total_damage)
                    
                    critical = strut_data['annual_damage'].argmax()
                    aggregated[config][f'Strut{strut}'] = {
                        'annual_damage': total_damage,
                        'fatigue_life': fatigue_life,
                        'critical_condition': int(strut_data['condition_id'].iloc[critical])
                    }
        
        return aggregated
    
    def generate_fatigue_report(self, aggregated_results: Dict, save_path: Optional[str] = None) -> str:
        """
        Generate comprehensive fatigue analysis report
        
        Args:
            aggregated_results: Aggregated damage results
            save_path: Path to save report
        
        Returns:
            Report text
        """
        report = []
        report.append("=" * 80)
        report.append("FATIGUE DAMAGE ANALYSIS REPORT")
        report.append("=" * 80)
        report.append("")
        
        report.append(f"Generated: {datetime.now().isoformat()}")
        report.append(f"S-N Curve: {self.sn_curve.curve_type}")
        report.append(f"Design Life: {self.design_life_years} years")
        report.append(f"Safety Factor: {self.safety_factor}")
        report.append("")
        
        report.append("CONFIGURATION RESULTS:")
        report.append("-" * 40)
        
        # Lives are shown with the digits that keep one just short of the design
        # life from reading as the design life beside its FAIL; a missing life
        # reads "not evaluated" and is never OK or PASS (#5438).
        design = self.design_life_years

        def life_text(life: float) -> str:
            return format_ratio(life, 1, limit=design)

        def life_status(life: float) -> str:
            if is_missing(life):
                return "NOT EVALUATED"
            return "PASS" if within_limit(design, life) else "FAIL"

        for config, strut_results in aggregated_results.items():
            report.append(f"\n{config}:")

            # Find critical strut (shortest evaluated life)
            min_life = float('inf')
            critical_strut = None

            for strut, data in strut_results.items():
                life = data['fatigue_life']
                if not is_missing(life) and real("fatigue_life", life) < min_life:
                    min_life = life
                    critical_strut = strut

                status = {"PASS": "✓ OK", "FAIL": "✗ FAIL"}.get(life_status(life), "NOT EVALUATED")
                life_shown = life_text(life) + ("" if is_missing(life) else " years")
                report.append(f"  {strut}: {life_shown} {status}")

            if critical_strut is None:
                report.append(f"  Critical: {NOT_EVALUATED}")
            else:
                report.append(f"  Critical: {critical_strut} ({life_text(min_life)} years)")

        report.append("")
        report.append("DESIGN COMPLIANCE:")
        report.append("-" * 40)

        overall = []
        for config, strut_results in aggregated_results.items():
            statuses = [life_status(data['fatigue_life']) for data in strut_results.values()]
            lives = [data['fatigue_life'] for data in strut_results.values()
                     if not is_missing(data['fatigue_life'])]
            status = ("FAIL" if "FAIL" in statuses
                      else "NOT EVALUATED" if "NOT EVALUATED" in statuses or not lives
                      else "PASS")
            overall.append(status)
            min_text = life_text(min(lives)) + " years" if lives else NOT_EVALUATED
            report.append(f"{config}: {status} (Min life: {min_text})")

        report.append("")
        overall_status = ("FAIL" if "FAIL" in overall
                          else "NOT EVALUATED" if "NOT EVALUATED" in overall or not overall
                          else "PASS")
        report.append(f"Overall Status: {overall_status}")

        report_text = "\n".join(report)
        
        if save_path:
            with open(save_path, 'w', encoding='utf-8') as f:
                f.write(report_text)
            logger.info(f"Report saved to: {save_path}")
        
        return report_text


def main():
    """Main execution function"""
    import argparse
    
    parser = argparse.ArgumentParser(description="Fatigue Damage Calculation")
    parser.add_argument('--stress-dir', default='output/stress_ranges',
                       help='Directory containing stress range files')
    parser.add_argument('--output-dir', default='output/fatigue_damage',
                       help='Output directory for damage results')
    parser.add_argument('--sn-curve', default='ABS_E_in_air',
                       choices=['ABS_E_in_air', 'DNV_C_in_air', 'DNV_D_in_air', 
                               'API_WJ_in_air', 'Eurocode3_80'],
                       help='S-N curve type')
    parser.add_argument('--design-life', type=float, default=25.0,
                       help='Design life in years')
    parser.add_argument('--safety-factor', type=float, default=1.0,
                       help='Safety factor for damage')
    parser.add_argument('--fatigue-conditions', default='input/fatigue_conditions.csv',
                       help='Path to fatigue conditions file')
    parser.add_argument('--single-file', default=None,
                       help='Process single stress file')
    
    args = parser.parse_args()
    
    # Create calculator
    calculator = FatigueDamageCalculator(
        sn_curve_type=args.sn_curve,
        design_life_years=args.design_life,
        safety_factor=args.safety_factor,
        output_dir=args.output_dir
    )
    
    if args.single_file:
        # Process single file
        result = calculator.process_stress_file(args.single_file)
        logger.info(f"Damage: {result['damage']:.6f}")
        logger.info(f"Annual Damage: {result['annual_damage']:.6f}")
        logger.info(f"Fatigue Life: {result['fatigue_life']:.1f} years")
    else:
        # Batch mode is not wired to process_configuration(); refuse rather than
        # report lives that no stress file produced (#6509).
        parser.error("batch mode is not implemented; pass --single-file <stress.csv>, "
                     "or call FatigueDamageCalculator.process_configuration() from Python")

if __name__ == "__main__":
    main()
