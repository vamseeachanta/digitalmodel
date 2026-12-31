"""
Load Scaling Module for Fatigue Analysis
=========================================
Main module for performing load scaling based on reference seastates.

This module implements the core load scaling methodology:
1. Reads reference seastate data and fatigue seastate definitions
2. Selects appropriate reference conditions for each fatigue seastate
3. Applies wind and wave scaling factors
4. Generates scaled tension time series
5. Outputs results in specified format
"""

import csv
import os
import logging
import re
from numbers import Integral
import yaml
import pandas as pd
import numpy as np
from typing import Dict, List, Tuple, Optional, Any
from dataclasses import dataclass
from pathlib import Path
import warnings

from digitalmodel.common import validate

# NIST Metric (SI) Prefixes. Only the legacy tension names may omit the unit.
_FORCE_TO_KN = {"N": 0.001, "kN": 1.0, "MN": 1000.0}
_UNMARKED_KN = {"tension", "effective tension", "effectivetension",
                "tension at vessel end", "effective tension at vessel end"}
_FORCE_TOKEN = re.compile(
    r"(?:[QRYZEPTGMkhdcmµμnpfazyrq]|da)?N"
    r"|(?i:n|kn|mn|[km]?lbf?s?|kips?|kgf|t[ef]?|ton(?:ne)?s?)"
)
_BRACKETED_FORCE = re.compile(r"\(\s*[kM]?N\s*\)|\[\s*[kM]?N\s*\]")
_TIME_SECONDS = re.compile(r"seconds|t_s|time(?:_s|\s*\(\s*s\s*\)|\s*\[\s*s\s*\])?", re.I)

# Configure logging
logging.basicConfig(
    level=logging.INFO,
    format='%(asctime)s - %(name)s - %(levelname)s - %(message)s'
)
logger = logging.getLogger(__name__)


def _number(value, name, *, positive=False, signed=False):
    """Read a finite real or numeric field, nonnegative unless signed or positive."""
    try:
        if isinstance(value, str):
            value = float(value)
        if positive:
            return validate.positive(name, value)
        if signed:
            return validate.finite(name, value)
        return validate.non_negative(name, value)
    except (TypeError, ValueError, OverflowError):
        raise ValueError(f"Invalid {name}: {value!r}") from None


def _reference_numbers(column):
    # Skip unusable candidates. Pandas otherwise maps a boolean to 0 or 1.
    values = column.mask(column.map(lambda x: isinstance(x, (bool, np.bool_))))
    return pd.to_numeric(values, errors="coerce")


def _direction_distance(column, target):
    # Compare signed and unsigned bearings on the same circle.
    degrees = _reference_numbers(column)
    return abs((degrees - target + 180) % 360 - 180)


@dataclass
class ScalingFactors:
    """Container for wind and wave scaling factors"""
    wind_factor: float
    wave_factor: float
    wind_reference: str
    wave_reference: str
    wind_match_quality: str
    wave_match_quality: str


@dataclass
class LoadCase:
    """Container for load case data"""
    config: str
    fatigue_condition: str
    strut: int
    scaled_tension: np.ndarray
    scaling_factors: ScalingFactors
    time_vector: np.ndarray


class LoadScalingProcessor:
    """Main processor for load scaling calculations"""
    
    def __init__(self, config_file: str):
        """
        Initialize the load scaling processor
        
        Args:
            config_file: Path to YAML configuration file
        """
        self.config_file = config_file
        self.config = self._load_config()
        self.reference_metadata = None
        self.fatigue_seastates = None
        self.reference_data = {}
        self.reference_times = {}
        self.results = []
        
    def _load_config(self) -> Dict[str, Any]:
        """Load and validate configuration from YAML file"""
        try:
            with open(self.config_file, 'r') as f:
                config = yaml.safe_load(f)
            logger.info(f"Configuration loaded from {self.config_file}")
            return config
        except Exception as e:
            logger.error(f"Failed to load configuration: {e}")
            raise
            
    def load_input_data(self):
        """Load all input data files"""
        logger.info("Loading input data...")
        
        # Load reference seastate metadata
        ref_meta_file = self.config['input_data']['reference_seastate']['metadata_file']
        self.reference_metadata = pd.read_csv(ref_meta_file)
        logger.info(f"Loaded {len(self.reference_metadata)} reference seastate definitions")
        
        # Load fatigue seastates
        fatigue_file = self.config['input_data']['fatigue_seastates']['metadata_file']
        self.fatigue_seastates = pd.read_csv(fatigue_file)
        logger.info(f"Loaded {len(self.fatigue_seastates)} fatigue seastates")
        
        # Validate occurrence sums to 100%
        total_occurrence = self.fatigue_seastates['Occurrence (%)'].sum()
        if abs(total_occurrence - 100.0) > 0.1:
            logger.warning(f"Fatigue seastate occurrences sum to {total_occurrence}%, expected 100%")
            
    def load_reference_data(self, config: str, env_ref: str, strut: int) -> np.ndarray:
        """Read a nonempty finite tension history and return kN.

        Config and env_ref are nonblank filename components. Strut is a
        positive integer. Signed tensions use N, kN or MN. Only names in
        _UNMARKED_KN default to kN and the tension header appears once. The
        one optional time header is Time, time_s, t_s or Seconds, with finite,
        strictly increasing seconds; any other header naming time, sec or
        seconds, or starting with a t token, is refused.
        """
        for name, value in (("config", config), ("env_ref", env_ref)):
            if (not isinstance(value, str) or not value.strip()
                    or re.search(r'[\\/:*?"<>|\x00-\x1f]', value)):
                raise ValueError(f"{name} must be a filename component")
        try:
            validate.positive("strut", strut)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if not isinstance(strut, Integral):
            raise ValueError("strut must be a positive integer")
        data_folder = self.config['input_data']['reference_seastate']['data_folder']
        file_name = f"{config}_mwl_{env_ref}_Strut{strut}.csv"
        file_path = os.path.join(data_folder, file_name)
        
        # Check cache first
        cache_key = (config, env_ref, str(strut))
        if cache_key in self.reference_data:
            return self.reference_data[cache_key]
            
        try:
            # Load CSV file
            df = pd.read_csv(file_path, skip_blank_lines=False, float_precision="round_trip")
            if not isinstance(df.index, pd.RangeIndex):
                raise ValueError(f"Unexpected reference CSV fields in {file_path}")
            tension_column = self.config['input_data']['reference_seastate']['tension_column']
            if not isinstance(tension_column, str) or not tension_column.strip():
                raise ValueError("tension_column must be a nonblank header")
            
            if tension_column not in df.columns:
                # Try alternative column names
                alt_columns = ['Effective Tension at Vessel End', 'Effective Tension (kN)', 
                              'Tension (kN)', 'EffectiveTension', 'Effective Tension']
                for col in alt_columns:
                    if col in df.columns:
                        tension_column = col
                        break
                else:
                    available_cols = ', '.join(df.columns.tolist())
                    raise ValueError(f"Tension column '{tension_column}' not found in {file_path}. Available columns: {available_cols}")
                    
            tensions = validate.finite_values("tension samples", df[tension_column])
            if not tensions.size:
                raise ValueError(f"Expected finite tension samples in {tension_column}")

            # Underscores also delimit tokens. Only complete force labels may
            # appear in brackets, and a compound unit like N/m is not a force.
            units = {
                token for token in re.split(r"[\W_]+", tension_column)
                if _FORCE_TOKEN.fullmatch(token)
            }
            bare_name = " ".join(tension_column.casefold().replace("_", " ").split())
            if (len(units) > 1 or not units.issubset(_FORCE_TO_KN)
                    or (not units and bare_name not in _UNMARKED_KN)
                    or re.search(r"[][()/]", _BRACKETED_FORCE.sub("", tension_column))):
                raise ValueError(f"Unsupported tension units in {tension_column}")
            unit = next(iter(units), "kN")
            if unit != "kN":
                tensions = validate.finite_values(
                    "tension samples in kN", tensions * _FORCE_TO_KN[unit]
                )

            # pandas renames a repeated header to "name.1", so read the raw row.
            with open(file_path, newline="", encoding="utf-8-sig") as f:
                header = next(csv.reader(f), [])
            if header.count(tension_column) != 1:
                raise ValueError(f"Duplicate tension column {tension_column} in {file_path}")

            # Any header naming time or seconds is a recorded clock, never
            # ignored: it is either a supported seconds column or refused.
            time_columns = [
                c for c in df if c != tension_column and (
                    re.search(r"time", c, re.I)
                    or re.match(r"t(?:[\W_]|$)", c.strip(), re.I)
                    or re.search(r"(?:^|[\W_])sec(?:ond)?s?(?:[\W_]|$)", c, re.I))
            ]
            if len(time_columns) > 1:
                raise ValueError(f"Ambiguous time columns: {time_columns}")
            if time_columns:
                column = time_columns[0]
                if not _TIME_SECONDS.fullmatch(column.strip()):
                    raise ValueError(f"Unsupported time column or units: {column}")
                times = validate.finite_values("time samples", df[column])
                if not np.all(times[1:] > times[:-1]):
                    raise ValueError(f"Invalid time samples in {column}")
                self.reference_times[cache_key] = times
            self.reference_data[cache_key] = tensions
            return tensions
            
        except Exception as e:
            logger.error(f"Failed to load reference data from {file_path}: {e}")
            raise
            
    def select_reference_conditions(self, fatigue_state: pd.Series) -> Tuple[str, str]:
        """
        Select best matching reference conditions for a fatigue seastate
        
        Args:
            fatigue_state: Row from fatigue seastates dataframe
            
        Returns:
            Tuple of (wind_reference, wave_reference)
        """
        # Extract fatigue parameters
        wind_dir = fatigue_state.get('Wind Dir (deg)', fatigue_state.get('Wind Dir (°)', None))
        if wind_dir is None:
            raise KeyError(f"Wind direction column not found in fatigue state: {fatigue_state.keys()}")
        wind_dir = _number(wind_dir, "Wind Dir", signed=True)
        wave_dir = fatigue_state.get('Wave Dir (deg)', fatigue_state.get('Wave Dir (°)', None))
        if wave_dir is None:
            raise KeyError(f"Wave direction column not found in fatigue state: {fatigue_state.keys()}")
        wave_dir = _number(wave_dir, "Wave Dir", signed=True)
        wave_tp = _number(fatigue_state['Tp (s)'], "Tp (s)", positive=True)
        
        # Filter reference metadata for wind and wave conditions
        wind_refs = self.reference_metadata[
            self.reference_metadata['env reference'].str.contains('wind', na=False)
        ].copy()
        
        wave_refs = self.reference_metadata[
            self.reference_metadata['env reference'].str.contains('wave', na=False)
        ].copy()
        
        # Select closest wind reference by direction
        wind_reference = self._select_closest_by_direction(
            wind_refs, wind_dir, 'Wind Dir [deg]'
        )
        
        # Select closest wave reference by direction and period
        wave_reference = self._select_closest_wave_reference(
            wave_refs, wave_dir, wave_tp
        )
        
        return wind_reference, wave_reference
        
    def _select_closest_by_direction(self, refs: pd.DataFrame, target_dir: float, 
                                     dir_column: str) -> str:
        """Select reference with closest direction match"""
        distance = _direction_distance(refs[dir_column], target_dir)
        if not np.isfinite(distance).any():
            raise ValueError(f"No valid reference for {dir_column}")
        return refs.loc[distance.idxmin(), 'env reference']

    def _select_closest_wave_reference(self, refs: pd.DataFrame, 
                                       target_dir: float, target_tp: float) -> str:
        """Select wave reference by direction and period"""
        refs = refs.copy()
        refs['dir_diff'] = _direction_distance(refs['Wave Dir [deg]'], target_dir)
        periods = _reference_numbers(refs['Tp [s]'])
        refs['tp_diff'] = abs(periods.where(periods > 0) - target_tp)

        # Combined score (weighted)
        dir_weight = 0.7
        tp_weight = 0.3
        refs['score'] = (refs['dir_diff'] / 180) * dir_weight + \
                       (refs['tp_diff'] / 10) * tp_weight
        
        # Find best match
        if not np.isfinite(refs['score']).any():
            raise ValueError("No valid wave direction and period reference")
        best_match = refs.loc[refs['score'].idxmin()]
        return best_match['env reference']
        
    def calculate_scaling_factors(self, fatigue_state: pd.Series, 
                                  wind_ref: str, wave_ref: str) -> ScalingFactors:
        """
        Calculate wind and wave scaling factors
        
        Args:
            fatigue_state: Fatigue seastate parameters
            wind_ref: Selected wind reference
            wave_ref: Selected wave reference
            
        Returns:
            ScalingFactors object with calculated factors
        """
        def reference_row(name):
            rows = self.reference_metadata[self.reference_metadata["env reference"] == name]
            if len(rows) != 1:
                raise ValueError(f"Expected one reference for {name}, found {len(rows)}")
            return rows.iloc[0]

        wind_ref_data = reference_row(wind_ref)
        wave_ref_data = reference_row(wave_ref)

        # Wind scaling: (V_fatigue / V_reference)^2
        v_fatigue = _number(fatigue_state['Wind Speed (m/s)'], "Wind Speed (m/s)")
        v_reference = _number(wind_ref_data['Vw [m/s]'], "Vw [m/s]", positive=True)
        wind_factor = (v_fatigue / v_reference) ** 2

        # Wave scaling: Hs_fatigue / Hs_reference
        hs_fatigue = _number(fatigue_state['Hs (m)'], "Hs (m)")
        hs_reference = _number(wave_ref_data['Hs [m]'], "Hs [m]", positive=True)
        wave_factor = hs_fatigue / hs_reference

        validation = self.config['load_scaling']['validation']

        def clip_factor(factor, kind):
            low, high = (f"{bound}_{kind}_scaling_factor" for bound in ("min", "max"))
            lower = _number(validation[low], low)
            upper = _number(validation[high], high)
            if lower > upper:
                raise ValueError(f"{low} exceeds {high}")
            return np.clip(factor, lower, upper)

        wind_factor = clip_factor(wind_factor, "wind")
        wave_factor = clip_factor(wave_factor, "wave")

        # Determine match quality
        wind_match = "exact" if abs(v_fatigue - v_reference) < 1.0 else "approximate"
        wave_match = "exact" if abs(hs_fatigue - hs_reference) < 0.05 else "approximate"
        
        return ScalingFactors(
            wind_factor=wind_factor,
            wave_factor=wave_factor,
            wind_reference=wind_ref,
            wave_reference=wave_ref,
            wind_match_quality=wind_match,
            wave_match_quality=wave_match
        )
        
    def apply_scaling(self, config: str, fatigue_idx: int, strut: int) -> LoadCase:
        """Combine aligned histories for a nonblank config and positive integer strut.

        fatigue_idx is a zero-based integer row index. The fallback grid uses
        a finite positive step in seconds. Recorded times must agree to 1 ns.
        """
        try:
            validate.in_range("fatigue_idx", fatigue_idx, 0, len(self.fatigue_seastates),
                              high_inclusive=False)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if not isinstance(fatigue_idx, Integral):
            raise ValueError("fatigue_idx must identify a fatigue seastate")
        fatigue_idx = int(fatigue_idx)
        fatigue_state = self.fatigue_seastates.iloc[fatigue_idx]
        
        # Select reference conditions
        wind_ref, wave_ref = self.select_reference_conditions(fatigue_state)
        
        # Load reference time series
        wind_tensions = self.load_reference_data(config, wind_ref, strut)
        wave_tensions = self.load_reference_data(config, wave_ref, strut)
        
        # Calculate scaling factors
        scaling_factors = self.calculate_scaling_factors(
            fatigue_state, wind_ref, wave_ref
        )
        
        # Apply scaling: Effective_tension = scaled_wind + scaled_wave
        if len(wind_tensions) != len(wave_tensions):
            raise ValueError("Wind and wave histories must have equal sample counts")
        # Use the configured grid only for histories without recorded times.
        series = self.config.get("processing", {}).get("time_series", {})
        step = _number(series.get("time_step_seconds", 0.1), "time_step_seconds", positive=True)
        grid = np.arange(len(wind_tensions)) * step
        wind_time = self.reference_times.get((config, wind_ref, str(strut)), grid)
        wave_time = self.reference_times.get((config, wave_ref, str(strut)), grid)
        if wind_time is not wave_time and not np.allclose(wind_time, wave_time, rtol=0, atol=1e-9):
            raise ValueError("Wind and wave sample times must match")
        time_vector = (wave_time if wind_time is grid else wind_time).copy()
        scaled_wind = wind_tensions * scaling_factors.wind_factor
        scaled_wave = wave_tensions * scaling_factors.wave_factor
        scaled_tension = scaled_wind + scaled_wave

        # Create load case result
        fc_number = fatigue_idx + 1
        return LoadCase(
            config=config,
            fatigue_condition=f"FC{fc_number:03d}",
            strut=strut,
            scaled_tension=scaled_tension,
            scaling_factors=scaling_factors,
            time_vector=time_vector
        )
        
    def process_all_cases(self):
        """Process all combinations of configurations, fatigue states, and struts"""
        configs = self.config['input_data']['vessel_configurations']['configs']
        struts = self.config['input_data']['vessel_configurations']['struts']
        
        total_cases = len(configs) * len(self.fatigue_seastates) * len(struts)
        processed = 0
        
        logger.info(f"Processing {total_cases} load cases...")
        
        for config_data in configs:
            config = config_data['id']
            logger.info(f"Processing configuration: {config}")
            
            for fatigue_idx in range(len(self.fatigue_seastates)):
                for strut in struts:
                    try:
                        # Process single load case
                        load_case = self.apply_scaling(config, fatigue_idx, strut)
                        self.results.append(load_case)
                        
                        processed += 1
                        if processed % 10 == 0:
                            logger.info(f"Processed {processed}/{total_cases} cases")
                            
                    except Exception as e:
                        logger.error(f"Failed to process {config}_FC{fatigue_idx+1:03d}_Strut{strut}: {e}")
                        if not self.config.get('execution', {}).get('error_handling', {}).get('continue_on_error', False):
                            raise
                            
        logger.info(f"Completed processing {len(self.results)} load cases")
        
    def save_outputs(self):
        """Save processed results to output files"""
        output_config = self.config['output']
        base_folder = output_config['base_folder']
        
        # Try to use efficient output format
        import sys
        module_dir = os.path.dirname(os.path.abspath(__file__))
        parent_dir = os.path.dirname(os.path.dirname(os.path.dirname(module_dir)))
        efficient_module_path = os.path.join(parent_dir, 'digitalmodel', 'structural', 'fatigue_apps')
        if efficient_module_path not in sys.path:
            sys.path.insert(0, efficient_module_path)
        
        try:
            from load_scaling_efficient_v2 import EfficientOutputWriterV2
            use_efficient = True
        except ImportError:
            try:
                from load_scaling_efficient import EfficientOutputWriter
                use_efficient = True
            except ImportError:
                logger.warning("Efficient output module not found, using standard format")
                use_efficient = False
        
        if use_efficient:
            # Use efficient output format with metadata extraction
            logger.info(f"Saving outputs to {base_folder} using enhanced efficient format")
            try:
                writer = EfficientOutputWriterV2(base_folder)
            except NameError:
                writer = EfficientOutputWriter(base_folder)
            
            # Save all results using efficient format
            for load_case in self.results:
                writer.write_scaled_tension(
                    config_id=load_case.config,
                    fc_number=int(load_case.fatigue_condition[2:]),
                    strut_number=load_case.strut,
                    time_series=load_case.time_vector,
                    scaled_tension=load_case.scaled_tension,
                    wind_factor=load_case.scaling_factors.wind_factor,
                    wave_factor=load_case.scaling_factors.wave_factor,
                    wind_reference=load_case.scaling_factors.wind_reference,
                    wave_reference=load_case.scaling_factors.wave_reference
                )
            
            # Finalize and write metadata
            writer.finalize()
        else:
            # Fallback to standard format
            os.makedirs(base_folder, exist_ok=True)
            logger.info(f"Saving outputs to {base_folder}")
            
            for load_case in self.results:
                # Generate filename
                file_name = output_config['file_naming']['pattern'].format(
                    config=load_case.config,
                    fc_number=int(load_case.fatigue_condition[2:]),
                    strut_number=load_case.strut,
                    type='scaled_tension'
                )
                
                file_path = os.path.join(base_folder, file_name)
                
                # Prepare data for saving
                data = pd.DataFrame({
                    'Time (s)': load_case.time_vector,
                    'Scaled Tension (kN)': load_case.scaled_tension,
                    'Wind Factor': load_case.scaling_factors.wind_factor,
                    'Wave Factor': load_case.scaling_factors.wave_factor,
                    'Wind Reference': load_case.scaling_factors.wind_reference,
                    'Wave Reference': load_case.scaling_factors.wave_reference
                })
                
                # Save to CSV
                data.to_csv(file_path, index=False)
            
        # Save summary report
        if output_config.get('generate_summary', True):
            self._save_summary_report()
            
        logger.info("Output files saved successfully")
        
    def _save_summary_report(self):
        """Generate and save summary report"""
        output_folder = self.config['output']['base_folder']
        summary_file = os.path.join(output_folder, 'scaling_factors_applied.csv')
        
        summary_data = []
        for load_case in self.results:
            summary_data.append({
                'Configuration': load_case.config,
                'Fatigue Condition': load_case.fatigue_condition,
                'Strut': load_case.strut,
                'Wind Factor': load_case.scaling_factors.wind_factor,
                'Wave Factor': load_case.scaling_factors.wave_factor,
                'Wind Reference': load_case.scaling_factors.wind_reference,
                'Wave Reference': load_case.scaling_factors.wave_reference,
                'Wind Match': load_case.scaling_factors.wind_match_quality,
                'Wave Match': load_case.scaling_factors.wave_match_quality
            })
            
        summary_df = pd.DataFrame(summary_data)
        summary_df.to_csv(summary_file, index=False)
        logger.info(f"Summary report saved to {summary_file}")
        
    def run(self):
        """Execute the complete load scaling pipeline"""
        logger.info("Starting load scaling analysis...")
        
        try:
            self.results.clear()
            self.reference_data.clear()
            self.reference_times.clear()
            self.load_input_data()
            
            # Process all load cases
            self.process_all_cases()
            
            # Save outputs
            self.save_outputs()
            
            logger.info("Load scaling analysis completed successfully")
            
        except Exception as e:
            logger.error(f"Load scaling analysis failed: {e}")
            raise


def main():
    """
    Main entry point for load scaling with argument parsing
    """
    import argparse
    
    parser = argparse.ArgumentParser(
        description='Load Scaling Analysis for Fatigue Assessment',
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="""
Examples:
    # Run with configuration file
    python -m digitalmodel.structural.fatigue_apps.load_scaling config.yml
    
    # Run with verbose output
    python load_scaling.py config.yml --verbose
    
    # Override output directory
    python load_scaling.py config.yml -o custom_output/
        """
    )
    
    parser.add_argument(
        'config_file',
        type=str,
        help='Path to YAML configuration file'
    )
    
    parser.add_argument(
        '-v', '--verbose',
        action='store_true',
        help='Enable verbose logging'
    )
    
    parser.add_argument(
        '-o', '--output-dir',
        type=str,
        help='Override output directory from configuration'
    )
    
    args = parser.parse_args()
    
    # Set logging level
    if args.verbose:
        logging.basicConfig(level=logging.DEBUG)
    
    # Create processor
    processor = LoadScalingProcessor(args.config_file)
    
    # Override output directory if specified
    if args.output_dir:
        processor.config['output']['base_folder'] = args.output_dir
        logger.info(f"Output directory overridden to: {args.output_dir}")
    
    # Run processing
    processor.run()


if __name__ == "__main__":
    import sys
    main()
    sys.exit(0)
