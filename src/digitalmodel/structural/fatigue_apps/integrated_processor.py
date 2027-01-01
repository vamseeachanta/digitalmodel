#!/usr/bin/env python
"""
Integrated Production Data Processor with Rainflow Counting and Fatigue Analysis
Processes 4 vessel configurations with complete fatigue life estimation
"""

import os
import re
import sys
from math import fsum, isclose
from numbers import Integral
import pandas as pd
import numpy as np
from pint import get_application_registry
from pathlib import Path
from typing import Dict, List, Tuple, Optional
from dataclasses import dataclass, replace
import logging

# Add parent directory to path to import modules
sys.path.append(str(Path(__file__).parent.parent.parent.parent))

from digitalmodel.structural.fatigue_apps._reference_csv import RepeatedHeaderError, read_unique_csv

# Import existing modules
from digitalmodel.common.validate import finite, finite_values, in_range, non_negative, positive, real
from digitalmodel.structural.fatigue_apps._reference_inputs import (
    TimestampError, _validate_condition, elapsed_seconds, time_column,
)
from digitalmodel.structural.fatigue_apps.rainflow_counter import RainflowCounter
from digitalmodel.structural.fatigue_apps.fatigue_damage_calculator import (
    FatigueDamageCalculator, SNCurveParameters
)
from digitalmodel.structural.fatigue_apps.reference_seastate_processor import (  # noqa: F401
    TensionToStressConverter, stress_converter_for
)

# Set up logging
logging.basicConfig(
    level=logging.INFO,
    format='%(asctime)s - %(levelname)s - %(message)s'
)
logger = logging.getLogger(__name__)


# Orcina's FF code displays kN or kpf. Include other common force labels
# (NIST SP 811, Appendix B.9). Stop at the operator so later labels stay visible.
_FORCE_UNIT = re.compile(
    r"\b(?:(?:da|[a-zA-Zµμ])?N"
    r"|(?i:kpf|k?lb[fs]?|kip[fs]?|kgf|tef|tf|ozf|dyn|dyne|poundal|kp|kilopond"
    r"|ton(?:ne)?s?|(?:pound|kilogram)s?[ -]force|(?:mega)?newtons?))\b"
    r"(?:/|\s*[·*^])?"
)
_LOCATION = re.compile(r"[A-Z][^\W\d_]*(?:\s+(?:[A-Z][^\W\d_]*|\d+))+")


@dataclass
class Configuration:
    """Vessel configuration data"""
    name: str
    weight: float
    description: str
    
@dataclass
class FatigueCondition:
    """Fatigue condition parameters"""
    id: int
    wind_speed: float  # m/s
    wind_dir: float    # degrees
    hs: float          # m
    tp: float          # s
    wave_dir: float    # degrees
    occurrence: float  # percentage


def _select_conditions(conditions, max_conditions):
    """Select the first positive integer count of conditions, or all for None."""
    if max_conditions is not None:
        if isinstance(max_conditions, bool) or not isinstance(max_conditions, Integral):
            raise ValueError("max_conditions must be a positive integer or None")
        positive("max_conditions", max_conditions)
    return conditions[:max_conditions]


def _validate_batch(struts, conditions):
    if len(set(struts)) != len(struts):
        raise ValueError("Duplicate strut numbers would count the same damage twice")
    if not conditions:
        raise ValueError("Fatigue conditions cannot be empty")
    # Subsets are allowed, but mutually exclusive states cannot exceed a year.
    total = fsum(in_range("occurrence", c.occurrence, 0, 100) for c in conditions)
    if total > 100 and not isclose(total, 100):
        raise ValueError("Total occurrence exceeds 100%")


class ProductionDataHandler:
    """Handles production data loading and processing"""
    
    def __init__(self, base_path: str = None, sample_timesteps: int = 1000):
        """Use a data directory (None for discovery) and an integer sample count >= 2."""
        if base_path is None:
            # Production data lives under DIGITALMODEL_PRIVATE_DATA.
            prod_path = Path(os.environ.get("DIGITALMODEL_PRIVATE_DATA", "<project_data>")) / "ctr9" / "fatigue_wsp_method" / "07c_fatigue" / "csv"
            sample_path = Path("sample_data")
            
            if prod_path.exists():
                self.base_path = prod_path
                logger.info(f"Using production data: {prod_path}")
            elif sample_path.exists():
                self.base_path = sample_path
                logger.info(f"Using sample data: {sample_path}")
            else:
                raise ValueError("No data source found")
        else:
            self.base_path = Path(base_path)
        
        if (
            isinstance(sample_timesteps, bool)
            or not isinstance(sample_timesteps, Integral)
            or finite("sample_timesteps", sample_timesteps) < 2
        ):
            raise ValueError("sample_timesteps must be an integer of at least 2")
        self.sample_timesteps = sample_timesteps
        
        # Define configurations with operational weights
        self.configurations = {
            'fsts_l015': Configuration(
                name='fsts_l015',
                weight=46.25,
                description='FSTs Light (15% loaded)'
            ),
            'fsts_l095': Configuration(
                name='fsts_l095', 
                weight=46.25,
                description='FSTs Full (95% loaded)'
            ),
            'fsts_l015_125km3_l100_pb': Configuration(
                name='fsts_l015_125km3_l100_pb',
                weight=3.75,
                description='FSTs Light + LNGC Full (Port Berthing)'
            ),
            'fsts_l095_125km3_l000_pb': Configuration(
                name='fsts_l095_125km3_l000_pb',
                weight=3.75,
                description='FSTs Full + LNGC Light (Port Berthing)'
            )
        }
    
    def get_reference_dirs(self, config_name: str) -> List[str]:
        """Get all reference directories for a configuration"""
        config_path = self.base_path / config_name
        if not config_path.exists():
            logger.warning(f"Configuration path does not exist: {config_path}")
            return []
        return [d.name for d in config_path.iterdir() if d.is_dir()]
    
    def parse_reference_dir(self, ref_dir: str) -> Dict:
        """Parse reference directory name to extract parameters"""
        parts = ref_dir.split('_')
        
        if parts[0] == 'wind':
            return {
                'type': 'wind',
                'direction': int(parts[1].replace('deg', '')),
                'speed': 10.0
            }
        elif parts[0] == 'wave':
            return {
                'type': 'wave',
                'direction': int(parts[1].replace('deg', '')),
                'hs': 0.5,
                'tp': float(parts[-1].replace('Tp', '').replace('cs', '')) / 100 if 'Tp' in parts[-1] else 2.7
            }
        return {}
    
    def load_strut_data(self, config_name: str, ref_dir: str, strut_num: int,
                       use_sample: bool = True) -> Tuple[np.ndarray, np.ndarray]:
        """Read finite seconds and kN for a positive integer strut.

        Supply nonblank directory names without NUL characters and a Boolean
        sampling flag. Read exactly one named seconds column.
        Time and tension samples must be finite real numbers.
        Accept the symbol kN or the case-insensitive words kilonewton and
        kilonewtons. A spaced slash may introduce a location: a word that
        is not a unit, or two or more capitalized words or numbers such as
        "A End". Reject compound units and other force declarations.
        Legacy headers assume kN unless a single bracketed token is ambiguous.
        """
        for name, value in (("config_name", config_name), ("ref_dir", ref_dir)):
            if not isinstance(value, str) or not value.strip() or "\0" in value:
                raise ValueError(f"{name} must be a nonblank directory name without NUL")
        if not isinstance(use_sample, (bool, np.bool_)):
            raise TypeError("use_sample must be a Boolean")
        positive("strut_num", strut_num)
        if not isinstance(strut_num, Integral):
            raise ValueError("strut_num must be an integer")
        file_path = self.base_path / config_name / ref_dir / f"Strut{strut_num}.csv"
        
        if not file_path.exists():
            logger.warning(f"File does not exist: {file_path}")
            return np.array([]), np.array([])
        
        try:
            df = read_unique_csv(file_path, encoding='latin-1')
            
            # Find vessel end tension column
            vessel_end_columns = [col for col in df.columns if 'Vessel End' in col and 'Effective' in col]
            if not vessel_end_columns:
                vessel_end_columns = [col for col in df.columns if 'FST' in col and 'Vessel' in col]
            
            if vessel_end_columns:
                tension_col = vessel_end_columns[0]
            else:
                logger.warning(f"Could not find vessel end tension column in {file_path}")
                return np.array([]), np.array([])
            
            time_data = df[time_column(df, file_path)].values
            tension_data = df[tension_col].values
            
            if use_sample and len(time_data) > self.sample_timesteps:
                time_data = time_data[:self.sample_timesteps]
                tension_data = tension_data[:self.sample_timesteps]
            
        except (RepeatedHeaderError, TimestampError):
            raise
        except Exception as e:
            logger.error(f"Error loading {file_path}: {e}")
            return np.array([]), np.array([])

        # Normalize only the spelled-out unit. Keep symbols case-sensitive
        # and scan the whole header for conflicts and compound units.
        header = re.sub(r"(?i)\bkilonewtons?\b", "kN", tension_col.replace("_", " "))
        units = _FORCE_UNIT.findall(header)
        # A slash separated from kN can introduce a label or a denominator.
        # Check unit names without maintaining a list of component names.
        # A capitalized phrase of two or more words, such as "A End" or
        # "Mid Deck", is a location even when its first word names a unit.
        compound = False
        for text in re.findall(r"\bkN\s+/\s*([^()\[\],]*)", header):
            text = text.strip()
            token = re.match(r"\d+|[^\W\d_]+", text)
            if not token or _LOCATION.fullmatch(text):
                continue
            token = token.group()
            compound |= token.isdecimal() or token in get_application_registry()
        # Without a force declaration, a lone symbol such as (unknown)
        # could be an unsupported unit. With kN, other labels describe the load.
        ambiguous = not units and re.search(r"[(\[]\s*[^()\[\]\s]+\s*[)\]]", header)
        if ambiguous or compound or any(unit != "kN" for unit in units):
            raise ValueError(f"Expected tension in kN, got {tension_col!r}")
        return finite_values("time", time_data), finite_values("tension", tension_data)


class IntegratedFatigueProcessor:
    """Integrated processor with rainflow counting and fatigue damage calculation"""
    
    def __init__(self, data_handler: ProductionDataHandler, sn_curve: Optional[SNCurveParameters] = None,
                 scf: float = 1.0, design_life_years: float = 20.0,
                 stress_table_path: Optional[str] = None):
        self.data_handler = data_handler
        self.base_wind_speed = 10.0  # m/s
        self.base_hs = 0.5  # m
        
        # Initialize components
        self.rainflow_counter = RainflowCounter(gate_value=0.0001)  # 0.01% gate
        self.stress_converter = stress_converter_for(stress_table_path)
        
        self.sn_curve = replace(FatigueDamageCalculator.CURVES['ABS_E_AIR'] if sn_curve is None else sn_curve)
        self.fatigue_calculator = FatigueDamageCalculator(
            sn_curve=self.sn_curve,
            scf=scf,
            design_life_years=design_life_years
        )
        
        # Load fatigue conditions
        self.fatigue_conditions = self.load_fatigue_conditions()
    
    def load_fatigue_conditions(self) -> List[FatigueCondition]:
        """Read the six required physical columns and an optional integer Row.

        Speeds and heights are nonnegative. Period is positive for nonzero
        waves and otherwise nonnegative. Directions are finite degrees and
        occurrence is a percentage in [0, 100]. An absent file uses sample data.
        """
        fatigue_file = Path("input/fatigue_conditions.csv")
        if not fatigue_file.exists():
            return self.create_sample_fatigue_conditions()

        df = read_unique_csv(fatigue_file)
        fields = {
            "wind_speed": "Wind Speed (m/s)",
            "wind_dir": "Wind Dir (°)",
            "hs": "Hs (m)",
            "tp": "Tp (s)",
            "wave_dir": "Wave Dir (°)",
            "occurrence": "Occurrence (%)",
        }
        missing = [field for field in fields.values() if field not in df.columns]
        if missing:
            raise ValueError(f"Missing required fatigue columns: {', '.join(missing)}")

        conditions = []
        for number, row in enumerate(df.to_dict("records"), 1):
            row_id = row.get("Row", number)
            if not finite("Row", row_id).is_integer():
                raise ValueError("Row must be an integer")
            values = {name: finite(field, row[field]) for name, field in fields.items()}
            condition = FatigueCondition(id=int(row_id), **values)
            _validate_condition(condition)
            conditions.append(condition)
        return conditions

    def create_sample_fatigue_conditions(self) -> List[FatigueCondition]:
        """Create sample fatigue conditions for testing"""
        sample_conditions = [
            (5, 0, 0.15, 1.93, 0, 7.76),
            (10, 45, 0.25, 2.70, 45, 5.50),
            (15, 90, 0.35, 3.47, 120, 3.25),
        ]
        
        conditions = []
        for i, (ws, wd, hs, tp, wvd, occ) in enumerate(sample_conditions, 1):
            conditions.append(FatigueCondition(
                id=i,
                wind_speed=ws,
                wind_dir=wd,
                hs=hs,
                tp=tp,
                wave_dir=wvd,
                occurrence=occ
            ))
        
        return conditions
    
    def select_closest_reference(self, config_name: str, ref_type: str,
                                direction: float, tp: Optional[float] = None) -> str:
        """Select the closest reference seastate based on parameters"""
        ref_dirs = self.data_handler.get_reference_dirs(config_name)
        
        if not ref_dirs:
            return ""
        
        typed_refs = []
        for ref_dir in ref_dirs:
            params = self.data_handler.parse_reference_dir(ref_dir)
            if params.get('type') == ref_type:
                typed_refs.append((ref_dir, params))
        
        if not typed_refs:
            return ""
        
        best_ref = None
        best_score = float('inf')
        
        for ref_dir, params in typed_refs:
            dir_diff = abs(params['direction'] - direction) % 360
            if dir_diff > 180:
                dir_diff = 360 - dir_diff
            
            score = dir_diff
            
            if ref_type == 'wave' and tp is not None and 'tp' in params:
                tp_diff = abs(params['tp'] - tp)
                score += tp_diff * 50
            
            if score < best_score:
                best_score = score
                best_ref = ref_dir
        
        return best_ref or ""
    
    def process_fatigue_condition(self, config_name: str, condition: FatigueCondition,
                                 strut_num: int) -> Dict:
        """Combine aligned kN histories for a positive integer strut and integer case.

        A nonblank configuration, finite directions, nonnegative wind and waves,
        positive period for waves and 0 to 100 percent occurrence are required.
        Missing histories and histories with no ranges give no result.
        """
        if not isinstance(config_name, str) or not config_name.strip() or "\0" in config_name:
            raise ValueError("Expected a nonblank config_name without NUL")
        positive("strut_num", strut_num)
        if not isinstance(strut_num, Integral):
            raise ValueError("strut_num must be an integer")
        _validate_condition(condition)
        finite("condition id", condition.id)
        if not isinstance(condition.id, Integral):
            raise ValueError("condition id must be an integer")

        # Calculate scaling factors
        wind_scale = (condition.wind_speed / self.base_wind_speed) ** 2
        wave_scale = condition.hs / self.base_hs
        
        # Select closest references
        wind_ref = self.select_closest_reference(config_name, 'wind', condition.wind_dir)
        wave_ref = self.select_closest_reference(config_name, 'wave', condition.wave_dir, condition.tp)
        
        if not wind_ref or not wave_ref:
            logger.warning(f"Could not find references for FC{condition.id:03d}")
            return {}
        
        # Load reference data
        wind_time, wind_tension = self.data_handler.load_strut_data(config_name, wind_ref, strut_num)
        wave_time, wave_tension = self.data_handler.load_strut_data(config_name, wave_ref, strut_num)
        
        if len(wind_tension) == 0 or len(wave_tension) == 0:
            return {}
        
        sample_seconds = elapsed_seconds(wind_time, wave_time)

        # Scale and combine
        scaled_wind = wind_tension * wind_scale
        scaled_wave = wave_tension * wave_scale
        effective_tension = scaled_wind + scaled_wave
        
        # Apply rainflow counting
        tension_ranges, cycle_counts = self.rainflow_counter.count_cycles(effective_tension)
        if not len(tension_ranges):
            return {}
        
        # Convert tension ranges to stress ranges
        stress_ranges = np.array([self.stress_converter.convert_to_stress(t) for t in tension_ranges])
        
        # Calculate fatigue damage
        damage = 0.0
        for stress_range, cycles in zip(stress_ranges, cycle_counts):
            if stress_range > 0:
                # Calculate cycles to failure
                n_failure = self.fatigue_calculator.cycles_to_failure(stress_range)
                # Accumulate damage
                damage += cycles / n_failure
        
        # Weight by occurrence percentage
        weighted_damage = damage * (condition.occurrence / 100.0)
        
        # Scale to annual damage
        seconds_per_year = 365.25 * 24 * 3600
        annual_damage = weighted_damage * (seconds_per_year / sample_seconds)
        
        # Calculate fatigue life
        fatigue_life = 1.0 / annual_damage if annual_damage > 0 else float('inf')
        
        return {
            'config': config_name,
            'condition_id': condition.id,
            'strut': strut_num,
            'tension_ranges': len(tension_ranges),
            'max_tension': float(np.max(effective_tension)),
            'min_tension': float(np.min(effective_tension)),
            'mean_tension': float(np.mean(effective_tension)),
            'max_stress_range': float(np.max(stress_ranges)),
            'damage': damage,
            'weighted_damage': weighted_damage,
            'annual_damage': annual_damage,
            'fatigue_life_years': fatigue_life,
            'occurrence_pct': condition.occurrence
        }

def summarize_struts(weight_pct, strut_damages):
    """Fatigue life per strut from annual damage summed over its conditions."""
    weight_pct = in_range("weight_pct", weight_pct, 0, 100)
    lives = {}
    for strut, damage in strut_damages.items():
        damage = non_negative("annual_damage", damage)
        lives[strut] = 1.0 / damage if damage > 0 else float('inf')
    critical_strut = min(lives, key=lives.get)
    return {
        'weight_pct': weight_pct,
        'critical_strut': critical_strut,
        'min_fatigue_life': lives[critical_strut],
        'strut_lives': lives,
    }


def _overall_life(summaries, missing=()):
    """Accumulate damage on each physical strut before selecting the worst.

    Returns None (life withheld) when any required contribution is missing:
    a skipped configuration or a condition and strut without data, passed in
    ``missing`` or listed in a summary's ``missing_contributions``. Counting a
    missing contribution as zero damage would overstate the life.
    """
    gaps = list(missing)
    for summary in summaries.values():
        gaps.extend(summary.get("missing_contributions", ()))
    if gaps:
        logger.warning("Overall fatigue life withheld: %d missing contribution(s): %s",
                       len(gaps), ", ".join(map(str, gaps)))
        return None
    if not summaries:
        return None
    struts = next(iter(summaries.values()))["strut_lives"].keys()
    if not struts or any(s["strut_lives"].keys() != struts for s in summaries.values()):
        return None
    weights = [in_range("weight_pct", s["weight_pct"], 0, 100) for s in summaries.values()]
    total = fsum(weights)
    if not isclose(total, 100):
        if total < 100:  # The CLI can select a subset of configurations.
            logger.warning("Overall fatigue life withheld: weights cover %g%%", total)
            return None
        raise ValueError("Configuration weights exceed 100%")
    damages = {}
    for summary, weight_pct in zip(summaries.values(), weights):
        weight = weight_pct / 100
        for strut, life in summary["strut_lives"].items():
            life = real("strut life", life)
            if not life > 0:  # Positive infinity represents measured zero damage.
                raise ValueError("strut life must be positive")
            damages[strut] = damages.get(strut, 0.0) + weight / life
    worst = max(damages.values(), default=0.0)
    return 1.0 / worst if worst else float("inf")


def main(data_path=None, *, processor=None, output_path="output", strut_nums=(1, 2),
         max_conditions: Optional[int] = 3, stress_table_path: Optional[str] = None):
    """Main execution function with integrated fatigue analysis.

    The defaults are the demonstration subset: struts 1 and 2 and the first
    three conditions. Pass ``max_conditions=None`` to run every condition.
    """
    logger.info("=" * 60)
    logger.info("INTEGRATED FATIGUE ANALYSIS WITH RAINFLOW & DAMAGE")
    logger.info("=" * 60)
    
    # Initialize handlers
    if processor is None:
        if not stress_table_path:
            raise ValueError("stress_table_path is required for analysis")
        processor = IntegratedFatigueProcessor(ProductionDataHandler(base_path=data_path, sample_timesteps=1000),
                                               stress_table_path=stress_table_path)
    data_handler = processor.data_handler
    conditions = _select_conditions(processor.fatigue_conditions, max_conditions)
    _validate_batch(strut_nums, conditions)
    
    # Create output directories
    output_base = Path(output_path)
    output_base.mkdir(exist_ok=True)
    
    # Results storage
    all_results = []
    config_summary = {}
    missing = []

    # Process each configuration
    for config_name, config in data_handler.configurations.items():
        logger.info(f"\nProcessing {config_name} (Weight: {config.weight}%)")
        logger.info(f"Description: {config.description}")
        
        config_path = data_handler.base_path / config_name
        if not config_path.exists():
            logger.warning(f"Skipping {config_name} - path does not exist")
            missing.append(f"{config_name} (no data folder)")
            continue
        
        ref_dirs = data_handler.get_reference_dirs(config_name)
        logger.info(f"Found {len(ref_dirs)} reference seastates")
        
        config_output = output_base / config_name
        config_output.mkdir(exist_ok=True)
        
        # Store damage accumulation for this configuration
        strut_damages = {}
        config_missing = []
        
        # Process fatigue conditions
        for condition in conditions:
            # Process struts
            for strut_num in strut_nums:
                logger.info(f"  Processing FC{condition.id:03d} - Strut{strut_num}")
                
                # Process with full fatigue analysis
                result = processor.process_fatigue_condition(
                    config_name, condition, strut_num
                )
                
                if result:
                    all_results.append(result)
                    key = f"Strut{strut_num}"
                    strut_damages[key] = strut_damages.get(key, 0.0) + result['annual_damage']
                else:
                    config_missing.append(f"{config_name} FC{condition.id:03d} Strut{strut_num}")
        
        # Calculate configuration fatigue life
        if strut_damages:
            config_summary[config_name] = summarize_struts(config.weight, strut_damages)
            config_summary[config_name]['missing_contributions'] = config_missing
        else:
            missing.extend(config_missing)
    
    # Save detailed results
    if all_results:
        results_df = pd.DataFrame(all_results)
        results_file = output_base / "integrated_fatigue_results.csv"
        results_df.to_csv(results_file, index=False)
        processor.fatigue_calculator.save_curve_parameters(results_file)
        
        overall_life = _overall_life(config_summary, missing)

        # Print summary
        logger.info("\n" + "=" * 60)
        logger.info("FATIGUE LIFE SUMMARY")
        logger.info("=" * 60)
        
        for config_name, summary in config_summary.items():
            logger.info(f"\n{config_name} (Weight: {summary['weight_pct']:.2f}%)")
            logger.info(f"  Critical Strut: {summary['critical_strut']}")
            logger.info(f"  Min Fatigue Life: {summary['min_fatigue_life']:.1f} years")
            
            for strut, life in summary['strut_lives'].items():
                if life < float('inf'):
                    logger.info(f"    {strut}: {life:.1f} years")
        
        if overall_life is None:
            logger.info("\nWeighted Overall Fatigue Life: withheld (missing contributions)")
        else:
            logger.info(f"\nWeighted Overall Fatigue Life: {overall_life:.1f} years")
        logger.info(f"Results saved to: {results_file}")
        
        # Save configuration summary
        summary_file = output_base / "configuration_summary.json"
        import json
        with open(summary_file, 'w') as f:
            json.dump(config_summary, f, indent=2, default=str)
        logger.info(f"Configuration summary saved to: {summary_file}")
    else:
        logger.warning("No results generated")
    
    return all_results, config_summary

if __name__ == "__main__":
    import argparse

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("data_path", nargs="?")
    parser.add_argument("--stress-table", required=True)
    args = parser.parse_args()
    results, summary = main(args.data_path, stress_table_path=args.stress_table)
