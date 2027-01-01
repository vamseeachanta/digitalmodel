#!/usr/bin/env python3
"""
Integrated Fatigue Analysis Processor with Proper Naming Convention

This module integrates all fatigue analysis components with the agreed
naming convention: {config}_FC{###}_Strut{#}_{type}.csv
"""

import numpy as np
import pandas as pd
import logging
from numbers import Integral
from pathlib import Path
from typing import List, Tuple, Optional
from dataclasses import replace

from digitalmodel.common.validate import in_range, non_negative_values, positive
from .integrated_processor import _overall_life, _select_conditions, _validate_batch
from .strut_foundation_processor import ProductionDataHandler, LoadScaler, FatigueCondition, SeaState
from .rainflow_counter import RainflowCounter
from .fatigue_damage_calculator import FatigueDamageCalculator
from .file_namer import create_output_structure

logger = logging.getLogger(__name__)


def _strut_summary(df_results: pd.DataFrame) -> pd.DataFrame:
    """Strut life is 1 / annual damage summed over its conditions (Miner sum)."""
    non_negative_values("annual_damage", df_results["annual_damage"])
    summary = df_results.groupby('strut', as_index=False)['annual_damage'].sum()
    damage = summary['annual_damage'].to_numpy(dtype=float)
    with np.errstate(divide='ignore'):
        summary['fatigue_life_years'] = np.where(damage > 0, 1.0 / damage, np.inf)
    return summary


class IntegratedFatigueProcessorWithNaming:
    """
    Integrated fatigue analysis processor with proper file naming
    """
    
    def __init__(self, data_handler: ProductionDataHandler, output_path: str = "output",
                 stress_table_path: Optional[str] = None):
        self.data_handler = data_handler
        self.load_scaler = LoadScaler(data_handler)
        
        # Initialize analysis components
        self.rainflow_counter = RainflowCounter(gate_value=0.0001)
        
        # Tension-to-stress table is an explicit input; none means conversion raises (#6749)
        from .integrated_processor import stress_converter_for
        self.stress_converter = stress_converter_for(stress_table_path)
        
        # Initialize fatigue calculator with ABS E in Air S-N curve
        self.sn_curve = replace(FatigueDamageCalculator.CURVES['ABS_E_AIR'])
        
        self.fatigue_calculator = FatigueDamageCalculator(
            sn_curve=self.sn_curve,
            scf=1.0,
            design_life_years=20.0
        )
        
        logger.info(f"Initialized fatigue calculator with {self.sn_curve.name} curve, SCF=1.0")
        
        # Load both fatigue conditions (legacy) and sea states (new)
        self.fatigue_conditions = self.load_scaler.fatigue_conditions
        self.sea_states = self.load_scaler.sea_states
        
        # Create file naming structure
        configs = list(data_handler.configurations.keys())
        self.namers = create_output_structure(output_path, configs)
        self.output_path = Path(output_path)
    
    def process_single_condition(self, config_name: str, condition: FatigueCondition, 
                                strut_num: int, save_intermediate: bool = True) -> Optional[dict]:
        """Process a single fatigue condition (legacy format)"""
        return self._process_condition_base(config_name, condition, strut_num, save_intermediate, 'legacy')
    
    def process_single_sea_state(self, config_name: str, sea_state: SeaState, 
                                strut_num: int, save_intermediate: bool = True) -> Optional[dict]:
        """Process a single sea state (new SS format)"""
        return self._process_condition_base(config_name, sea_state, strut_num, save_intermediate, 'new')
    
    def _process_condition_base(self, config_name: str, condition, 
                               strut_num: int, save_intermediate: bool = True, 
                               format_type: str = 'legacy') -> Optional[dict]:
        """Use a configured name, a validated strut load case and a Boolean export flag.

        Legacy conditions have integer IDs and sea states have text IDs.
        Missing histories or empty rainflow ranges cannot establish life.
        """
        if not isinstance(save_intermediate, (bool, np.bool_)):
            raise TypeError("save_intermediate must be a Boolean")
        if format_type not in ("legacy", "new"):
            raise ValueError("Expected legacy or new format_type")
        if not isinstance(config_name, str) or config_name not in self.namers:
            raise ValueError("Unknown config_name")
        # Get file namer for this configuration
        namer = self.namers[config_name]
        
        # Step 1: Get scaled tensions based on format type
        if format_type == 'new':
            effective_tension, metadata = self.load_scaler.process_sea_state(
                config_name, condition, strut_num
            )
            condition_id = condition.id  # SS001, SS002, etc.
            condition_name = condition.id
        else:
            effective_tension, metadata = self.load_scaler.process_fatigue_condition(
                config_name, condition, strut_num
            )
            condition_id = int(condition.id)  # Normalise NumPy integer IDs for the file namer.
            condition_name = f"FC{condition.id:03d}"
        
        if len(effective_tension) == 0:
            logger.warning(f"No data for {config_name} {condition_name} Strut{strut_num}")
            return None
        
        tension_ranges, cycle_counts = self.rainflow_counter.count_cycles(effective_tension)
        if not len(tension_ranges):
            return None

        if save_intermediate:
            combined_file = namer.get_combined_filename(condition_id, strut_num)
            df_combined = pd.DataFrame({
                'Time': metadata['time_s'],
                'Effective_Tension_kN': effective_tension,
                'Wind_Scale': metadata['wind_scale_factor'],
                'Wave_Scale': metadata['wave_scale_factor']
            })
            df_combined.to_csv(combined_file, index=False)

            rainflow_file = namer.get_rainflow_filename(condition_id, strut_num)
            df_rainflow = pd.DataFrame({
                'Tension_Range_kN': tension_ranges,
                'Cycle_Count': cycle_counts
            })
            df_rainflow.to_csv(rainflow_file, index=False)
        
        # Step 3: Convert tension to stress
        stress_ranges = self.stress_converter.convert_to_stress(tension_ranges)
        
        # Step 4: Calculate damage
        damage = self.fatigue_calculator.calculate_damage(stress_ranges, cycle_counts)
        weighted_damage = damage * (condition.occurrence / 100.0)
        
        # Scale to annual damage
        seconds_per_year = 365.25 * 24 * 3600
        sample_seconds = metadata['duration_s']
        annual_damage = weighted_damage * (seconds_per_year / sample_seconds)
        fatigue_life = 1 / annual_damage if annual_damage > 0 else float('inf')
        
        # Save damage results if requested
        if save_intermediate:
            damage_file = namer.get_damage_filename(condition_id, strut_num)
            df_damage = pd.DataFrame({
                'Stress_Range_MPa': stress_ranges,
                'Cycle_Count': cycle_counts,
                'Damage_Per_Cycle': [
                    1.0 / self.fatigue_calculator.cycles_to_failure(s) for s in stress_ranges
                ],
                'Total_Damage': damage,
                'Weighted_Damage': weighted_damage,
                'Annual_Damage': annual_damage,
                'Fatigue_Life_Years': fatigue_life
            })
            df_damage.to_csv(damage_file, index=False)
        
        return {
            'config': config_name,
            'condition_id': condition_id,
            'condition_name': condition_name,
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
            'occurrence_pct': condition.occurrence,
            'format_type': format_type
        }
    
    def process_configuration(self, config_name: str, struts: List[int] = None,
                            conditions: List[FatigueCondition] = None,
                            save_intermediate: bool = True) -> Tuple[List[dict], dict]:
        """Run validated legacy conditions on distinct positive integer struts.

        Use a configured name and a Boolean export flag. Defaults select eight
        struts and the first three legacy conditions.
        """
        if conditions is None:
            conditions = self.fatigue_conditions[:3]
        return self._process_configuration(config_name, struts, conditions, save_intermediate, False)

    def process_configuration_with_sea_states(self, config_name: str, struts: List[int] = None,
                                              sea_states: List[SeaState] = None,
                                              save_intermediate: bool = True) -> Tuple[List[dict], dict]:
        """Run all loaded sea states or the supplied nonempty selection.

        Use a configured name, distinct positive integer struts (default 1–8)
        and a Boolean export flag. The selected occurrences may total up to 100%.
        """
        if sea_states is None:
            sea_states = self.sea_states
        return self._process_configuration(config_name, struts, sea_states, save_intermediate, True)

    def _process_configuration(self, config_name, struts, cases, save_intermediate, use_sea_states):
        """Summarize a configured batch only where all selected cases contributed.

        Use positive integer struts, Boolean flags and validated conditions or
        sea states. Configuration weight and occurrence are percentages.
        """
        if not isinstance(config_name, str) or config_name not in self.data_handler.configurations:
            raise ValueError("Unknown config_name")
        if not isinstance(save_intermediate, (bool, np.bool_)) or not isinstance(use_sea_states, bool):
            raise TypeError("save_intermediate and use_sea_states must be Boolean")
        if struts is None:
            struts = range(1, 9)
        if not len(struts):
            raise ValueError("Expected at least one strut")
        for number in struts:
            positive("strut_num", number)
            if not isinstance(number, Integral):
                raise ValueError("strut_num must be an integer")
        _validate_batch(struts, cases)
        config = self.data_handler.configurations[config_name]
        weight = in_range("weight_pct", config.weight, 0, 100)
        run = self.process_single_sea_state if use_sea_states else self.process_single_condition
        results = []
        missing = []
        gaps = dict.fromkeys(struts, 0)
        for case in cases:
            for number in struts:
                result = run(config_name, case, number, save_intermediate)
                if result:
                    results.append(result)
                else:
                    label = case.id if use_sea_states else f"FC{case.id:03d}"
                    missing.append(f"{config_name} {label} Strut{number}")
                    gaps[number] += 1

        summary_file = self.namers[config_name].get_summary_filename()
        if not results and not summary_file.exists():
            return [], {}

        # Keep individual measurements, but never sum a partial year as a life.
        complete = [row for row in results if not gaps[row["strut"]]]
        rows = pd.DataFrame(complete, columns=["strut", "annual_damage"])
        summary = _strut_summary(rows).set_index("strut").reindex(struts)
        summary["missing_contributions"] = pd.Series(gaps)
        summary.to_csv(summary_file)
        if not results:
            return [], {}

        lives = {f"Strut{number}": life for number, life in summary["fatigue_life_years"].items()
                 if not gaps[number]}
        critical = None if missing else min(lives, key=lives.get)
        config_summary = {
            "weight_pct": weight,
            "critical_strut": critical,
            "min_fatigue_life": lives.get(critical),
            "strut_lives": lives,
            "missing_contributions": missing,
        }
        if use_sea_states:
            config_summary["naming_convention"] = "new"
        return results, config_summary

    def run_complete_analysis(self, struts: List[int] = None, 
                            max_conditions: int = None,
                            save_intermediate: bool = True,
                            use_sea_states: bool = False) -> Tuple[pd.DataFrame, dict]:
        """
        Run complete fatigue analysis with proper file naming
        
        Args:
            struts: List of strut numbers to process
            max_conditions: Maximum number of conditions to process
            save_intermediate: Whether to save intermediate files
            use_sea_states: If True, use new SS naming convention; if False, use legacy FC naming
        """
        if struts is None:
            struts = [1, 2]  # Default to first 2 struts for testing
        
        # Select conditions based on naming convention
        conditions = _select_conditions(
            self.sea_states if use_sea_states else self.fatigue_conditions, max_conditions
        )
        
        all_results = []
        config_summaries = {}
        missing = []
        
        # Process each configuration
        for config_name in self.data_handler.configurations:
            config_path = self.data_handler.base_path / config_name
            if not config_path.exists():
                logger.warning(f"Skipping {config_name} - path does not exist")
                missing.append(f"{config_name} (no data folder)")
                continue
            
            if use_sea_states:
                results, summary = self.process_configuration_with_sea_states(
                    config_name, struts, conditions, save_intermediate
                )
            else:
                results, summary = self.process_configuration(
                    config_name, struts, conditions, save_intermediate
                )
            
            if results:
                all_results.extend(results)
                config_summaries[config_name] = summary
            else:
                missing.append(f"{config_name} (no results)")
        
        # Create overall summary
        if all_results:
            df_all = pd.DataFrame(all_results)
            
            # Save overall summary
            overall_namer = self.namers['overall']
            overall_file = overall_namer.get_overall_summary_filename()
            
            overall_fatigue_life = _overall_life(config_summaries, missing)
            n_missing = len(missing) + sum(
                len(summary.get('missing_contributions', ())) for summary in config_summaries.values())

            # Save overall summary
            overall_summary = pd.DataFrame([{
                'Overall_Fatigue_Life_Years': overall_fatigue_life,
                'Missing_Contributions': n_missing,
                'Total_Configurations': len(config_summaries),
                'Total_Conditions': len(conditions),
                'Total_Struts': len(struts)
            }])
            overall_summary.to_csv(overall_file, index=False)
            
            # Save configuration comparison
            comparison_file = overall_namer.get_configuration_comparison_filename()
            comparison_data = []
            for config_name, summary in config_summaries.items():
                comparison_data.append({
                    'Configuration': config_name,
                    'Weight_Pct': summary['weight_pct'],
                    'Critical_Strut': summary['critical_strut'],
                    'Min_Fatigue_Life_Years': summary['min_fatigue_life']
                })
            
            df_comparison = pd.DataFrame(comparison_data)
            df_comparison.to_csv(comparison_file, index=False)
            
            if overall_fatigue_life is None:
                logger.info("\nOverall Weighted Fatigue Life: withheld (missing contributions)")
            else:
                logger.info(f"\nOverall Weighted Fatigue Life: {overall_fatigue_life:.2f} years")
            logger.info(f"Results saved with proper naming convention in {self.output_path}")
            
            return df_all, config_summaries
        
        return pd.DataFrame(), {}


def main(data_path=None, use_sea_states=False, *, stress_table_path=None):
    """Run named exports for a data directory or default discovery.

    Supply a Boolean sea-state flag and the path of a kN-to-MPa table.
    The demonstration uses all sea states or the first three legacy cases.
    """
    if not isinstance(use_sea_states, (bool, np.bool_)):
        raise TypeError("use_sea_states must be a Boolean")
    logger.info("=" * 60)
    naming_type = "NEW SS NAMING CONVENTION" if use_sea_states else "LEGACY FC NAMING CONVENTION"
    logger.info(f"FATIGUE ANALYSIS WITH {naming_type}")
    logger.info("=" * 60)
    
    if not stress_table_path:
        raise ValueError("stress_table_path is required for analysis")
    data_handler = ProductionDataHandler(base_path=data_path, sample_timesteps=1000)
    processor = IntegratedFatigueProcessorWithNaming(data_handler, stress_table_path=stress_table_path)
    
    df_results, config_summaries = processor.run_complete_analysis(
        struts=[1, 2],  # Process first 2 struts
        max_conditions=None if use_sea_states else 3,
        save_intermediate=True,  # Save all intermediate files
        use_sea_states=use_sea_states
    )
    
    # Display summary
    for config_name, summary in config_summaries.items():
        logger.info(f"\n{config_name}:")
        logger.info(f"  Critical Strut: {summary['critical_strut']}")
        if summary["min_fatigue_life"] is None:
            logger.info("  Min Fatigue Life: withheld (missing contributions)")
        else:
            logger.info(f"  Min Fatigue Life: {summary['min_fatigue_life']:.2f} years")
        naming_convention = summary.get('naming_convention', 'legacy')
        logger.info(f"  Naming Convention: {naming_convention}")
        for strut, life in summary['strut_lives'].items():
            logger.info(f"    {strut}: {life:.2f} years")
    
    return df_results, config_summaries


if __name__ == "__main__":
    import argparse

    logging.basicConfig(level=logging.INFO, format='%(levelname)s: %(message)s')
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("data_path", nargs="?", default="sample_data")
    parser.add_argument("--sea-states", "--ss", action="store_true")
    parser.add_argument("--stress-table", required=True)
    args = parser.parse_args()
    results, summary = main(args.data_path, use_sea_states=args.sea_states,
                            stress_table_path=args.stress_table)
