#!/usr/bin/env python3
"""
Reference Seastate Scaling Fatigue Analysis CLI

This module provides command-line interface for fatigue analysis of strut foundations
using reference seastate scaling methodology with rainflow counting and S-N curves.

Usage:
    python -m digitalmodel.structural.fatigue_apps --stress-table table.csv [options]
    
Examples:
    # Run with default production data
    python -m digitalmodel.structural.fatigue_apps --stress-table table.csv
    
    # Run with specific input directory
    python -m digitalmodel.structural.fatigue_apps --stress-table table.csv --input-directory ./data
    
    # Run with sample data for testing
    python -m digitalmodel.structural.fatigue_apps --stress-table table.csv --sample --timesteps 1000
    
    # Run specific configurations
    python -m digitalmodel.structural.fatigue_apps --stress-table table.csv --configs fsts_l015,fsts_l095
"""

import argparse
import csv
import sys
import logging
import os
from dataclasses import asdict
from pathlib import Path
from typing import List, Optional
import json
import numpy as np

# Default production data folder, under DIGITALMODEL_PRIVATE_DATA
# (a placeholder when unset, so it is reported as not found).
PRODUCTION_DATA_PATH = Path(os.environ.get("DIGITALMODEL_PRIVATE_DATA", "<project_data>")) / "ctr9" / "fatigue_wsp_method" / "07c_fatigue" / "csv"

# Add parent directory to path
sys.path.append(str(Path(__file__).parent.parent.parent.parent))

from digitalmodel.common.validate import finite, in_range, non_negative, positive
from digitalmodel.structural.fatigue_apps.fatigue_damage_calculator import (
    FatigueDamageCalculator,
)
from digitalmodel.structural.fatigue_apps.integrated_processor import (
    FatigueCondition as IntegratedFatigueCondition,
    IntegratedFatigueProcessor,
    ProductionDataHandler,
    main as run_integrated_analysis,
)
from digitalmodel.structural.fatigue_apps.reference_seastate_processor import (
    ReferenceSeaStateProcessor,
    FatigueCondition,
    Configuration
)

def setup_logging(verbose: bool = False):
    """Setup logging configuration"""
    level = logging.DEBUG if verbose else logging.INFO
    format_str = '%(asctime)s - %(name)s - %(levelname)s - %(message)s' if verbose else '%(levelname)s: %(message)s'
    
    logging.basicConfig(
        level=level,
        format=format_str,
        handlers=[
            logging.StreamHandler(sys.stdout),
        ]
    )
    
    # Suppress some verbose libraries
    if not verbose:
        logging.getLogger('matplotlib').setLevel(logging.WARNING)
        logging.getLogger('PIL').setLevel(logging.WARNING)

def parse_arguments():
    """Parse command line arguments"""
    parser = argparse.ArgumentParser(
        description='Reference Seastate Scaling Fatigue Analysis for Strut Foundations',
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="""
Examples:
  %(prog)s --stress-table table.csv                              # Run with default production data
  %(prog)s --stress-table table.csv --input-directory ./data    # Use specific input directory
  %(prog)s --stress-table table.csv --sample --timesteps 1000   # Run with sample data
  %(prog)s --stress-table table.csv --configs fsts_l015         # Process specific configuration
  %(prog)s --stress-table table.csv --struts 1,2,3,4           # Process specific struts
  %(prog)s --dry-run                   # Preview without processing
        """
    )
    
    # Input/Output arguments
    parser.add_argument(
        '--input-directory', '--directory', '-d',
        type=str,
        dest='input_directory',
        help='Input directory containing CSV data files'
    )
    
    parser.add_argument(
        '--output-directory', '--output', '-o',
        type=str,
        dest='output_directory',
        default='output',
        help='Output directory for results (default: output)'
    )
    
    # Processing options
    parser.add_argument(
        '--configs',
        type=str,
        help='Comma-separated list of configurations to process (default: all)'
    )
    
    parser.add_argument(
        '--struts',
        type=str,
        default='1,2,3,4,5,6,7,8',
        help='Comma-separated list of strut numbers to process (default: 1-8)'
    )
    
    parser.add_argument(
        '--conditions',
        type=str,
        help='Path to fatigue conditions CSV file'
    )
    
    parser.add_argument(
        '--weights',
        type=str,
        help='Path to configuration weights CSV file'
    )
    
    parser.add_argument(
        '--stress-table',
        type=str,
        help='Tension-to-stress lookup CSV (required for analysis)'
    )
    
    # Sample data options
    parser.add_argument(
        '--sample',
        action='store_true',
        help='Use sample data for testing'
    )
    
    parser.add_argument(
        '--timesteps',
        type=int,
        default=1000,
        help='Number of timesteps to use from each file (default: 1000)'
    )
    
    # S-N Curve options
    parser.add_argument(
        '--sn-curve',
        type=str,
        default='ABS_E_AIR',
        choices=FatigueDamageCalculator.CURVES,
        help='S-N curve to use for fatigue analysis (default: ABS_E_AIR)'
    )
    
    parser.add_argument(
        '--scf',
        type=float,
        default=1.0,
        help='Stress Concentration Factor (default: 1.0)'
    )
    
    parser.add_argument(
        '--design-life',
        type=float,
        default=20.0,
        help='Design life in years (default: 20.0)'
    )
    
    # Processing control
    parser.add_argument(
        '--parallel',
        type=int,
        default=1,
        help='Number of parallel workers (default: 1, 0=auto)'
    )
    
    parser.add_argument(
        '--adaptive',
        action='store_true',
        help='Use adaptive parallel processing based on system load'
    )
    
    parser.add_argument(
        '--dry-run',
        action='store_true',
        help='Preview operations without processing'
    )
    
    parser.add_argument(
        '--verbose', '-v',
        action='store_true',
        help='Enable verbose output'
    )
    
    parser.add_argument(
        '--export-intermediate',
        action='store_true',
        help='Export intermediate results (tensions, cycles, damage)'
    )
    
    return parser.parse_args()

def validate_inputs(args):
    """Validate input arguments and paths"""
    errors = []
    
    # Check input directory
    if args.input_directory:
        input_path = Path(args.input_directory)
        if not input_path.exists():
            errors.append(f"Input directory does not exist: {input_path}")
    elif not args.sample:
        # Check for default production path
        prod_path = PRODUCTION_DATA_PATH
        if not prod_path.exists():
            errors.append("Production data path not found. Use --input-directory or --sample")
    
    # Check optional file paths
    if args.conditions and not Path(args.conditions).exists():
        errors.append(f"Conditions file not found: {args.conditions}")
    
    if args.weights and not Path(args.weights).exists():
        errors.append(f"Weights file not found: {args.weights}")
    
    if not args.dry_run and not args.stress_table:
        errors.append("--stress-table is required for analysis")
    elif args.stress_table is not None and not Path(args.stress_table).is_file():
        errors.append(f"Stress table file not found: {args.stress_table}")
    
    # Validate struts
    try:
        strut_list = [int(s.strip()) for s in args.struts.split(',')]
        if not all(1 <= s <= 8 for s in strut_list):
            errors.append("Strut numbers must be between 1 and 8")
    except ValueError:
        errors.append("Invalid strut numbers format. Use comma-separated integers.")
    
    if errors:
        for error in errors:
            logging.error(error)
        return False
    
    return True


def _check_csv_width(path):
    """Reject shifted fields before pandas can infer an index or pad a short row."""
    with open(path, encoding="utf-8-sig", newline="") as stream:
        reader = csv.reader(stream, strict=True)
        header = next((row for row in reader if row), None)
        if not header:
            raise ValueError(f"{path}: missing CSV header")
        for row in reader:
            if row and len(row) != len(header):
                raise ValueError(
                    f"{path} line {reader.line_num}: expected {len(header)} fields, got {len(row)}"
                )


def run_analysis(args):
    """Run the fatigue analysis with given arguments"""
    
    if not args.dry_run and not args.stress_table:
        logging.error("--stress-table is required for analysis")
        return False

    # Determine data source
    if args.sample:
        data_path = "sample_data"
        logging.info("Using sample data for analysis")
    elif args.input_directory:
        data_path = args.input_directory
        logging.info(f"Using input directory: {data_path}")
    else:
        data_path = str(PRODUCTION_DATA_PATH)
        logging.info(f"Using production data: {data_path}")
    
    # Parse configurations
    config_list = None
    if args.configs:
        config_list = [c.strip() for c in args.configs.split(',')]
        logging.info(f"Processing configurations: {', '.join(config_list)}")
    
    # Parse struts
    strut_list = [int(s.strip()) for s in args.struts.split(',')]
    logging.info(f"Processing struts: {strut_list}")
    
    # Initialize processor
    try:
        positive("scf", args.scf)
        positive("design_life", args.design_life)
        if args.timesteps < 2:
            raise ValueError("timesteps must allow at least two samples for a range")
        if len(set(strut_list)) != len(strut_list):
            raise ValueError("Duplicate strut selection")

        # Create data handler
        data_handler = ProductionDataHandler(
            base_path=data_path,
            sample_timesteps=args.timesteps
        )
        
        conditions_path = Path(args.conditions or "input/fatigue_conditions.csv")
        if args.conditions or conditions_path.is_file():
            _check_csv_width(conditions_path)
        if args.weights:
            _check_csv_width(args.weights)

        # Filter configurations if specified
        if config_list:
            available_configs = {k: v for k, v in data_handler.configurations.items() 
                               if k in config_list}
            if len(available_configs) != len(config_list):
                logging.error(f"Unknown or duplicate configuration. Available: {list(data_handler.configurations)}")
                return False
            data_handler.configurations = available_configs
        
        if args.weights:
            from digitalmodel.structural.fatigue_apps.fatigue_damage import read_csv_unique_headings
            weights = read_csv_unique_headings(args.weights).set_index("configuration", verify_integrity=True)
            for name, config in data_handler.configurations.items():
                config.weight = in_range("weight_pct", weights.at[name, "weight_pct"], 0, 100)
            if sum(c.weight for c in data_handler.configurations.values()) > 100 + 1e-10:
                raise ValueError("Configuration weights exceed 100%")

        # Create processor
        curve = FatigueDamageCalculator.CURVES[args.sn_curve]
        processor = IntegratedFatigueProcessor(data_handler, curve, args.scf, args.design_life,
                                               stress_table_path=args.stress_table)
        
        # Validate CSV values before converting booleans or truncating row IDs.
        conditions_path = Path(args.conditions or "input/fatigue_conditions.csv")
        if args.conditions or conditions_path.is_file():
            from digitalmodel.structural.fatigue_apps.fatigue_damage import (
                _CONDITION_ALIASES, _condition_columns, read_csv_unique_headings)
            df = _condition_columns(read_csv_unique_headings(conditions_path, _CONDITION_ALIASES))
            if "occurrence_pct" not in df:
                raise ValueError("Conditions require Occurrence (%) or occurrence_pct")
            # Convert to FatigueCondition objects
            conditions = []
            for _, row in df.iterrows():
                conditions.append(IntegratedFatigueCondition(
                    id=int(row.get('condition_id', len(conditions) + 1)),
                    wind_speed=non_negative('wind_speed', row.get('wind_speed', 5.0)),
                    wind_dir=finite('wind_dir', row.get('wind_direction', 0.0)),
                    hs=non_negative('hs', row.get('hs', 0.15)),
                    tp=positive('tp', row.get('tp', 2.0)),
                    wave_dir=finite('wave_dir', row.get('wave_direction', 0.0)),
                    occurrence=in_range('occurrence', row['occurrence_pct'], 0, 100)
                ))
            processor.fatigue_conditions = conditions
            logging.info(f"Loaded {len(conditions)} fatigue conditions from {conditions_path}")
        
        # Create output directory
        output_path = Path(args.output_directory)
        output_path.mkdir(parents=True, exist_ok=True)
        
        if args.dry_run:
            # Preview mode
            logging.info("\n" + "="*60)
            logging.info("DRY RUN - Preview Mode")
            logging.info("="*60)
            
            logging.info(f"\nConfigurations to process:")
            for config_name, config in data_handler.configurations.items():
                logging.info(f"  - {config_name}: {config.description} (Weight: {config.weight}%)")
            
            logging.info(f"\nStruts to process: {strut_list}")
            logging.info(f"Fatigue conditions: {len(processor.fatigue_conditions)}")
            logging.info(f"Output directory: {output_path.absolute()}")
            
            # Count files
            total_files = 0
            for config_name in data_handler.configurations:
                config_path = Path(data_path) / config_name
                if config_path.exists():
                    ref_dirs = len(list(config_path.iterdir()))
                    total_files += ref_dirs * len(strut_list)
            
            logging.info(f"\nEstimated files to process: {total_files}")
            logging.info("\nUse without --dry-run to execute analysis")
            
            return True
        
        # Run the analysis
        logging.info("\n" + "="*60)
        logging.info("STARTING FATIGUE ANALYSIS")
        logging.info("="*60)

        parallel_workers = getattr(args, 'parallel', 1)
        if not isinstance(parallel_workers, int):
            parallel_workers = 1
        adaptive_processing = getattr(args, 'adaptive', False)
        if not isinstance(adaptive_processing, bool):
            adaptive_processing = False

        # Check if parallel processing is requested
        if parallel_workers > 1:
            # Use parallel processor
            from .parallel_processor import (
                ParallelFatigueProcessor,
                AdaptiveParallelProcessor
            )
            
            # Create base processor for parallel processing
            from .reference_seastate_processor import (
                ReferenceSeaStateProcessor,
            )
            from .integrated_processor import summarize_struts
            
            base_processor = ReferenceSeaStateProcessor(
                data_path=data_path,
                output_path=args.output_directory,
                sn_curve=curve,
                scf=args.scf,
                design_life_years=args.design_life,
                sample_timesteps=args.timesteps,
                # Same stress table as the sequential path, so the worker count
                # does not change the damage.
                stress_table_path=args.stress_table,
            )
            
            # Create appropriate parallel processor
            if adaptive_processing:
                parallel_processor = AdaptiveParallelProcessor(
                    base_processor=base_processor,
                    num_workers=parallel_workers if parallel_workers > 0 else None,
                    show_progress=not args.verbose
                )
                logging.info("Using adaptive parallel processing")
            else:
                parallel_processor = ParallelFatigueProcessor(
                    base_processor=base_processor,
                    num_workers=parallel_workers,
                    show_progress=not args.verbose
                )
                logging.info(f"Using parallel processing with {parallel_workers} workers")
            
            # Get configurations to process
            if config_list:
                configs_to_process = config_list
            else:
                configs_to_process = list(data_handler.configurations.keys())
            
            # Load fatigue conditions
            conditions = processor.fatigue_conditions
            
            # Create tasks and process in parallel
            tasks = parallel_processor.create_tasks(
                config_names=configs_to_process,
                strut_nums=strut_list,
                conditions=conditions
            )
            
            results = parallel_processor.process_batch_parallel(tasks)
            
            # Get performance metrics
            metrics = parallel_processor.get_performance_metrics()
            
            # Convert results to format expected by rest of code
            results_data = [asdict(result) for result in results]
            
            # Create summary: damage accumulates over the conditions of one strut
            summary = {}
            for config in dict.fromkeys(result.config for result in results):
                damages = {f"Strut{strut}": 0.0 for strut in strut_list}
                for result in results:
                    if result.config == config:
                        damages[f"Strut{result.strut}"] += result.annual_damage
                summary[config] = summarize_struts(
                    data_handler.configurations[config].weight, damages
                )
            
            # Save performance report
            if parallel_workers > 1:
                parallel_processor.save_performance_report()
                logging.info(f"Parallel processing metrics:")
                logging.info(f"  Total tasks: {metrics['total_tasks']}")
                logging.info(f"  Successful: {metrics['successful_tasks']}")
                logging.info(f"  Average time per task: {metrics['average_time']:.2f}s")
                logging.info(f"  Parallelization efficiency: {metrics['parallelization_efficiency']:.1f}%")
            
            results = results_data
            calculator = base_processor.fatigue_calculator
        else:
            # Use sequential processing (original method)
            results, summary = run_integrated_analysis(
                processor=processor, output_path=output_path,
                strut_nums=strut_list, max_conditions=None
            )
            calculator = processor.fatigue_calculator
        
        # Save results
        if results:
            # Export detailed results
            import pandas as pd
            results_df = pd.DataFrame(results)
            results_file = output_path / "fatigue_analysis_results.csv"
            results_df.to_csv(results_file, index=False)
            calculator.save_curve_parameters(results_file)
            logging.info(f"Results saved to: {results_file}")
            
            # Export summary
            summary_file = output_path / "configuration_summary.json"
            with open(summary_file, 'w') as f:
                json.dump(summary, f, indent=2, default=str)
            logging.info(f"Summary saved to: {summary_file}")
            
            # Print summary
            logging.info("\n" + "="*60)
            logging.info("ANALYSIS COMPLETE")
            logging.info("="*60)
            
            for config_name, config_summary in summary.items():
                logging.info(f"\n{config_name}:")
                logging.info(f"  Weight: {config_summary['weight_pct']:.2f}%")
                logging.info(f"  Critical Strut: {config_summary['critical_strut']}")
                logging.info(f"  Min Fatigue Life: {config_summary['min_fatigue_life']:.1f} years")
            
            return True
        else:
            logging.error("No results generated")
            return False
            
    except Exception as e:
        logging.error(f"Analysis failed: {str(e)}", exc_info=args.verbose)
        return False

def main():
    """Main entry point"""
    args = parse_arguments()
    
    # Setup logging
    setup_logging(args.verbose)
    
    # Validate inputs
    if not validate_inputs(args):
        sys.exit(1)
    
    # Run analysis
    success = run_analysis(args)
    
    sys.exit(0 if success else 1)

if __name__ == "__main__":
    main()
