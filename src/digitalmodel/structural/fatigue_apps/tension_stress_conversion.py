#!/usr/bin/env python
"""
Tension to Stress Conversion Module for Fatigue Analysis
========================================================

This module converts tension ranges from rainflow counting to stress ranges
using FEA (Finite Element Analysis) lookup tables. It supports linear interpolation
and extrapolation for values outside the lookup table range.

Key Features:
- FEA-based tension to stress conversion
- Linear and polynomial interpolation methods
- Support for multiple strut locations
- Stress concentration factor (SCF) application
- Unit load normalization

Input Files Required:
- tension_stress_lookup.csv: FEA results mapping tension to stress
- rainflow_cycles/FC###_cycles.csv: Cycle count data from rainflow module
- stress_concentration_factors.csv: SCF values per location (optional)
"""

import os
import re
import pandas as pd
import numpy as np
from pathlib import Path
from typing import Dict, List, Tuple, Optional, Union
import logging
from datetime import datetime
import json
from scipy import interpolate

# Set up logging
logging.basicConfig(
    level=logging.INFO,
    format='%(asctime)s - %(levelname)s - %(message)s'
)
logger = logging.getLogger(__name__)


def _location_token(location) -> Optional[str]:
    """Text a location shows in a file name; None for a blank (NaN) entry."""
    if location is None:
        return None
    if isinstance(location, (float, np.floating)):
        if not np.isfinite(location):
            return None
        if float(location).is_integer():
            return str(int(location))  # pandas reads 1, 2, NaN as 1.0, 2.0, NaN
    token = str(location).strip()
    return token or None


def match_location(file_name: Union[str, Path], locations: Dict) -> Optional[object]:
    """Location whose pattern is a whole "_"-separated token of the file stem.

    The longest matching pattern wins, so FC001_Strut1_top_cycles.csv takes
    Strut1_top over Strut1, and Strut1 never matches FC001_Strut12_cycles.csv.
    """
    stem = Path(file_name).stem
    best = None
    for pattern, location in locations.items():
        token = _location_token(pattern)
        if token is None or not re.search(rf"(?:^|_){re.escape(token)}(?:_|$)", stem):
            continue
        if best is None or len(token) > len(best[0]):
            best = (token, location)
    return best[1] if best else None


class TensionStressConverter:
    """Converts tension ranges to stress ranges using FEA lookup tables"""
    
    def __init__(self,
                 lookup_table_path: str = "input/tension_stress_lookup.csv",
                 scf_path: Optional[str] = None,
                 output_dir: str = "output/stress_ranges"):
        """
        Initialize the tension to stress converter
        
        Args:
            lookup_table_path: Path to FEA lookup table
            scf_path: Path to stress concentration factors file (optional)
            output_dir: Directory for stress range outputs
        """
        self.lookup_table_path = lookup_table_path
        self.scf_path = scf_path
        self.output_dir = Path(output_dir)
        self.output_dir.mkdir(parents=True, exist_ok=True)
        
        # Load lookup table and SCF data
        self.lookup_table = None
        self.scf_data = None
        self.interpolator = None
        
        self._load_lookup_table()
        self._load_scf_data()
        self._create_interpolator()
    
    def _load_lookup_table(self):
        """Load the FEA tension to stress lookup table; refuse a missing or unreadable one.

        A missing table or unrecognised columns used to be replaced by an
        invented Stress = Tension / 4 table written back to disk. A recognised
        table of fewer than two rows kept its bytes but was interpolated by the
        same Tension / 4 relation in memory. Either way every stress range came
        from an assumed cross-section (#3322 F1).
        """
        logger.info(f"Loading lookup table from {self.lookup_table_path}")
        path = Path(self.lookup_table_path)
        if not path.exists():
            raise FileNotFoundError(f"Tension-stress lookup table not found: {path}")
        table = pd.read_csv(path)
        required_cols = ['tension_kn', 'stress_mpa']
        if not all(col in table.columns for col in required_cols):
            tension_cols = [c for c in table.columns if 'tension' in c.lower()]
            stress_cols = [c for c in table.columns if 'stress' in c.lower()]
            if not (tension_cols and stress_cols):
                raise ValueError(
                    f"Lookup table {path} needs tension and stress columns; found {list(table.columns)}")
            table = table.rename(columns={tension_cols[0]: 'tension_kn', stress_cols[0]: 'stress_mpa'})
        values = table[required_cols].to_numpy(dtype=float)
        if len(table) < 2 or not np.isfinite(values).all():
            raise ValueError(f"Lookup table {path} needs at least two finite rows")
        self.lookup_table = table
        logger.info(f"Loaded {len(self.lookup_table)} lookup points")

    def _load_scf_data(self):
        """Load stress concentration factors if available"""
        if self.scf_path and Path(self.scf_path).exists():
            logger.info(f"Loading SCF data from {self.scf_path}")
            self.scf_data = pd.read_csv(self.scf_path)
            
            # Create SCF lookup dictionary
            if 'location' in self.scf_data.columns and 'scf' in self.scf_data.columns:
                self.scf_dict = dict(zip(
                    self.scf_data['location'],
                    self.scf_data['scf']
                ))
            else:
                self.scf_dict = {}
        else:
            logger.info("No SCF data provided, using SCF = 1.0")
            self.scf_dict = {}
    
    def _create_interpolator(self):
        """Create the linear interpolation function from the lookup table."""
        self.lookup_table = self.lookup_table.sort_values('tension_kn')
        self.interpolator = interpolate.interp1d(
            self.lookup_table['tension_kn'].values,
            self.lookup_table['stress_mpa'].values,
            kind='linear',
            bounds_error=False,
            fill_value='extrapolate'
        )
        logger.info("Created interpolation function for tension-stress conversion")

    def convert_tension_to_stress(self, 
                                 tension_range: Union[float, np.ndarray],
                                 location: Optional[str] = None) -> Union[float, np.ndarray]:
        """
        Convert tension range to stress range
        
        Args:
            tension_range: Tension range(s) in kN
            location: Location identifier for SCF lookup
        
        Returns:
            Stress range(s) in MPa
        """
        # Apply interpolation
        stress_range = self.interpolator(tension_range)
        
        # Apply SCF if available
        if location is not None and location in self.scf_dict:
            scf = self.scf_dict[location]
            stress_range = stress_range * scf
            logger.debug(f"Applied SCF={scf} for location {location}")
        
        return stress_range
    
    def process_rainflow_results(self,
                                cycles_file: Union[str, Path],
                                location: Optional[str] = None) -> Dict:
        """
        Process rainflow counting results to convert tension to stress
        
        Args:
            cycles_file: Path to rainflow cycles CSV file
            location: Location identifier for SCF lookup
        
        Returns:
            Dictionary with stress ranges and cycle counts
        """
        cycles_file = Path(cycles_file)
        
        # Read cycle data
        # Skip comment lines
        with open(cycles_file, 'r') as f:
            lines = f.readlines()
            data_start = 0
            for i, line in enumerate(lines):
                if not line.startswith('#'):
                    data_start = i
                    break
        
        df = pd.read_csv(cycles_file, skiprows=data_start)
        
        if len(df) == 0:
            logger.warning(f"No cycles found in {cycles_file}")
            return {
                'file': cycles_file.name,
                'location': location,
                'stress_ranges': np.array([]),
                'cycle_counts': np.array([]),
                'statistics': {
                    'num_ranges': 0,
                    'max_stress': float('nan'),
                    'min_stress': float('nan'),
                    'mean_stress': float('nan'),
                    'weighted_mean_stress': float('nan'),
                    'total_cycles': 0.0,
                }
            }
        
        # Convert tension ranges to stress ranges
        tension_ranges = df['range'].values
        cycle_counts = df['cycles'].values
        
        stress_ranges = self.convert_tension_to_stress(tension_ranges, location)
        
        # Calculate statistics
        statistics = {
            'num_ranges': len(stress_ranges),
            'max_stress': float(np.max(stress_ranges)) if len(stress_ranges) > 0 else 0,
            'min_stress': float(np.min(stress_ranges)) if len(stress_ranges) > 0 else 0,
            'mean_stress': float(np.mean(stress_ranges)) if len(stress_ranges) > 0 else 0,
            'weighted_mean_stress': float(np.average(stress_ranges, weights=cycle_counts)) if len(stress_ranges) > 0 else 0,
            'total_cycles': float(np.sum(cycle_counts)) if len(cycle_counts) > 0 else 0
        }
        
        result = {
            'file': cycles_file.name,
            'location': location,
            'stress_ranges': stress_ranges,
            'cycle_counts': cycle_counts,
            'statistics': statistics
        }
        
        return result
    
    def save_stress_data(self, result: Dict, output_path: Union[str, Path]):
        """
        Save stress range data to file
        
        Args:
            result: Stress conversion results
            output_path: Path to save the results
        """
        output_path = Path(output_path)
        
        # Create DataFrame with results
        if len(result['stress_ranges']) > 0:
            df = pd.DataFrame({
                'stress_mpa': result['stress_ranges'],
                'cycles': result['cycle_counts']
            })
        else:
            df = pd.DataFrame(columns=['stress_mpa', 'cycles'])
        
        # Add metadata as comments
        with open(output_path, 'w') as f:
            f.write(f"# Stress Range Data\n")
            f.write(f"# Source: {result['file']}\n")
            f.write(f"# Location: {result.get('location', 'default')}\n")
            f.write(f"# Max Stress: {result['statistics'].get('max_stress', 0):.2f} MPa\n")
            f.write(f"# Mean Stress: {result['statistics'].get('mean_stress', 0):.2f} MPa\n")
            f.write(f"# Total Cycles: {result['statistics'].get('total_cycles', 0):.2f}\n")
            df.to_csv(f, index=False)
    
    def process_batch(self,
                     input_dir: Union[str, Path],
                     pattern: str = "*_cycles.csv",
                     locations: Optional[Dict[str, str]] = None) -> pd.DataFrame:
        """
        Process multiple cycle files in batch
        
        Args:
            input_dir: Directory containing cycle count files
            pattern: File pattern to match
            locations: Dictionary mapping file patterns to locations; a
                pattern matches a whole "_"-separated token of the file stem
                (see match_location). A file that matches none is logged.
        
        Returns:
            Summary DataFrame with all results
        """
        input_dir = Path(input_dir)
        files = sorted(input_dir.glob(pattern))
        
        logger.info(f"Processing {len(files)} cycle files from {input_dir}")
        
        results = []
        
        for i, file_path in enumerate(files):
            # Determine location if provided
            location = None
            if locations is not None:
                location = match_location(file_path.name, locations)
                if location is None:
                    logger.warning(f"{file_path.name} matches no SCF location; SCF 1.0 is used")
            
            # Process file
            result = self.process_rainflow_results(file_path, location)
            
            # Save individual results
            output_file = self.output_dir / f"{file_path.stem}_stress.csv"
            self.save_stress_data(result, output_file)
            
            # Add to summary
            results.append({
                'file': file_path.name,
                'location': 'default' if location is None else location,
                'num_ranges': result['statistics']['num_ranges'],
                'max_stress_mpa': result['statistics']['max_stress'],
                'mean_stress_mpa': result['statistics']['mean_stress'],
                'weighted_mean_mpa': result['statistics']['weighted_mean_stress'],
                'total_cycles': result['statistics']['total_cycles']
            })
            
            if (i + 1) % 10 == 0:
                logger.info(f"Processed {i + 1}/{len(files)} files")
        
        # Create summary DataFrame
        summary_df = pd.DataFrame(results)
        
        # Save summary
        summary_path = self.output_dir / "stress_conversion_summary.csv"
        summary_df.to_csv(summary_path, index=False)
        logger.info(f"Saved summary to: {summary_path}")
        
        # Generate report
        self._generate_report(summary_df)
        
        return summary_df
    
    def visualize_lookup_table(self, save_path: Optional[str] = None):
        """
        Create visualization of the tension-stress relationship
        
        Args:
            save_path: Path to save the plot (optional)
        """
        try:
            import matplotlib.pyplot as plt
        except ImportError:
            logger.warning("Matplotlib not available for visualization")
            return
        
        fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(12, 5))
        
        # Plot lookup table points
        ax1.scatter(self.lookup_table['tension_kn'],
                   self.lookup_table['stress_mpa'],
                   label='Lookup Points', color='blue', s=50)
        
        # Plot interpolation line
        tension_range = np.linspace(0, self.lookup_table['tension_kn'].max() * 1.2, 100)
        stress_range = self.interpolator(tension_range)
        ax1.plot(tension_range, stress_range, 'r-', label='Interpolation', alpha=0.7)
        
        ax1.set_xlabel('Tension Range (kN)')
        ax1.set_ylabel('Stress Range (MPa)')
        ax1.set_title('Tension to Stress Conversion')
        ax1.legend()
        ax1.grid(True, alpha=0.3)
        
        # Plot derivative (stress per unit tension)
        if len(self.lookup_table) > 1:
            tensions = self.lookup_table['tension_kn'].values
            stresses = self.lookup_table['stress_mpa'].values
            derivatives = np.gradient(stresses, tensions)
            
            ax2.plot(tensions[:-1], derivatives[:-1], 'g-', linewidth=2)
            ax2.set_xlabel('Tension Range (kN)')
            ax2.set_ylabel('dStress/dTension (MPa/kN)')
            ax2.set_title('Conversion Rate')
            ax2.grid(True, alpha=0.3)
        
        plt.tight_layout()
        
        if save_path:
            plt.savefig(save_path, dpi=150, bbox_inches='tight')
            logger.info(f"Saved visualization to: {save_path}")
        else:
            plt.show()
    
    def _generate_report(self, summary_df: pd.DataFrame):
        """Generate processing report"""
        report_path = self.output_dir / "stress_conversion_report.txt"
        
        with open(report_path, 'w') as f:
            f.write("=" * 80 + "\n")
            f.write("TENSION TO STRESS CONVERSION REPORT\n")
            f.write("=" * 80 + "\n\n")
            
            f.write(f"Generated: {datetime.now().isoformat()}\n")
            f.write(f"Total Files Processed: {len(summary_df)}\n\n")
            
            f.write("LOOKUP TABLE INFO:\n")
            if self.lookup_table is not None:
                f.write(f"  Lookup Points: {len(self.lookup_table)}\n")
                f.write(f"  Tension Range: {self.lookup_table['tension_kn'].min():.1f} - "
                       f"{self.lookup_table['tension_kn'].max():.1f} kN\n")
                f.write(f"  Stress Range: {self.lookup_table['stress_mpa'].min():.1f} - "
                       f"{self.lookup_table['stress_mpa'].max():.1f} MPa\n")
            
            if self.scf_dict:
                f.write(f"  SCF Locations: {list(self.scf_dict.keys())}\n")
                f.write(f"  SCF Range: {min(self.scf_dict.values()):.2f} - "
                       f"{max(self.scf_dict.values()):.2f}\n")
            else:
                f.write("  SCF: 1.0 (default)\n")
            f.write("\n")
            
            f.write("STRESS STATISTICS:\n")
            f.write(f"  Maximum Stress: {summary_df['max_stress_mpa'].max():.2f} MPa\n")
            f.write(f"  Average Max Stress: {summary_df['max_stress_mpa'].mean():.2f} MPa\n")
            f.write(f"  Average Mean Stress: {summary_df['mean_stress_mpa'].mean():.2f} MPa\n\n")
            
            f.write("TOP 5 HIGHEST STRESS FILES:\n")
            top5 = summary_df.nlargest(5, 'max_stress_mpa')
            for _, row in top5.iterrows():
                f.write(f"  {row['file']}: {row['max_stress_mpa']:.2f} MPa\n")
        
        logger.info(f"Generated report: {report_path}")


def main():
    """Main execution function"""
    import argparse
    
    parser = argparse.ArgumentParser(description="Tension to Stress Conversion")
    parser.add_argument('--lookup-table', default='input/tension_stress_lookup.csv',
                       help='Path to FEA lookup table')
    parser.add_argument('--scf-file', default=None,
                       help='Path to stress concentration factors file')
    parser.add_argument('--input-dir', default='output/rainflow_cycles',
                       help='Directory containing cycle count files')
    parser.add_argument('--output-dir', default='output/stress_ranges',
                       help='Output directory for stress ranges')
    parser.add_argument('--pattern', default='*_cycles.csv',
                       help='File pattern to match')
    parser.add_argument('--visualize', action='store_true',
                       help='Create visualization of lookup table')
    parser.add_argument('--single-file', default=None,
                       help='Process a single file instead of batch')
    
    args = parser.parse_args()
    
    # Create converter
    converter = TensionStressConverter(
        lookup_table_path=args.lookup_table,
        scf_path=args.scf_file,
        output_dir=args.output_dir
    )
    
    # Visualize if requested
    if args.visualize:
        viz_path = Path(args.output_dir) / "lookup_visualization.png"
        converter.visualize_lookup_table(viz_path)
    
    # Match each file to the SCF location that is a whole token of its name
    locations = {loc: loc for loc in converter.scf_dict} if args.scf_file else None

    if args.single_file:
        # Process single file
        name = Path(args.single_file).name
        location = match_location(name, locations) if locations is not None else None
        if locations is not None and location is None:
            logger.warning(f"{name} matches no SCF location; SCF 1.0 is used")
        result = converter.process_rainflow_results(args.single_file, location)
        output_path = Path(args.output_dir) / f"{Path(args.single_file).stem}_stress.csv"
        converter.save_stress_data(result, output_path)
        logger.info(f"Processed {args.single_file}")
        logger.info(f"Results saved to: {output_path}")
    else:
        # Process batch
        summary = converter.process_batch(args.input_dir, args.pattern, locations)
        logger.info("Stress conversion complete!")
        logger.info(f"Processed {len(summary)} files")
        logger.info(f"Results saved to: {args.output_dir}")


if __name__ == "__main__":
    main()