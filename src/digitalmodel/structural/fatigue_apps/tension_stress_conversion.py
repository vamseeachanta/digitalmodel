#!/usr/bin/env python
"""
Tension to Stress Conversion Module for Fatigue Analysis
========================================================

This module converts tension ranges from rainflow counting to stress ranges
using FEA (Finite Element Analysis) lookup tables. It interpolates linearly and
extrapolates linearly outside the lookup table range; each output record states
the SCF applied and which ranges were extrapolated.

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

from digitalmodel.common import validate

# Set up logging
logging.basicConfig(
    level=logging.INFO,
    format='%(asctime)s - %(levelname)s - %(message)s'
)
logger = logging.getLogger(__name__)

# Lookup-table units the converter works in; a header may name only these (#6750).
_ACCEPTED_UNITS = {'tension': {'kn'}, 'stress': {'mpa', 'n/mm2', 'n/mm^2'}}
# Descriptor words a header may carry beside the keyword and its unit (#6750).
_UNIT_FREE_WORDS = {'range', 'ranges', 'effective', 'hot', 'spot'}


def _find_column(columns, keyword: str, path) -> str:
    """Return the one header naming ``keyword``; refuse none, several or a foreign unit.

    Every other word of the header, before or after ``keyword`` and bracketed
    or not, must be an accepted unit or a descriptor in ``_UNIT_FREE_WORDS``.
    So 'Tension (N)', 'N tension', 'lbf_tension' or 'stress_psi' is refused
    rather than read as kN or MPa, and so is a word that merely contains the
    keyword, such as 'Pretension'.
    """
    matches = [c for c in columns if keyword in str(c).lower()]
    if not matches:
        raise ValueError(
            f"Lookup table {path} needs tension and stress columns; found {list(columns)}")
    if len(matches) > 1:
        raise ValueError(f"Lookup table {path} needs one {keyword} column; found {matches}")
    header = str(matches[0]).lower()
    words = re.findall(r"[a-z0-9/^]+", header)
    allowed = {keyword} | _ACCEPTED_UNITS[keyword] | _UNIT_FREE_WORDS
    bad = [w for w in words if w not in allowed]
    if bad:
        raise ValueError(
            f"Lookup table {path} column {matches[0]!r} names unit {bad[0]!r}; "
            f"{keyword} must be in {sorted(_ACCEPTED_UNITS[keyword])}")
    return matches[0]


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
        tension_col = _find_column(table.columns, 'tension', path)
        stress_col = _find_column(table.columns, 'stress', path)
        table = table.rename(columns={tension_col: 'tension_kn', stress_col: 'stress_mpa'})
        values = table[required_cols].to_numpy(dtype=float)
        if len(table) < 2 or not np.isfinite(values).all():
            raise ValueError(f"Lookup table {path} needs at least two finite rows")
        self.lookup_table = table
        logger.info(f"Loaded {len(self.lookup_table)} lookup points")

    def _load_scf_data(self):
        """Load stress concentration factors; refuse a missing file or unreadable columns.

        Headers 'location' and 'scf' are matched without regard to case or
        surrounding spaces. Each SCF must be finite and positive (#6750).
        """
        self.scf_dict = {}
        if not self.scf_path:
            logger.info("No SCF data provided, using SCF = 1.0")
            return
        path = Path(self.scf_path)
        if not path.exists():
            raise FileNotFoundError(f"SCF file not found: {path}")
        logger.info(f"Loading SCF data from {path}")
        self.scf_data = pd.read_csv(path, keep_default_na=False)
        names = {str(c).strip().lower(): c for c in self.scf_data.columns}
        if 'location' not in names or 'scf' not in names:
            raise ValueError(
                f"SCF file {path} needs location and scf columns; found {list(self.scf_data.columns)}")
        for loc, raw in zip(self.scf_data[names['location']], self.scf_data[names['scf']]):
            value = pd.to_numeric(raw, errors='coerce') if isinstance(raw, str) else raw
            if isinstance(raw, str) and pd.isna(value):
                raise ValueError(f"SCF for {loc!r} must be a number, got {raw!r}")
            self.scf_dict[str(loc)] = validate.positive(f"SCF for {loc!r}", value)
    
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

    def scf_for(self, location: Optional[str] = None) -> float:
        """Return the SCF applied at ``location``: 1.0 for None, else the SCF file value.

        A location that is not text, or that is not in the SCF file, is refused;
        it used to get SCF 1.0 without a record (#6750).
        """
        if location is None:
            return 1.0
        if not isinstance(location, str):
            raise TypeError(f"location must be text or None, got {location!r}")
        if location not in self.scf_dict:
            raise KeyError(f"No SCF for location {location!r}; known: {sorted(self.scf_dict)}")
        return self.scf_dict[location]

    def extrapolated(self, tension_range) -> np.ndarray:
        """Return True where a tension range (kN) lies outside the lookup table."""
        tensions = validate.non_negative_values('tension_range', tension_range)
        column = self.lookup_table['tension_kn']
        return (tensions < column.min()) | (tensions > column.max())

    def convert_tension_to_stress(self,
                                 tension_range: Union[float, np.ndarray],
                                 location: Optional[str] = None) -> Union[float, np.ndarray]:
        """
        Convert tension range to stress range

        Args:
            tension_range: Tension range(s) in kN; real, finite and non-negative
                (checked with validate.non_negative_values).
            location: None (SCF 1.0) or a location in the SCF file.

        Returns:
            Stress range(s) in MPa. Values outside the table are extrapolated
            linearly and logged as a warning; see ``extrapolated``.
        """
        tensions = validate.non_negative_values('tension_range', tension_range)
        scf = self.scf_for(location)
        outside = self.extrapolated(tensions)
        if outside.any():
            logger.warning(f"{int(outside.sum())} tension range(s) outside the lookup table "
                           f"were extrapolated linearly")
        return self.interpolator(tensions) * scf
    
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
        
        scf = self.scf_for(location)
        if len(df) == 0:
            logger.warning(f"No cycles found in {cycles_file}")
            return {
                'file': cycles_file.name,
                'location': location,
                'scf': scf,
                'extrapolated': np.array([], dtype=bool),
                'stress_ranges': np.array([]),
                'cycle_counts': np.array([]),
                'statistics': {}
            }
        
        # Convert tension ranges to stress ranges
        tension_ranges = df['range'].values
        cycle_counts = df['cycles'].values
        
        stress_ranges = self.convert_tension_to_stress(tension_ranges, location)
        extrapolated = self.extrapolated(tension_ranges)
        
        # Calculate statistics
        statistics = {
            'num_ranges': len(stress_ranges),
            'max_stress': float(np.max(stress_ranges)) if len(stress_ranges) > 0 else 0,
            'min_stress': float(np.min(stress_ranges)) if len(stress_ranges) > 0 else 0,
            'mean_stress': float(np.mean(stress_ranges)) if len(stress_ranges) > 0 else 0,
            'weighted_mean_stress': float(np.average(stress_ranges, weights=cycle_counts)) if len(stress_ranges) > 0 else 0,
            'total_cycles': float(np.sum(cycle_counts)) if len(cycle_counts) > 0 else 0,
            'num_extrapolated': int(np.sum(extrapolated))
        }

        result = {
            'file': cycles_file.name,
            'location': location,
            'scf': scf,
            'extrapolated': extrapolated,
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
            f.write(f"# SCF: {result.get('scf', 1.0)}\n")
            f.write(f"# Extrapolated ranges: {int(np.sum(result.get('extrapolated', [])))} "
                    f"of {len(result['stress_ranges'])}\n")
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
            locations: Dictionary mapping file patterns to locations
        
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
            if locations:
                for pattern, loc in locations.items():
                    if pattern in file_path.name:
                        location = loc
                        break
            
            # Process file
            result = self.process_rainflow_results(file_path, location)
            
            # Save individual results
            output_file = self.output_dir / f"{file_path.stem}_stress.csv"
            self.save_stress_data(result, output_file)
            
            # Add to summary
            results.append({
                'file': file_path.name,
                'location': location or 'default',
                'scf': result['scf'],
                'num_ranges': result['statistics']['num_ranges'],
                'num_extrapolated': result['statistics'].get('num_extrapolated', 0),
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
    
    # Match each file to the longest SCF location in its name
    locations = {loc: loc for loc in sorted(converter.scf_dict, key=lambda k: -len(str(k)))}

    if args.single_file:
        # Process single file
        name = Path(args.single_file).name
        location = next((loc for loc in locations if str(loc) in name), None)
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