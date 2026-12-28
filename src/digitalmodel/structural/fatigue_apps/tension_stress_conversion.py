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
from collections import defaultdict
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


_INTEGER_TEXT = re.compile(r"[+-]?\d+\.0*")


def _location_token(token: str) -> str:
    """Strip one nonblank text token and fold integer decimal aliases."""
    if not isinstance(token, str):
        raise TypeError("location token must be text")
    token = token.strip()
    if not token or token.lower().lstrip("+-") in {"nan", "none", "inf", "infinity", "true", "false"}:
        raise ValueError(f"invalid SCF location token {token!r}")
    if _INTEGER_TEXT.fullmatch(token):
        return str(int(token.split('.')[0]))
    if re.fullmatch(r"[+-]?[0-9.]+", token) and not re.fullmatch(r"[+-]?\d+", token):
        raise ValueError(f"invalid numeric SCF location token {token!r}")
    return token


def _scf_key(location) -> str:
    """Canonicalise a text label or a finite integer-valued Python or NumPy number.

    Blank CSV cells give an empty key for the reader to skip. Each part of
    a nonblank label is a name or integer ID separated by underscores.
    """
    if isinstance(location, str):
        if not location.strip():
            return ""
        return "_".join(_location_token(part) for part in location.split("_"))
    if isinstance(location, (int, float, np.integer, np.floating)):
        try:
            validate.finite("location", location)
        except ValueError as exc:
            raise TypeError("location must be finite") from exc
        if location == int(location):
            return str(int(location))
    raise TypeError(f"location must be text or an integer ID, got {location!r}")


def match_location(file_name: Union[str, Path], locations: Dict) -> object:
    """Match a nonblank file name or path against a dictionary of SCF locations.

    In the underscore-separated stem, Hs and Tp (case-insensitive) introduce
    a finite numeric sea-state value. Neither field belongs to a location.
    Integer aliases elsewhere match IDs. The longest consecutive sequence
    of whole tokens must identify a single location.
    Patterns and targets must be nonblank SCF labels or finite integer IDs.
    Aliases of one pattern must name the same SCF location, even when that
    pattern does not match this file. Reject a missing match.
    """
    if not isinstance(file_name, (str, Path)) or not isinstance(locations, dict):
        raise TypeError("expected a file name or path and an SCF location dictionary")
    name = Path(file_name).stem
    if not name.strip() or "\x00" in name:
        raise ValueError("expected a nonblank file stem without null characters")
    parts = (part.strip() for part in name.split("_"))
    tokens = []
    for part in parts:
        if part.casefold() in {"hs", "tp"}:
            validate.finite(part, float(next(parts, "")))
            tokens.append("")  # Keep locations on opposite sides nonconsecutive.
        else:
            tokens.append(_location_token(part) if _INTEGER_TEXT.fullmatch(part) else part)
    stem = "_" + "_".join(tokens) + "_"
    seen = {}
    matches = defaultdict(dict)
    for pattern, location in locations.items():
        token = _scf_key(pattern)
        target = _scf_key(location)
        if not token or not target:
            raise ValueError("SCF patterns and locations must not be blank")
        if seen.setdefault(token, target) != target:
            raise ValueError(f"conflicting SCF locations for pattern {token!r}")
        if f"_{token}_" in stem:
            length = token.count("_") + 1
            matches[length].setdefault(target, location)
    if not matches:
        raise ValueError(f"{file_name} matches no SCF location")
    best = matches[max(matches)]
    if len(best) > 1:
        raise ValueError(f"{file_name} matches ambiguous SCF locations: {sorted(best)}")
    return next(iter(best.values()))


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
        surrounding spaces; two headers that both read 'location' or both read
        'scf' are refused. Each SCF must be finite and positive (#6750).
        Locations are keyed by ``_scf_key``, so the ids 0, 3 and 3.0 give the
        keys '0', '3' and '3'. A row with a blank location is skipped with a
        warning, and two rows with the same key are refused.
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
        names = {}
        for c in self.scf_data.columns:
            names.setdefault(str(c).strip().lower(), []).append(c)
        if 'location' not in names or 'scf' not in names:
            raise ValueError(
                f"SCF file {path} needs location and scf columns; found {list(self.scf_data.columns)}")
        for name in ('location', 'scf'):
            if len(names[name]) > 1:
                raise ValueError(f"SCF file {path} needs one {name} column; found {names[name]}")
        for loc, raw in zip(self.scf_data[names['location'][0]], self.scf_data[names['scf'][0]]):
            key = _scf_key(str(loc))
            if not key:
                logger.warning(f"SCF file {path}: a row with a blank location is skipped")
                continue
            if key in self.scf_dict:
                raise ValueError(f"SCF file {path} lists location {key!r} twice")
            value = pd.to_numeric(raw, errors='coerce') if isinstance(raw, str) else raw
            if isinstance(raw, str) and pd.isna(value):
                raise ValueError(f"SCF for {loc!r} must be a number, got {raw!r}")
            self.scf_dict[key] = validate.positive(f"SCF for {loc!r}", value)
    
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

        ``location`` and the SCF keys are compared after ``_scf_key``, so text,
        an int, a NumPy integer or an integer-valued float is accepted: 0, 0.0
        and '0' all name location '0'. A bool, a NaN or non-integer float or
        another type is refused with TypeError, and a location that is not in
        the SCF file with KeyError; either used to get SCF 1.0 without a
        record (#6750).
        """
        if location is None:
            return 1.0
        key = _scf_key(location)
        table = {_scf_key(k): v for k, v in self.scf_dict.items()}
        if key not in table:
            raise KeyError(f"No SCF for location {location!r}; known: {sorted(table)}")
        return table[key]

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
                'statistics': {
                    'num_ranges': 0,
                    'max_stress': float('nan'),
                    'min_stress': float('nan'),
                    'mean_stress': float('nan'),
                    'weighted_mean_stress': float('nan'),
                    'total_cycles': 0.0,
                    'num_extrapolated': 0,
                }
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
                     locations: Optional[Dict] = None) -> pd.DataFrame:
        """
        Process multiple cycle files in batch
        
        Args:
            input_dir: Directory containing cycle count files
            pattern: File pattern to match
            locations: None for the default SCF or a dictionary mapping
                whole token sequences to SCF locations (see match_location).
                All matches are checked before any file is processed.
        
        Returns:
            Summary DataFrame with all results

        Raises:
            TypeError: input_dir is not text or a path, pattern is not
                text, or locations is not a dict or None.
            ValueError: pattern is blank, mappings conflict or a file is unmatched.
            FileNotFoundError: input_dir does not exist, or no file in it
                matches pattern (nothing is written then).
            NotADirectoryError: input_dir is not a directory.
        """
        if isinstance(input_dir, os.PathLike):
            input_dir = os.fspath(input_dir)
        if not isinstance(input_dir, str):
            raise TypeError(f"input_dir must be text or a path, not "
                            f"{type(input_dir).__name__}")
        if not isinstance(pattern, str):
            raise TypeError(f"pattern must be text, not {type(pattern).__name__}")
        if not pattern.strip():
            raise ValueError("pattern must not be blank")
        if locations is not None and not isinstance(locations, dict):
            raise TypeError(f"locations must be a dict or None, not "
                            f"{type(locations).__name__}")
        input_dir = Path(input_dir)
        if not input_dir.exists():
            raise FileNotFoundError(f"input directory not found: {input_dir}")
        if not input_dir.is_dir():
            raise NotADirectoryError(f"input_dir is not a directory: {input_dir}")
        files = sorted(p for p in input_dir.glob(pattern) if not p.is_dir())
        if not files:
            raise FileNotFoundError(
                f"no file matching '{pattern}' in {input_dir}")

        logger.info(f"Processing {len(files)} cycle files from {input_dir}")
        
        results = []
        
        matched = [match_location(path.name, locations) if locations is not None else None
                   for path in files]
        for i, (file_path, location) in enumerate(zip(files, matched)):
            # Process file
            result = self.process_rainflow_results(file_path, location)
            
            # Save individual results
            output_file = self.output_dir / f"{file_path.stem}_stress.csv"
            self.save_stress_data(result, output_file)
            
            # Add to summary
            results.append({
                'file': file_path.name,
                'location': 'default' if location is None else location,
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
    
    # Match each file to the SCF location that is a whole token of its name
    locations = {loc: loc for loc in converter.scf_dict} if args.scf_file else None

    if args.single_file:
        # Process single file
        name = Path(args.single_file).name
        location = match_location(name, locations) if locations is not None else None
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
