#!/usr/bin/env python
"""
Rainflow Counting Module for Fatigue Analysis
=============================================

This module implements the rainflow counting algorithm to extract load cycles
from time series data. It processes the scaled effective tension data to identify
tension ranges and cycle counts for fatigue damage calculation.

Key Features:
- ASTM E1049-85 compliant rainflow counting algorithm
- Half-cycle and full-cycle extraction
- Gate filtering for small cycles
- Cycle range binning and statistics
- Support for multiple time series formats

Input Files Required:
- scaled_loads/FC###_scaled.npz: Scaled load time series from load_scaling module
- Or direct time series CSV files with time and load columns
"""

import os
import pandas as pd
import numpy as np
from pathlib import Path
from typing import Dict, List, Tuple, Optional, Union
import logging
from datetime import datetime
import json

from digitalmodel.structural.rainflow_cycles import count_reversals, extract_reversals

# Set up logging
logging.basicConfig(
    level=logging.INFO,
    format='%(asctime)s - %(levelname)s - %(message)s'
)
logger = logging.getLogger(__name__)


def _check_report_path(path: Path, header: str) -> None:
    """Allow a report Path with its expected nonempty, single-line header."""
    if not isinstance(path, Path) or not isinstance(header, str):
        raise TypeError("Expected a report Path and a text header")
    if not header.strip() or "\r" in header or "\n" in header:
        raise ValueError("Expected a nonempty single-line report header")
    if path.exists():
        expected = header.encode()
        with path.open("rb") as stream:
            first = stream.readline(len(expected) + 2)
            # An empty batch can leave only the line ending in its summary.
            if (path.name == "rainflow_summary.csv"
                    and first in (b"", b"\n", b"\r\n") and not stream.read(1)):
                return
            if first.rstrip(b"\r\n") != expected:
                raise ValueError(f"Refusing to overwrite existing data in {path}")


class RainflowCounter:
    """Implements rainflow counting algorithm for fatigue analysis"""
    
    def __init__(self, 
                 gate_value: float = 0.0,
                 bin_width: Optional[float] = None,
                 output_dir: str = "output/rainflow_cycles"):
        """
        Initialize the rainflow counter
        
        Args:
            gate_value: Minimum range to consider (percentage of max range if <1, absolute if >=1)
            bin_width: Width of bins for cycle range histogram (optional)
            output_dir: Directory for cycle count outputs
        """
        self.gate_value = gate_value
        self.bin_width = bin_width
        self.output_dir = Path(output_dir)
        self.output_dir.mkdir(parents=True, exist_ok=True)
        
        # Statistics storage
        self.processing_stats = []
    
    def find_peaks_and_valleys(self, time_series: np.ndarray) -> np.ndarray:
        """
        Find peaks and valleys (turning points) in the time series
        
        Args:
            time_series: Input time series data
        
        Returns:
            Array of turning points
        """
        return np.array(extract_reversals(time_series)[0])
    
    def apply_gate_filter(self, ranges: np.ndarray, max_range: float) -> np.ndarray:
        """
        Apply gate filter to remove small cycles
        
        Args:
            ranges: Cycle ranges
            max_range: Maximum range in the data
        
        Returns:
            Filtered ranges
        """
        if self.gate_value == 0:
            return ranges
        
        # If gate_value < 1, treat as percentage
        if self.gate_value < 1:
            threshold = self.gate_value * max_range
        else:
            threshold = self.gate_value
        
        filtered = ranges[ranges >= threshold]
        
        if len(filtered) < len(ranges):
            logger.debug(f"Gate filter removed {len(ranges) - len(filtered)} small cycles")
        
        return filtered
    
    def rainflow_counting_astm(self, turning_points: np.ndarray) -> Tuple[np.ndarray, np.ndarray]:
        """
        Perform rainflow counting using ASTM E1049-85 method
        
        Args:
            turning_points: Array of turning points
        
        Returns:
            Tuple of (ranges, counts) arrays
        """
        # Aggregate same ranges
        totals: Dict[float, float] = {}
        for cycle in count_reversals(turning_points, range(len(turning_points))):
            totals[cycle.range_value] = totals.get(cycle.range_value, 0.0) + cycle.count
        
        ranges = np.array(sorted(totals), dtype=float)
        return ranges, np.array([totals[r] for r in ranges], dtype=float)
    
    def process_time_series(self, 
                           time_series: np.ndarray,
                           time: Optional[np.ndarray] = None,
                           label: str = "timeseries") -> Dict:
        """
        Process a complete time series through rainflow counting
        
        Args:
            time_series: Load time series data
            time: Time array (optional)
            label: Label for this time series
        
        Returns:
            Dictionary with rainflow counting results
        """
        logger.debug(f"Processing {label}: {len(time_series)} points")
        
        # Find turning points
        turning_points = self.find_peaks_and_valleys(time_series)
        logger.debug(f"Found {len(turning_points)} turning points")
        
        # Perform rainflow counting
        ranges, counts = self.rainflow_counting_astm(turning_points)
        
        if len(ranges) == 0:
            logger.warning(f"No cycles found in {label}")
        
        # Apply gate filter to the ranges and their counts
        if self.gate_value > 0 and len(ranges) > 0:
            kept = np.isin(ranges, self.apply_gate_filter(ranges, np.max(ranges)))
            ranges, counts = ranges[kept], counts[kept]
            if len(ranges) == 0:
                logger.warning(f"Gate filter removed every cycle in {label}")

        # Calculate statistics; with no cycle left the counts are 0 and the ranges NaN
        statistics = {
            'total_cycles': float(np.sum(counts)),
            'unique_ranges': len(ranges),
            'turning_points': len(turning_points),
            'original_points': len(time_series)
        }
        if len(ranges) > 0:
            statistics.update({
                'max_range': float(np.max(ranges)),
                'min_range': float(np.min(ranges)),
                'mean_range': float(np.mean(ranges)),
                'weighted_mean_range': float(np.average(ranges, weights=counts)),
            })
        else:
            statistics.update(dict.fromkeys(
                ('max_range', 'min_range', 'mean_range', 'weighted_mean_range'), float('nan')))
        
        result = {
            'label': label,
            'ranges': ranges,
            'counts': counts,
            'statistics': statistics
        }
        
        return result
    
    def create_cycle_histogram(self, ranges: np.ndarray, counts: np.ndarray, 
                             n_bins: int = 50) -> Tuple[np.ndarray, np.ndarray]:
        """
        Create histogram of cycle ranges
        
        Args:
            ranges: Cycle ranges
            counts: Cycle counts
            n_bins: Number of histogram bins
        
        Returns:
            Tuple of (bin_edges, bin_counts)
        """
        if len(ranges) == 0:
            return np.array([]), np.array([])
        
        # Create bins
        if self.bin_width:
            bin_edges = np.arange(0, np.max(ranges) + self.bin_width, self.bin_width)
            bin_edges[-1] = max(bin_edges[-1], np.max(ranges))
        else:
            bin_edges = np.linspace(0, np.max(ranges), n_bins + 1)
        
        # Accumulate counts in bins
        bin_counts = np.zeros(len(bin_edges) - 1)
        
        for r, c in zip(ranges, counts):
            bin_idx = np.searchsorted(bin_edges[1:], r)
            if bin_idx < len(bin_counts):
                bin_counts[bin_idx] += c
        
        return bin_edges, bin_counts
    
    def process_scaled_load_file(self, file_path: Union[str, Path]) -> Dict:
        """
        Process a scaled load file from the load_scaling module
        
        Args:
            file_path: Path to the scaled load file (.npz format)
        
        Returns:
            Rainflow counting results
        """
        file_path = Path(file_path)
        
        if file_path.suffix == '.npz':
            # Load numpy archive
            data = np.load(file_path, allow_pickle=True)
            combined_loads = data['combined_loads']
            
            # Extract metadata if available
            if 'metadata' in data:
                metadata = json.loads(str(data['metadata']))
                label = f"FC{metadata.get('condition_id', 'unknown'):03d}"
            else:
                label = file_path.stem
        elif file_path.suffix == '.csv':
            # Load CSV file
            df = pd.read_csv(file_path)
            
            # Try to find load column
            load_columns = [c for c in df.columns if 'load' in c.lower() or 'tension' in c.lower()]
            if load_columns:
                combined_loads = df[load_columns[0]].values
            else:
                # Assume second column is loads
                combined_loads = df.iloc[:, 1].values
            
            label = file_path.stem
        else:
            raise ValueError(f"Unsupported file format: {file_path.suffix}")
        
        # Process through rainflow counting
        result = self.process_time_series(combined_loads, label=label)
        
        return result
    
    def process_batch(self, input_dir: Union[str, Path], 
                     pattern: str = "*.npz") -> pd.DataFrame:
        """
        Process multiple scaled load files in batch
        
        Args:
            input_dir: Directory containing scaled load files
            pattern: File pattern to match
        
        Returns:
            Summary DataFrame with all results
        """
        input_dir = Path(input_dir)
        files = sorted(input_dir.glob(pattern))
        outputs = [self.output_dir / f"{path.stem}_cycles.csv" for path in files]
        resolved = {path.resolve() for path in outputs}
        if len(resolved) != len(files):
            raise ValueError("duplicate cycle output paths")
        # unit.npz writes unit_cycles.csv; that name may itself be an input.
        overwritten = sorted(str(path) for path in resolved & {f.resolve() for f in files})
        if overwritten:
            raise ValueError(f"cycle output paths would overwrite batch inputs: {overwritten}")
        summary_path = self.output_dir / "rainflow_summary.csv"
        _check_report_path(summary_path, "file,label,total_cycles,unique_ranges,max_range,mean_range,weighted_mean")
        # A file outside the selected pattern (unit_cycles.csv under *.npz) may
        # still be a load history: only a prior cycle report may be replaced.
        for output in outputs:
            _check_report_path(output, "# Rainflow Cycle Counting Results")
        
        logger.info(f"Processing {len(files)} files from {input_dir}")
        
        results = []
        
        for i, file_path in enumerate(files):
            # Process file
            result = self.process_scaled_load_file(file_path)
            
            # Save individual results
            self.save_cycle_data(result, outputs[i])
            
            # Add to summary
            results.append({
                'file': file_path.name,
                'label': result['label'],
                'total_cycles': result['statistics']['total_cycles'],
                'unique_ranges': result['statistics']['unique_ranges'],
                'max_range': result['statistics']['max_range'],
                'mean_range': result['statistics']['mean_range'],
                'weighted_mean': result['statistics']['weighted_mean_range']
            })
            
            if (i + 1) % 10 == 0:
                logger.info(f"Processed {i + 1}/{len(files)} files")
        
        # Create summary DataFrame
        summary_df = pd.DataFrame(results)
        
        # Save summary
        if files:  # An empty selection has no report header and must not erase a prior run.
            summary_df.to_csv(summary_path, index=False)
            logger.info(f"Saved summary to: {summary_path}")
        
        # Generate report
        self._generate_report(summary_df)
        
        return summary_df
    
    def save_cycle_data(self, result: Dict, output_path: Union[str, Path]):
        """
        Save rainflow counting results to file
        
        Args:
            result: Rainflow counting results
            output_path: Path to save the results
        """
        output_path = Path(output_path)
        
        # Create DataFrame with results
        if len(result['ranges']) > 0:
            df = pd.DataFrame({
                'range': result['ranges'],
                'cycles': result['counts']
            })
        else:
            df = pd.DataFrame(columns=['range', 'cycles'])
        
        # Add metadata as comments
        with open(output_path, 'w') as f:
            f.write(f"# Rainflow Cycle Counting Results\n")
            f.write(f"# Label: {result['label']}\n")
            f.write(f"# Total Cycles: {result['statistics'].get('total_cycles', 0):.2f}\n")
            f.write(f"# Max Range: {result['statistics'].get('max_range', 0):.4f}\n")
            f.write(f"# Mean Range: {result['statistics'].get('mean_range', 0):.4f}\n")
            f.write(f"# Turning Points: {result['statistics'].get('turning_points', 0)}\n")
            df.to_csv(f, index=False)
    
    def _generate_report(self, summary_df: pd.DataFrame):
        """Generate processing report"""
        report_path = self.output_dir / "rainflow_report.txt"
        
        with open(report_path, 'w') as f:
            f.write("=" * 80 + "\n")
            f.write("RAINFLOW COUNTING REPORT\n")
            f.write("=" * 80 + "\n\n")
            
            f.write(f"Generated: {datetime.now().isoformat()}\n")
            f.write(f"Total Files Processed: {len(summary_df)}\n\n")
            
            f.write("CYCLE STATISTICS:\n")
            f.write(f"  Total Cycles: {summary_df['total_cycles'].sum():.0f}\n")
            f.write(f"  Average Cycles per File: {summary_df['total_cycles'].mean():.1f}\n")
            f.write(f"  Maximum Range: {summary_df['max_range'].max():.2f}\n")
            f.write(f"  Average Range: {summary_df['mean_range'].mean():.2f}\n\n")
            
            f.write("FILE STATISTICS:\n")
            f.write(f"  Files with Most Cycles: {summary_df.nlargest(5, 'total_cycles')['label'].tolist()}\n")
            f.write(f"  Files with Largest Range: {summary_df.nlargest(5, 'max_range')['label'].tolist()}\n\n")
            
            f.write("GATE FILTER:\n")
            f.write(f"  Gate Value: {self.gate_value}\n")
            f.write(f"  Bin Width: {self.bin_width if self.bin_width else 'Auto'}\n")
        
        logger.info(f"Generated report: {report_path}")


def main():
    """Main execution function"""
    import argparse
    
    parser = argparse.ArgumentParser(description="Rainflow Counting for Fatigue Analysis")
    parser.add_argument('--input-dir', default='output/scaled_loads',
                       help='Directory containing scaled load files')
    parser.add_argument('--output-dir', default='output/rainflow_cycles',
                       help='Output directory for cycle counts')
    parser.add_argument('--pattern', default='*.npz',
                       help='File pattern to match (e.g., *.npz, *.csv)')
    parser.add_argument('--gate-value', type=float, default=0.0,
                       help='Gate filter value (0 for no filter)')
    parser.add_argument('--bin-width', type=float, default=None,
                       help='Bin width for cycle histogram')
    parser.add_argument('--single-file', default=None,
                       help='Process a single file instead of batch')
    
    args = parser.parse_args()
    
    # Create rainflow counter
    counter = RainflowCounter(
        gate_value=args.gate_value,
        bin_width=args.bin_width,
        output_dir=args.output_dir
    )
    
    if args.single_file:
        # Process single file
        result = counter.process_scaled_load_file(args.single_file)
        output_path = Path(args.output_dir) / f"{result['label']}_cycles.csv"
        counter.save_cycle_data(result, output_path)
        logger.info(f"Processed {args.single_file}")
        logger.info(f"Results saved to: {output_path}")
    else:
        # Process batch
        summary = counter.process_batch(args.input_dir, args.pattern)
        logger.info("Rainflow counting complete!")
        logger.info(f"Processed {len(summary)} files")
        logger.info(f"Results saved to: {args.output_dir}")


if __name__ == "__main__":
    main()