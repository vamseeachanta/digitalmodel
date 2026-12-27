"""
Rainflow counting algorithm implementation

ASTM E1049-85 compliant rainflow cycle counting for fatigue analysis.
This implementation does not depend on external rainflow packages.
"""

import numpy as np
import pandas as pd
from typing import Union, Optional
import logging

from digitalmodel.structural.rainflow_cycles import count_cycles as count_astm_cycles

logger = logging.getLogger(__name__)


class RainflowCounter:
    """
    Rainflow cycle counting for fatigue analysis
    
    Implements the ASTM E1049-85 standard rainflow counting algorithm
    for fatigue analysis applications.
    """
    
    def __init__(self, method: str = 'astm', bin_count: Optional[int] = None):
        """
        Initialize rainflow counter
        
        Parameters
        ----------
        method : str, default='astm'
            'half_cycle' splits closed cycles. Other nonblank names count as 'astm'.
        bin_count : int, optional
            Positive integer number of bins for histogram generation
        """
        if not isinstance(method, str) or not method.strip():
            raise ValueError("method must be a nonblank string")
        if bin_count is not None and (
            isinstance(bin_count, (bool, np.timedelta64))
            or not isinstance(bin_count, (int, np.integer))
            # The byte size of the n + 1 floating-point edges must fit np.intp.
            or not 0 < int(bin_count) < np.iinfo(np.intp).max // np.dtype(float).itemsize
        ):
            raise ValueError("bin_count must be a positive integer with representable bin edges")
        self.method = method
        self.bin_count = bin_count
        self.cycles = None
        
    def count_cycles(self, signal: Union[list, np.ndarray], 
                    extract_info: bool = True) -> pd.DataFrame:
        """
        Count rainflow cycles in signal
        
        Parameters
        ----------
        signal : array-like
            Input signal for cycle counting
        extract_info : bool, default=True
            Include the original sample indices of the reversal pair. Grouped
            rows retain the first pair. In half_cycle mode each row has weight
            0.5, and the two halves of a closed cycle share its indices.
            
        Returns
        -------
        pd.DataFrame
            DataFrame with columns: range, mean, count, i_start, i_end
        """
        columns = ['range', 'mean', 'count']
        if extract_info:
            columns += ['i_start', 'i_end']

        rows = []
        grouped = {}
        for cycle in count_astm_cycles(signal):
            key = (cycle.range_value, cycle.mean_value)
            if self.method != 'half_cycle' and key in grouped:
                grouped[key][2] += cycle.count
                continue

            row = [cycle.range_value, cycle.mean_value, cycle.count]
            if extract_info:
                row.extend([cycle.start_index, cycle.end_index])
            rows.append(row)
            if self.method == 'half_cycle':
                if cycle.count == 1.0:
                    # Both half cycles refer to the same closed reversal pair.
                    row[2] = 0.5
                    rows.append(row.copy())
            else:
                grouped[key] = row

        self.cycles = pd.DataFrame(rows, columns=columns)
        logger.info(f"Extracted {len(self.cycles)} cycles from signal")
        return self.cycles

    def get_histogram(self, cycles_df: Optional[pd.DataFrame] = None, 
                     bins: Optional[int] = None) -> pd.DataFrame:
        """
        Generate cycle histogram
        
        Parameters
        ----------
        cycles_df : pd.DataFrame, optional
            Cycles DataFrame (uses self.cycles if not provided)
        bins : int, optional
            Number of bins (uses self.bin_count if not provided)
            
        Returns
        -------
        pd.DataFrame
            Histogram with columns: range_min, range_max, count
        """
        if cycles_df is None:
            cycles_df = self.cycles
            
        if cycles_df is None:
            raise ValueError("No cycles data available. Run count_cycles first.")
        
        if bins is None:
            bins = self.bin_count or 50
        
        # Create histogram
        ranges = cycles_df['range'].values
        counts = cycles_df['count'].values
        
        # Weight by cycle counts
        weighted_ranges = np.repeat(ranges, (counts * 2).astype(int))
        
        # Create bins
        hist, bin_edges = np.histogram(weighted_ranges, bins=bins)
        
        # Create DataFrame
        histogram_df = pd.DataFrame({
            'range_min': bin_edges[:-1],
            'range_max': bin_edges[1:],
            'count': hist / 2  # Divide by 2 to account for doubling
        })
        
        return histogram_df
    
    def get_statistics(self, cycles_df: Optional[pd.DataFrame] = None) -> dict:
        """
        Calculate cycle statistics
        
        Parameters
        ----------
        cycles_df : pd.DataFrame, optional
            Cycles DataFrame (uses self.cycles if not provided)
            
        Returns
        -------
        dict
            Statistics dictionary
        """
        if cycles_df is None:
            cycles_df = self.cycles
            
        if cycles_df is None:
            raise ValueError("No cycles data available. Run count_cycles first.")
        
        stats = {
            'total_cycles': cycles_df['count'].sum(),
            'unique_cycles': len(cycles_df),
            'max_range': cycles_df['range'].max(),
            'min_range': cycles_df['range'].min(),
            'mean_range': cycles_df['range'].mean(),
            'std_range': cycles_df['range'].std(),
            'max_mean': cycles_df['mean'].max(),
            'min_mean': cycles_df['mean'].min(),
            'mean_mean': cycles_df['mean'].mean(),
            'std_mean': cycles_df['mean'].std(),
        }
        
        # Add weighted statistics
        weights = cycles_df['count'].values
        ranges = cycles_df['range'].values
        means = cycles_df['mean'].values
        
        if stats['total_cycles'] == 0:
            stats.update(weighted_mean_range=np.nan, weighted_mean_mean=np.nan,
                         weighted_std_range=np.nan)
            return stats
        stats['weighted_mean_range'] = np.average(ranges, weights=weights)
        stats['weighted_std_range'] = np.sqrt(np.average(
            (ranges - stats['weighted_mean_range']) ** 2, weights=weights))
        stats['weighted_mean_mean'] = np.average(means, weights=weights)
        
        return stats
    
    def validate_against_astm(self, signal: None = None) -> bool:
        """
        Check this counter against the ASTM E1049-85 worked signal.

        Counts ``[-2, 1, -3, 5, -1, 3, -4, 4, -2]`` with this counter's own
        ``count_cycles`` (a subclass is checked) and compares every
        ``(range, mean, count)`` row with the hand-derived table
        ``CONTRACT_EXACT`` in :mod:`digitalmodel.fatigue.counting_contract`
        (counts by range: 3 -> 0.5, 4 -> 1.5, 6 -> 0.5, 8 -> 1.0, 9 -> 0.5).
        Rows with the same range and mean are summed first, so grouped and
        ``half_cycle`` output are compared alike. ``self.cycles`` is left as
        it was.

        Parameters
        ----------
        signal : None
            Not used; the check always runs on the fixed worked signal. Any
            other value raises ``TypeError``.

        Returns
        -------
        bool
            True when every row matches, False otherwise (each difference
            is logged as a warning). Also False when the count has no
            ``range``, ``mean`` or ``count`` column, a nonfinite range, mean
            or count, or a negative count.
        """
        if signal is not None:
            raise TypeError(
                "validate_against_astm takes no signal; it checks the fixed "
                "ASTM E1049-85 worked signal"
            )
        from digitalmodel.fatigue.counting_contract import (
            CONTRACT_EXACT,
            CycleCount,
            check_exact_distribution,
        )

        stored = self.cycles
        try:
            df = self.count_cycles(CONTRACT_EXACT["signal"], extract_info=False)
        finally:
            self.cycles = stored
        if not {"range", "mean", "count"} <= set(getattr(df, "columns", ())):
            logger.warning("ASTM E1049-85 check: count has no range, mean or count column")
            return False
        columns = {
            name: pd.to_numeric(df[name], errors="coerce").to_numpy(dtype=float)
            for name in ("range", "mean", "count")
        }
        # The table comparison passes a NaN count (abs(nan - w) > tol is
        # False), so refuse nonfinite rows here.
        if not all(np.isfinite(values).all() for values in columns.values()):
            logger.warning("ASTM E1049-85 check: nonfinite range, mean or count")
            return False
        # A negative count is never valid, and summing would let it offset
        # a spurious positive count at the same (range, mean).
        if (columns["count"] < 0).any():
            logger.warning("ASTM E1049-85 check: negative cycle count")
            return False
        result = CycleCount(
            ranges=columns["range"], counts=columns["count"], means=columns["mean"]
        )
        violations = check_exact_distribution(result, CONTRACT_EXACT["expected"])
        for violation in violations:
            logger.warning("ASTM E1049-85 check: %s", violation)
        return not violations
