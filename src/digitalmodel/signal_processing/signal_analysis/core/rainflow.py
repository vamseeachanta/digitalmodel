"""
Rainflow counting algorithm implementation

ASTM E1049-85 compliant rainflow cycle counting for fatigue analysis.
This implementation does not depend on external rainflow packages.
"""

import copy

import numpy as np
import pandas as pd
from typing import Union, Optional
import logging

from digitalmodel.structural.rainflow_cycles import count_cycles as count_astm_cycles

logger = logging.getLogger(__name__)

#: ASTM E1049-85 rainflow worked example (section 5.4.4): load points A..I.
ASTM_E1049_EXAMPLE = (-2, 1, -3, 5, -1, 3, -4, 4, -2)
#: Its published rainflow count: cycles per range, non-zero rows only. The same
#: table is hand-derived in digitalmodel.fatigue.counting_contract (CONTRACT_EXACT).
ASTM_E1049_EXAMPLE_COUNTS = {3.0: 0.5, 4.0: 1.5, 6.0: 0.5, 8.0: 1.0, 9.0: 0.5}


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
            Counting method: 'astm', 'simplified', 'half_cycle', 'full_cycle'
        bin_count : int, optional
            Number of bins for histogram generation
        """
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
        
        stats['weighted_mean_range'] = np.average(ranges, weights=weights)
        stats['weighted_mean_mean'] = np.average(means, weights=weights)
        
        return stats
    
    def validate_against_astm(self, signal: Optional[Union[list, np.ndarray]] = None) -> bool:
        """
        Check this counter against the ASTM E1049-85 rainflow worked example

        The example load history is A..I = -2, 1, -3, 5, -1, 3, -4, 4, -2
        (ASTM E1049-85, section 5.4.4). Its published rainflow count is
        range 3: 0.5, range 4: 1.5, range 6: 0.5, range 8: 1.0, range 9: 0.5
        cycles, and zero cycles at ranges 5, 7 and 10.

        Parameters
        ----------
        signal : array-like, optional
            The example history. Only the ASTM example has a published count,
            so any other history is refused.

        Returns
        -------
        bool
            True when the cycles counted per range equal the published count,
            False otherwise, and False when a row has a nonfinite range or
            count, a negative count, or the range or count column is missing.

        Raises
        ------
        ValueError
            If ``signal`` is not the ASTM E1049-85 example history.
        """
        if signal is not None and not np.array_equal(
            np.asarray(signal, dtype=float), np.asarray(ASTM_E1049_EXAMPLE, dtype=float)
        ):
            raise ValueError(
                "validate_against_astm checks the ASTM E1049-85 example history "
                f"{ASTM_E1049_EXAMPLE}; no published count exists for another signal"
            )

        # Count with this counter's own count_cycles (a subclass is checked,
        # not the base class), on a shallow copy so self.cycles is unchanged.
        cycles_df = copy.copy(self).count_cycles(ASTM_E1049_EXAMPLE, extract_info=False)
        if not {"range", "count"} <= set(getattr(cycles_df, "columns", ())):
            logger.warning("ASTM E1049-85 example: count has no range or count column")
            return False
        ranges = pd.to_numeric(cycles_df["range"], errors="coerce").to_numpy(dtype=float)
        counts = pd.to_numeric(cycles_df["count"], errors="coerce").to_numpy(dtype=float)
        # groupby drops a NaN key, so reject nonfinite rows before aggregating.
        if not (np.isfinite(ranges).all() and np.isfinite(counts).all()):
            logger.warning("ASTM E1049-85 example: nonfinite range or count in the count")
            return False
        # A negative count is never valid, and summing would let it offset
        # a spurious positive count at the same range.
        if (counts < 0).any():
            logger.warning("ASTM E1049-85 example: negative cycle count in the count")
            return False
        counted = pd.Series(counts).groupby(ranges).sum()
        counted = {float(r): float(c) for r, c in counted.items() if c != 0}
        passed = counted == ASTM_E1049_EXAMPLE_COUNTS
        if passed:
            logger.info("ASTM E1049-85 example count reproduced")
        else:
            logger.warning(
                "ASTM E1049-85 example count not reproduced: counted %s, published %s",
                counted, ASTM_E1049_EXAMPLE_COUNTS,
            )
        return passed
