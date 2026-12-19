"""Group comparison module for mooring analysis."""

from pathlib import Path
from typing import Callable, Dict, List, Optional
import re
import logging

import numpy as np

from .models import AnalysisResults

logger = logging.getLogger(__name__)


class GroupComparator:
    """Performs comparative analysis across run groups."""
    
    def __init__(self, group_patterns: List[str] = None):
        """Initialize group comparator.
        
        Args:
            group_patterns: List of regex patterns for grouping
        """
        self.group_patterns = group_patterns or [
            r'(?P<vessel>lngc|fsru|fpso|fso)',
            r'(?P<depth>\d+km\d+)',
            r'(?P<condition>ballast|loaded|pb|sb)',
            r'(?P<environment>\d+yr|survival|operational)',
        ]
    
    def identify_groups(self, files: List[Path]) -> Dict[str, List[Path]]:
        """Identify groups from filename patterns.
        
        Args:
            files: List of file paths
            
        Returns:
            Dictionary of group name to file list
        """
        groups = {}
        
        for file in files:
            filename = file.stem.lower()
            group_key = self._extract_group_key(filename)
            
            if group_key not in groups:
                groups[group_key] = []
            groups[group_key].append(file)
        
        return groups
    
    def _extract_group_key(self, filename: str) -> str:
        """Extract group key from filename."""
        components = []
        
        for pattern in self.group_patterns:
            match = re.search(pattern, filename)
            if match:
                for key, value in match.groupdict().items():
                    if value:
                        components.append(value)
        
        return '_'.join(components) if components else 'default'
    
    def compare_metrics(self, group_results: Dict[str, List[AnalysisResults]]) -> Dict:
        """Compare metrics across groups.

        Args:
            group_results: Results organized by group

        Returns:
            Per group, over the runs that carry each analysis:

            - ``num_runs``: number of runs
            - ``avg_convergence``: mean of ``PretensionMetrics.mean_convergence`` (-)
            - ``max_stiffness``: largest diagonal translational stiffness (kN/m)
            - ``max_fender_utilization``: largest utilisation of a rated fender (%)
            - ``unrated_fenders``: fenders without a design capacity, over all runs

            A metric that no run supplies, or that is not finite, is ``None``.
        """
        comparison = {}
        for group_name, results in group_results.items():
            fenders = [r.fender_metrics for r in results if r.fender_metrics is not None]
            utilizations = [u for f in fenders for u in f.utilization_rates.values()]
            comparison[group_name] = {
                'num_runs': len(results),
                'avg_convergence': _finite_or_none(np.mean, [
                    r.pretension_metrics.mean_convergence
                    for r in results if r.pretension_metrics is not None
                ]),
                'max_stiffness': _finite_or_none(np.max, [
                    k for r in results if r.stiffness_metrics is not None
                    for k in np.diag(r.stiffness_metrics.stiffness_matrix.translational)
                ]),
                'max_fender_utilization': _finite_or_none(
                    np.max, [u for u in utilizations if not np.isnan(u)]
                ),
                'unrated_fenders': sum(1 for u in utilizations if np.isnan(u)),
            }
        return comparison

    def rank_configurations(self, comparison: Dict) -> Dict[str, List[str]]:
        """Order groups by each metric of :meth:`compare_metrics`.

        The order is arithmetic, not an engineering acceptance: convergence and
        stiffness run from high to low, fender utilisation from low to high. A
        group without the metric is left out, and so is a group with an unrated
        fender from the fender order, because its largest utilisation is unknown.

        Args:
            comparison: Comparison metrics

        Returns:
            Group names in order, by metric
        """
        def order(metric: str, descending: bool, groups: Dict) -> List[str]:
            known = [g for g, m in groups.items() if m[metric] is not None]
            return sorted(known, key=lambda g: groups[g][metric], reverse=descending)

        rated = {g: m for g, m in comparison.items() if not m['unrated_fenders']}
        return {
            'convergence': order('avg_convergence', True, comparison),
            'stiffness': order('max_stiffness', True, comparison),
            'fender_utilization': order('max_fender_utilization', False, rated),
        }

    def identify_trends(self, comparison: Dict) -> List[str]:
        """Identify trends across groups (not implemented).

        Raises:
            NotImplementedError: Always. No trend is calculated, so any returned
                text would be invented (#1630).
        """
        raise NotImplementedError(
            "GroupComparator.identify_trends is not implemented: no trend is "
            "calculated from the comparison. See issue #1630."
        )


def _finite_or_none(reduce: Callable, values: List[float]) -> Optional[float]:
    """``reduce(values)``, or None when there is no value or it is not finite."""
    if not values:
        return None
    result = float(reduce(values))
    return result if np.isfinite(result) else None
