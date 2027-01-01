#!/usr/bin/env python3
"""
Fatigue Damage Calculator using S-N Curves and Miner's Rule

This module calculates fatigue damage from rainflow counting results using:
- S-N curves (stress-life relationships)
- Miner's linear damage accumulation rule
- Mean stress corrections (optional)

References:
    - ABS Guide for Fatigue Assessment of Offshore Structures
    - DNV-RP-C203: Fatigue Design of Offshore Steel Structures
"""

import numpy as np
import pandas as pd
from typing import Dict, Optional, Tuple, List
from collections.abc import Mapping
from dataclasses import asdict, dataclass, replace
import json
import logging
from math import log10
from pathlib import Path

from digitalmodel.common.validate import (
    finite, finite_values, in_range, non_negative, non_negative_values, positive,
)
from digitalmodel.citations.schema import Citation, validate_citation
from digitalmodel.fatigue import c203_sn_tables as _c203
from digitalmodel.common.limits import within_limit

logger = logging.getLogger(__name__)


@dataclass
class SNCurveParameters:
    """S-N curve parameters for fatigue analysis"""
    name: str               # Curve name (e.g., "ABS E in Air")
    log_a1: float          # Log of coefficient A for N < threshold
    m1: float              # Slope for N < threshold
    log_a2: Optional[float] = None  # Log of coefficient A for N >= threshold
    m2: Optional[float] = None      # Slope for N >= threshold
    threshold: Optional[float] = None  # Cycle threshold for bi-linear curve
    stress_units: str = "MPa"  # Stress units
    
    @property
    def a1(self) -> float:
        """Get coefficient A1"""
        return 10 ** self.log_a1
    
    @property
    def a2(self) -> float:
        """Get coefficient A2"""
        return 10 ** self.log_a2 if self.log_a2 is not None else self.a1

    @property
    def transition_cycles(self) -> Optional[float]:
        """Return the intersection of the two laws, allowing a 1% rounded knee."""
        if self.threshold is None:
            return None
        if self.log_a2 is None or self.m2 is None:
            raise ValueError("A bilinear threshold requires both log_a2 and m2")
        if not (self.threshold > 0 and self.m1 > 0 and self.m2 > 0):
            raise ValueError("The knee and both slopes must be positive")
        if self.m1 == self.m2:
            if self.log_a1 == self.log_a2:
                return self.threshold
            raise ValueError("Parallel S-N branches cannot intersect at the knee")

        log_stress = (self.log_a2 - self.log_a1) / (self.m2 - self.m1)
        log_cycles = self.log_a1 - self.m1 * log_stress
        if not abs(log_cycles - log10(self.threshold)) <= log10(1.01):
            raise ValueError("S-N branch intersection differs from the supplied knee by more than 1%")
        return 10 ** log_cycles


def _abs_curve(name, a, c, nq):
    """ABS Guide, June 2020, Tables 1 and 2. Stress range in MPa.

    Class E (A) and class F (A and C) in air were verified against the ABS
    Spectral-Based Fatigue Guide for FPSO Installations (May 2010), Appendix
    2, Table 1, to within 0.3 %, the rounding of three significant figures
    (``citations/edition_evidence.yaml``, ``abs-fpso-fatigue-2010-sn-classes``).
    """
    return SNCurveParameters(name, log10(a), 3.0, log10(c), 5.0, nq, "MPa")


_ABS_CURVES = {
    'ABS_E_AIR': _abs_curve("ABS E in Air", 1.04e12, 2.30e15, 1e7),
    'ABS_F_AIR': _abs_curve("ABS F in Air", 6.30e11, 9.97e14, 1e7),
    'ABS_E_CP': _abs_curve("ABS E in Seawater with CP", 4.16e11, 2.30e15, 1.01e6),
    'ABS_F_CP': _abs_curve("ABS F in Seawater with CP", 2.52e11, 9.97e14, 1.01e6),
}

def _dnv_curve(name, curve_class, *, cathodic_protection):
    """DNV-RP-C203 (October 2011) Table 2-1 (air) or 2-2 (seawater with CP)."""
    p = _c203.BILINEAR[curve_class]
    return SNCurveParameters(
        name,
        p.log_a1_cp if cathodic_protection else p.log_a1_air,
        p.m1,
        p.log_a2,
        p.m2,
        _c203.N_KNEE_SEAWATER_CP if cathodic_protection else _c203.N_KNEE_AIR,
        "MPa",
    )


class FatigueDamageCalculator:
    """
    Calculates fatigue damage using S-N curves and Miner's rule
    """
    
    CITATION_ROOT = Path(__file__).parent
    CURVE_CITATIONS = {
        key: Citation(
            code_id="abs-gui-115-fatigue-offshore", publisher="American Bureau of Shipping",
            revision="June 2020", section=section,
            wiki_path="wikis/abs-gui-115-fatigue-offshore-2020.md",
            source_sibling="generic",
        )
        for key, section in (
            ("ABS_E_AIR", "Table 1, p. 25, class E"),
            ("ABS_F_AIR", "Table 1, p. 25, class F"),
            ("ABS_E_CP", "Table 2, p. 26, class E"),
            ("ABS_F_CP", "Table 2, p. 26, class F"),
        )
    }

    CURVES = {
        **_ABS_CURVES,
        # DNV-RP-C203 (October 2011) Tables 2-1 and 2-2, from the shared
        # table module (#4265 item 3).
        'DNV_D_AIR': _dnv_curve("DNV D in Air", "D", cathodic_protection=False),
        'DNV_C_SEAWATER': _dnv_curve("DNV C in Seawater with CP", "C", cathodic_protection=True),
    }
    
    def __init__(self, sn_curve: Optional[SNCurveParameters] = None,
                 scf: float = 1.0,
                 design_life_years: float = 20.0):
        """
        Initialize the fatigue damage calculator
        
        Args:
            sn_curve: S-N curve parameters (default: ABS E in Air)
            scf: Stress Concentration Factor (default: 1.0)
            design_life_years: Design life in years for fatigue assessment
        """
        self.sn_curve = self.CURVES['ABS_E_AIR'] if sn_curve is None else sn_curve
        if not isinstance(self.sn_curve, SNCurveParameters):
            raise TypeError("sn_curve must be SNCurveParameters")
        if self.sn_curve.stress_units != "MPa":
            raise ValueError("S-N coefficients must use MPa stress ranges")
        # Use the validated floats. Fixed-width powers and unsigned negation
        # can wrap before the stress-life equation is evaluated.
        self.sn_curve = replace(
            self.sn_curve, log_a1=finite("log_a1", self.sn_curve.log_a1),
            m1=positive("m1", self.sn_curve.m1),
        )
        if self.sn_curve.threshold is None:
            if self.sn_curve.log_a2 is not None or self.sn_curve.m2 is not None:
                raise ValueError("A second S-N branch requires a cycle threshold")
        else:
            if self.sn_curve.log_a2 is None or self.sn_curve.m2 is None:
                raise ValueError("A bilinear threshold requires both log_a2 and m2")
            self.sn_curve = replace(
                self.sn_curve, threshold=positive("threshold", self.sn_curve.threshold),
                log_a2=finite("log_a2", self.sn_curve.log_a2),
                m2=positive("m2", self.sn_curve.m2),
            )
        for key, preset in _ABS_CURVES.items():
            if self.sn_curve == preset:
                validate_citation(self.CURVE_CITATIONS[key], repo_root=self.CITATION_ROOT)
                break
        self.scf = positive("scf", scf)
        self.design_life_years = positive("design_life_years", design_life_years)
        self.damage_results = []
        
        logger.info(f"Initialized fatigue calculator with {self.sn_curve.name} curve, SCF={scf}")
    
    def save_curve_parameters(self, results_file: Path) -> None:
        """Save the curve used for nominal stress ranges beside its results CSV."""
        parameters = {**asdict(self.sn_curve), "scf": self.scf}
        results_file.with_suffix(".sn.json").write_text(json.dumps(parameters, indent=2), encoding="utf-8")

    def cycles_to_failure(self, stress_range: float) -> float:
        """
        Calculate number of cycles to failure for a given stress range
        
        Args:
            stress_range: Stress range in MPa
            
        Returns:
            Number of cycles to failure
        """
        # Apply stress concentration factor
        stress = non_negative("stress_range", stress_range) * self.scf
        if stress == 0:
            return float("inf")
        
        curve = self.sn_curve
        try:
            n_failure = curve.a1 * (stress ** -curve.m1)
            knee = curve.transition_cycles
            if knee is not None and n_failure >= knee:
                n_failure = curve.a2 * (stress ** -curve.m2)
        except OverflowError as exc:
            raise ValueError("cycles_to_failure exceeds numeric range") from exc
        return positive("cycles_to_failure", n_failure)
    
    def calculate_damage(self, stress_ranges: np.ndarray, 
                        cycle_counts: np.ndarray,
                        time_duration: float = 200.0) -> float:
        """
        Calculate fatigue damage using Miner's rule
        
        Args:
            stress_ranges: Array of stress ranges (MPa)
            cycle_counts: Array of cycle counts
            time_duration: Duration of the time series (seconds)
            
        Returns:
            Total fatigue damage (dimensionless)
        """
        stress_ranges = non_negative_values("stress_ranges", stress_ranges)
        cycle_counts = non_negative_values("cycle_counts", cycle_counts)
        if stress_ranges.ndim != 1 or stress_ranges.shape != cycle_counts.shape:
            raise ValueError("Provide one cycle count per stress range")
        time_duration = non_negative("time_duration", time_duration)
        
        total_damage = 0.0
        damage_contributions = []
        
        for stress_range, n_cycles in zip(stress_ranges, cycle_counts):
            if stress_range > 0:  # Ignore zero ranges
                # Calculate cycles to failure
                n_failure = self.cycles_to_failure(stress_range)
                
                # Calculate damage contribution (Miner's rule)
                damage = n_cycles / n_failure
                total_damage += damage
                
                damage_contributions.append({
                    'stress_range': stress_range,
                    'cycles': n_cycles,
                    'cycles_to_failure': n_failure,
                    'damage': damage,
                    'damage_percent': damage * 100
                })
        
        # Store detailed results
        self.damage_results = damage_contributions
        
        # Scale to annual damage if needed
        if time_duration > 0:
            seconds_per_year = 365.25 * 24 * 3600
            scaling_factor = finite("time_duration scaling", seconds_per_year / time_duration)
            annual_damage = total_damage * scaling_factor
        else:
            annual_damage = total_damage
        
        logger.info(f"Total damage: {total_damage:.6e}, Annual damage: {annual_damage:.6e}")
        
        return total_damage
    
    def calculate_fatigue_life(self, stress_ranges: np.ndarray,
                               cycle_counts: np.ndarray,
                               time_duration: float = 200.0,
                               occurrence_weight: float = 1.0) -> Dict[str, float]:
        """
        Calculate fatigue life from stress ranges and cycle counts
        
        Args:
            stress_ranges: Array of stress ranges (MPa)
            cycle_counts: Array of cycle counts
            time_duration: Duration of the time series (seconds)
            occurrence_weight: Weighting factor for this load case (0-1)
            
        Returns:
            Dictionary with fatigue life results
        """
        time_duration = positive("time_duration", time_duration)
        occurrence_weight = in_range("occurrence_weight", occurrence_weight, 0, 1)
        # Calculate damage
        damage = self.calculate_damage(stress_ranges, cycle_counts, time_duration)
        if len(stress_ranges) == 0:
            raise ValueError("stress_ranges must contain at least one bin to estimate life")
        
        # Apply occurrence weighting
        weighted_damage = damage * occurrence_weight
        
        # Scale to annual damage
        seconds_per_year = 365.25 * 24 * 3600
        annual_damage = weighted_damage * (seconds_per_year / time_duration)
        
        # Calculate fatigue life
        if annual_damage > 0:
            fatigue_life = 1.0 / annual_damage
        else:
            fatigue_life = float('inf')
        
        # Calculate design factor (ratio of life to design life)
        design_factor = fatigue_life / self.design_life_years
        
        results = {
            'damage': damage,
            'weighted_damage': weighted_damage,
            'annual_damage': annual_damage,
            'fatigue_life_years': fatigue_life,
            'design_life_years': self.design_life_years,
            'design_factor': design_factor,
            'passes_check': within_limit(1.0, design_factor)
        }
        
        return results
    
    def mean_stress_correction(self, stress_ranges: np.ndarray,
                              mean_stresses: np.ndarray,
                              method: str = 'goodman') -> np.ndarray:
        """
        Apply mean stress correction to stress ranges
        
        Args:
            stress_ranges: Array of stress ranges
            mean_stresses: Array of mean stresses
            method: Correction method ('goodman', 'gerber', 'soderberg')
            
        Returns:
            Corrected stress ranges
        """
        # Ultimate tensile strength (typical for steel)
        uts = 500.0  # MPa
        yield_strength = 355.0  # MPa
        
        ranges = non_negative_values("stress_ranges", stress_ranges)
        means = finite_values("mean_stresses", mean_stresses)
        if ranges.shape != means.shape:
            raise ValueError("Provide one mean stress per stress range")
        if method == 'goodman':
            denominator = 1 - means / uts
        elif method == 'gerber':
            denominator = 1 - (means / uts) ** 2
        elif method == 'soderberg':
            denominator = 1 - means / yield_strength
        else:
            raise ValueError("Unknown mean stress correction method")
        if np.any(denominator <= 0):
            raise ValueError("Mean stress correction requires a positive denominator")
        return ranges / denominator

    def get_damage_histogram(self, n_bins: int = 20) -> pd.DataFrame:
        """
        Get histogram of damage contributions
        
        Args:
            n_bins: Number of histogram bins: a Python or NumPy integer >= 1.
                Booleans, floats, text, None and np.timedelta64 are refused.
            
        Returns:
            DataFrame with damage histogram
        """
        if isinstance(n_bins, bool) or not isinstance(n_bins, (int, np.integer)) or n_bins < 1:
            raise ValueError("n_bins must be a positive integer")
        # np.timedelta64 is a NumPy integer subclass; the shared check refuses it.
        positive("n_bins", n_bins)
        if not self.damage_results:
            return pd.DataFrame()
        
        df = pd.DataFrame(self.damage_results)
        
        # Create stress range bins. Group by the integer bin code, not by the
        # Interval categorical: grouping by Interval categories makes pandas
        # hash them through a string cast that emits a NumPy RuntimeWarning on
        # some machines, which the repository's warnings-as-errors turns into
        # a crash. Empty bins are kept with zero sums.
        binned = pd.cut(df['stress_range'], bins=n_bins)
        codes = binned.cat.codes
        intervals = binned.cat.categories
        sums = (
            df[['cycles', 'damage', 'damage_percent']]
            .groupby(codes.to_numpy())
            .sum()
            .reindex(range(len(intervals)), fill_value=0.0)
        )
        histogram = pd.DataFrame({
            'stress_bin': pd.Categorical.from_codes(
                range(len(intervals)), categories=intervals, ordered=True),
            'cycles': sums['cycles'].to_numpy(dtype=float),
            'damage': sums['damage'].to_numpy(dtype=float),
            'damage_percent': sums['damage_percent'].to_numpy(dtype=float),
        })

        return histogram
    
    def export_results(self, filename: str):
        """
        Export detailed damage results to CSV
        
        Args:
            filename: Output CSV filename
        """
        if not self.damage_results:
            logger.warning("No damage results to export")
            return
        
        df = pd.DataFrame(self.damage_results)
        
        # Add summary statistics
        with open(filename, 'w') as f:
            f.write(f"# Fatigue Damage Analysis Results\n")
            f.write(f"# S-N Curve: {self.sn_curve.name}\n")
            f.write(f"# SCF: {self.scf}\n")
            f.write(f"# Total Damage: {df['damage'].sum():.6e}\n")
            f.write(f"# Number of Stress Ranges: {len(df)}\n")
            
            df.to_csv(f, index=False)
        
        logger.info(f"Damage results exported to {filename}")


def calculate_combined_damage(configurations: Dict[str, Dict[str, float]],
                              weights: Optional[Dict[str, float]] = None) -> Dict[str, float]:
    """
    Calculate combined fatigue damage for multiple configurations
    
    Args:
        configurations: Dictionary of configuration damages
        weights: Optional fractions of a year, totalling at most one
        
    Returns:
        Combined fatigue life results
    """
    if not isinstance(configurations, Mapping):
        raise ValueError("configurations must map names to damage records")
    if not configurations:
        return {}
    
    # Default equal weights
    if weights is None:
        weights = {config: 1.0 / len(configurations) 
                  for config in configurations}
    
    if not isinstance(weights, Mapping):
        raise ValueError("weights must map configuration names to fractions")
    if configurations.keys() != weights.keys():
        raise ValueError("Provide one weight per configuration")

    # Calculate weighted damage
    total_annual_damage = 0.0
    total_weight = 0.0
    
    for config, results in configurations.items():
        if not isinstance(results, Mapping) or "annual_damage" not in results:
            raise ValueError(f"Provide annual_damage for {config}")
        weight = in_range(f"weight of {config}", weights[config], 0, 1)
        total_weight += weight
        damage = non_negative(f"annual_damage of {config}", results['annual_damage'])
        total_annual_damage += damage * weight
    if not within_limit(total_weight, 1.0):
        raise ValueError("Configuration weights exceed one year")
    
    # Calculate combined fatigue life
    if total_annual_damage > 0:
        combined_life = 1.0 / total_annual_damage
    else:
        combined_life = float('inf')
    
    return {
        'combined_annual_damage': total_annual_damage,
        'combined_fatigue_life': combined_life,
        'configurations': configurations,
        'weights': weights
    }


# Example usage
if __name__ == "__main__":
    # Example stress ranges and counts from rainflow
    stress_ranges = np.array([50, 100, 150, 200, 250])  # MPa
    cycle_counts = np.array([1000, 500, 100, 50, 10])
    
    # Initialize calculator
    calculator = FatigueDamageCalculator(
        sn_curve=FatigueDamageCalculator.CURVES['ABS_E_AIR'],
        scf=1.2,
        design_life_years=25
    )
    
    # Calculate fatigue life
    results = calculator.calculate_fatigue_life(
        stress_ranges=stress_ranges,
        cycle_counts=cycle_counts,
        time_duration=200.0,
        occurrence_weight=0.05
    )
    
    print("Fatigue Analysis Results:")
    print(f"  Annual Damage: {results['annual_damage']:.3e}")
    print(f"  Fatigue Life: {results['fatigue_life_years']:.1f} years")
    print(f"  Design Factor: {results['design_factor']:.2f}")
    print(f"  Passes Check: {results['passes_check']}")
