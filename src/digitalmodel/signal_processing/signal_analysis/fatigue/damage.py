"""
Fatigue damage calculation module

Implements various fatigue damage accumulation methods and S-N curve models.
"""

from datetime import date, timedelta

import numpy as np
import pandas as pd
from typing import Union, Dict, Optional, Tuple
import logging

from digitalmodel.common.validate import finite_values, non_negative_values, positive

from .curves import SNCurve, resolve_bilinear_parameters

logger = logging.getLogger(__name__)


class FatigueDamageCalculator:
    """
    Fatigue damage calculator using various methods
    
    Supports Miner's rule, modified Miner's rule, and other damage accumulation methods.
    """
    
    def __init__(self, method: str = 'miners'):
        """
        Initialize fatigue damage calculator
        
        Parameters
        ----------
        method : str, default='miners'
            Damage accumulation method: 'miners', 'modified_miners', 'nonlinear'
        """
        self.method = method
        self.damage_history = []
    
    def calculate_damage(self, cycles_df: pd.DataFrame, 
                        sn_curve: Dict,
                        mean_stress_correction: Optional[str] = None) -> Dict:
        """
        Calculate fatigue damage from rainflow cycles
        
        Parameters
        ----------
        cycles_df : pd.DataFrame
            Rainflow cycles with columns: range, mean, count
        sn_curve : dict
            S-N curve parameters
        mean_stress_correction : str, optional
            Mean stress correction: None, 'goodman', 'soderberg', 'gerber'
            
        Returns
        -------
        dict
            Damage results including total damage and life fraction
        """
        logger.info(f"Calculating fatigue damage using {self.method} method")
        if not cycles_df.empty:
            original_ranges = cycles_df['range']
            if (
                pd.api.types.is_datetime64_any_dtype(original_ranges.dtype)
                or pd.api.types.is_timedelta64_dtype(original_ranges.dtype)
                or any(isinstance(value, (date, timedelta, np.datetime64, np.timedelta64))
                       for value in original_ranges)
            ):
                raise ValueError("A counted cycle has a datetime or timedelta stress range")
            if original_ranges.isna().any():
                raise ValueError("A counted cycle has a missing or invalid stress range")
            try:
                ranges = pd.to_numeric(original_ranges, errors="raise")
            except (TypeError, ValueError) as exc:
                raise ValueError("A counted cycle needs a numeric stress range") from exc
            if not np.isfinite(ranges.to_numpy(dtype=float)).all():
                raise ValueError("A counted cycle needs a finite stress range")
            non_negative_values("cycle range", ranges)
            non_negative_values("cycle count", cycles_df['count'])
            cycles_df = cycles_df.assign(range=ranges)
        if sn_curve.get('curve_id') == 'BS7608:C:air':
            # The catalogue ID selects the curve type; only a conflicting type is an error.
            sn_curve = {'type': 'bilinear', **sn_curve}
            if sn_curve['type'] != 'bilinear':
                raise ValueError("BS7608:C:air requires a bilinear curve type")
        if sn_curve.get('type') == 'bilinear':
            sn_curve = resolve_bilinear_parameters(sn_curve)
        
        # Apply mean stress correction if specified
        if mean_stress_correction:
            cycles_df = self._apply_mean_stress_correction(
                cycles_df, sn_curve, mean_stress_correction
            )
        
        # Calculate damage based on method
        if self.method == 'miners':
            damage = self._miners_rule(cycles_df, sn_curve)
        elif self.method == 'modified_miners':
            damage = self._modified_miners_rule(cycles_df, sn_curve)
        elif self.method == 'nonlinear':
            damage = self._nonlinear_damage(cycles_df, sn_curve)
        else:
            raise ValueError(f"Unknown damage method: {self.method}")
        
        # Calculate life metrics
        results = {
            'total_damage': damage,
            'life_fraction_used': damage,
            'life_fraction_remaining': max(0, 1 - damage),
            'cycles_to_failure': self._estimate_cycles_to_failure(cycles_df, sn_curve, damage),
            'safety_factor': 1.0 / damage if damage > 0 else float('inf')
        }
        
        # Store in history
        self.damage_history.append(results)
        
        return results
    
    def _miners_rule(self, cycles_df: pd.DataFrame, sn_curve: Dict) -> float:
        """
        Calculate damage using Miner's rule (linear damage accumulation)
        
        Parameters
        ----------
        cycles_df : pd.DataFrame
            Rainflow cycles
        sn_curve : dict
            S-N curve parameters
            
        Returns
        -------
        float
            Total damage
        """
        total_damage = 0.0
        
        for _, cycle in cycles_df.iterrows():
            stress_range = cycle['range']
            n_cycles = cycle['count']
            
            # Calculate allowable cycles from S-N curve
            N_allowable = self._calculate_allowable_cycles(stress_range, sn_curve)
            
            # Accumulate damage
            if N_allowable > 0:
                damage = n_cycles / N_allowable
                total_damage += damage
        
        return total_damage
    
    def _modified_miners_rule(self, cycles_df: pd.DataFrame, sn_curve: Dict) -> float:
        """
        Calculate damage using modified Miner's rule
        
        Accounts for load sequence effects.
        
        Parameters
        ----------
        cycles_df : pd.DataFrame
            Rainflow cycles
        sn_curve : dict
            S-N curve parameters
            
        Returns
        -------
        float
            Total damage
        """
        # Sort cycles by range (largest first for conservative estimate)
        sorted_cycles = cycles_df.sort_values('range', ascending=False).copy()
        
        total_damage = 0.0
        
        for _, cycle in sorted_cycles.iterrows():
            stress_range = cycle['range']
            n_cycles = cycle['count']
            
            increment = n_cycles / self._calculate_allowable_cycles(stress_range, sn_curve)
            # Only the part beyond 30% accumulates at the accelerated rate.
            ordinary = min(increment, max(0.0, 0.3 - total_damage))
            total_damage += ordinary + 1.2 * (increment - ordinary)

        return total_damage
    
    def _nonlinear_damage(self, cycles_df: pd.DataFrame, sn_curve: Dict) -> float:
        """
        Calculate damage using nonlinear damage accumulation
        
        Parameters
        ----------
        cycles_df : pd.DataFrame
            Rainflow cycles
        sn_curve : dict
            S-N curve parameters
            
        Returns
        -------
        float
            Total damage
        """
        reference = positive("fatigue_limit", sn_curve.get("fatigue_limit", 100))
        total_damage = 0.0
        
        # Sort by increasing stress range
        sorted_cycles = cycles_df.sort_values('range').copy()
        
        for _, cycle in sorted_cycles.iterrows():
            stress_range = cycle['range']
            n_cycles = cycle['count']
            
            # Calculate allowable cycles
            N_allowable = self._calculate_allowable_cycles(stress_range, sn_curve)
            
            if N_allowable > 0:
                # Nonlinear damage function
                damage_ratio = n_cycles / N_allowable
                
                # Marco-Starkey model: D = (n/N)^alpha
                alpha = 0.4 * (stress_range / reference)
                damage = damage_ratio ** alpha
                
                total_damage += damage
        
        return total_damage
    
    def _calculate_allowable_cycles(self, stress_range: float, sn_curve: Dict) -> float:
        """
        Calculate allowable cycles from S-N curve
        
        Parameters
        ----------
        stress_range : float
            Stress range
        sn_curve : dict
            S-N curve parameters
            
        Returns
        -------
        float
            Allowable number of cycles
        """
        curve_type = sn_curve.get('type', 'power_law')
        
        if curve_type == 'bilinear':
            params = {key: value for key, value in sn_curve.items() if key != "type"}
            # Exported curves use A and m. Preserve the original A1/m1 input form.
            if "A" not in params and "m" not in params:
                params.update(A=params.get("A1", 1e12), m=params.get("m1", 3.0))
                params.setdefault("N_transition", 1e6)
                params.setdefault("A2", 1e15)
                params.setdefault("a2_mode", "tabulated")
            N = float(SNCurve("bilinear", **params).get_allowable_cycles(stress_range))

        elif curve_type == 'power_law':
            # N = A * S^(-m)
            A = sn_curve.get('A', 1e12)
            m = sn_curve.get('m', 3.0)
            
            # Check fatigue limit
            fatigue_limit = sn_curve.get('fatigue_limit', 0)
            if stress_range <= fatigue_limit:
                return float('inf')
            
            N = A * (stress_range ** (-m))
            
        elif curve_type == 'basquin':
            # Basquin's equation: S_a = sigma_f * (2N)^b, S_a = range / 2
            sigma_f = sn_curve.get('sigma_f', 1000)  # Fatigue strength coefficient
            b = sn_curve.get('b', -0.1)  # Fatigue strength exponent

            N = 0.5 * ((0.5 * stress_range / sigma_f) ** (1 / b))
            
        else:
            raise ValueError(f"Unknown S-N curve type: {curve_type}")
        
        return max(1, N)  # Ensure at least 1 cycle
    
    def _apply_mean_stress_correction(self, cycles_df: pd.DataFrame,
                                     sn_curve: Dict,
                                     method: str) -> pd.DataFrame:
        """
        Apply mean stress correction to cycles
        
        Parameters
        ----------
        cycles_df : pd.DataFrame
            Rainflow cycles
        sn_curve : dict
            S-N curve parameters
        method : str
            Correction method: 'goodman', 'soderberg', 'gerber'
            
        Returns
        -------
        pd.DataFrame
            Corrected cycles
        """
        if method not in ("goodman", "soderberg", "gerber"):
            raise ValueError(f"Unknown mean stress correction: {method}")
        if cycles_df.empty:
            return cycles_df.copy()
        if method == "soderberg":
            strength = positive("yield_strength", sn_curve.get("yield_strength", 800))
        else:
            strength = positive("ultimate_strength", sn_curve.get("ultimate_strength", 1000))
        ratio = finite_values("mean stress", cycles_df["mean"]) / strength
        denominator = 1 - (ratio**2 if method == "gerber" else ratio)
        if np.any(denominator <= 0):
            raise ValueError(f"Mean stress exceeds the valid range for {method}")
        # Assign by position so repeated row labels remain independent.
        return cycles_df.assign(range=cycles_df["range"].to_numpy(dtype=float) / denominator)

    def _estimate_cycles_to_failure(self, cycles_df: pd.DataFrame,
                                   sn_curve: Dict,
                                   current_damage: float) -> float:
        """
        Estimate remaining cycles to failure
        
        Parameters
        ----------
        cycles_df : pd.DataFrame
            Current loading cycles
        sn_curve : dict
            S-N curve parameters
        current_damage : float
            Current damage level
            
        Returns
        -------
        float
            Estimated cycles to failure
        """
        if current_damage >= 1.0:
            return 0
        
        if current_damage == 0:
            return float('inf')
        
        # Calculate damage rate per cycle
        total_cycles = cycles_df['count'].sum()
        if total_cycles > 0:
            damage_rate = current_damage / total_cycles
            remaining_damage = 1.0 - current_damage
            cycles_to_failure = remaining_damage / damage_rate
        else:
            cycles_to_failure = float('inf')
        
        return cycles_to_failure
    
    def calculate_equivalent_stress(self, cycles_df: pd.DataFrame,
                                   reference_cycles: float = 2e6,
                                   m: float = 3.0) -> float:
        """
        Calculate equivalent constant amplitude stress

        S_eq = (sum(n_i * S_i**m) / reference_cycles) ** (1/m), the Miner
        equivalence for a single-slope S-N curve N = A * S**(-m). It does not
        apply to a curve with a knee or fatigue limit.

        Parameters
        ----------
        cycles_df : pd.DataFrame
            Rainflow cycles
        reference_cycles : float
            Reference number of cycles
        m : float, default=3.0
            S-N curve slope; pass the slope used for the damage calculation.

        Returns
        -------
        float
            Equivalent stress range
        """
        if m <= 0:
            raise ValueError(f"S-N slope m must be positive, got {m}")

        numerator = 0
        denominator = 0
        
        for _, cycle in cycles_df.iterrows():
            stress_range = cycle['range']
            n_cycles = cycle['count']
            
            numerator += n_cycles * (stress_range ** m)
            denominator += n_cycles
        
        if denominator > 0:
            S_eq = (numerator / reference_cycles) ** (1 / m)
        else:
            S_eq = 0
        
        return S_eq
