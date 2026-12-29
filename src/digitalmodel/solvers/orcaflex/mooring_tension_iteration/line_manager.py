"""
Line property management module.

This module handles mooring line property modifications, backup/restore,
and stiffness calculations.
"""

from math import inf, nextafter

import numpy as np
from digitalmodel.common.validate import finite, non_negative, positive
from typing import Dict, List, Optional, Tuple
from dataclasses import dataclass, field
from loguru import logger
import copy

from .orcaflex_interface import OrcaFlexModelInterface
from .config import LineProperties


@dataclass
class LineState:
    """State of a mooring line at a point in time."""
    name: str
    sections: List[float]  # Section lengths
    total_length: float
    tension: Optional[float] = None
    EA: Optional[float] = None  # Axial stiffness
    
    def copy(self) -> 'LineState':
        """Create a deep copy of the line state."""
        return LineState(
            name=self.name,
            sections=self.sections.copy(),
            total_length=self.total_length,
            tension=self.tension,
            EA=self.EA
        )


class LinePropertyManager:
    """
    Manager for mooring line property modifications.
    
    Handles line length adjustments, property backup/restore,
    and stiffness-based calculations.
    """
    
    def __init__(self, model_interface: OrcaFlexModelInterface):
        """
        Initialize the line property manager.
        
        Args:
            model_interface: Interface to OrcaFlex model
        """
        self.model = model_interface
        self.original_state: Dict[str, LineState] = {}
        self.current_state: Dict[str, LineState] = {}
        self.line_properties: Dict[str, LineProperties] = {}
        
    def set_line_properties(self, properties: List[LineProperties]) -> None:
        """
        Set line properties from configuration.
        
        Args:
            properties: List of LineProperties objects
        """
        self.line_properties = {prop.name: prop for prop in properties}
        logger.info(f"Set properties for {len(properties)} lines")
    
    def backup_original_properties(self) -> None:
        """
        Backup original line properties before modifications.
        """
        logger.info("Backing up original line properties")
        
        line_lengths = self.model.get_line_lengths()
        
        for line_name, sections in line_lengths.items():
            total_length = sum(s for s in sections if s is not None)
            
            state = LineState(
                name=line_name,
                sections=sections.copy(),
                total_length=total_length
            )
            
            # Add EA if available
            if line_name in self.line_properties:
                prop = self.line_properties[line_name]
                if ((prop.min_length is not None and total_length < prop.min_length)
                        or (prop.max_length is not None and total_length > prop.max_length)):
                    raise ValueError(f"{line_name}: initial length {total_length:g} m outside limits")
                state.EA = prop.EA
            
            self.original_state[line_name] = state
            self.current_state[line_name] = state.copy()
        
        logger.info(f"Backed up properties for {len(self.original_state)} lines")
    
    def restore_original_properties(self) -> None:
        """
        Restore original line properties.
        """
        logger.info("Restoring original line properties")
        
        lengths_to_restore = {}
        for line_name, state in self.original_state.items():
            lengths_to_restore[line_name] = state.sections
        
        self.model.set_line_lengths(lengths_to_restore)
        self.current_state = {name: state.copy() 
                             for name, state in self.original_state.items()}
        
        logger.info("Original properties restored")
    
    @staticmethod
    def _variable_sections(prop, total):
        """Configured sections (m) with the one variable section set so they sum to ``total``.

        Accepted input: ``prop.sections`` holds exactly one None (the variable
        section); every other entry and ``total`` are finite positive reals.
        The variable length must come out positive. Anything else raises.
        """
        if sum(s is None for s in prop.sections) != 1:
            raise ValueError(f"{prop.name}: expected one variable section")
        sections = [
            None if s is None else positive(f"{prop.name} fixed section", s)
            for s in prop.sections
        ]
        total = positive(f"{prop.name} total length", total)
        variable = total - sum(s for s in sections if s is not None)
        if not variable > 0:
            raise ValueError(f"{prop.name}: fixed sections leave no variable length")
        sections[sections.index(None)] = variable
        return sections

    @staticmethod
    def _bounded_total(prop, total):
        """Total length (m) held inside the configured min/max length bounds.

        Accepted input: ``total`` a finite positive real (checked here);
        ``prop.min_length``/``prop.max_length`` None or validated by the config.
        """
        total = positive(f"{prop.name} total length", total)
        if prop.min_length and total < prop.min_length:
            return float(prop.min_length)
        if prop.max_length and total > prop.max_length:
            return float(prop.max_length)
        return total

    def adjust_line_lengths(
        self, new_lengths: Dict[str, List[Optional[float]] | float]
    ) -> None:
        """Apply section lists or finite solver trial totals in metres.

        Explicit lengths must be positive. Only a model's existing None
        marker may be restored. Project a solver trial onto the feasible
        interval before rebuilding sections, including for Jacobian probes.
        """
        validated_lengths = {}
        for name, update in new_lengths.items():
            state = self.current_state[name]
            prop = self.line_properties.get(name)
            trial = not isinstance(update, list)
            source = state.sections if trial else update
            if not source:
                raise ValueError(f"{name}: expected section lengths")
            sections = [
                None if s is None else positive(f"{name} section", s) for s in source
            ]
            if None in sections and not trial:
                baseline = self.original_state[name].sections
                if [s is None for s in sections] != [s is None for s in baseline]:
                    raise ValueError(f"{name}: unexpected variable section marker")

            length = positive(f"{name} length", sum(s for s in sections if s is not None))
            total = finite(f"{name} trial length", update) if trial else length
            if prop:
                prop.validate()
                if None in prop.sections and len(prop.sections) > 1 and (trial or None not in sections):
                    if len(prop.sections) != len(sections):
                        raise ValueError(f"{name}: section count differs from model")
                    if trial:
                        # fsolve needs the same residual for the same probe. The
                        # smallest representable total above the fixed sum keeps
                        # the variable section positive without changing the root.
                        fixed = sum(float(s) for s in prop.sections if s is not None)
                        total = max(total, nextafter(fixed, inf))
                    sections = self._variable_sections(prop, self._bounded_total(prop, total))
                    validated_lengths[name] = sections
                    continue
                total = self._bounded_total(prop, total)
            scale = positive(f"{name} total length", total) / length
            validated_lengths[name] = [None if s is None else s * scale for s in sections]

        self.model.set_line_lengths(validated_lengths)
        for name, sections in validated_lengths.items():
            self.current_state[name].sections = sections.copy()
            self.current_state[name].total_length = sum(s for s in sections if s is not None)
        logger.debug(f"Adjusted lengths for {len(validated_lengths)} lines")

    def calculate_stiffness_matrix(self, line_names: List[str]) -> np.ndarray:
        """Fixed-end elastic dT/dL0 (kN/m), without vessel motion coupling.

        For taut lines T = EA (Ls / L0 - 1), so dT/dL0 = -(EA + T) / L0.
        A slack line contributes zero on the slack side.
        """
        result = self.model.run_static_analysis()
        if not result.converged:
            raise ValueError("Stiffness requires converged statics")
        slopes = []
        for name in line_names:
            prop = self.line_properties[name]
            length = self.current_state[name].total_length
            tension = non_negative(f"tension of {name}", result.tensions[name])
            slopes.append(-(prop.EA + tension) / length if tension > 0 else 0.0)
        return np.diag(slopes)

    def calculate_length_updates_ea(self,
                                   tension_errors: Dict[str, float]) -> Dict[str, List[float]]:
        """
        Calculate length updates from the elastic line relation.

        A taut line between fixed end points carries T = EA (Ls - L0) / L0, so
        dT/dL0 = -EA Ls / L0**2, about -EA / L0. The first-order update for a
        tension error e = T_current - T_target is

            dL0 = +L0 e / EA

        A line that is too tight (e > 0) is lengthened; a slack line (e < 0)
        is shortened. This is the sign used by ``mooring.py``
        ``evaluate_line_length_next_iteration``.

        Errors are finite real kN. EA (kN), lengths and optional bounds (m)
        are finite and positive. None marks a variable section. If the trial
        would consume the fixed sections, use a feasible minimum or halve
        the available variable length. The maximum still applies.

        Args:
            tension_errors: Line name to tension error (current - target), kN

        Returns:
            Line name to updated section lengths, m
        """
        updated_lengths = {}

        for line_name, error in tension_errors.items():
            if line_name not in self.current_state:
                continue

            state = self.current_state[line_name]
            prop = self.line_properties.get(line_name)

            if not prop:
                logger.warning(f"No properties for line {line_name}")
                continue

            prop.validate()
            strain_change = finite(f"tension error of {line_name}", error) / positive("EA", prop.EA)
            lengths = [
                None if s is None else positive(f"{line_name} section", s)
                for s in state.sections
            ]
            if None in prop.sections and len(prop.sections) == len(lengths):
                current = positive(f"{line_name} total length", state.total_length)
                fixed = sum(float(s) for s in prop.sections if s is not None)
                trial = current * (1.0 + strain_change)
                if trial <= fixed:
                    minimum = prop.min_length or 0.0
                    trial = minimum if minimum > fixed else fixed + (current - fixed) / 2
                total = self._bounded_total(prop, trial)
                updated_lengths[line_name] = self._variable_sections(prop, total)
            else:
                # Keep the model's own variable-section marker (None).
                updated_lengths[line_name] = [
                    None if s is None else max(0.1, s * (1.0 + strain_change))
                    for s in lengths
                ]

        return updated_lengths

    def apply_safety_limits(self, 
                           length_updates: Dict[str, float],
                           max_change_factor: float = 0.1) -> Dict[str, float]:
        """
        Apply safety limits to length updates.
        
        Args:
            length_updates: Dictionary of line names to length changes
            max_change_factor: Maximum fractional change allowed (0.1 = 10%)
            
        Returns:
            Limited length updates
        """
        limited_updates = {}
        
        for line_name, delta_length in length_updates.items():
            if line_name in self.current_state:
                current_length = self.current_state[line_name].total_length
                max_change = current_length * max_change_factor
                
                if abs(delta_length) > max_change:
                    logger.warning(f"{line_name}: Limiting change from {delta_length:.1f}m to {max_change:.1f}m")
                    limited_updates[line_name] = np.sign(delta_length) * max_change
                else:
                    limited_updates[line_name] = delta_length
            else:
                limited_updates[line_name] = delta_length
        
        return limited_updates
    
    def get_current_lengths(self) -> Dict[str, List[float]]:
        """
        Get current line section lengths.
        
        Returns:
            Dictionary of line names to section lengths
        """
        return {name: state.sections.copy() 
                for name, state in self.current_state.items()}
    
    def get_total_lengths(self) -> Dict[str, float]:
        """
        Get total line lengths.
        
        Returns:
            Dictionary of line names to total lengths
        """
        return {name: state.total_length 
                for name, state in self.current_state.items()}
    
    def generate_length_report(self) -> str:
        """
        Generate a report of line length changes.
        
        Returns:
            Formatted report string
        """
        lines = ["LINE LENGTH MODIFICATIONS"]
        lines.append("-" * 60)
        
        if not self.original_state:
            lines.append("No original state recorded")
            return "\n".join(lines)
        
        lines.append(f"{'Line':<10} {'Original':>12} {'Current':>12} {'Change':>12} {'Change %':>10}")
        lines.append("-" * 60)
        
        for line_name in sorted(self.original_state.keys()):
            original = self.original_state[line_name].total_length
            current = self.current_state.get(line_name, self.original_state[line_name]).total_length
            change = current - original
            change_pct = (change / original) * 100 if original != 0 else 0
            
            lines.append(
                f"{line_name:<10} "
                f"{original:>12.2f} "
                f"{current:>12.2f} "
                f"{change:>12.2f} "
                f"{change_pct:>10.2f}"
            )
        
        return "\n".join(lines)