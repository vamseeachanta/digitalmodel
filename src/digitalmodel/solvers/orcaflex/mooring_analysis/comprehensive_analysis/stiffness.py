"""Stiffness analysis module for mooring systems."""

from pathlib import Path
from typing import Optional, Dict, List, Tuple
import pandas as pd
import numpy as np
import logging
from datetime import datetime

from .models import (
    StiffnessLineData,
    StiffnessData,
    StiffnessMatrix,
    StiffnessMetrics
)
from .exceptions import DataParsingError, StiffnessCalculationError
from ..natural_periods import KN_TO_N, TONNE_TO_KG, natural_period

logger = logging.getLogger(__name__)


class StiffnessAnalyzer:
    """Analyzes stiffness characteristics of mooring systems."""
    
    def __init__(self, include_rotational: bool = False):
        """Initialize stiffness analyzer.
        
        Args:
            include_rotational: Assemble the 6x6 matrix. ``mooring.py``
                ``calculate_mooring_stiffness_3d`` writes the translational
                terms only (k_x, k_y, k_z, k_xy, k_xz, k_yz in kN/m), so the
                default is the 3x3 translation block (#4952). Six-DOF assembly
                needs the rotational columns from another source.
        """
        self.include_rotational = include_rotational
    
    def parse_stiffness_csv(self, file: Path) -> StiffnessData:
        """Parse stiffness CSV file.
        
        Args:
            file: Path to CSV file
            
        Returns:
            Parsed stiffness data
            
        Raises:
            DataParsingError: If CSV cannot be parsed
        """
        try:
            df = pd.read_csv(file)
            
            # Validate required columns
            required_columns = [
                'ObjectName', 'k_x', 'k_y', 'k_z'
            ]
            
            missing_columns = set(required_columns) - set(df.columns)
            if missing_columns:
                raise DataParsingError(
                    str(file),
                    f"Missing required columns: {missing_columns}"
                )
            
            # Parse line data
            lines = []
            for _, row in df.iterrows():
                line_data = StiffnessLineData(
                    object_name=row['ObjectName'],
                    k_axial=float(row.get('k_axial', 0)),
                    k_x=float(row['k_x']),
                    k_y=float(row['k_y']),
                    k_z=float(row['k_z']),
                    k_xy=float(row.get('k_xy', 0)),
                    k_xz=float(row.get('k_xz', 0)),
                    k_yz=float(row.get('k_yz', 0)),
                    direction_cosines=(
                        float(row.get('cos_x', 0)),
                        float(row.get('cos_y', 0)),
                        float(row.get('cos_z', 0))
                    ),
                    forces=(
                        float(row.get('Fx', 0)),
                        float(row.get('Fy', 0)),
                        float(row.get('Fz', 0))
                    )
                )
                lines.append(line_data)
            
            return StiffnessData(
                filename=file,
                timestamp=datetime.now(),
                lines=lines,
                raw_dataframe=df
            )
            
        except Exception as e:
            raise DataParsingError(str(file), str(e))
    
    def compute_stiffness_matrix(self, data: StiffnessData) -> np.ndarray:
        """Sum per-line symmetric stiffness matrices about a common reference.

        Six-DOF assembly requires all upper-triangle entries, including
        explicit zeros. Translation, translation-rotation and rotation blocks
        use kN/m, kN/rad and kN m/rad, respectively. With rotations disabled,
        return the 3x3 translation block using the existing CSV convention.
        """
        df = data.raw_dataframe
        columns = (
            ('k_x', 'k_xy', 'k_xz', 'k_x_rx', 'k_x_ry', 'k_x_rz'),
            ('k_y', 'k_yz', 'k_y_rx', 'k_y_ry', 'k_y_rz'),
            ('k_z', 'k_z_rx', 'k_z_ry', 'k_z_rz'),
            ('k_rx', 'k_rx_ry', 'k_rx_rz'),
            ('k_ry', 'k_ry_rz'),
            ('k_rz',),
        )
        size = 6 if self.include_rotational else 3
        k_matrix = np.zeros((size, size))
        for i, row in enumerate(columns[:size]):
            for j, name in enumerate(row[:size - i], start=i):
                if name not in df:
                    if self.include_rotational:
                        raise StiffnessCalculationError(
                            f"Six-DOF stiffness requires {name} for every line; "
                            "mooring.py writes translational terms only, so use "
                            "include_rotational=False for its output"
                        )
                    continue
                values = df[name].to_numpy(dtype=float)
                if self.include_rotational and (not values.size or not np.isfinite(values).all()):
                    raise StiffnessCalculationError(f"Six-DOF stiffness requires finite {name} for every line")
                k_matrix[i, j] = k_matrix[j, i] = values.sum()
        return k_matrix
    
    def analyze_characteristics(self, matrix: np.ndarray) -> StiffnessMetrics:
        """Analyze stiffness characteristics.
        
        Args:
            matrix: Stiffness matrix
            
        Returns:
            Stiffness metrics
        """
        # Create StiffnessMatrix object
        stiffness_matrix = StiffnessMatrix(
            matrix=matrix,
            translational=matrix[:3, :3],
            rotational=matrix[3:, 3:] if matrix.shape[0] > 3 else None
        )
        
        # Compute eigenvalues and eigenvectors
        try:
            eigenvalues, eigenvectors = np.linalg.eig(matrix[:3, :3])
            stiffness_matrix.eigenvalues = eigenvalues
            stiffness_matrix.eigenvectors = eigenvectors
            stiffness_matrix.condition_number = np.linalg.cond(matrix)
        except np.linalg.LinAlgError as e:
            logger.warning(f"Failed to compute eigenvalues: {e}")
        
        # Find dominant stiffness direction
        if stiffness_matrix.eigenvectors is not None:
            max_idx = np.argmax(np.abs(stiffness_matrix.eigenvalues))
            dominant_direction = tuple(stiffness_matrix.eigenvectors[:, max_idx].real)
        else:
            dominant_direction = (1.0, 0.0, 0.0)
        
        # Calculate stiffness ratios
        k_x = matrix[0, 0]
        k_y = matrix[1, 1]
        k_z = matrix[2, 2]
        
        stiffness_ratios = {
            'x/y': k_x / k_y if k_y > 0 else np.inf,
            'x/z': k_x / k_z if k_z > 0 else np.inf,
            'y/z': k_y / k_z if k_z > 0 else np.inf
        }
        
        # Anisotropy factor: k_max / k_min of the diagonal translational terms,
        # independent of axis order. Unbounded when one direction has no
        # positive stiffness, undefined when none has (#4966).
        diagonal = np.array([k_x, k_y, k_z], dtype=float)
        if not np.isfinite(diagonal).all():
            anisotropy_factor = np.nan
        elif (diagonal > 0).all():
            anisotropy_factor = diagonal.max() / diagonal.min()
        elif (diagonal > 0).any():
            anisotropy_factor = np.inf
        else:
            anisotropy_factor = np.nan
        
        return StiffnessMetrics(
            stiffness_matrix=stiffness_matrix,
            dominant_direction=dominant_direction,
            stiffness_ratios=stiffness_ratios,
            anisotropy_factor=anisotropy_factor,
            critical_lines=None,  # the summed matrix does not identify lines (#1630)
            natural_periods=None,  # To be calculated if vessel mass provided
            system_characteristics={
                'total_stiffness_x': k_x,
                'total_stiffness_y': k_y,
                'total_stiffness_z': k_z
            }
        )
    
    def estimate_natural_periods(
        self, matrix: np.ndarray, mass: float, added_mass: Tuple[float, float, float]
    ) -> Dict[str, float]:
        """Uncoupled translational natural periods, T = 2 pi sqrt((m + ma) / k).

        Uses ``natural_periods.natural_period``, the definition shared with
        ``mooring.py`` and ``NaturalPeriodAnalyzer``.

        Rotational periods are not returned: they are not established without
        the vessel moments of inertia and rotational added inertia. (The
        previous 0.0 placeholders read as periods.)

        Args:
            matrix: Stiffness matrix, translation block in kN/m
            mass: Vessel structural mass, tonnes
            added_mass: Surge, sway and heave added mass, tonnes
            
        Returns:
            Surge, sway and heave natural periods, s
        """
        added = tuple(float(a) for a in added_mass)
        if len(added) != 3:
            raise ValueError(f"added_mass needs surge, sway and heave terms, got {added_mass}")
        periods = {}
        for i, dof in enumerate(['surge', 'sway', 'heave']):
            periods[dof] = natural_period(
                mass * TONNE_TO_KG, added[i] * TONNE_TO_KG, float(matrix[i, i]) * KN_TO_N
            )
        if matrix.shape[0] > 3:
            logger.warning(
                "Rotational natural periods not established: moments of inertia "
                "and rotational added inertia are not supplied"
            )
        return periods
