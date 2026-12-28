"""
Hydrodynamic Coefficients Database and Interpolation Module

Provides comprehensive management of frequency-dependent hydrodynamic coefficients
including added mass and damping matrices with 2D interpolation capabilities.

Classes:
    CoefficientDatabase: Main database for hydrodynamic coefficients
    FrequencyDependentMatrix: Container for 6×6 matrices at specific frequencies
    KramersKronigValidator: Validates causality relationships
"""

import numpy as np
import pandas as pd
from pathlib import Path
from typing import Dict, Tuple, Union
from dataclasses import dataclass
from scipy.interpolate import interp1d
import warnings

from digitalmodel.common import validate


# DOF mapping for marine engineering
DOF_NAMES = ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']
DOF_INDEX = {name: idx for idx, name in enumerate(DOF_NAMES)}


@dataclass
class FrequencyDependentMatrix:
    """Container for a 6×6 hydrodynamic coefficient matrix at a specific frequency.

    Attributes:
        frequency: Finite nonnegative wave frequency in rad/s
        matrix: 6×6 numpy array of coefficient values
        matrix_type: Type of matrix ('added_mass' or 'damping')
    """
    frequency: float
    matrix: np.ndarray
    matrix_type: str

    def __post_init__(self):
        """Require a nonnegative frequency and finite real 6×6 coefficients."""
        self.frequency = validate.non_negative("frequency", self.frequency)
        self.matrix = validate.finite_values("matrix", self.matrix)
        if self.matrix.shape != (6, 6):
            raise ValueError(f"Matrix must be 6×6, got {self.matrix.shape}")
        if self.matrix_type not in ['added_mass', 'damping']:
            raise ValueError(f"Invalid matrix type: {self.matrix_type}")

    def get_coefficient(self, dof_i: Union[int, str], dof_j: Union[int, str]) -> float:
        """Get coefficient for specific DOF pair.

        Args:
            dof_i: First DOF (0-5 or 'Surge', 'Sway', etc.)
            dof_j: Second DOF (0-5 or 'Surge', 'Sway', etc.)

        Returns:
            Coefficient value at (i, j)
        """
        indices = []
        for name, dof in (("dof_i", dof_i), ("dof_j", dof_j)):
            if isinstance(dof, str):
                if dof not in DOF_INDEX:
                    raise ValueError(f"Unknown {name}: {dof!r}")
                dof = DOF_INDEX[dof]
            index = validate.in_range(name, dof, 0, 5)
            if not index.is_integer():
                raise ValueError(f"{name} must be an integer index or DOF name")
            indices.append(int(index))
        return float(self.matrix[tuple(indices)])

    def is_symmetric(self, rtol: float = 1e-5) -> bool:
        """Check if matrix is symmetric.

        Args:
            rtol: Relative tolerance for symmetry check

        Returns:
            True if matrix is symmetric within tolerance
        """
        return np.allclose(self.matrix, self.matrix.T, rtol=rtol)

    def get_diagonal(self) -> np.ndarray:
        """Get diagonal elements (uncoupled coefficients)."""
        return np.diag(self.matrix)

    def get_off_diagonal(self) -> np.ndarray:
        """Get off-diagonal elements (coupling coefficients)."""
        mask = ~np.eye(6, dtype=bool)
        return self.matrix[mask]


class KramersKronigValidator:
    """Screen a finite band for a stable radiation impedance model.

    Following the OrcaFlex vessel convolution convention, fit
    B + s*A = s*A_inf + P(s)/Q(s), s = i*omega. A strictly proper real
    transfer function with left-half-plane poles satisfies the dispersion
    relations. Finite samples cannot establish causality outside the band.
    """

    @staticmethod
    def validate_pair(frequencies: np.ndarray,
                     added_mass: np.ndarray,
                     damping: np.ndarray,
                     tolerance: float = 0.1) -> Tuple[bool, float]:
        """Validate Kramers-Kronig relation for a DOF pair.

        Args:
            frequencies: At least two distinct finite positive frequencies in rad/s
            added_mass: Finite real added mass at each frequency
            damping: Finite real damping at each frequency
            tolerance: Positive finite relative error limit

        Returns:
            Fit verdict and maximum complex residual relative to peak radiation
            impedance. A missing stable fit returns (False, 1.0).
        """
        w = validate.finite_values("frequencies", frequencies)
        mass = validate.finite_values("added_mass", added_mass)
        b = validate.finite_values("damping", damping)
        tolerance = validate.positive("tolerance", tolerance)
        if w.ndim != 1 or mass.shape != w.shape or b.shape != w.shape:
            raise ValueError("Expected matching one-dimensional radiation series")
        # At DC, i*w*A vanishes for every A. This fit cannot validate A(0).
        if len(w) < 2 or np.any(w <= 0) or len(np.unique(w)) != len(w):
            raise ValueError("Need distinct positive radiation frequencies")

        # Remove a nominal inertial slope for conditioning. Fit its correction
        # alongside the kernel so the last sample need not equal A_inf.
        z = b + 1j * w * (mass - mass[w.argmax()])
        if not np.any(z):
            return True, 0.0
        s = 1j * w / w.max()

        def real_fit(columns, target):
            matrix = np.column_stack(columns)
            return np.linalg.lstsq(np.vstack((matrix.real, matrix.imag)),
                                   np.r_[target.real, target.imag], rcond=None)[0]

        # Identify a monic denominator by cross multiplication. Keep the fit
        # overdetermined and limit polynomial order on wide grids.
        best = None
        for n in range(1, min(8, len(w) - 2) + 1):
            powers = [s**j for j in range(n + 2)]
            fit = real_fit([-z * x for x in powers[:n]] + powers, z * s**n)
            q = np.r_[fit[:n], 1.0]
            if np.any(np.polynomial.polynomial.polyroots(q).real >= 0):
                continue
            denominator = np.polynomial.polynomial.polyval(s, q)
            basis = np.column_stack([s] + [x / denominator for x in powers[:n]])
            weights = real_fit(basis.T, z)
            radiation = z - weights[0] * s
            error = np.max(abs(z - basis @ weights)) / np.max(abs(radiation))
            if np.isfinite(error) and (best is None or error < best):
                best = float(error)
        if best is None:
            return False, 1.0
        return best < tolerance, best


def _matrix_files(directory: Path, kind: str) -> Dict[float, Path]:
    """Index one matrix series by unique finite nonnegative frequencies in rad/s."""
    prefix = f"{kind}_omega_"
    files = {}
    for path in sorted(directory.glob(f"{prefix}*.csv")):
        frequency = validate.non_negative("frequency", float(path.stem[len(prefix):]))
        if frequency in files:
            raise ValueError(f"Duplicate {kind} frequency in {files[frequency]} and {path}")
        files[frequency] = path
    return files


class CoefficientDatabase:
    """Main database for frequency-dependent hydrodynamic coefficients.

    Manages added mass and damping matrices across frequencies with interpolation
    capabilities and validation methods.

    Attributes:
        frequencies: Array of available frequencies in rad/s
        added_mass_matrices: Dictionary of FrequencyDependentMatrix objects
        damping_matrices: Dictionary of FrequencyDependentMatrix objects
    """

    def __init__(self):
        """Initialize empty coefficient database."""
        self.frequencies: np.ndarray = np.array([])
        self.added_mass_matrices: Dict[float, FrequencyDependentMatrix] = {}
        self.damping_matrices: Dict[float, FrequencyDependentMatrix] = {}
        self._interpolators: Dict[str, interp1d] = {}

    @classmethod
    def from_csv(cls, data_dir: Union[str, Path]) -> 'CoefficientDatabase':
        """Load coefficient database from CSV files.

        Expected file naming convention:
        - added_mass_omega_{frequency}.csv
        - damping_omega_{frequency}.csv

        Frequencies are finite and nonnegative in rad/s. Each matrix has
        six labelled rows and columns of finite real coefficients. Coverage
        includes frequencies present in either series. Each numeric frequency
        may appear only once per series.

        Args:
            data_dir: Directory containing CSV files

        Returns:
            Populated CoefficientDatabase instance
        """
        db = cls()
        data_path = Path(data_dir)

        for kind, records in (("added_mass", db.added_mass_matrices),
                              ("damping", db.damping_matrices)):
            for frequency, path in _matrix_files(data_path, kind).items():
                frame = pd.read_csv(path, index_col=0)
                for labels in (frame.index, frame.columns):
                    if not labels.is_unique or set(labels) != set(DOF_NAMES):
                        raise ValueError("Expected each DOF once on both matrix axes")
                matrix = frame.loc[DOF_NAMES, DOF_NAMES].to_numpy()
                records[frequency] = FrequencyDependentMatrix(frequency, matrix, kind)

        mass = db.added_mass_matrices.keys()
        damping = db.damping_matrices.keys()
        db.frequencies = np.array(sorted(mass | damping))
        if mass != damping:
            warnings.warn("Added mass and damping frequencies do not match")
        return db

    def _build_interpolators(self):
        """Interpolate each finite matrix series on its own frequency grid."""
        for kind, records in (("added_mass", self.added_mass_matrices),
                              ("damping", self.damping_matrices)):
            if kind in self._interpolators or len(records) < 2:
                continue
            grid = sorted(records)
            self._interpolators[kind] = interp1d(
                grid, [records[w].matrix for w in grid], axis=0,
                kind="cubic" if len(grid) >= 4 else "linear",
                bounds_error=False, fill_value="extrapolate",
            )

    def _matrix_at(self, frequency: float, kind: str) -> FrequencyDependentMatrix:
        """Look up added_mass or damping at a finite nonnegative frequency."""
        frequency = validate.non_negative("frequency", frequency)
        records = (self.added_mass_matrices if kind == "added_mass"
                   else self.damping_matrices)
        if frequency in records:
            return records[frequency]
        if len(records) < 2:
            raise ValueError(f"Need at least two {kind} frequencies to interpolate")
        self._build_interpolators()
        return FrequencyDependentMatrix(frequency, self._interpolators[kind](frequency), kind)

    def get_added_mass(self, frequency: float,
                       dof_i: Union[int, str],
                       dof_j: Union[int, str]) -> float:
        """Get added mass coefficient at specified frequency.

        Args:
            frequency: Finite nonnegative wave frequency in rad/s
            dof_i: First DOF (0-5 or 'Surge', 'Sway', etc.)
            dof_j: Second DOF (0-5 or 'Surge', 'Sway', etc.)

        Returns:
            Interpolated added mass coefficient
        """
        return self._matrix_at(frequency, "added_mass").get_coefficient(dof_i, dof_j)

    def get_damping(self, frequency: float,
                    dof_i: Union[int, str],
                    dof_j: Union[int, str]) -> float:
        """Get damping coefficient at specified frequency.

        Args:
            frequency: Finite nonnegative wave frequency in rad/s
            dof_i: First DOF (0-5 or 'Surge', 'Sway', etc.)
            dof_j: Second DOF (0-5 or 'Surge', 'Sway', etc.)

        Returns:
            Interpolated damping coefficient
        """
        return self._matrix_at(frequency, "damping").get_coefficient(dof_i, dof_j)

    def get_added_mass_matrix(self, frequency: float) -> np.ndarray:
        """Get full 6×6 added mass matrix at specified frequency.

        Args:
            frequency: Finite nonnegative wave frequency in rad/s

        Returns:
            6×6 added mass matrix
        """
        return self._matrix_at(frequency, "added_mass").matrix.copy()

    def get_damping_matrix(self, frequency: float) -> np.ndarray:
        """Get full 6×6 damping matrix at specified frequency.

        Args:
            frequency: Finite nonnegative wave frequency in rad/s

        Returns:
            6×6 damping matrix
        """
        return self._matrix_at(frequency, "damping").matrix.copy()

    def calculate_critical_damping_ratio(self, mass: float,
                                        stiffness: float,
                                        frequency: float,
                                        dof: Union[int, str]) -> float:
        """Calculate critical damping ratio for a DOF.

        Args:
            mass: Positive finite system mass (including added mass)
            stiffness: Positive finite system stiffness
            frequency: Finite nonnegative wave frequency in rad/s
            dof: Degree of freedom (0-5 or 'Surge', 'Sway', etc.)

        Returns:
            Critical damping ratio (dimensionless)
        """
        mass = validate.positive("mass", mass)
        stiffness = validate.positive("stiffness", stiffness)
        B = self.get_damping(frequency, dof, dof)
        return B / (2.0 * np.sqrt(stiffness * mass))

    def validate_causality(self, dof_i: Union[int, str],
                          dof_j: Union[int, str],
                          tolerance: float = 0.1) -> Tuple[bool, float]:
        """Screen a DOF pair on matching, strictly positive frequency grids.

        Args:
            dof_i: First DOF (0-5 or 'Surge', 'Sway', etc.)
            dof_j: Second DOF (0-5 or 'Surge', 'Sway', etc.)
            tolerance: Positive finite relative error limit

        Returns:
            Tuple of (is_valid, max_error)
        """
        mass = self.added_mass_matrices
        damping = self.damping_matrices
        if mass.keys() != damping.keys():
            raise ValueError(
                f"Unpaired frequencies: missing added mass at {sorted(damping.keys() - mass.keys())}, "
                f"missing damping at {sorted(mass.keys() - damping.keys())}"
            )
        grid = sorted(mass)
        return KramersKronigValidator.validate_pair(
            grid, [mass[w].get_coefficient(dof_i, dof_j) for w in grid],
            [damping[w].get_coefficient(dof_i, dof_j) for w in grid], tolerance
        )

    def get_frequency_range(self) -> Tuple[float, float]:
        """Get minimum and maximum frequencies in database.

        Returns:
            Tuple of (min_frequency, max_frequency)
        """
        return float(self.frequencies.min()), float(self.frequencies.max())

    def get_coefficient_statistics(self, coefficient_type: str) -> pd.DataFrame:
        """Get statistical summary of coefficients.

        Args:
            coefficient_type: 'added_mass' or 'damping'

        Returns:
            DataFrame with statistics for each DOF pair
        """
        stats = []

        matrices = (self.added_mass_matrices if coefficient_type == 'added_mass'
                   else self.damping_matrices)

        for i, dof_i in enumerate(DOF_NAMES):
            for j, dof_j in enumerate(DOF_NAMES):
                values = np.array([m.matrix[i, j] for m in matrices.values()])

                stats.append({
                    'DOF_i': dof_i,
                    'DOF_j': dof_j,
                    'Mean': np.mean(values),
                    'Std': np.std(values),
                    'Min': np.min(values),
                    'Max': np.max(values),
                    'Range': np.max(values) - np.min(values)
                })

        return pd.DataFrame(stats)

    def export_to_csv(self, output_dir: Union[str, Path]):
        """Export finite real 6×6 matrices at finite nonnegative frequencies.

        Refuse existing frequencies per series, including alternate spellings,
        before writing any files.

        Args:
            output_dir: Directory to save CSV files
        """
        output_path = Path(output_dir)
        output_path.mkdir(parents=True, exist_ok=True)

        outputs = {}
        for kind, matrices in (("added_mass", self.added_mass_matrices),
                               ("damping", self.damping_matrices)):
            existing = _matrix_files(output_path, kind)
            for freq, record in matrices.items():
                frequency = validate.non_negative("frequency", freq)
                if frequency in existing:
                    raise FileExistsError(existing[frequency])
                path = output_path / f"{kind}_omega_{frequency!r}.csv"
                if path in outputs:
                    raise FileExistsError(path)
                outputs[path] = FrequencyDependentMatrix(frequency, record.matrix, kind).matrix
        for path, matrix in outputs.items():
            pd.DataFrame(matrix, index=DOF_NAMES, columns=DOF_NAMES).to_csv(path, mode="x")

    def __repr__(self) -> str:
        """String representation of database."""
        freq_range = self.get_frequency_range()
        return (f"CoefficientDatabase("
                f"frequencies={len(self.frequencies)}, "
                f"range={freq_range[0]:.3f}-{freq_range[1]:.3f} rad/s)")
