"""Hydrodynamic coefficient validator.

Validates hydrodynamic coefficients (added mass, damping, RAOs) for
physical consistency including symmetry, positive definiteness, and
physical limits.
"""

from typing import Tuple, List
import numpy as np
from loguru import logger

from digitalmodel.common import validate
from digitalmodel.hydrodynamics.diffraction import (
    DiffractionResults,
    AddedMassSet,
    DampingSet,
)
from ..core.interfaces import ValidatorInterface, ValidationReport


class CoefficientValidator(ValidatorInterface):
    """Validate hydrodynamic coefficients for physical consistency.

    Performs the following checks:
    - Matrix symmetry (added mass and damping should be symmetric)
    - Radiation passivity and the sign of added mass diagonals
    - Physical limits (no NaN/Inf values)
    - RAO magnitude non-negativity

    Attributes:
        check_symmetry: Whether to check matrix symmetry.
        check_positive_definite: Whether to check positive semi-definiteness.
        check_physical_limits: Whether to check RAOs for NaN/Inf values.
        tolerance: Relative tolerance for symmetry checks.
    """

    def __init__(
        self,
        check_symmetry: bool = True,
        check_positive_definite: bool = True,
        check_physical_limits: bool = True,
        tolerance: float = 0.01,
    ):
        """Initialize coefficient validator.

        Args:
            check_symmetry: Enable matrix symmetry checks.
            check_positive_definite: Enable positive semi-definiteness checks.
            check_physical_limits: Enable RAO NaN/Inf checks. Coefficient
                matrices always require finite real entries.
            tolerance: Finite real relative tolerance in [0, 1).
        """
        self.check_symmetry = check_symmetry
        self.check_positive_definite = check_positive_definite
        self.check_physical_limits = check_physical_limits
        try:
            self.tolerance = validate.in_range("tolerance", tolerance, 0, 1, high_inclusive=False)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    def validate(self, results: DiffractionResults) -> ValidationReport:
        """Validate hydrodynamic coefficients.

        Args:
            results: Diffraction results containing added mass, damping, RAOs.

        Returns:
            ValidationReport with errors, warnings, and metrics.
        """
        report = ValidationReport()

        # Validate added mass
        if results.added_mass is not None:
            am_errors, am_warnings = self._validate_added_mass(results.added_mass)
            for error in am_errors:
                report.add_error(error)
            for warning in am_warnings:
                report.add_warning(warning)
        else:
            # AQ-02: absent coefficients are not evaluated, which is not a pass.
            report.add_error("Added mass not evaluated: no added mass data")

        # Validate damping
        if results.damping is not None:
            d_errors, d_warnings = self._validate_damping(results.damping)
            for error in d_errors:
                report.add_error(error)
            for warning in d_warnings:
                report.add_warning(warning)
        else:
            report.add_error("Damping not evaluated: no damping data")

        # Validate RAOs
        if results.raos is not None:
            rao_errors, rao_warnings = self._validate_raos(results)
            for error in rao_errors:
                report.add_error(error)
            for warning in rao_warnings:
                report.add_warning(warning)

        return report

    def is_valid(self, results: DiffractionResults) -> bool:
        """Quick check if results are valid.

        Args:
            results: Diffraction results to validate.

        Returns:
            True if results pass all validation checks.
        """
        report = self.validate(results)
        return report.is_valid

    def _negative_threshold(self, m: np.ndarray) -> np.ndarray:
        """Magnitude below zero tolerated on each diagonal entry.

        The tolerance is ``tolerance * max(|m|)`` over finite entries with the
        same units as the diagonal entry: the translation block (surge, sway,
        heave) or the rotation block (roll, pitch, yaw) of each body. Numerical
        noise is not flagged, and large rotational entries cannot hide a
        negative translational diagonal. A matrix whose size is not a multiple
        of six has no known unit layout, so no negative value is tolerated.
        """
        size = m.shape[0]
        thresholds = np.zeros(size)
        if size % 6:
            return thresholds
        for start in range(0, size, 3):
            kind = slice(start, start + 3)
            block = np.abs(m[kind, kind])
            finite = block[np.isfinite(block)]
            thresholds[kind] = self.tolerance * (finite.max() if finite.size else 0.0)
        return thresholds

    def has_negative_damping(self, matrix: np.ndarray) -> bool:
        """Check dissipation for all velocities, allowing block-local noise."""
        if not np.isfinite(matrix).all():
            return False  # reported separately as invalid coefficients
        # Congruence scaling preserves the sign of v.T B v. Apply the
        # same per-body, per-unit allowance as for the diagonal check.
        symmetric = (matrix.astype(float) + matrix.T) / 2
        symmetric += np.diag(self._negative_threshold(matrix))
        scale = np.sqrt(np.abs(np.diag(symmetric)))
        scale[scale == 0] = 1
        scaled = symmetric / scale[:, None] / scale[None, :]
        return np.linalg.eigvalsh(scaled)[0] < -1e-12

    def _validate_added_mass(self, added_mass: AddedMassSet) -> Tuple[List[str], List[str]]:
        """Validate added mass matrices.

        Args:
            added_mass: Finite real square matrices at nonnegative frequencies.
                Only the explicit infinite-frequency limit may use +inf.

        Returns:
            Tuple of (errors, warnings) lists.
        """
        errors = []
        warnings = []

        if not list(getattr(added_mass, "matrices", None) or []):
            errors.append("Added mass not evaluated: coefficient set is empty")
            return errors, warnings

        matrices = [(matrix, False) for matrix in added_mass.matrices]
        limit = getattr(added_mass, "infinite_frequency", None)
        if limit is not None:
            matrices.append((limit, True))
        for matrix_obj, limiting in matrices:
            try:
                freq = validate.real("added mass frequency", matrix_obj.frequency)
                if not (limiting and freq == np.inf):
                    validate.non_negative("added mass frequency", freq)
                m = validate.finite_values("added mass matrix", matrix_obj.matrix)
            except (TypeError, ValueError) as exc:
                errors.append(str(exc))
                continue
            if m.ndim != 2 or not m.size or m.shape[0] != m.shape[1]:
                errors.append(f"Expected a nonempty square added mass matrix at freq={freq:.3f}")
                continue

            # Check symmetry (added mass should be symmetric)
            if self.check_symmetry:
                if not np.allclose(m, m.T, rtol=self.tolerance):
                    warnings.append(
                        f"Added mass matrix not symmetric at freq={freq:.3f}"
                    )

            # Check added mass diagonal signs
            if self.check_positive_definite:
                diag = np.diag(m)
                if np.any(diag < -self._negative_threshold(m)):
                    errors.append(
                        f"Negative added mass diagonal at freq={freq:.3f}"
                    )

        return errors, warnings

    def _validate_damping(self, damping: DampingSet) -> Tuple[List[str], List[str]]:
        """Validate damping matrices.

        Args:
            damping: Finite real square matrices at finite nonnegative frequencies.

        Returns:
            Tuple of (errors, warnings) lists.
        """
        errors = []
        warnings = []

        if not list(getattr(damping, "matrices", None) or []):
            errors.append("Damping not evaluated: coefficient set is empty")
            return errors, warnings

        for matrix_obj in damping.matrices:
            try:
                freq = validate.non_negative("damping frequency", matrix_obj.frequency)
                m = validate.finite_values("damping matrix", matrix_obj.matrix)
            except (TypeError, ValueError) as exc:
                errors.append(str(exc))
                continue
            if m.ndim != 2 or not m.size or m.shape[0] != m.shape[1]:
                errors.append(f"Expected a nonempty square damping matrix at freq={freq:.3f}")
                continue

            # Damping should be symmetric
            if self.check_symmetry:
                if not np.allclose(m, m.T, rtol=self.tolerance):
                    warnings.append(
                        f"Damping matrix not symmetric at freq={freq:.3f}"
                    )

            # Radiation damping should be non-negative (energy dissipation)
            if self.check_positive_definite and self.has_negative_damping(m):
                errors.append(f"Negative damping at freq={freq:.3f}")

        return errors, warnings

    def _validate_raos(self, results: DiffractionResults) -> Tuple[List[str], List[str]]:
        """Validate RAO data.

        Args:
            results: Diffraction results containing RAO set.

        Returns:
            Tuple of (errors, warnings) lists.
        """
        errors = []
        warnings = []

        raos = results.raos
        dof_names = ["surge", "sway", "heave", "roll", "pitch", "yaw"]

        for dof in dof_names:
            component = getattr(raos, dof, None)
            if component is None:
                continue

            mag = component.magnitude
            phase = component.phase

            # Check for NaN/Inf in magnitude
            if self.check_physical_limits:
                if np.any(np.isnan(mag)) or np.any(np.isinf(mag)):
                    errors.append(f"NaN/Inf in {dof} RAO magnitude")

            # Check magnitude is non-negative
            if np.any(np.asarray(mag) < 0):
                # AQ-02: an RAO amplitude cannot be negative.
                errors.append(f"Negative {dof} RAO magnitude")

            # Check phase is in reasonable range
            if np.any(np.abs(phase) > 360):
                warnings.append(f"{dof} RAO phase outside [-360, 360] range")

            # Check for NaN/Inf in phase
            if self.check_physical_limits:
                if np.any(np.isnan(phase)) or np.any(np.isinf(phase)):
                    errors.append(f"NaN/Inf in {dof} RAO phase")

        return errors, warnings


def validate_coefficients(
    results: DiffractionResults,
    strict: bool = False,
) -> ValidationReport:
    """Convenience function to validate hydrodynamic coefficients.

    Args:
        results: Diffraction results to validate.
        strict: Retained for compatibility; diagonal sign checks run in
            every mode.

    Returns:
        ValidationReport with validation results.
    """
    # AQ-02: sign checks (positive added-mass and damping diagonals) are
    # always on; ``strict`` is retained for API compatibility.
    validator = CoefficientValidator(
        check_symmetry=True,
        check_positive_definite=True,
        check_physical_limits=True,
    )
    return validator.validate(results)
