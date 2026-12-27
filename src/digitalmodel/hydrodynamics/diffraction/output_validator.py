#!/usr/bin/env python3
"""
Diffraction Output Validation Module

Comprehensive validation scripts for checking completeness and physical validity
of diffraction analysis results.
"""

import numpy as np
from typing import Dict, List, Tuple, Optional
from pathlib import Path
import json

from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DOF,
    DiffractionResults,
    RAOComponent,
    require_water_depth,
    validate_diffraction_results,
)

from digitalmodel.common.validate import finite_values, non_negative
from digitalmodel.hydrodynamics.diffraction.equilibrium_checks import (
    check_cog_cob, check_mass_displacement, check_force_balance,
)

_TRANSLATION_DOFS = {DOF.SURGE, DOF.SWAY, DOF.HEAVE}
_TRANSLATION_AMP_LIMIT = 3.0   # m/m
_ROTATION_AMP_LIMIT = 15.0     # deg/m
# Factor from each accepted RAO unit to the unit of the limits above.
_TRANSLATION_UNITS = {"m/m": 1.0}
_ROTATION_UNITS = {"deg/m": 1.0, "rad/m": float(np.degrees(1.0))}
_SHARP_PEAK_RATIO = 10.0       # ratio to average of neighbours


def _rao_unit_factor(component: RAOComponent) -> Optional[float]:
    """Factor to m/m or deg/m, or None when the unit is not one for this DOF."""
    units = _TRANSLATION_UNITS if component.dof in _TRANSLATION_DOFS else _ROTATION_UNITS
    return units.get(str(component.unit).strip().lower())


# Fail when a scaled damping coupling exceeds 1 + PASSIVITY_TOLERANCE.
# AQWA's damping summary table prints 3 significant figures, so each entry
# may be off by r = 0.5 % of itself, and a scaled coupling
# |S_ij| / sqrt(S_ii S_jj) by at most (1 + r) / (1 - r) - 1 = 2r / (1 - r)
# = 1.005 %. A rank-1 pair (coupling exactly 1) can thus print up to
# 1.01005; 2e-2 is an assumed screening tolerance, about twice that, not
# a derived bound. A coupling inside it may still be negative dissipation:
# 1.015 on unit diagonals gives v.T S v = 2 - 2 * 1.015 = -0.03 for
# v = (1, -1). The WEC-Sim WAMIT sphere fixture
# reaches 1 + 1.3e-5 in its heave-yaw pair, where yaw damping is solver
# noise (about 2e-13 of heave on an axisymmetric body).
PASSIVITY_TOLERANCE = 2e-2


def _largest_scaled_coupling(matrix: np.ndarray):
    """Return max |S_ij| / sqrt(S_ii S_jj) over pairs i != j, or a reason string.

    Accepted domain: a square real array of finite values (checked with
    digitalmodel.common.validate.finite_values). Dissipated power v.T B v
    depends only on the symmetric part S. The test is the 2 x 2 principal
    minor of every pair (Cauchy-Schwarz): S_ii >= 0 and
    S_ij**2 <= S_ii S_jj. These are necessary for v.T S v >= 0 and are
    unchanged when the sign of one off-diagonal pair is flipped, as the
    AQWA converter does for B24/B42 alone; the full eigenvalue test is not,
    so it would judge the converter's convention rather than the solver's
    data. A negative diagonal, or a zero diagonal with a nonzero entry in
    its row (v = t e_i + e_j gives 2 t S_ij + S_jj), returns a reason
    string. Fewer than two nonzero diagonals give 0.0.
    """
    values = finite_values("damping matrix", matrix)
    if values.ndim != 2 or values.shape[0] != values.shape[1]:
        raise ValueError(f"damping matrix must be square, got shape {values.shape}")
    sym = values + (values.T - values) / 2  # no overflow for symmetric input
    diag = np.diagonal(sym)
    if np.any(diag < 0):
        return "Negative dissipation: negative diagonal damping"
    zero = diag == 0
    if np.any(sym[zero] != 0):
        return "Negative dissipation: coupling to a degree of freedom with zero damping"
    keep = ~zero
    if np.count_nonzero(keep) < 2:
        return 0.0
    scale = np.sqrt(diag[keep])
    scaled = np.abs(sym[np.ix_(keep, keep)]) / scale[:, None] / scale[None, :]
    np.fill_diagonal(scaled, 0.0)
    return float(scaled.max())


def _passivity_problem(matrix: np.ndarray, tolerance: float = PASSIVITY_TOLERANCE) -> Optional[str]:
    """Return why a damping matrix dissipates negative power, or None.

    ``matrix``: as for _largest_scaled_coupling. ``tolerance``: a finite
    real scalar >= 0 (digitalmodel.common.validate.non_negative). The
    matrix fails when a scaled coupling exceeds 1 + tolerance (strict).
    """
    limit = non_negative("passivity tolerance", tolerance)
    largest = _largest_scaled_coupling(matrix)
    if isinstance(largest, str):
        return largest
    if largest > 1.0 + limit:
        return (f"Negative dissipation: scaled damping coupling {largest:.6g} "
                f"exceeds 1 + {limit:g} (Cauchy-Schwarz)")
    return None


class OutputValidator:
    """Validate diffraction analysis outputs"""

    def __init__(self, results: DiffractionResults, *, equilibrium_inputs: Optional[Dict] = None):
        """
        Initialize validator

        Args:
            results: Diffraction results to validate
            equilibrium_inputs: Optional mapping of cog_cob, mass_displacement
                and force_balance to keyword arguments for the corresponding
                equilibrium_checks functions. Units and tolerances are explicit.
                Missing rules remain not evaluated; no evidence is inferred.
        """
        self.results = results
        self.validation_report = {}
        self.equilibrium_inputs = equilibrium_inputs or {}

    def run_all_validations(self) -> Dict:
        """
        Run complete validation suite

        Returns:
            Comprehensive validation report
        """
        print("Running diffraction output validation...")
        print("=" * 70)

        # Basic schema validation
        schema_issues = validate_diffraction_results(self.results)

        # Physical validity checks
        physical_issues = self._validate_physical_validity()

        # Range checks
        range_issues = self._validate_ranges()

        # Frequency coverage checks
        freq_issues = self._validate_frequency_coverage()

        # Heading coverage checks
        heading_issues = self._validate_heading_coverage()

        # Symmetry checks
        symmetry_issues = self._validate_symmetry()

        # Resonance checks (WRK-030)
        resonance_issues = self._validate_resonance()

        # Data-integrity checks (D2-01, D2-02): non-finite values, placeholder
        # coefficients and all-zero responses are blocking errors.
        integrity_errors, provenance, passivity_notes = self._validate_data_integrity()

        equilibrium_issues, not_evaluated = self._validate_equilibrium()
        equilibrium_failed = any(equilibrium_issues.values())
        equilibrium_status = (
            'FAIL' if equilibrium_failed else
            'NOT_EVALUATED' if not_evaluated else 'PASS'
        )

        # Compile comprehensive report
        self.validation_report = {
            'vessel_name': self.results.vessel_name,
            'analysis_tool': self.results.analysis_tool,
            'validation_date': self.results.created_date,
            'schema_validation': schema_issues,
            'physical_validity': physical_issues,
            'range_checks': range_issues,
            'frequency_coverage': freq_issues,
            'heading_coverage': heading_issues,
            'symmetry_checks': symmetry_issues,
            'resonance_checks': resonance_issues,
            'equilibrium_checks': equilibrium_issues,
            'equilibrium_status': equilibrium_status,
            'equilibrium_not_evaluated': not_evaluated,
            'data_integrity': {'errors': integrity_errors,
                               'passivity_notes': passivity_notes},
            'coefficient_provenance': provenance,
            'overall_status': self._determine_overall_status(
                schema_issues, physical_issues, range_issues,
                freq_issues, heading_issues, symmetry_issues,
                resonance_issues, equilibrium_issues,
            )
        }

        if equilibrium_failed or integrity_errors:
            self.validation_report['overall_status'] = 'FAIL'

        self._print_validation_summary()

        return self.validation_report

    def _validate_equilibrium(self) -> Tuple[Dict[str, List[str]], Dict[str, str]]:
        """Return failures separately from reasons for unevaluated rules.

        See equilibrium_checks for the physical assumptions, units and required
        caller-selected tolerances. Invalid evidence is a failed check.
        Missing evidence does not change the overall validation verdict. The
        equilibrium status is NOT_EVALUATED unless every rule passes; any
        failure takes precedence, including when other rules lack evidence.
        Scalar reasons remain separate from the lists consumed as issues.
        """
        rules = {"cog_cob": check_cog_cob,
                 "mass_displacement": check_mass_displacement,
                 "force_balance": check_force_balance}
        issues = {}
        not_evaluated = {}
        unknown = set(self.equilibrium_inputs) - set(rules)
        if unknown:
            issues["input_errors"] = [f"Unknown equilibrium rules: {sorted(unknown)}"]
        for name, check in rules.items():
            inputs = self.equilibrium_inputs.get(name)
            if inputs is None:
                issues[name] = []
                not_evaluated[name] = "Not evaluated: explicit evidence and tolerance required"
                continue
            try:
                issues[name] = check(**inputs)
            except (TypeError, ValueError, OverflowError) as error:
                issues[name] = [f"Invalid evidence: {error}"]
        return issues, not_evaluated

    def _validate_data_integrity(self) -> Tuple[List[str], str, List[str]]:
        """Return blocking errors, the coefficient provenance statement and notes.

        Errors (overall FAIL):
        - any non-finite RAO magnitude/phase or coefficient value (D2-01);
        - an RAO unit that is not m/m (translation), deg/m or rad/m (rotation),
          because the magnitude limits cannot then be applied (D2-22);
        - coefficient matrices marked ``source="placeholder"`` (D2-02);
        - all-zero diagonal added mass or damping over every frequency (D2-02);
        - all six RAO components identically zero (D2-02).
        - a damping matrix with a negative diagonal, a coupling to a
          zero-damping DOF, or a scaled coupling above 1 + PASSIVITY_TOLERANCE.

        The provenance statement is ``"solver"`` when every matrix is marked
        solver output, otherwise ``"NOT_ESTABLISHED: ..."`` naming the
        sources; it is reported without changing the overall status.

        A damping matrix whose largest scaled coupling lies in
        (1, 1 + PASSIVITY_TOLERANCE] is listed in the notes, not the errors.
        The tolerance is an assumed screening value. Printing and
        discretisation can contribute to small violations, but the cause of
        a given violation is not established, and it may be negative
        dissipation.
        """
        errors: List[str] = []
        not_established: List[str] = []
        notes: List[str] = []

        reference = self.results.raos.surge
        for part in (self.results, self.results.raos, self.results.added_mass, self.results.damping):
            try:
                require_water_depth(part.water_depth)
            except ValueError as exc:
                errors.append(f"{type(part).__name__}: {exc}")

        all_zero_dofs = []
        for dof in DOF:
            comp = self.results.raos.get_component(dof)
            frequencies = np.asarray(comp.frequencies.values)
            headings = np.asarray(comp.headings.values)
            if (not np.all(np.isfinite(frequencies)) or np.any(frequencies <= 0)
                    or not np.array_equal(frequencies, reference.frequencies.values)):
                errors.append(f"{dof.name}: invalid or inconsistent frequency grid")
            if (not np.all(np.isfinite(headings))
                    or not np.array_equal(headings, reference.headings.values)):
                errors.append(f"{dof.name}: invalid or inconsistent heading grid")
            mag = np.asarray(comp.magnitude, dtype=float)
            phase = np.asarray(comp.phase, dtype=float)
            if _rao_unit_factor(comp) is None:
                errors.append(
                    f"{dof.name}: RAO unit {comp.unit!r} is not recognised; the "
                    "magnitude limits were not applied")
            if mag.size == 0:
                errors.append(f"{dof.name}: RAO magnitude array is empty")
                continue
            n_bad = int(np.count_nonzero(~np.isfinite(mag)))
            if n_bad:
                errors.append(
                    f"{dof.name}: {n_bad} non-finite RAO magnitude values")
            n_bad = int(np.count_nonzero(~np.isfinite(phase)))
            if n_bad:
                errors.append(f"{dof.name}: {n_bad} non-finite RAO phase values")
            if np.all(mag == 0.0):
                all_zero_dofs.append(dof.name)
        if len(all_zero_dofs) == len(DOF):
            errors.append(
                "All RAO components are identically zero; the RAO set carries "
                "no response data")

        for label, mset in (("added_mass", self.results.added_mass),
                            ("damping", self.results.damping)):
            matrices = list(mset.matrices)
            if not matrices:
                errors.append(f"{label}: no coefficient matrices")
                continue
            sources = sorted({str(m.source) for m in matrices})
            if "placeholder" in sources:
                errors.append(
                    f"{label}: placeholder coefficient matrices "
                    f"(source={sources}); not solver output")
            if any(src != "solver" for src in sources):
                not_established.append(f"{label} source={sources}")
            stack = np.array([np.asarray(m.matrix, dtype=float)
                              for m in matrices])
            n_bad = int(np.count_nonzero(~np.isfinite(stack)))
            if n_bad:
                errors.append(f"{label}: {n_bad} non-finite coefficient values")
            elif label == "damping":
                for i, matrix in enumerate(stack):
                    problem = _passivity_problem(matrix)
                    if problem:
                        errors.append(f"{problem} at {matrices[i].frequency:g} rad/s")
                        continue
                    largest = _largest_scaled_coupling(matrix)
                    if largest > 1:
                        notes.append(
                            f"Scaled damping coupling {largest:.6g} at "
                            f"{matrices[i].frequency:g} rad/s exceeds 1 but is within "
                            f"the assumed screening tolerance {PASSIVITY_TOLERANCE:g}; "
                            "printing or discretisation can contribute, but the "
                            "cause is not established")
            diag = np.diagonal(stack, axis1=-2, axis2=-1)
            if diag.size and np.all(diag == 0.0):
                errors.append(
                    f"{label}: every diagonal coefficient is zero at every "
                    "frequency")
        provenance = ("NOT_ESTABLISHED: " + "; ".join(not_established)
                      if not_established else "solver")
        return errors, provenance, notes

    def _validate_physical_validity(self) -> Dict[str, List[str]]:
        """
        Check physical validity of coefficients

        Returns:
            Dictionary of physical validity issues
        """
        issues = {
            'raos': [],
            'added_mass': [],
            'damping': []
        }

        # RAO physical validity
        raos = self.results.raos

        # Check for unreasonably large RAO values
        for dof in ['surge', 'sway', 'heave', 'roll', 'pitch', 'yaw']:
            component = getattr(raos, dof)

            factor = _rao_unit_factor(component)
            if factor is None:
                continue  # reported by _validate_data_integrity
            max_mag = np.max(component.magnitude) * factor

            # Translation RAOs typically < 2-3 m/m
            if dof in ['surge', 'sway', 'heave']:
                if max_mag > 5.0:
                    issues['raos'].append(
                        f"{dof.capitalize()}: Maximum RAO magnitude {max_mag:.2f} exceeds typical range"
                    )

            # Rotation RAOs typically < 10-15 deg/m
            else:
                if max_mag > 20.0:
                    issues['raos'].append(
                        f"{dof.capitalize()}: Maximum RAO magnitude {max_mag:.2f} deg/m exceeds typical range"
                    )

        # Added mass physical validity
        # Diagonal terms should be positive
        for matrix in self.results.added_mass.matrices:
            for i in range(6):
                if matrix.matrix[i, i] < 0:
                    issues['added_mass'].append(
                        f"Negative diagonal term at frequency {matrix.frequency:.4f} rad/s, DOF {i+1}"
                    )

        # Damping physical validity
        # Diagonal terms should be non-negative
        for matrix in self.results.damping.matrices:
            for i in range(6):
                if matrix.matrix[i, i] < 0:
                    issues['damping'].append(
                        f"Negative diagonal damping at frequency {matrix.frequency:.4f} rad/s, DOF {i+1}"
                    )

        return issues

    def _validate_ranges(self) -> Dict[str, List[str]]:
        """
        Validate coefficient ranges are reasonable

        Returns:
            Dictionary of range validation issues
        """
        issues = {
            'raos': [],
            'added_mass': [],
            'damping': []
        }

        # Check phase ranges (should be -180 to 180 or 0 to 360)
        raos = self.results.raos

        for dof in ['surge', 'sway', 'heave', 'roll', 'pitch', 'yaw']:
            component = getattr(raos, dof)

            min_phase = np.min(component.phase)
            max_phase = np.max(component.phase)

            if min_phase < -180 or max_phase > 360:
                issues['raos'].append(
                    f"{dof.capitalize()}: Phase range [{min_phase:.1f}, {max_phase:.1f}] outside expected bounds"
                )

        # Check for extremely large or small coefficient values
        for matrix in self.results.added_mass.matrices:
            max_val = np.max(np.abs(matrix.matrix))
            if max_val > 1e10:
                issues['added_mass'].append(
                    f"Extremely large coefficient ({max_val:.2e}) at frequency {matrix.frequency:.4f}"
                )

        for matrix in self.results.damping.matrices:
            max_val = np.max(np.abs(matrix.matrix))
            if max_val > 1e10:
                issues['damping'].append(
                    f"Extremely large damping ({max_val:.2e}) at frequency {matrix.frequency:.4f}"
                )

        return issues

    def _validate_frequency_coverage(self) -> Dict[str, List[str]]:
        """
        Validate frequency discretization adequacy

        Returns:
            Frequency coverage issues
        """
        issues = {
            'coverage': [],
            'discretization': []
        }

        freqs = self.results.raos.surge.frequencies

        # Check minimum frequency coverage
        # Typically should cover peak wave periods (0.05 - 0.3 rad/s or 20-120s periods)
        if freqs.min_freq > 0.1:
            issues['coverage'].append(
                f"Minimum frequency {freqs.min_freq:.4f} rad/s may miss low-frequency response (< 0.1 rad/s)"
            )

        # Check maximum frequency
        # Should typically go to at least 2-3 rad/s for deepwater vessels
        if freqs.max_freq < 1.5:
            issues['coverage'].append(
                f"Maximum frequency {freqs.max_freq:.4f} rad/s may miss high-frequency response"
            )

        # Check frequency spacing
        freq_diffs = np.diff(freqs.values)
        max_diff = np.max(freq_diffs)
        min_diff = np.min(freq_diffs)

        if max_diff / min_diff > 5.0:
            issues['discretization'].append(
                f"Inconsistent frequency spacing: ratio {max_diff/min_diff:.2f} suggests non-uniform discretization"
            )

        # Check number of frequencies
        if freqs.count < 20:
            issues['discretization'].append(
                f"Only {freqs.count} frequencies - may be insufficient for accurate interpolation"
            )

        return issues

    def _validate_heading_coverage(self) -> Dict[str, List[str]]:
        """
        Validate heading angle coverage

        Returns:
            Heading coverage issues
        """
        issues = {
            'coverage': [],
            'discretization': []
        }

        heads = self.results.raos.surge.headings

        # Check full circle coverage
        angular_range = heads.max_heading - heads.min_heading

        if angular_range < 350:
            issues['coverage'].append(
                f"Heading range {angular_range:.1f} deg - may need full 360 deg coverage for omnidirectional analysis"
            )

        # Check heading spacing
        if heads.count > 1:
            head_diffs = np.diff(heads.values)
            max_diff = np.max(head_diffs)

            if max_diff > 45:
                issues['discretization'].append(
                    f"Large heading gap ({max_diff:.1f} deg) - may affect interpolation accuracy"
                )

        # Check number of headings
        if heads.count < 8:
            issues['discretization'].append(
                f"Only {heads.count} headings - recommend at least 8 for good directional resolution"
            )

        return issues

    def _validate_resonance(self) -> Dict[str, List[str]]:
        """Check for resonance indicators: sharp peaks and excessive amplification."""
        issues: Dict[str, List[str]] = {
            "sharp_peaks": [],
            "excessive_amplification": [],
        }

        for dof in DOF:
            comp = self.results.raos.get_component(dof)
            mag = comp.magnitude  # shape: (nfreq, nheading)
            factor = _rao_unit_factor(comp)  # None: see _validate_data_integrity
            freqs = comp.frequencies.values
            is_translation = dof in _TRANSLATION_DOFS
            amp_limit = _TRANSLATION_AMP_LIMIT if is_translation else _ROTATION_AMP_LIMIT

            for hi in range(mag.shape[1]):
                heading = float(comp.headings.values[hi])

                # Excessive amplification
                max_val = float(np.max(mag[:, hi])) * (factor or 0.0)
                if factor is not None and max_val > amp_limit:
                    unit = "m/m" if is_translation else "deg/m"
                    issues["excessive_amplification"].append(
                        f"{dof.name}: {max_val:.2f} {unit} at heading {heading:.0f}° "
                        f"exceeds {amp_limit} {unit}"
                    )

                # Sharp peaks (interior frequencies only)
                for fi in range(1, mag.shape[0] - 1):
                    val = mag[fi, hi]
                    neighbour_avg = (mag[fi - 1, hi] + mag[fi + 1, hi]) / 2.0
                    if neighbour_avg > 0 and val / neighbour_avg > _SHARP_PEAK_RATIO:
                        issues["sharp_peaks"].append(
                            f"{dof.name}: sharp peak at freq {freqs[fi]:.4f} rad/s, "
                            f"heading {heading:.0f}° (ratio {val / neighbour_avg:.1f}x)"
                        )

        return issues

    def _validate_symmetry(self) -> Dict[str, List[str]]:
        """
        Check for expected symmetries in results

        Returns:
            Symmetry validation issues
        """
        issues = {
            'added_mass': [],
            'damping': []
        }

        # Check matrix symmetry (should be symmetric for physical validity)
        for matrix in self.results.added_mass.matrices:
            # Compute symmetry error
            symmetry_error = np.max(np.abs(matrix.matrix - matrix.matrix.T))

            if symmetry_error > 0.01 * np.max(np.abs(matrix.matrix)):
                issues['added_mass'].append(
                    f"Matrix at frequency {matrix.frequency:.4f} has significant asymmetry (error: {symmetry_error:.2e})"
                )

        for matrix in self.results.damping.matrices:
            symmetry_error = np.max(np.abs(matrix.matrix - matrix.matrix.T))

            if symmetry_error > 0.01 * np.max(np.abs(matrix.matrix)):
                issues['damping'].append(
                    f"Matrix at frequency {matrix.frequency:.4f} has significant asymmetry (error: {symmetry_error:.2e})"
                )

        return issues

    def _determine_overall_status(self, *issue_dicts) -> str:
        """
        Determine overall validation status

        Returns:
            Overall status: PASS, WARNING, or FAIL
        """
        total_errors = 0
        total_warnings = 0

        for issue_dict in issue_dicts:
            for category, issues in issue_dict.items():
                if isinstance(issues, list):
                    # Critical issues (errors)
                    if 'negative' in str(issues).lower() or 'missing' in str(issues).lower():
                        total_errors += len(issues)
                    else:
                        total_warnings += len(issues)
                elif isinstance(issues, dict):
                    for sub_issues in issues.values():
                        total_warnings += len(sub_issues)

        if total_errors > 0:
            return "FAIL"
        elif total_warnings > 0:
            return "WARNING"
        else:
            return "PASS"

    def _print_validation_summary(self):
        """Print validation summary to console"""
        print("\nValidation Summary")
        print("=" * 70)
        print(f"Overall Status: {self.validation_report['overall_status']}")
        print("=" * 70)

        # Count total issues
        total_issues = 0

        for category, issues in self.validation_report.items():
            if isinstance(issues, dict):
                for subcategory, sub_issues in issues.items():
                    if isinstance(sub_issues, list):
                        count = len(sub_issues)
                        if count > 0:
                            total_issues += count
                            print(f"\n{category}.{subcategory}: {count} issues")
                            for issue in sub_issues[:3]:  # Show first 3
                                print(f"  - {issue}")
                            if count > 3:
                                print(f"  ... and {count - 3} more")

        print("\n" + "=" * 70)
        print(f"Total Issues: {total_issues}")
        print("=" * 70)

    def export_report(self, output_file: Path):
        """
        Export validation report to JSON file

        Args:
            output_file: Path to output JSON file
        """
        with open(output_file, 'w') as f:
            json.dump(self.validation_report, f, indent=2)

        print(f"\nValidation report exported: {output_file}")


# Convenience function

def validate_results(
    results: DiffractionResults,
    output_file: Optional[Path] = None,
    *,
    equilibrium_inputs: Optional[Dict] = None,
) -> Dict:
    """
    Run validation and optionally export report

    Args:
        results: Diffraction results to validate
        output_file: Optional path for JSON report export
        equilibrium_inputs: Optional explicit evidence and caller-selected
            tolerances for the equilibrium rules. Uses the same mapping as
            OutputValidator; omitted rules remain NOT_EVALUATED.

    Returns:
        Validation report dictionary
    """
    validator = OutputValidator(results, equilibrium_inputs=equilibrium_inputs)
    report = validator.run_all_validations()

    if output_file:
        validator.export_report(output_file)

    return report
