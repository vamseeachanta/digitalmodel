# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""FFS Level 2 detailed assessment — RSF and Folias-factor calculations.

Implements API 579-1/ASME FFS-1 Level 2 acceptance criterion:

  RSF >= RSFa  →  ACCEPT
  RSF <  RSFa  →  FAIL_LEVEL_2

Two assessment paths:

GML (General Metal Loss, Part 4):
  RSF = t_am / t_c
  where t_am = area-averaged measured thickness over the assessment region,
        t_c  = t_min (the Part 4 comparison with the required wall).
  Simplified per API 579 Part 4 Level 2 Section 4.4.2.

LML (Local Metal Loss, Part 5):
  RSF = t_mm / (t_c * (1 - (1 - Rt) / Mt))     [equivalent to Part 5 eq.]
  where Rt  = (t_mm - FCA) / t_c                 (thickness ratio)
        t_c = the basis with the lower RSF of t_min and t_rd - FCA, t_rd the
              mean wall outside the flaw (#5415; the Part 5 text is not held)
        Mt  = Folias (bulging) factor (Eq. 4.20 / Table 4.4)
        L_a = longitudinal flaw length (derived from flaw bounding box)

The Folias factor M_t for a cylindrical shell.  This uses the *simplified*
Table 4.4 closed form, sqrt(1 + 0.48*lambda^2); the API 579-1 2021 main
relation (Eq. 4.20) is a higher-order polynomial in lambda — the simplified
form is a conservative approximation valid over the tabulated range:
  For lambda <= 0.354:   M_t = 1.0
  For lambda in (0.354, 20]:
      M_t = sqrt(1 + 0.48 * lambda^2)
  For lambda > 20:        M_t = sqrt(1 + 0.48 * 20^2)   (frozen at the
      lambda = 20 table limit; the simplified form is not extrapolated)

  lambda = 1.285 * L_a / sqrt(D * t_c)
  where D = nominal inside diameter = OD - 2*t_c (approximately OD - 2*t_min)

RSFa default = 0.9 per API 579 Annex 2B.

References:
  API 579-1/ASME FFS-1 2021 Edition, Part 4 §4.4, Part 5 §5.4
"""

from __future__ import annotations

import math

import numpy as np
import pandas as pd

from digitalmodel.asset_integrity.applicability import (
    API579_FOLIAS_LAMBDA_FLAG,
    Applicability,
    check_upper_limit,
    flagged,
    merge,
)
from digitalmodel.common.limits import within_limit
from .ffs_router import _wall_threshold, below_wall_cutoff
from .grid_parser import GridParser
from .screening_report import finite_number

_SUPPORTED_TYPES = {"GML", "LML"}

# Folias factor breakpoints per API 579 Table 4.4 simplified cylindrical column
_LAMBDA_LOWER = 0.354
_LAMBDA_UPPER = 20.0
# Existing flaw-identification heuristic; not a code acceptance criterion.
_FLAW_THRESHOLD_RATIO = 0.9
# Flags marking evidence as not established (#3279 A03, A07); any of them
# withholds an ACCEPT verdict.
_NOT_EVALUATED_FLAGS = frozenset({"ffs.unmeasured_cells", "ffs.row_spacing_assumed"})


class Level2Engine:
    """Perform a Level 2 FFS assessment against RSFa.

    Args:
        assessment_type: ``'GML'`` or ``'LML'``.
        nominal_od_in: Nominal outside diameter (inches).
        nominal_wt_in: Nominal wall thickness (inches).
        t_min_in: Code-required minimum wall thickness (inches).
        rsf_a: Allowable remaining strength factor (default 0.9).
        row_spacing_in: Explicit axial pitch, overriding inferred index gaps.
        flaw_length_in: Optional LML flaw length (inches), overriding the
            extent found by the engine's flaw mask.  A caller that has already
            characterized the flaw extent (the pitting equivalent LTA, #3851)
            passes it here, so the Folias/RSF physics stays in this engine.

    Raises:
        ValueError: If assessment_type is not ``'GML'`` or ``'LML'``; if OD,
            nominal wall or t_min is not finite and positive; if OD does not
            exceed twice the larger wall (no physical inside diameter); or if
            rsf_a is not finite in (0, 1] (#3279 A05, A06).
    """

    def __init__(
        self,
        assessment_type: str,
        nominal_od_in: float,
        nominal_wt_in: float,
        t_min_in: float,
        rsf_a: float = 0.9,
        *,
        row_spacing_in: float | None = None,
        flaw_length_in: float | None = None,
        fca_in: float = 0.0,
    ) -> None:
        normalised = assessment_type.strip().upper()
        if normalised not in _SUPPORTED_TYPES:
            raise ValueError(
                f"assessment_type '{assessment_type}' is not supported.  "
                f"Choose from: {sorted(_SUPPORTED_TYPES)}"
            )
        self._type = normalised
        self._od = finite_number({"nominal_od_in": nominal_od_in}, "nominal_od_in")
        self._nominal_wt = finite_number({"nominal_wt_in": nominal_wt_in}, "nominal_wt_in")
        # t_c reference: a zero, negative or NaN value must not become RSF=1.
        self._t_min = finite_number({"t_min_in": t_min_in}, "t_min_in")
        if self._od <= 2.0 * max(self._nominal_wt, self._t_min):
            raise ValueError(
                "nominal_od_in must exceed twice the nominal and required wall; "
                "the inside diameter is not physical for this geometry."
            )
        self._rsf_a = finite_number({"rsf_a": rsf_a}, "rsf_a")
        if self._rsf_a > 1.0:
            raise ValueError("rsf_a must lie in (0, 1]")
        self._row_spacing = (
            finite_number({"row_spacing_in": row_spacing_in}, "row_spacing_in")
            if row_spacing_in is not None else None
        )
        self._flaw_length = (
            finite_number({"flaw_length_in": flaw_length_in}, "flaw_length_in")
            if flaw_length_in is not None else None
        )
        self._fca = finite_number({"fca_in": fca_in}, "fca_in", positive=False)

    # ------------------------------------------------------------------
    # Public interface
    # ------------------------------------------------------------------

    def evaluate(self, grid_df: pd.DataFrame) -> dict:
        """Run the Level 2 assessment on the parsed wall-thickness grid.

        Args:
            grid_df: Normalised wall-thickness DataFrame (inches).

        Returns:
            dict with keys:
                verdict (str): ``'ACCEPT'`` or ``'FAIL_LEVEL_2'``
                rsf (float): Computed remaining strength factor
                rsf_a (float): Allowable RSF threshold
                t_am_in (float): Area-averaged thickness (inches)
                t_mm_in (float): Minimum measured thickness (inches)
                assessment_type (str): ``'GML'`` or ``'LML'``
                folias_factor (float): M_t (always present; 1.0 for pure GML)
                applicability (Applicability): validity record; LML raises
                    ``API579_FOLIAS_LAMBDA_GT_20`` when the shell parameter
                    exceeds the Table 4.4 range and M_t was frozen (#1094)
        """
        GridParser.validate_readings(grid_df)
        result = (self._evaluate_gml(grid_df) if self._type == "GML"
                  else self._evaluate_lml(grid_df))
        unmeasured = GridParser.unmeasured_count(grid_df)
        if unmeasured:
            # NaN cells are absent evidence, not sound wall (#3279 A03).
            result["unmeasured_cells"] = unmeasured
            result["applicability"] = merge(result["applicability"], flagged(
                "ffs.unmeasured_cells",
                f"{unmeasured} grid cell(s) are unmeasured; the Level 2 result "
                "excludes them and does not establish the wall at those cells.",
            ))
        withheld = _NOT_EVALUATED_FLAGS.intersection(result["applicability"].flags)
        if withheld and result["verdict"] == "ACCEPT":
            # A favourable verdict is not issued while part of the evidence or
            # criterion is not evaluated; the RSF is kept for reference.
            result["numeric_verdict"] = result["verdict"]
            result["verdict"] = "NOT_EVALUATED"
        return result

    def local_loss_projection_domain(self, grid_df: pd.DataFrame):
        """Lambda-range wall interval when only current minima decrease.

        Geometry is checked without evaluating an unsupported strength result.
        The existing Table 4.4 cap and Rt=1 exception govern this interval;
        remaining-thickness ratio and minimum-wall limits are not checked.
        Zero is a mathematical endpoint, not a qualified perforated wall.
        ``None`` means the current geometry is outside that lambda range.
        """
        values = grid_df.to_numpy(dtype=float)
        present = values[~np.isnan(values)]
        dimensions = (self._od, self._nominal_wt, self._t_min)
        if (self._type != "LML" or not present.size
                or not np.isfinite(present).all() or (present <= 0).any()
                or not all(math.isfinite(v) and v > 0 for v in dimensions)
                or self._od <= 2 * self._t_min):
            raise ValueError("Local-loss projection requires positive finite geometry")
        upper = float(present.min())
        projected = grid_df.copy()
        projected[grid_df == upper] = 0.0  # Geometry only; no strength calculation.
        _, projected_lam, _ = self._lml_geometry(projected)
        if projected_lam <= _LAMBDA_UPPER:
            return 0.0, upper
        lower = self._t_min  # Rt=1 remains supported by the existing engine.
        _, current_lam, _ = self._lml_geometry(grid_df)
        threshold = _wall_threshold(self._nominal_wt, _FLAW_THRESHOLD_RATIO)
        # The cell at ``upper`` is outside the flaw down to the threshold itself.
        if current_lam <= _LAMBDA_UPPER and not below_wall_cutoff(
                upper, self._nominal_wt, _FLAW_THRESHOLD_RATIO):
            lower = min(lower, threshold)
        return (lower, upper) if lower <= upper else None

    # ------------------------------------------------------------------
    # GML assessment (Part 4 Level 2)
    # ------------------------------------------------------------------

    def _evaluate_gml(self, grid_df: pd.DataFrame) -> dict:
        """Part 4 Level 2: area-averaged RSF for general metal loss.

        RSF = t_am / t_c  (t_c = t_min for current assessment)
        """
        # True area-average over all valid cells.  ``df.mean().mean()`` averages
        # the column means and is biased when columns hold unequal NaN counts.
        # Future wall basis: FCA is taken from the measured readings (#5415).
        t_am = float(np.nanmean(grid_df.to_numpy(dtype=float))) - self._fca
        t_mm = float(grid_df.min(skipna=True).min()) - self._fca
        t_c = self._t_min  # Part 4 comparison with the required wall (validated > 0)

        rsf = min(t_am / t_c, 1.0)  # RSF cannot exceed 1.0

        verdict = "ACCEPT" if within_limit(self._rsf_a, rsf) else "FAIL_LEVEL_2"

        return {
            "verdict": verdict,
            "rsf": rsf,
            "rsf_a": self._rsf_a,
            "t_am_in": t_am,
            "t_mm_in": t_mm,
            "assessment_type": "GML",
            "folias_factor": 1.0,  # not used for GML area-averaging
            "applicability": Applicability(),  # no lambda cap in the GML path
        }

    # ------------------------------------------------------------------
    # LML assessment (Part 5 Level 2)
    # ------------------------------------------------------------------

    def _evaluate_lml(self, grid_df: pd.DataFrame) -> dict:
        """Part 5 Level 2: localised RSF with Folias factor.

        1. Identify the flaw bounding box (cells below threshold).
        2. Compute flaw longitudinal length L_a from bounding box rows.
        3. Compute Folias factor M_t.
        4. Compute RSF = Rt / (1 - (1 - Rt) / M_t).
        """
        t_mm = float(grid_df.min(skipna=True).min())
        # True area-average over all valid cells (unbiased vs df.mean().mean()).
        t_am = float(np.nanmean(grid_df.to_numpy(dtype=float)))

        # t_c basis (#5415, PRO-121): the cited clause (API 579-1 2021 Part 5)
        # takes t_c from the wall away from the flaw less the future corrosion
        # allowance. That clause is not held in this repository, so both bases
        # are evaluated and the lower RSF governs: t_c = t_min, and
        # t_c = t_rd - FCA with t_rd the mean of the cells outside the flaw.
        cells = grid_df.to_numpy(dtype=float)
        remote = cells[np.isfinite(cells)
                       & ~below_wall_cutoff(cells, self._nominal_wt, _FLAW_THRESHOLD_RATIO)]
        t_rd = float(remote.mean()) if remote.size else None
        # The flaw and remote masks use the measured readings; FCA is deducted
        # afterwards, so corrosion cannot empty the remote region (Codex review
        # on #5453: a pre-deducted grid lost every remote cell once FCA took the
        # background below 0.9 nominal, and t_c fell back to t_min).
        t_mm_future = t_mm - self._fca
        bases = {"t_min": self._t_min}
        if t_rd is not None and t_rd - self._fca > 0.0:
            bases["t_rd - FCA"] = t_rd - self._fca

        # Where the flaw length came from (#3851): an explicit pitch or
        # override, the grid's numeric coordinates, or a 1 in reference pitch
        # because there is one row or the labels are counts rather than axial
        # coordinates (NumPy, YAML list, CSV without an index column, default
        # RangeIndex).
        single_row = len(grid_df) == 1
        if self._flaw_length is not None:
            spacing_source = "flaw_length_in"
        elif self._row_spacing is not None:
            spacing_source = "explicit"
        elif single_row or GridParser.axial_labels_generated(grid_df):
            spacing_source = "assumed_unit_spacing"
        else:
            spacing_source = "index"
        l_a, lam, mt = self._lml_geometry(grid_df, allow_assumed_spacing=True)

        def _rsf(t_c: float) -> tuple[float, float]:
            # Rt = (t_mm - FCA) / t_c, capped at 1; RSF per Part 5 Eq. (5.13).
            ratio = min(max(t_mm_future, 0.0) / t_c, 1.0)
            denom = 1.0 - (1.0 - ratio) / mt
            return ratio, (min(ratio / denom, 1.0) if denom > 0 else 0.0)

        by_basis = {name: _rsf(t_c) for name, t_c in bases.items()}
        t_c_basis = min(by_basis, key=lambda name: by_basis[name][1])
        t_c = bases[t_c_basis]
        rt = by_basis[t_c_basis][0]

        # Applicability (finding #1094-11): beyond lambda = 20 M_t is frozen at
        # the Table 4.4 limit.  That is flagged rather than returned silently --
        # but only when M_t actually enters the RSF (Rt < 1).  At Rt = 1 the
        # RSF is identically 1.0 whatever M_t is, so nothing was extrapolated.
        applicability = Applicability()
        if rt < 1.0:
            applicability = check_upper_limit(
                lam, _LAMBDA_UPPER, flag=API579_FOLIAS_LAMBDA_FLAG,
                quantity="lambda", method="API 579-1 Table 4.4 Folias",
                advice="M_t frozen at the lambda = 20 value; Level 3 or a "
                       "long-flaw method is required")
        # The circumferential extent never enters this longitudinal RSF; with
        # the ligament below t_c it is returned as not evaluated so that
        # component clearance cannot rest on the RSF alone (#3279 A08).  The
        # verdict remains the longitudinal Part 5 criterion.
        not_evaluated = {}
        if rt < 1.0:
            not_evaluated["circumferential_extent"] = (
                "Circumferential extent of the local metal loss is not assessed "
                "(no circumferential criterion or supplemental loads are "
                "evaluated); the longitudinal RSF alone does not clear the "
                "component when t_mm < t_c."
            )
        # A single row is always flagged (#3279 A07).  For generated labels on
        # a multi-row grid the assumed length is flagged unless the RSF is
        # length-independent on every t_c basis (Rt = 1 on each); the selected
        # basis alone is not enough, because an assumed length with M_t = 1
        # can tie a basis with Rt < 1 at RSF = 1 (Codex review on #5564).
        # Rt = 1 within round-off: the mean of equal readings can exceed them
        # by one ulp, which would otherwise read as a length-dependent RSF.
        length_enters_rsf = any(ratio < 1.0 and not math.isclose(ratio, 1.0, rel_tol=1e-12)
                                for ratio, _ in by_basis.values())
        spacing_assumed = (spacing_source == "assumed_unit_spacing"
                           and (single_row or length_enters_rsf))
        if spacing_assumed:
            applicability = merge(applicability, flagged(
                "ffs.row_spacing_assumed",
                ("A single axial index does not establish physical pitch; supply row_spacing_in."
                 if single_row else
                 "Generated row labels are counts, not axial coordinates; the flaw "
                 "length uses a 1 in reference pitch. Supply row_spacing_in."),
            ))

        # RSF per API 579 Part 5 Level 2 Eq. (5.13), on the governing basis.
        rsf = by_basis[t_c_basis][1]

        verdict = "ACCEPT" if within_limit(self._rsf_a, rsf) else "FAIL_LEVEL_2"

        return {
            "verdict": verdict,
            "rsf": rsf,
            "rsf_a": self._rsf_a,
            "t_am_in": t_am - self._fca,
            "t_mm_in": t_mm_future,
            "assessment_type": "LML",
            "folias_factor": mt,
            "flaw_length_in": l_a,
            "row_spacing_source": spacing_source,
            "rt": rt,
            "t_c_in": t_c,
            "t_c_basis": t_c_basis,
            "t_rd_in": t_rd,
            "fca_in": self._fca,
            "t_min_in": self._t_min,
            "rsf_by_t_c_basis": {name: v[1] for name, v in by_basis.items()},
            "t_c_basis_note": (
                "API 579-1 (2021) Part 5 is not held in this repository; the lower "
                "RSF of t_c = t_min and t_c = t_rd - FCA governs (#5415)"
            ),
            "lambda": lam,
            "applicability": applicability,
            "not_evaluated": not_evaluated,
        }

    def _lml_geometry(self, grid_df: pd.DataFrame, *, allow_assumed_spacing: bool = False):
        """Shared geometry for assessment and projection-domain qualification.

        The flaw length is the complete axial extent from the first to the last
        flawed row, not the count of flawed rows (#3279 A07).  A supplied
        ``flaw_length_in`` replaces that extent (#3851).
        """
        nominal_id = self._od - 2.0 * self._t_min
        if self._flaw_length is not None:
            length = self._flaw_length
            return (length, self._shell_parameter(length, nominal_id, self._t_min),
                    self._folias_factor(length, nominal_id, self._t_min))
        flaw = below_wall_cutoff(grid_df.to_numpy(dtype=float), self._nominal_wt,
                                 _FLAW_THRESHOLD_RATIO)
        flaw_rows = np.flatnonzero(flaw.any(axis=1))
        if self._row_spacing is not None:
            spacing = self._row_spacing
        elif allow_assumed_spacing and (
                len(grid_df) == 1 or GridParser.axial_labels_generated(grid_df)):
            spacing = 1.0  # reference only; flagged ffs.row_spacing_assumed
        else:
            spacing = self._infer_spacing(grid_df.index)
        row_extent = int(flaw_rows[-1] - flaw_rows[0] + 1) if flaw_rows.size else 1
        length = row_extent * spacing
        return (length, self._shell_parameter(length, nominal_id, self._t_min),
                self._folias_factor(length, nominal_id, self._t_min))

    # ------------------------------------------------------------------
    # Static helpers
    # ------------------------------------------------------------------

    @staticmethod
    def _folias_factor(l_a: float, nominal_id: float, t_c: float) -> float:
        """Compute the Folias bulging factor M_t per API 579 Table 4.4.

        lambda = 1.285 * L_a / sqrt(D * t_c)

        For lambda <= 0.354:          M_t = 1.0
        For lambda in (0.354, 20]:    M_t = sqrt(1 + 0.48 * lambda**2)
        For lambda > 20:              M_t = sqrt(1 + 0.48 * 20**2)
                                      (frozen at the lambda = 20 table limit;
                                      the simplified form is not extrapolated)

        Args:
            l_a: Flaw longitudinal extent (inches).
            nominal_id: Nominal inside diameter (inches).
            t_c: Reference thickness (inches).

        Returns:
            Folias factor M_t (always >= 1.0).
        """
        lam = Level2Engine._shell_parameter(l_a, nominal_id, t_c)

        if lam <= _LAMBDA_LOWER:
            mt = 1.0
        elif lam <= _LAMBDA_UPPER:
            mt = math.sqrt(1.0 + 0.48 * lam ** 2)
        else:
            # Long flaw: use upper-bound approximation
            mt = math.sqrt(1.0 + 0.48 * _LAMBDA_UPPER ** 2)

        return max(mt, 1.0)

    @staticmethod
    def _shell_parameter(l_a: float, nominal_id: float, t_c: float) -> float:
        """API 579 shell parameter ``lambda = 1.285 L_a / sqrt(D t_c)``.

        Raises ``ValueError`` for a non-finite or nonpositive geometry; a
        degenerate shell no longer returns lambda = 0 / M_t = 1 (#3279 A06).
        """
        values = (l_a, nominal_id, t_c)
        if not all(math.isfinite(v) for v in values) or l_a < 0 or nominal_id <= 0 or t_c <= 0:
            raise ValueError(
                "Folias shell parameter requires finite L_a >= 0 and positive D and t_c"
            )
        return 1.285 * l_a / math.sqrt(nominal_id * t_c)

    @staticmethod
    def _infer_spacing(index: pd.Index) -> float:
        """Axial pitch (inches) from ordered, regularly spaced numeric labels.

        Raises ``ValueError`` instead of substituting a 1.0 in pitch when the
        labels are nonnumeric, non-finite, fewer than two, not strictly
        increasing, or irregularly spaced (#3279 A07); supply
        ``row_spacing_in`` for such grids.
        """
        try:
            coordinates = np.asarray([float(v) for v in index], dtype=float)
        except (TypeError, ValueError):
            raise ValueError(
                "Axial row labels are not numeric coordinates; supply row_spacing_in."
            ) from None
        if coordinates.size < 2:
            raise ValueError("A single axial row does not establish pitch; supply row_spacing_in.")
        gaps = np.diff(coordinates)
        if not np.isfinite(coordinates).all() or (gaps <= 0).any():
            raise ValueError(
                "Axial row coordinates must be finite and strictly increasing; "
                "supply row_spacing_in."
            )
        if not np.allclose(gaps, gaps[0], rtol=1e-9, atol=0.0):
            raise ValueError(
                "Axial row coordinates are irregularly spaced; the supported grid "
                "convention is a uniform pitch. Supply row_spacing_in or resample."
            )
        return float(gaps[0])
