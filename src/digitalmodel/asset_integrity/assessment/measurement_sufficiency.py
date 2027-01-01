# ABOUTME: Field measurement-sufficiency engine for FFS — tells an inspector
# ABOUTME: whether thickness data is adequate (sufficient / take more / escalate).
"""Measurement-sufficiency engine (FFS Phase 1).

The FFS assessment modules return a *verdict* (ACCEPT / RE_RATE / ...), but a
field inspector also needs to know whether the wall-thickness measurements they
took are **adequate to trust that verdict** — and, if not, exactly what else to
capture *before leaving the site*. This module answers that question so that
re-measurement does not become a new work order / re-mobilisation.

It consumes the outputs of the existing Phase-1 pipeline
(:class:`~...assessment.grid_parser.GridParser`,
:class:`~...assessment.ffs_router.FFSRouter`,
:class:`~...assessment.level1_screener.Level1Screener`,
:class:`~...assessment.level2_engine.Level2Engine`) and returns one of three
field actions:

* ``SUFFICIENT`` — data is adequate and Level 1 passes with margin; the
  inspector can demobilise.
* ``TAKE_MORE`` — capture specific additional readings now (with counts and
  locations) before leaving.
* ``ESCALATE`` — data is adequate but the result needs a higher-level (office
  Level 2 / Level 3) assessment; do not re-measure in the field, hand to
  engineering.

This screening **does not replace** a detailed Level 2/3 assessment; it guides
the field decision.

Thresholds are engineering defaults informed by API 579-1/ASME FFS-1 Part 4
(point-thickness averaging is justified when the coefficient of variation is
small) and common UT practice; they are configurable, not code mandates.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass, field
import math
from numbers import Integral, Real
from typing import Optional

import numpy as np
import pandas as pd

from digitalmodel.common import validate
from digitalmodel.common.limits import LIMIT_REL_TOL, within_limit

from .ffs_router import below_threshold, below_wall_cutoff
from .grid_parser import GridParser
from .level2_engine import Level2Engine, _FLAW_THRESHOLD_RATIO
from .pitting import _row_spacing
from .screening_report import numeric_grid

# RSF below which the component is in repair/replace territory — more field
# readings will not change the need for an engineering (Level 3) assessment.
_SEVERE_RSF_FLOOR = 0.50


@dataclass
class SufficiencyAction:
    """A concrete recommended field action."""

    action: str          # e.g. add_readings | densify_readings | extend_coverage
                         #      | remeasure_min_cell | escalate_level_2 | escalate_level_3
    location: str        # where to act (human-readable)
    rationale: str       # why
    count: Optional[int] = None   # recommended number of additional readings


@dataclass
class SufficiencyResult:
    """Outcome of a measurement-sufficiency evaluation."""

    status: str          # SUFFICIENT | TAKE_MORE | ESCALATE
    confidence: str      # high | medium | low
    reasons: list = field(default_factory=list)
    actions: list = field(default_factory=list)  # list[SufficiencyAction]
    metrics: dict = field(default_factory=dict)


class MeasurementSufficiency:
    """Assess whether a thickness-measurement grid is adequate for an FFS verdict.

    Parameters
    ----------
    min_readings:
        Minimum number of valid thickness readings before area-averaging /
        screening is considered statistically supported (Part 4 favours a
        reasonable sample; 15 is a common practice default).
    max_cov_gml:
        Maximum coefficient of variation (std/mean) for which uniform
        (general metal loss) area-averaging is trustworthy. Above this the
        loss is non-uniform and a local thin spot may be masked.
    ut_tolerance_in:
        Ultrasonic thickness measurement tolerance (inches). If the pass
        margin is smaller than this, the verdict is within measurement error.
    min_lml_profile_cells:
        Minimum number of grid cells that must resolve a local flaw for the
        river-bottom (critical thickness) profile to be considered sampled.
    """

    def __init__(
        self,
        *,
        min_readings: int = 15,
        max_cov_gml: float = 0.10,
        ut_tolerance_in: float = 0.020,
        min_lml_profile_cells: int = 5,
    ) -> None:
        # Thresholds must support their comparisons: a NaN tolerance would
        # silently suppress the sensitivity action (#3279 A17).
        self.min_readings = _positive_int(min_readings, "min_readings")
        self.max_cov_gml = _positive_real(max_cov_gml, "max_cov_gml")
        self.ut_tolerance_in = _positive_real(ut_tolerance_in, "ut_tolerance_in")
        self.min_lml_profile_cells = _positive_int(min_lml_profile_cells, "min_lml_profile_cells")

    # ------------------------------------------------------------------
    def evaluate(
        self,
        grid_df: pd.DataFrame,
        *,
        nominal_wt_in: float,
        assessment_type: str,
        level1_result: dict,
        level2_result: dict,
    ) -> SufficiencyResult:
        """Return a :class:`SufficiencyResult` for the given grid and results.

        Args:
            grid_df: Rectangular wall grid in inches. Readings are finite,
                real and nonnegative. NaN, None and pd.NA are unmeasured.
            nominal_wt_in: Positive finite nominal wall in inches.
            assessment_type: ``'GML'``, ``'LML'`` or ``'PITTING'`` (from FFSRouter).
            level1_result: Mapping with verdict and finite margin_in. ACCEPT
                requires positive t_min_in and a margin equal to the measured
                minimum less nonnegative fca_in (default zero) and t_min_in.
                Optional t_measured_min_in and t_mm_in give the measured and
                net minima respectively. All thicknesses are in inches.
            level2_result: Mapping with rsf in [0, 1] and rsf_a in (0, 1].
                Optional t_mm_in is nonnegative; before SUFFICIENT is granted
                it must equal the grid minimum less the Level 1 fca_in (the
                coordinator's FCA, also applied by the pitting equivalent
                LTA). Ratio-only results contain just rsf, rsf_a and an
                optional verdict.
                Any GML or LML record with keys beyond the ratio-only set
                requires a complete grid for clearance, with or without
                t_mm_in. LML and PITTING engine records require positive
                t_min_in equal to the Level 1 t_min_in. LML engine records require a minimum, the same
                nonnegative fca_in as Level 1, a finite positive
                flaw_length_in and t_rd_in, the finite positive
                mean wall outside the flaw before FCA (None only when no
                remote cells exist). On a nonuniform grid the length must
                match the full span of degraded rows (one pitch if none).
                Pitch requires finite, uniformly increasing physical DataFrame
                row coordinates in inches. Unverifiable geometry withholds
                clearance. A uniform wall passing Level 1 is length-independent.
                PITTING engine records require t_mm_in and an equivalent_lta
                mapping with finite pit_threshold_in in (0, nominal_wt_in]
                and positive finite effective_thickness_in. The pit mean
                must match the minimum before FCA and the equivalent wall
                after FCA. The record also needs a whole positive
                axial_rows, positive axial_extent_in and row_spacing_in, and
                row_spacing_source. axial_rows must equal the current pitted
                row span (first through last row) and axial_extent_in that
                span times the pitch. An explicit pitch is kept; an index pitch
                must be re-derived from this grid's physical row labels; any
                other source withholds clearance. Missing evidence prevents
                clearance.
                Nonfinite rsf means strength was not evaluated and escalates
                without requiring a margin.

        Raises:
            ValueError: For invalid measurements, scalar domains or a Level 1
                ACCEPT inconsistent with the grid or required wall.
        """
        atype = assessment_type.upper().strip() if isinstance(assessment_type, str) else ""
        if atype not in {"GML", "LML", "PITTING"}:
            raise ValueError("assessment_type must be GML, LML or PITTING")
        if not isinstance(level1_result, Mapping):
            raise ValueError("level1_result must be a mapping")
        if not isinstance(level2_result, Mapping):
            raise ValueError("level2_result must be a mapping")
        arr = numeric_grid(grid_df)
        validate.non_negative_values("grid readings", arr[~np.isnan(arr)])
        verdict = level1_result.get("verdict")
        l1_pass = isinstance(verdict, str) and verdict == "ACCEPT"
        try:
            nominal_wt_in = validate.positive("nominal_wt_in", nominal_wt_in)
            rsf_a = validate.in_range(
                "level2_result['rsf_a']", level2_result.get("rsf_a"), 0.0, 1.0,
                low_inclusive=False,
            )
            rsf = validate.real("level2_result['rsf']", level2_result.get("rsf"))
            margin_in = level1_result.get("margin_in")
            level2_min = None
            flaw_length = remote_wall = allowance = None
            cutoff = effective = extent = axial_rows = pitch_in = source = None
            level2_required = None
            if atype in {"LML", "PITTING"} and "t_min_in" in level2_result:
                level2_required = validate.positive(
                    "level2_result['t_min_in']", level2_result["t_min_in"]
                )
            if atype == "LML":
                if "flaw_length_in" in level2_result:
                    flaw_length = validate.positive(
                        "level2_result['flaw_length_in']", level2_result["flaw_length_in"]
                    )
                if "fca_in" in level2_result:
                    allowance = validate.non_negative(
                        "level2_result['fca_in']", level2_result["fca_in"]
                    )
                if level2_result.get("t_rd_in") is not None:
                    remote_wall = validate.positive(
                        "level2_result['t_rd_in']", level2_result["t_rd_in"]
                    )
            elif atype == "PITTING":
                lta = level2_result.get("equivalent_lta")
                if isinstance(lta, Mapping):
                    if "pit_threshold_in" in lta:
                        cutoff = validate.in_range(
                            "equivalent_lta['pit_threshold_in']", lta["pit_threshold_in"],
                            0.0, nominal_wt_in, low_inclusive=False,
                        )
                    if "effective_thickness_in" in lta:
                        effective = validate.positive(
                            "equivalent_lta['effective_thickness_in']", lta["effective_thickness_in"]
                        )
                    if "axial_extent_in" in lta:
                        extent = validate.positive(
                            "equivalent_lta['axial_extent_in']", lta["axial_extent_in"]
                        )
                    if "row_spacing_in" in lta:
                        pitch_in = validate.positive(
                            "equivalent_lta['row_spacing_in']", lta["row_spacing_in"]
                        )
                    if "axial_rows" in lta:
                        rows_value = validate.positive(
                            "equivalent_lta['axial_rows']", lta["axial_rows"]
                        )
                        if not rows_value.is_integer():
                            raise ValueError("equivalent_lta['axial_rows'] must be a whole number")
                        axial_rows = int(rows_value)
                    if isinstance(lta.get("row_spacing_source"), str):
                        source = lta["row_spacing_source"]
            if math.isfinite(rsf):
                validate.in_range("level2_result['rsf']", rsf, 0.0, 1.0)
                if "t_mm_in" in level2_result:
                    level2_min = validate.non_negative(
                        "level2_result['t_mm_in']", level2_result["t_mm_in"]
                    )
                margin_in = validate.finite("level1_result['margin_in']", margin_in)
            elif margin_in is not None:
                margin_in = validate.real("level1_result['margin_in']", margin_in)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

        metrics = self._metrics(arr, nominal_wt_in)
        metrics.update(t_margin_in=margin_in, rsf=rsf, rsf_a=rsf_a)
        reasons: list = []
        actions: list = []

        def unevaluated_strength() -> SufficiencyResult:
            reasons.append(
                "Level 2 strength was not evaluated; field "
                "measurements cannot be judged sufficient for a verdict."
            )
            actions.append(SufficiencyAction(
                action="escalate_level_3",
                location="office / engineering review",
                rationale="strength result not evaluated",
            ))
            return SufficiencyResult(
                status="ESCALATE", confidence="low",
                reasons=reasons, actions=actions, metrics=metrics,
            )

        if not math.isfinite(rsf):
            return unevaluated_strength()
        if l1_pass:
            # The coordinator screens the measured minimum after deducting FCA.
            # Compare walls so equality tolerates roundoff even at zero margin.
            measured = metrics["min_thickness_in"]
            if "t_min_in" not in level1_result:
                raise ValueError("level1_result needs t_min_in to verify margin_in")
            try:
                fca = validate.non_negative(
                    "level1_result['fca_in']", level1_result.get("fca_in", 0.0)
                )
                required = validate.positive("level1_result['t_min_in']", level1_result["t_min_in"])
                net = None if measured is None else measured - fca
                for key, expected in (("t_measured_min_in", measured), ("t_mm_in", net)):
                    if key not in level1_result:
                        continue
                    reported = validate.positive(f"level1_result['{key}']", level1_result[key])
                    if expected is not None and not math.isclose(
                        reported, expected, rel_tol=LIMIT_REL_TOL
                    ):
                        raise ValueError(f"level1_result {key} disagrees with the grid minimum and FCA")
                    if key == "t_mm_in" and net is None:
                        net = reported  # Check the record even if no grid cell was measured.
            except TypeError as exc:
                raise ValueError(str(exc)) from exc
            if net is not None and not math.isclose(net, required + margin_in, rel_tol=LIMIT_REL_TOL):
                raise ValueError(
                    "level1_result margin_in must equal the grid minimum minus fca_in and t_min_in"
                )
            if margin_in < 0 and (net is None or not math.isclose(net, required, rel_tol=LIMIT_REL_TOL)):
                raise ValueError("level1_result verdict ACCEPT contradicts negative margin_in")

        # --- Precedence 1: severe loss → escalate (data won't change need) ---
        if rsf < _SEVERE_RSF_FLOOR:
            reasons.append(
                f"RSF={rsf:.3f} is below the {_SEVERE_RSF_FLOOR:.2f} floor — the "
                "component is in repair/replace territory; a Level 3 / engineering "
                "assessment is required regardless of additional field readings."
            )
            actions.append(SufficiencyAction(
                action="escalate_level_3",
                location="office / engineering review",
                rationale="RSF below safe re-rating floor",
            ))
            # Still useful to map the full extent for repair scoping.
            if metrics["min_on_edge"] and metrics["min_degraded"]:
                actions.append(SufficiencyAction(
                    action="extend_coverage",
                    location=f"beyond grid edge near min cell {metrics['min_location']}",
                    rationale="bound the full extent of loss for repair scoping",
                ))
            return SufficiencyResult(
                status="ESCALATE", confidence="high",
                reasons=reasons, actions=actions, metrics=metrics,
            )

        # --- Precedence 2: data-adequacy gaps → take more readings now ---
        if metrics["n_readings"] < self.min_readings:
            reasons.append(
                f"Only {metrics['n_readings']} valid readings; at least "
                f"{self.min_readings} are recommended before averaging/screening "
                "is statistically supported."
            )
            actions.append(SufficiencyAction(
                action="add_readings",
                count=self.min_readings - metrics["n_readings"],
                location="distributed across the component / CML grid",
                rationale="insufficient reading count",
            ))

        if atype == "GML" and metrics["cov"] is not None and metrics["cov"] > self.max_cov_gml:
            reasons.append(
                f"Thickness scatter COV={metrics['cov']:.2f} exceeds {self.max_cov_gml:.2f}; "
                "loss is non-uniform, so general (area-averaged) assessment may mask a "
                "local thin spot."
            )
            actions.append(SufficiencyAction(
                action="densify_readings",
                location=f"around the minimum-thickness cell {metrics['min_location']}",
                rationale="high scatter — possible localised metal loss",
            ))

        # Only an observed local flaw has a profile to resolve.
        if atype == "LML" and 0 < metrics["profile_cells"] < self.min_lml_profile_cells:
            reasons.append(
                f"Local flaw is resolved by only {metrics['profile_cells']} grid cells; "
                "the critical (river-bottom) thickness profile is under-sampled."
            )
            actions.append(SufficiencyAction(
                action="densify_readings",
                count=self.min_lml_profile_cells - metrics["profile_cells"],
                location="across and immediately around the flaw",
                rationale="under-resolved local thickness profile",
            ))

        if metrics["min_on_edge"] and metrics["min_degraded"]:
            reasons.append(
                "The minimum thickness lies on the grid boundary; the thinned region "
                "may continue beyond the measured area."
            )
            actions.append(SufficiencyAction(
                action="extend_coverage",
                location=f"beyond the grid edge near min cell {metrics['min_location']}",
                rationale="boundary minimum — coverage may be incomplete",
            ))

        # Accepted equality may leave a slightly negative subtraction residual.
        if (margin_in >= 0.0 or l1_pass) and margin_in < self.ut_tolerance_in:
            reasons.append(
                f"Minimum thickness margin against t_min is {metrics['t_margin_in']:.3f} in, "
                f"within the UT tolerance of {self.ut_tolerance_in:.3f} in — the pass is "
                "within measurement error."
            )
            actions.append(SufficiencyAction(
                action="remeasure_min_cell",
                count=3,
                location=f"at/around the minimum-thickness cell {metrics['min_location']}",
                rationale="verdict is sensitive to measurement error",
            ))

        if actions:
            confidence = "low" if metrics["n_readings"] < self.min_readings else "medium"
            return SufficiencyResult(
                status="TAKE_MORE", confidence=confidence,
                reasons=reasons, actions=actions, metrics=metrics,
            )

        # --- Precedence 3: data adequate → sufficient or escalate by verdict ---
        # A finite reference RSF cannot authorize demobilisation. Preserve
        # any specific TAKE_MORE actions above when field data are incomplete.
        level2_verdict = level2_result.get("verdict", "ACCEPT")
        if isinstance(level2_verdict, str) and level2_verdict == "NOT_EVALUATED":
            return unevaluated_strength()
        if l1_pass and within_limit(rsf_a, rsf):
            if not isinstance(level2_verdict, str) or level2_verdict != "ACCEPT":
                return SufficiencyResult(
                    status="ESCALATE", confidence="low", metrics=metrics,
                    reasons=["Level 2 verdict does not confirm the passing RSF."],
                    actions=[SufficiencyAction("escalate_level_2", "office / engineering review",
                                               "resolve conflicting Level 2 results")],
                )
            # A Level 2 record from another grid must not authorize clearance.
            if level2_min is not None:
                if not math.isclose(level2_min, measured - fca, rel_tol=LIMIT_REL_TOL):
                    raise ValueError(
                        "level2_result t_mm_in disagrees with the grid minimum and FCA"
                    )
            ratio_only = level2_result.keys() <= {"rsf", "rsf_a", "verdict"}
            # An engine record, with or without its minimum, needs every cell.
            if atype in {"GML", "LML"} and not ratio_only and metrics["n_readings"] < arr.size:
                reasons.append("The grid has unmeasured cells.")
                return unevaluated_strength()
            if atype in {"LML", "PITTING"} and not ratio_only:
                # The required wall is one t_c basis of the engine's RSF.
                if level2_required is None or not math.isclose(
                    level2_required, required, rel_tol=LIMIT_REL_TOL
                ):
                    reasons.append("The Level 2 required wall disagrees with Level 1.")
                    return unevaluated_strength()
            if atype == "LML" and not ratio_only:
                if None in (level2_min, flaw_length, allowance) or "t_rd_in" not in level2_result:
                    reasons.append("Level 2 needs minimum and remote walls, FCA and axial length.")
                    return unevaluated_strength()
                # One gross-wall mask defines both the remote population and
                # the axial extent. The engine deducts FCA after averaging.
                flaw = below_wall_cutoff(arr, nominal_wt_in, _FLAW_THRESHOLD_RATIO)
                remote = arr[~flaw]
                remote_matches = remote_wall is None
                if remote.size:
                    remote_matches = remote_wall is not None and math.isclose(
                        remote_wall, remote.mean(), rel_tol=LIMIT_REL_TOL
                    )
                if not remote_matches or not math.isclose(allowance, fca, rel_tol=LIMIT_REL_TOL):
                    reasons.append("The Level 2 remote wall or its FCA disagrees with this assessment.")
                    return unevaluated_strength()
                # With a uniform passing wall, Rt is one on both engine bases.
                if np.any(arr != measured):
                    if not isinstance(grid_df, pd.DataFrame) or GridParser.axial_labels_generated(grid_df):
                        reasons.append("The grid lacks physical axial coordinates.")
                        return unevaluated_strength()
                    try:
                        coordinates = validate.finite_values("axial coordinates", grid_df.index)
                        pitch = Level2Engine._infer_spacing(coordinates)
                    except ValueError:
                        reasons.append("The grid does not establish a uniform axial pitch.")
                        return unevaluated_strength()
                    # Include sound rows between the first and last flawed rows.
                    rows = np.flatnonzero(flaw.any(axis=1))
                    span = int(rows[-1] - rows[0] + 1) if rows.size else 1
                    if not math.isclose(flaw_length, span * pitch, rel_tol=LIMIT_REL_TOL):
                        reasons.append("The Level 2 axial flaw length disagrees with the grid.")
                        return unevaluated_strength()
            elif atype == "PITTING" and not ratio_only:
                if None in (level2_min, cutoff, effective, extent, axial_rows, pitch_in, source):
                    reasons.append("Level 2 lacks the pit cutoff or equivalent wall evidence.")
                    return unevaluated_strength()
                # Classify gross readings. Only a uniform population can be
                # represented by the mean wall used in the equivalent LTA.
                pits = arr[below_threshold(arr, cutoff)]
                mean_wall = float(pits.mean()) if pits.size else None
                if mean_wall is None or not math.isclose(mean_wall, measured, rel_tol=LIMIT_REL_TOL):
                    reasons.append("The current grid does not establish uniform pit depths.")
                    return unevaluated_strength()
                if not math.isclose(effective, max(mean_wall, measured) - fca, rel_tol=LIMIT_REL_TOL):
                    reasons.append("The equivalent wall disagrees with the net pit wall.")
                    return unevaluated_strength()
                # The equivalent length spans the first through last pitted
                # rows of this grid at a pitch the grid itself supports.
                rows = np.flatnonzero(below_threshold(arr, cutoff).any(axis=1))
                span = int(rows[-1] - rows[0] + 1)
                if source == "explicit":
                    current_pitch = pitch_in  # Supplied to the assessment, not read from labels.
                elif source == "index" and isinstance(grid_df, pd.DataFrame):
                    current_pitch, current_source = _row_spacing(
                        grid_df.index, None, GridParser.axial_coordinate_origin(grid_df)
                    )
                    if current_source != "index":
                        current_pitch = None
                else:
                    current_pitch = None
                if (current_pitch is None or axial_rows != span
                        or not math.isclose(pitch_in, current_pitch, rel_tol=LIMIT_REL_TOL)
                        or not math.isclose(extent, span * current_pitch, rel_tol=LIMIT_REL_TOL)):
                    reasons.append("The equivalent LTA extent or pitch disagrees with this grid.")
                    return unevaluated_strength()
            comfortable = metrics["t_margin_in"] >= 2.0 * self.ut_tolerance_in
            reasons.append(
                "Grid coverage and scatter are adequate and Level 1 passes with margin "
                "— the field measurements are sufficient to support the verdict."
            )
            return SufficiencyResult(
                status="SUFFICIENT",
                confidence="high" if comfortable else "medium",
                reasons=reasons, actions=actions, metrics=metrics,
            )

        # Data adequate but Level 1 fails or Level 2 below RSFa → office escalation.
        if not l1_pass and within_limit(rsf_a, rsf):
            reasons.append(
                "Level 1 fails (t_mm < t_min) but Level 2 RSF passes — a formal "
                "Level 2 re-rating in the office is warranted; field data is adequate."
            )
            actions.append(SufficiencyAction(
                action="escalate_level_2",
                location="office Level 2 re-rating",
                rationale="Level 1 screening fail with passing Level 2 RSF",
            ))
        else:  # rsf in [floor, rsf_a)
            reasons.append(
                f"RSF={rsf:.3f} is between the {_SEVERE_RSF_FLOOR:.2f} floor and "
                f"RSFa={rsf_a:.2f} — re-rating / Level 2 evaluation in the office; "
                "field data is adequate."
            )
            actions.append(SufficiencyAction(
                action="escalate_level_2",
                location="office Level 2 re-rating",
                rationale="RSF below RSFa but above the replace floor",
            ))
        return SufficiencyResult(
            status="ESCALATE", confidence="high",
            reasons=reasons, actions=actions, metrics=metrics,
        )

    # ------------------------------------------------------------------
    def _metrics(
        self,
        arr: np.ndarray,
        nominal_wt_in: float,
    ) -> dict:
        """Summarise validated nonnegative readings, gaps and positive nominal wall."""
        n = int(np.count_nonzero(~np.isnan(arr)))
        mean = float(np.nanmean(arr)) if n else 0.0
        std = float(np.nanstd(arr)) if n else 0.0  # population std (ddof=0)
        cov = (std / mean) if (n > 1 and mean > 0) else (0.0 if n else None)

        # Cells that participate in a local flaw (>10% loss from nominal).
        # NaN comparisons evaluate False, so NaN cells are not counted.
        degraded = below_wall_cutoff(arr, nominal_wt_in, 0.90)
        profile_cells = int(degraded.sum())

        # Location of the minimum thickness and whether it sits on a boundary.
        if n:
            min_thickness = float(np.nanmin(arr))
            # A tied minimum on the boundary governs the coverage action.
            rows, cols = np.nonzero(arr == min_thickness)
            edge = ((rows == 0) | (rows == arr.shape[0] - 1)
                    | (cols == 0) | (cols == arr.shape[1] - 1))
            on_edge = bool(edge.any())
            i = edge.argmax()  # first minimum if none are on the edge
            min_location = (int(rows[i]), int(cols[i]))
            min_degraded = bool(degraded[min_location])
        else:
            min_thickness = None
            on_edge = False
            min_location = None
            min_degraded = False

        return {
            "n_readings": n,
            "cov": cov,
            "min_thickness_in": min_thickness,
            "min_location": min_location,
            "min_on_edge": on_edge,
            "min_degraded": min_degraded,
            "profile_cells": profile_cells,
        }


def _real(value, name: str) -> float:
    if isinstance(value, bool) or not isinstance(value, Real) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number; got {value!r}")
    return float(value)


def _positive_real(value, name: str) -> float:
    value = _real(value, name)
    if value <= 0.0:
        raise ValueError(f"{name} must be positive; got {value!r}")
    return value


def _positive_int(value, name: str) -> int:
    if isinstance(value, bool) or not isinstance(value, Integral) or value < 1:
        raise ValueError(f"{name} must be a positive integer; got {value!r}")
    return int(value)
