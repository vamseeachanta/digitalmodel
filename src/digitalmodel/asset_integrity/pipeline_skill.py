"""Agent-callable pipeline integrity skill for digitalmodel.

Provides a zero-config, chained assessment:
  Step 1 — Wall thickness / hoop stress check (ASME B31.4 / B31.8 style)
  Step 2 — Fitness-For-Service (FFS) corrosion assessment per API 579-1
            using the standalone rsf_calculations helpers.

Units are internally SI (MPa, mm). Conversions to imperial at the FFS
boundary use Pint (see digitalmodel.units) instead of hardcoded factors.
"""
from __future__ import annotations

from dataclasses import dataclass, field, replace
from typing import Optional

from digitalmodel.materials import smys_mpa as canonical_smys_mpa
from digitalmodel.units import Q_
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, non_negative, positive
from .rsf_calculations import check_ffs_level1

SKILL_NAME = "pipeline_integrity"

# ---------------------------------------------------------------------------
# Material grade table — canonical SI SMYS in MPa, converged under #1147.
# Uses the maintained grade matrix for the existing six-grade assessment set.
# Material qualification and the governing design basis still require review.
# ---------------------------------------------------------------------------
SMYS_TABLE: dict[str, float] = {
    grade: canonical_smys_mpa(grade)
    for grade in ("X52", "X60", "X65", "X70", "X80", "X100")
}

# Hoop stress factor assumed for this assessment; not a universal design factor.
HOOP_DESIGN_FACTOR = 0.72

# The FFS step screens the remaining wall only; the defect length is not used
# (issue #3279, A57).
FFS_METHOD_UNIFORM_WALL = "uniform_wall_loss_thickness_screen"
LIMITATION_LENGTH_NOT_USED = (
    "CORROSION_LENGTH_NOT_USED: the corrosion depth is screened as uniform "
    "wall loss; no length-dependent local metal loss method was evaluated"
)


# ---------------------------------------------------------------------------
# Public dataclasses
# ---------------------------------------------------------------------------


@dataclass
class PipelineInput:
    """Input parameters for a pipeline integrity assessment.

    ``material_grade`` must be stated; it is not assumed. ``corrosion_depth_mm``
    of ``None`` (the default) means the corrosion condition is unknown: the
    FFS step is then ``not_evaluated`` and no safe pressure is reported.
    ``0.0`` confirms no corrosion (issue #3279, A56).

    ``design_factor`` is the hoop design factor F applied to SMYS in both
    steps: the allowable hoop stress is F * SMYS, and the safe pressure of a
    corroded pipe is the Barlow pressure of the remaining wall times F. It
    must lie in (0, 1]; the default is the 0.72 of ``HOOP_DESIGN_FACTOR``
    (issue #5434, PRO-118).

    ``corrosion_length_mm`` is validated and echoed but does not enter the
    assessment: the FFS step is a thickness screen that treats the corrosion
    depth as uniform wall loss over the whole pipe. No length-dependent
    (local metal loss) method is evaluated, and the result says so in
    ``summary["ffs_method"]`` and ``summary["limitations"]`` (issue #3279,
    A57).
    """

    outer_diameter_mm: float
    wall_thickness_mm: float
    design_pressure_mpa: float
    material_grade: Optional[str] = None
    corrosion_depth_mm: Optional[float] = None
    corrosion_length_mm: float = 0.0
    design_factor: float = HOOP_DESIGN_FACTOR

    def __post_init__(self) -> None:
        # Convert before arithmetic so fixed-width integer products cannot wrap.
        try:
            self.outer_diameter_mm = positive("outer_diameter_mm", self.outer_diameter_mm)
            self.wall_thickness_mm = positive("wall_thickness_mm", self.wall_thickness_mm)
            self.design_pressure_mpa = positive("design_pressure_mpa", self.design_pressure_mpa)
            if self.corrosion_depth_mm is not None:
                self.corrosion_depth_mm = non_negative("corrosion_depth_mm", self.corrosion_depth_mm)
            self.corrosion_length_mm = non_negative("corrosion_length_mm", self.corrosion_length_mm)
            self.design_factor = finite("design_factor", self.design_factor)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if self.wall_thickness_mm >= self.outer_diameter_mm / 2:
            raise ValueError("wall_thickness_mm must leave a positive bore")
        if self.corrosion_depth_mm is not None and self.corrosion_depth_mm > self.wall_thickness_mm:
            raise ValueError("corrosion_depth_mm cannot exceed wall_thickness_mm")
        if not 0.0 < self.design_factor <= 1.0:
            raise ValueError(
                "design_factor must be in (0, 1] (hoop design factor applied "
                f"to SMYS), got {self.design_factor}"
            )
        if self.material_grade is None:
            raise ValueError(
                "material_grade must be stated explicitly; no grade is assumed. "
                f"Valid options: {', '.join(sorted(SMYS_TABLE))}"
            )
        if not isinstance(self.material_grade, str) or self.material_grade not in SMYS_TABLE:
            valid = ", ".join(sorted(SMYS_TABLE))
            raise ValueError(
                f"Unknown material_grade {self.material_grade!r}. "
                f"Valid options: {valid}"
            )


@dataclass
class PipelineIntegrityResult:
    """Result from a pipeline integrity assessment."""

    wall_thickness_ok: bool
    utilisation_ratio: float
    # "accept" | "repair" | "replace" | "not_applicable" | "not_evaluated"
    ffs_verdict: str
    ffs_safe_pressure_mpa: Optional[float]  # None when not evaluated
    summary: dict = field(default_factory=dict)
    source: str = f"skill:{SKILL_NAME}"


# ---------------------------------------------------------------------------
# Main entry point
# ---------------------------------------------------------------------------


def pipeline_integrity(inp: PipelineInput) -> PipelineIntegrityResult:
    """Run a chained pipeline integrity assessment.

    Step 1: Hoop stress utilisation check.
    Step 2: API 579-1 Level 1 FFS assessment if corrosion is present.

    Args:
        inp: PipelineInput with pipe geometry, material, and corrosion data.

    Returns:
        PipelineIntegrityResult with full assessment outputs.
    """
    if not isinstance(inp, PipelineInput):
        raise ValueError("inp must be a PipelineInput")
    inp = replace(inp)  # Revalidate a snapshot in case the caller edited the case.
    smys_mpa = SMYS_TABLE[inp.material_grade]

    # ------------------------------------------------------------------
    # Step 1 — Wall thickness / hoop stress check
    # ------------------------------------------------------------------
    hoop_stress_mpa = _hoop_stress_mpa(
        inp.design_pressure_mpa, inp.outer_diameter_mm, inp.wall_thickness_mm
    )
    allowable_stress_mpa = smys_mpa * inp.design_factor
    utilisation_ratio = hoop_stress_mpa / allowable_stress_mpa
    wall_thickness_ok = within_limit(utilisation_ratio, 1.0)

    # ------------------------------------------------------------------
    # Step 2 — FFS / corrosion assessment
    # ------------------------------------------------------------------
    # Unknown corrosion (None) is not a pristine pipe: no favourable safe
    # pressure is reported (issue #3279, A56).
    has_corrosion: Optional[bool]
    if inp.corrosion_depth_mm is None:
        has_corrosion = None
        ffs_verdict = "not_evaluated"
        ffs_safe_pressure_mpa = None
    elif inp.corrosion_depth_mm > 0.0:
        has_corrosion = True
        ffs_verdict, ffs_safe_pressure_mpa = _ffs_assessment(inp, smys_mpa)
    else:
        has_corrosion = False
        ffs_verdict = "not_applicable"
        ffs_safe_pressure_mpa = inp.design_pressure_mpa if wall_thickness_ok else None
    limitations: list[str] = []
    if has_corrosion:
        ffs_method = FFS_METHOD_UNIFORM_WALL
        limitations.append(LIMITATION_LENGTH_NOT_USED)
    else:
        ffs_method = None

    summary = {
        "material_grade": inp.material_grade,
        "smys_mpa": smys_mpa,
        "design_factor": inp.design_factor,
        "hoop_stress_mpa": round(hoop_stress_mpa, 3),
        "allowable_stress_mpa": round(allowable_stress_mpa, 3),
        "utilisation_ratio": round(utilisation_ratio, 4),
        "wall_thickness_ok": wall_thickness_ok,
        "ffs_verdict": ffs_verdict,
        "ffs_safe_pressure_mpa": ffs_safe_pressure_mpa,
        "has_corrosion": has_corrosion,
        "ffs_method": ffs_method,
        "corrosion_length_mm": inp.corrosion_length_mm,
        "corrosion_length_used": False,
        "limitations": limitations,
    }

    return PipelineIntegrityResult(
        wall_thickness_ok=wall_thickness_ok,
        utilisation_ratio=round(utilisation_ratio, 6),
        ffs_verdict=ffs_verdict,
        ffs_safe_pressure_mpa=ffs_safe_pressure_mpa,
        summary=summary,
    )


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------


def _hoop_stress_mpa(pressure_mpa: float, od_mm: float, t_mm: float) -> float:
    """Thin-wall hoop stress: sigma = P * D / (2 * t)."""
    return pressure_mpa * od_mm / (2.0 * t_mm)


def _ffs_assessment(
    inp: PipelineInput, smys_mpa: float
) -> tuple[str, float]:
    """API 579-1 Level 1 FFS check adapted from rsf_calculations.check_ffs_level1.

    Converts SI inputs to imperial for the existing helper, then converts
    the reduced MAWP back to MPa.

    Returns:
        (verdict, safe_pressure_mpa) where verdict is one of:
        "accept", "repair", "replace".
    """
    t_nominal_mm = inp.wall_thickness_mm
    t_measured_mm = inp.wall_thickness_mm - inp.corrosion_depth_mm

    # Required minimum thickness for design pressure (Barlow rearranged):
    # t_req = P * D / (2 * SMYS * F)
    t_required_mm = (
        inp.design_pressure_mpa
        * inp.outer_diameter_mm
        / (2.0 * smys_mpa * inp.design_factor)
    )

    # Convert to imperial for rsf_calculations helper using Pint
    t_measured_in = Q_(t_measured_mm, "mm").to("inch").magnitude
    t_required_in = Q_(t_required_mm, "mm").to("inch").magnitude
    t_nominal_in = Q_(t_nominal_mm, "mm").to("inch").magnitude
    od_in = Q_(inp.outer_diameter_mm, "mm").to("inch").magnitude
    design_pressure_psi = Q_(inp.design_pressure_mpa, "MPa").to("psi").magnitude
    smys_psi = Q_(smys_mpa, "MPa").to("psi").magnitude

    # Guard against corrosion eating through wall
    if t_measured_mm <= 0.0:
        return "replace", 0.0

    result = check_ffs_level1(
        t_measured=t_measured_in,
        t_required=t_required_in,
        t_nominal=t_nominal_in,
        design_pressure_psi=design_pressure_psi,
        smys_psi=smys_psi,
        outer_diameter_in=od_in,
    )

    # Reduced MAWP in MPa. check_ffs_level1 returns the unfactored Barlow
    # pressure 2*SMYS*t/OD (the pressure at which the remaining wall reaches
    # SMYS). A pressure reported as safe holds the same design factor as the
    # step-1 allowable stress (issue #5434, PRO-118); before, 323.9 x 12.7 mm
    # X65 with 5 mm corrosion reported 21.395 MPa instead of 15.404 MPa.
    mawp_psi = result["mawp_psi"]
    mawp_mpa = Q_(mawp_psi, "psi").to("MPa").magnitude * inp.design_factor

    # Determine FFS verdict
    if result["acceptable"]:
        verdict = "accept"
        safe_pressure_mpa = inp.design_pressure_mpa
    else:
        # Pipe can operate at reduced pressure only
        # Compare the supplied dimensions before conversion to inches.
        if within_limit(0.80, inp.corrosion_depth_mm / t_nominal_mm):
            verdict = "replace"
        else:
            verdict = "repair"
        safe_pressure_mpa = mawp_mpa

    return verdict, safe_pressure_mpa
