"""
Fatigue Assessment Skill
========================

Agent-callable skill wrapper for fatigue assessment using the Digital Model
fatigue analysis engine. Accepts stress ranges and cycle counts (histogram
format) and returns damage, life, and utilisation metrics.

Zero-config: works fully offline with no API keys or data files.

Usage::

    from digitalmodel.structural.fatigue.skill import (
        fatigue_assessment, FatigueAssessmentInput, SKILL_NAME
    )

    inp = FatigueAssessmentInput(
        stress_ranges=[50.0, 80.0, 120.0],
        cycle_counts=[1e6, 5e4, 1e3],
    )
    result = fatigue_assessment(inp)
    print(result.utilisation_ratio)  # Miner's sum D
    print(result.life_years)         # 1 / D years (block-normalised)

Author: Digital Model Team
Version: 1.0.0
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import List

import numpy as np
import pandas as pd

from digitalmodel.common.validate import non_negative_values
from digitalmodel.fatigue.sn_library import get_library_curve

from .sn_curves import PowerLawSNCurve, get_dnv_curve, get_api_curve, get_bs_curve
from .damage_accumulation import LinearDamageAccumulation

# ---------------------------------------------------------------------------
# Skill identity
# ---------------------------------------------------------------------------

SKILL_NAME = "fatigue_assessment"

# Valid curve classes per standard (used for validation)
_DNV_CLASSES = {"B1", "B2", "C", "C1", "C2", "D", "E", "F", "F1", "F3", "G", "W1", "W2", "W3"}
_API_CLASSES = {"X", "X_prime", "Y", "S-N1", "S-N2"}
_BS_CLASSES = {"B", "C", "D", "E", "F", "F2", "G", "W"}

_VALID_CLASSES: dict[str, set] = {
    "DNV": _DNV_CLASSES,
    "API": _API_CLASSES,
    "BS": _BS_CLASSES,
}

_VALID_STANDARDS = set(_VALID_CLASSES.keys())

# API X and X' are the API RP 2A-WSD 21st-edition curves in the shared catalogue
# (#6021): X m 4.38, A 1.15e15 (100 MPa at 2e6 cycles); X' m 3.74, A 2.50e13
# (79 MPa at 2e6 cycles). The rows in sn_curves.API_CURVES (m 3, cut-offs at
# 48 and 32.7 MPa) have no source; through them a spectrum at 30 MPa and 1e8
# cycles on X' gave D = 0 where the 21st-edition curve gives 1.34 (#6585).
# Single slope with no cut-off and no thickness correction, as the records hold.
_API_LIBRARY_IDS = {
    "X": "API-RP-2A:X-21st:air",
    "X_prime": "API-RP-2A:X'-21st:air",
}


# ---------------------------------------------------------------------------
# Input / output dataclasses
# ---------------------------------------------------------------------------

@dataclass
class FatigueAssessmentInput:
    """Input to the fatigue assessment skill.

    Parameters
    ----------
    stress_ranges : list of float
        Stress ranges in MPa — one entry per histogram bin.
    cycle_counts : list of float
        Number of applied cycles for each stress range bin.
        Must have the same length as *stress_ranges*.
    sn_curve_name : str, default "D"
        S-N curve class identifier.  DNV classes: B1, B2, C, C1, C2, D, E,
        F, F1, F3, G, W1, W2, W3.  API: X, X_prime (API RP 2A-WSD 21st
        edition, single slope, no cut-off), Y, S-N1, S-N2.  BS: B, C, D, E,
        F, F2, G, W.  Classes match without regard to case.
    design_code : str, default "DNV"
        Standard to use: "DNV", "API", or "BS".
    output_formats : list of str, default ["summary"]
        Requested output sections.  Currently only ``"summary"`` is used;
        reserved for future extension.
    """

    stress_ranges: List[float]
    cycle_counts: List[float]
    sn_curve_name: str = "D"
    design_code: str = "DNV"
    output_formats: List[str] = field(default_factory=lambda: ["summary"])


@dataclass
class FatigueAssessmentResult:
    """Result returned by the fatigue assessment skill.

    Parameters
    ----------
    utilisation_ratio : float
        Miner's cumulative damage sum D = Σ(nᵢ/Nᵢ).  Failure when D ≥ 1.0.
    life_years : float
        Estimated fatigue life in years, defined as 1 / D (block-normalised).
        Returns ``inf`` when D = 0.
    governing_load_case : str
        Stress range [MPa] that contributes the most damage, as a label string.
    sn_curve_used : str
        Description of the S-N curve applied (e.g. "DNV-D").
    damage_per_block : list of float
        Damage increment for each histogram bin (same order as input).
    summary : dict
        Summary statistics: total_damage, life_years, utilisation_ratio,
        sn_curve, total_cycles, max_stress_range_mpa, governing_load_case.
    source : str
        Always ``"skill:fatigue_assessment"``.
    """

    utilisation_ratio: float
    life_years: float
    governing_load_case: str
    sn_curve_used: str
    damage_per_block: List[float]
    summary: dict
    source: str = "skill:fatigue_assessment"


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

def _validate_input(inp: FatigueAssessmentInput) -> None:
    """Raise ValueError for invalid input before any computation."""
    for name, values in (("stress_ranges", inp.stress_ranges), ("cycle_counts", inp.cycle_counts)):
        if non_negative_values(name, values).ndim != 1:
            raise ValueError(f"{name} must be one-dimensional")
    if len(inp.stress_ranges) == 0:
        raise ValueError("stress_ranges must not be empty")
    if not isinstance(inp.design_code, str):
        raise ValueError("design_code must be a string")
    if not isinstance(inp.sn_curve_name, str):
        raise ValueError("sn_curve_name must be a string")

    if len(inp.stress_ranges) != len(inp.cycle_counts):
        raise ValueError(
            f"stress_ranges and cycle_counts must have the same length; "
            f"got {len(inp.stress_ranges)} and {len(inp.cycle_counts)}"
        )

    standard = inp.design_code.upper()
    if standard not in _VALID_STANDARDS:
        raise ValueError(
            f"Unknown design_code '{inp.design_code}'. "
            f"Supported: {sorted(_VALID_STANDARDS)}"
        )

    valid_for_standard = _VALID_CLASSES[standard]
    if _canonical_class(standard, inp.sn_curve_name) is None:
        raise ValueError(
            f"Unknown sn_curve_name '{inp.sn_curve_name}' for standard '{standard}'. "
            f"Valid classes: {sorted(valid_for_standard)}"
        )


def _canonical_class(standard: str, name: str) -> str | None:
    """Listed class matching ``name`` without regard to case, or None.

    Upper-casing alone turned API 'X_prime' into 'X_PRIME', which no list holds (#6321).
    """
    for listed in _VALID_CLASSES[standard]:
        if listed.upper() == name.upper():
            return listed
    return None


def _get_sn_curve(design_code: str, curve_class: str):
    """Retrieve the appropriate S-N curve object."""
    standard = design_code.upper()
    cls = _canonical_class(standard, curve_class)
    if standard == "DNV":
        return get_dnv_curve(cls)
    elif standard == "API":
        if cls in _API_LIBRARY_IDS:
            return _api_library_curve(cls)
        return get_api_curve(cls)
    elif standard == "BS":
        return get_bs_curve(cls)
    # Should never reach here after validation
    raise ValueError(f"Unsupported standard: {standard}")


def _api_library_curve(cls: str) -> PowerLawSNCurve:
    """API X or X' from its 21st-edition catalogue record, N = A S^-m at every
    stress range (the record applies no endurance limit and no cycle cap)."""
    rec = get_library_curve(_API_LIBRARY_IDS[cls])
    return PowerLawSNCurve(
        name=f"API-{cls}",
        A=10.0**rec.log_a1,
        m=rec.m1,
        fatigue_limit=0.0,
        cutoff_cycles=math.inf,
    )


def _build_cycles_dataframe(
    stress_ranges: List[float],
    cycle_counts: List[float],
) -> pd.DataFrame:
    """Build a cycles DataFrame suitable for LinearDamageAccumulation."""
    return pd.DataFrame({
        "range": [float(s) for s in stress_ranges],
        "mean": [0.0] * len(stress_ranges),
        "count": [float(n) for n in cycle_counts],
    })


# ---------------------------------------------------------------------------
# Main skill entry point
# ---------------------------------------------------------------------------

def fatigue_assessment(inp: FatigueAssessmentInput) -> FatigueAssessmentResult:
    """Run a fatigue assessment from a stress-range histogram.

    This is the single entry point for agent-callable fatigue evaluation.
    It applies Palmgren-Miner linear damage accumulation against the requested
    S-N curve and returns a structured result.

    Parameters
    ----------
    inp : FatigueAssessmentInput
        Validated input describing the stress histogram and curve selection.

    Returns
    -------
    FatigueAssessmentResult
        Damage, life, and summary statistics.

    Raises
    ------
    ValueError
        If *stress_ranges* is empty, lengths mismatch, or the design code /
        curve class is unrecognised.
    """
    _validate_input(inp)

    sn_curve = _get_sn_curve(inp.design_code, inp.sn_curve_name)
    standard = inp.design_code.upper()
    sn_curve_label = f"{standard}-{_canonical_class(standard, inp.sn_curve_name)}"

    cycles_df = _build_cycles_dataframe(inp.stress_ranges, inp.cycle_counts)

    calc = LinearDamageAccumulation()
    damage_result = calc.calculate_damage(cycles_df, sn_curve)

    total_damage: float = damage_result["total_damage"]
    life_years: float = (1.0 / total_damage) if total_damage > 0.0 else math.inf

    # Damage per histogram bin (preserving original order)
    contributions = damage_result.get("damage_contributions", [])
    damage_per_block: List[float] = [c["damage_increment"] for c in contributions]

    # Pad with zeros for bins that contributed no damage (below fatigue limit)
    # Contributions only include bins with finite N_allowable; we need to map
    # them back to the original bins.
    full_damage_per_block: List[float] = []
    contrib_iter = iter(contributions)
    next_contrib = next(contrib_iter, None)

    for s, n in zip(inp.stress_ranges, inp.cycle_counts):
        if (
            next_contrib is not None
            and abs(next_contrib["stress_range"] - s) < 1e-9
            and abs(next_contrib["cycles_applied"] - n) < 1e-6
        ):
            full_damage_per_block.append(next_contrib["damage_increment"])
            next_contrib = next(contrib_iter, None)
        else:
            full_damage_per_block.append(0.0)

    # Governing load case: bin with highest damage contribution
    if full_damage_per_block and max(full_damage_per_block) > 0.0:
        idx_max = int(np.argmax(full_damage_per_block))
        governing_load_case = f"{inp.stress_ranges[idx_max]:.1f} MPa"
    elif inp.stress_ranges:
        governing_load_case = f"{max(inp.stress_ranges):.1f} MPa"
    else:
        governing_load_case = "N/A"

    summary = {
        "total_damage": total_damage,
        "life_years": life_years,
        "utilisation_ratio": total_damage,
        "sn_curve": sn_curve_label,
        "total_cycles": float(sum(inp.cycle_counts)),
        "max_stress_range_mpa": float(max(inp.stress_ranges)),
        "governing_load_case": governing_load_case,
    }

    return FatigueAssessmentResult(
        utilisation_ratio=total_damage,
        life_years=life_years,
        governing_load_case=governing_load_case,
        sn_curve_used=sn_curve_label,
        damage_per_block=full_damage_per_block,
        summary=summary,
        source="skill:fatigue_assessment",
    )
