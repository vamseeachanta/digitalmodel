"""FFS Phase 1 wall thickness assessment pipeline.

Provides:
  GridParser       — normalise any grid input to a pandas DataFrame
  FFSRouter        — classify GML vs LML damage type per API 579 Part 4/5
  Level1Screener   — compare t_mm to code-required t_min
  Level2Engine     — RSF/Folias-factor detailed assessment
  FFSDecision      — legacy pressure-class verdict (inch / psi)
  decide           — shared ACCEPT/MONITOR/DERATE/REPAIR/REPLACE/ESCALATE
                     verdict with a per-asset-class action map (#2205)
  MeasurementSufficiency — field guidance: sufficient / take more / escalate
  FFSReport        — self-contained HTML report generator
"""

from .crack_fad import (
    CrackFlawAssessment,
    assess_crack_like_flaw,
    critical_flaw_depth_mm,
    fad_curve_option1,
    kmat_from_charpy,
    newman_raju_k,
    reference_stress_surface_flaw,
)
from .ffs_decision import (
    ASSET_CLASSES,
    AssetClass,
    Decision,
    DecisionBands,
    FFSDecision,
    UnitTagError,
    Verdict,
    action_for,
    decide,
    from_traffic_light,
    reduced_mawp,
    remaining_life,
    scaled_limit,
)
from .ffs_report import FFSReport
from .ffs_router import FFSRouter
from .grid_parser import GridParser
from .level1_screener import Level1Screener
from .level2_engine import Level2Engine
from .measurement_sufficiency import (
    MeasurementSufficiency,
    SufficiencyAction,
    SufficiencyResult,
)
from .pitting import (
    PitFieldCharacterization,
    assess_pitting,
    assess_pitting_level2_equivalent_lta,
    characterize_pit_field,
    crack_examination_action,
    pit_couple_data,
    screen_pitting_level1,
)
from .ffs_coordinator import (
    FFSComponent,
    FFSAssessmentResult,
    assess_component,
)

__all__ = [
    "GridParser",
    "FFSRouter",
    "Level1Screener",
    "Level2Engine",
    "FFSDecision",
    "ASSET_CLASSES",
    "AssetClass",
    "Decision",
    "DecisionBands",
    "UnitTagError",
    "Verdict",
    "action_for",
    "decide",
    "from_traffic_light",
    "reduced_mawp",
    "remaining_life",
    "scaled_limit",
    "MeasurementSufficiency",
    "SufficiencyAction",
    "SufficiencyResult",
    "FFSComponent",
    "FFSAssessmentResult",
    "assess_component",
    "FFSReport",
    "PitFieldCharacterization",
    "assess_pitting",
    "assess_pitting_level2_equivalent_lta",
    "characterize_pit_field",
    "crack_examination_action",
    "pit_couple_data",
    "screen_pitting_level1",
]
