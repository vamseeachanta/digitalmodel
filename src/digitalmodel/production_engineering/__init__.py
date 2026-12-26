# ABOUTME: Production Engineering module — well test quality, nodal analysis, GIGO detection
# ABOUTME: Data quality is the foundation of reliable nodal analysis (WRK-164)

"""
Production Engineering — Well Test Quality & Nodal Analysis Foundation
=======================================================================

Core insight: reliable nodal analysis starts with production test data quality,
not with algorithm sophistication. (See WRK-164 user voice.)

Public API:
    test_quality_scorer  — score a production test record (0-100 + flags)
    nonlinearity_flags   — detect nonlinear flow conditions in a test
    gas_pvt              — gas pseudo-criticals, z factor, viscosity
    ipr_models           — Vogel, Fetkovich, Composite IPR
    vlp_correlations     — simplified traverse; Hagedorn-Brown/Beggs-Brill aliases
    nodal_solver         — IPR/VLP intersection with confidence bounds
    gigo_detector        — model vs test divergence with physics diagnosis
    reconciliation_workflow — end-to-end QC → calibrate → confidence pipeline
"""

from digitalmodel.production_engineering.gas_pvt import (
    brill_beggs_coefficients,
    gas_density_lbm_ft3,
    gas_viscosity_ckb,
    gas_viscosity_one_atm,
    pseudo_critical_sour,
    pseudo_critical_standing,
    z_brill_beggs,
    z_hall_yarborough,
)
from digitalmodel.production_engineering.ipr_models import (
    CompositeIpr,
    FetkovichIpr,
    LinearIpr,
    ReservoirConditions,
    VogelIpr,
)
from digitalmodel.production_engineering.nodal_solver import (
    ConfidenceBound,
    NodalOperatingPoint,
    NodalSolver,
)
from digitalmodel.production_engineering.nonlinearity_flags import (
    NonlinearityDetector,
    NonlinearityFlag,
)
from digitalmodel.production_engineering.reconciliation_workflow import (
    ReconciliationResult,
    ReconciliationWorkflow,
)
from digitalmodel.production_engineering.test_quality_scorer import (
    ProductionTestQualityScorer,
    ProductionTestRecord,
    QualityFlag,
    QualityScore,
    WellType,
)
from digitalmodel.production_engineering.vlp_correlations import (
    FlowConditions,
    FluidProperties,
    TubingConfig,
    beggs_brill_pwf,
    hagedorn_brown_pwf,
    simplified_homogeneous_pwf,
    vlp_curve,
)

__all__ = [
    "CompositeIpr",
    "ConfidenceBound",
    "FetkovichIpr",
    "FlowConditions",
    "FluidProperties",
    "LinearIpr",
    "NodalOperatingPoint",
    "NodalSolver",
    "NonlinearityDetector",
    "NonlinearityFlag",
    "ProductionTestQualityScorer",
    "ProductionTestRecord",
    "QualityFlag",
    "QualityScore",
    "ReconciliationResult",
    "ReconciliationWorkflow",
    "ReservoirConditions",
    "TubingConfig",
    "VogelIpr",
    "WellType",
    "beggs_brill_pwf",
    "brill_beggs_coefficients",
    "gas_density_lbm_ft3",
    "gas_viscosity_ckb",
    "gas_viscosity_one_atm",
    "hagedorn_brown_pwf",
    "pseudo_critical_sour",
    "pseudo_critical_standing",
    "simplified_homogeneous_pwf",
    "vlp_curve",
    "z_brill_beggs",
    "z_hall_yarborough",
]
