"""Public aliases for the shared hydrodynamic coefficient implementation."""

from digitalmodel.marine_ops.marine_analysis.hydrodynamic_coefficients.coefficients import (
    CoefficientDatabase,
    FrequencyDependentMatrix,
    KramersKronigValidator,
    DOF_NAMES,
    DOF_INDEX,
)

__all__ = ['CoefficientDatabase', 'FrequencyDependentMatrix', 'KramersKronigValidator', 'DOF_NAMES', 'DOF_INDEX']
