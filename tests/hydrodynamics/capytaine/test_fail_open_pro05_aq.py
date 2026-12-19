"""Fail-closed regressions for Capytaine findings AQ-15 and AQ-16 (issue #4979).

Capytaine itself is not required: AQ-15 uses the manual RAO path and AQ-16
exercises ``validate_inputs`` only.
"""

import numpy as np
import pytest

from digitalmodel.hydrodynamics.capytaine.models import (
    BEMResult,
    BodyConfig,
    MeshConfig,
    WaveConditions,
)
from digitalmodel.hydrodynamics.capytaine.rao import compute_rao_manual


def test_aq15_undamped_resonance_is_not_a_zero_rao():
    # 1-DOF M=1, A=0, B=0, K=1: Z(omega=1) = 0, so the RAO is unbounded.
    omegas = np.array([0.5, 1.0, 1.5])
    bem = BEMResult(
        omegas=omegas,
        added_mass=np.zeros((3, 1, 1)),
        radiation_damping=np.zeros((3, 1, 1)),
        excitation_force=np.ones((3, 1, 1), dtype=complex),
    )
    with pytest.raises(ValueError, match="singular"):
        compute_rao_manual(bem, np.eye(1), np.eye(1))


@pytest.mark.parametrize(
    "kwargs",
    [
        {"omegas": np.array([np.nan, 1.0])},
        {"omegas": np.array([1.0]), "water_depth": np.nan},
        {"omegas": np.array([1.0]), "rho": np.nan},
        {"omegas": np.array([1.0]), "g": -9.81},
    ],
    ids=["nan_omega", "nan_depth", "nan_rho", "negative_g"],
)
def test_aq16_validate_inputs_rejects_nonfinite_and_negative(kwargs):
    from digitalmodel.hydrodynamics.capytaine.solver import CapytaineSolver

    solver = CapytaineSolver(
        BodyConfig(mesh=MeshConfig(predefined_shape="sphere")), WaveConditions(**kwargs)
    )
    valid, errors = solver.validate_inputs()
    assert valid is False
    assert errors
