# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Issue 6030: NumPy scalar inputs to the E305 Pipe and weight build-up.

Synthetic geometry only; no standards table data.
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.on_bottom_stability.e305_simplified import Pipe, weight_build_up

BASE = dict(
    steel_od_m=1.0, wall_m=0.2, corrosion_allowance_m=0.1,
    steel_density_kg_m3=8.0, corrosion_coating_m=0.1,
    corrosion_coating_density_kg_m3=3.0, concrete_m=0.1,
    concrete_density_kg_m3=4.0, absorption_mass_fraction=0.5,
    marine_growth_m=0.1, marine_growth_density_kg_m3=2.0,
    field_joint_fraction=0.25, field_joint_m=0.05,
    field_joint_density_kg_m3=5.0, contents_density_kg_m3=1.0,
    added_mass_kg_m=2.0, water_density_kg_m3=1.0,
)


@pytest.mark.parametrize('value', [np.int64(8), np.int32(8), np.float32(8.0), np.float64(8.0), 8])
def test_numpy_scalar_density_matches_float(value):
    reference = weight_build_up(Pipe(**BASE), g=10.0)
    pipe = Pipe(**{**BASE, 'steel_density_kg_m3': value})
    assert type(pipe.steel_density_kg_m3) is float
    result = weight_build_up(pipe, g=np.int32(10))
    assert type(result.submerged_weight_n_m) is float
    assert result.submerged_weight_n_m == pytest.approx(reference.submerged_weight_n_m, rel=1e-12)


@pytest.mark.parametrize('value', [
    np.float64('nan'), float('nan'), np.float32('inf'), -np.int32(1),
    True, np.bool_(True), '8', None, np.array([8.0]),
])
def test_non_finite_or_non_real_density_rejected(value):
    with pytest.raises(ValueError):
        Pipe(**{**BASE, 'steel_density_kg_m3': value})


def test_numpy_zero_rejected_where_positive_required():
    with pytest.raises(ValueError, match='positive'):
        Pipe(**{**BASE, 'water_density_kg_m3': np.int64(0)})
    assert math.isfinite(Pipe(**{**BASE, 'added_mass_kg_m': np.int64(0)}).added_mass_kg_m)
