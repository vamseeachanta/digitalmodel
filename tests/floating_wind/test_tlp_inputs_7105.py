"""TLP refuses inputs that gave NaN or infinite results; hand values (#7105, rev E).

F14 (TLP part): the F12 defects of ``SemiSubmersible`` were also in ``TLP``.
An infinite dimension, mass or tendon stiffness was accepted, and a boolean
was read as 1. The hand values follow the module's own formulas on synthetic
inputs (H12); they check the arithmetic, not the method.
"""

from __future__ import annotations

import math

import pytest
from pydantic import ValidationError

from digitalmodel.floating_wind.floaters import IEA_15MW_RNA, TLP

BASE = dict(n_columns=4, column_diameter=10.0, column_radius=30.0, draft=25.0,
            pontoon_height=6.0, pontoon_volume=8000.0, steel_mass_t=3000.0,
            n_tendons=4, tendon_EA_N=5.0e9, tendon_length_m=175.0)
FLOATS = ["column_diameter", "column_radius", "draft", "pontoon_height", "pontoon_volume",
          "steel_mass_t", "steel_vcg_frac", "tendon_EA_N", "tendon_length_m"]


@pytest.mark.parametrize("key", FLOATS)
@pytest.mark.parametrize("value", [math.inf, math.nan])
def test_non_finite_refused(key, value):
    with pytest.raises(ValidationError):
        TLP(**{**BASE, key: value})


@pytest.mark.parametrize("key", ["n_columns", "n_tendons", *FLOATS])
def test_boolean_refused(key):
    with pytest.raises(ValidationError):
        TLP(**{**BASE, key: True})


def test_hand_values():
    p = TLP(**BASE).properties(IEA_15MW_RNA)
    a = math.pi / 4 * 10.0**2
    v_col = 4 * a * (25.0 - 6.0)
    v = v_col + 8000.0
    assert p.waterplane_area_m2 == pytest.approx(4 * a, rel=1e-12)
    assert p.displacement_t == pytest.approx(1.025 * v, rel=1e-12)
    assert p.KB_m == pytest.approx((8000.0 * 3.0 + v_col * (6.0 + 19.0 / 2)) / v, rel=1e-12)
    i_wp = 4 * math.pi / 64 * 10.0**4 + a * 30.0**2 * 4 / 2
    assert p.BM_m == pytest.approx(i_wp / v, rel=1e-12)
    light_kg = (3000.0 + 2280.0) * 1000.0
    k = 4 * 5.0e9 / 175.0
    assert p.heave_natural_period_s == pytest.approx(
        2 * math.pi * math.sqrt(1.3 * light_kg / k), rel=1e-12)
    top = 25 + (1017 * 150 + 1263 * 82.5) / 2280
    # Parallel-axis contribution of two masses about their common centre.
    kyy = math.hypot(0.45 * 60, math.sqrt(3000 * 2280) / 5280 * (top - 0.45 * 25))
    assert p.pitch_natural_period_s == pytest.approx(
        2 * math.pi * math.sqrt(1.3 * light_kg * kyy**2 / (k * 30.0**2 / 2)), rel=1e-12)
    assert p.tendon_stabilised is True and p.feasible is True
