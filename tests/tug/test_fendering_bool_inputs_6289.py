"""Issue #6289: tug.fendering.berthing_energy must refuse boolean inputs.

A bool is an int subclass, so ``True`` was read as 1 (1 t ship, 1 m/s).
``hydrodynamics.berthing_energy`` already refuses booleans; the two agree now.
"""

import math

import numpy as np
import pytest

from digitalmodel.tug.fendering import berthing_energy

BASE = {
    "displacement_t": 5000.0,
    "approach_speed_m_s": 0.2,
    "fender_rated_energy_kj": 100.0,
    "mass_coefficient": 1.5,
    "eccentricity_coefficient": 0.7,
    "softness_coefficient": 1.0,
}


@pytest.mark.parametrize("name", list(BASE))
@pytest.mark.parametrize("flag", [True, False, np.True_, np.False_])
def test_boolean_input_is_refused(name, flag):
    kwargs = dict(BASE, **{name: flag})
    with pytest.raises(ValueError, match=f"{name} must be a number, not a boolean"):
        berthing_energy(**kwargs)


def test_issue_example_true_displacement_refused():
    with pytest.raises(ValueError, match="displacement_t must be a number, not a boolean"):
        berthing_energy(True, 0.2, 100)


@pytest.mark.parametrize("name", list(BASE))
def test_nan_still_refused(name):
    with pytest.raises(ValueError):
        berthing_energy(**dict(BASE, **{name: float("nan")}))


def test_numpy_integer_inputs_still_accepted():
    res = berthing_energy(np.int32(5000), np.float64(0.2), np.int64(100))
    ref = berthing_energy(5000.0, 0.2, 100.0)
    assert math.isclose(res.berthing_energy_kj, ref.berthing_energy_kj)
    assert math.isclose(res.berthing_energy_kj, 0.5 * 5000 * 0.2**2 * 1.5 * 0.7)


def test_none_and_string_refused_with_value_error():
    with pytest.raises(ValueError):
        berthing_energy(None, 0.2, 100)
    with pytest.raises(ValueError):
        berthing_energy("5000", 0.2, 100)
