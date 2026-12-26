# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Module-report review fix F1 (#7870): quantities must be real numbers.

A bool is an int subclass, so ``QualifiedLimit(True, ...)`` was accepted as a
1 Pa allowable and ``water_depth=True`` as 1 m. A string raised TypeError from
``math.isfinite`` instead of the module's ValueError. All inputs are synthetic.
"""

import pytest

from digitalmodel.subsea.umbilicals import (
    FunctionalElement,
    QualifiedLimit,
    RadialBuildLayer,
    check_pressure,
)


def tube(**kwargs):
    values = dict(name="a", kind="steel_tube", count=1, outer_diameter=0.02,
                  inner_diameter=0.01, wall_density=8000.0, contents_density=1000.0)
    values.update(kwargs)
    return FunctionalElement(**values)


@pytest.mark.parametrize("value", [True, False, "5", None])
def test_limit_value_must_be_a_real_number(value):
    with pytest.raises(ValueError, match="finite"):
        QualifiedLimit(value, "synthetic")


@pytest.mark.parametrize("field", ["outer_diameter", "wall_density", "contents_density"])
def test_element_quantities_refuse_bool(field):
    with pytest.raises(ValueError, match="finite"):
        tube(**{field: True})


def test_layer_refuses_bool_fraction():
    with pytest.raises(ValueError, match="finite"):
        RadialBuildLayer(0.005, 1000.0, True)


@pytest.mark.parametrize("name", ["water_depth", "water_density", "gravity"])
def test_pressure_check_refuses_bool_environment(name):
    kwargs = dict(water_depth=100.0, water_density=1025.0, gravity=9.80665)
    kwargs[name] = True
    with pytest.raises(ValueError, match="finite"):
        check_pressure((tube(),), {"a": 0.0}, **kwargs)


def test_pressure_check_refuses_text_internal_pressure():
    with pytest.raises(ValueError, match="finite"):
        check_pressure((tube(),), {"a": "1e6"}, water_depth=100.0,
                       water_density=1025.0, gravity=9.80665)


def test_numpy_and_int_values_remain_accepted():
    np = pytest.importorskip("numpy")
    assert QualifiedLimit(np.float64(2.0e7), "synthetic").value == 2.0e7
    assert QualifiedLimit(20_000_000, "synthetic").value == 20_000_000
