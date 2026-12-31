# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Finding F1 of the plate_capacity module report: booleans are not numbers.

``bool`` is a subclass of ``int``, so ``True`` passed the finite-and-positive
checks and ``plate_buckling_coefficient(True)`` returned 4.0 (a/b = 1).
Each public scalar input of the closed-form core shall refuse a boolean.
"""

import numpy as np
import pytest

from digitalmodel.structural.plate_capacity.classical_elastic_buckling import (
    governing_half_waves,
    plate_buckling_coefficient,
    rectangular_plate_elastic_buckling_stress,
)
from digitalmodel.structural.plate_capacity.elastic_buckling import (
    square_plate_elastic_buckling_stress,
)
from digitalmodel.structural.plate_capacity.perry_robertson import (
    perry_robertson_strength_ratio,
    perry_robertson_stress,
)

SQUARE = dict(youngs_modulus=200000.0, poisson_ratio=0.3, thickness=10.0, side_length=1000.0)
RECT = dict(youngs_modulus=200000.0, poisson_ratio=0.3, thickness=10.0, length=2000.0, width=1000.0)
RATIO = dict(reduced_slenderness=1.0, imperfection_parameter=0.5)
STRESS = dict(
    youngs_modulus=200000.0, yield_strength=250.0, slenderness_ratio=88.0, imperfection_parameter=0.5
)


@pytest.fixture(params=[True, False, np.bool_(True), np.bool_(False)])
def flag(request):
    return request.param


def test_aspect_ratio_refuses_bool(flag):
    with pytest.raises(ValueError, match="aspect_ratio"):
        plate_buckling_coefficient(flag)
    with pytest.raises(ValueError, match="aspect_ratio"):
        governing_half_waves(flag)
    with pytest.raises(ValueError, match="half_waves"):
        plate_buckling_coefficient(1.0, half_waves=flag)


@pytest.mark.parametrize("name", sorted(SQUARE))
def test_square_plate_refuses_bool(name, flag):
    with pytest.raises(ValueError, match=name):
        square_plate_elastic_buckling_stress(**{**SQUARE, name: flag})


@pytest.mark.parametrize("name", sorted(RECT))
def test_rectangular_plate_refuses_bool(name, flag):
    with pytest.raises(ValueError, match=name):
        rectangular_plate_elastic_buckling_stress(**{**RECT, name: flag})


@pytest.mark.parametrize("name", sorted(RATIO))
def test_strength_ratio_refuses_bool(name, flag):
    with pytest.raises(ValueError, match=name):
        perry_robertson_strength_ratio(**{**RATIO, name: flag})


@pytest.mark.parametrize("name", sorted(STRESS))
def test_first_yield_stress_refuses_bool(name, flag):
    with pytest.raises(ValueError, match=name):
        perry_robertson_stress(**{**STRESS, name: flag})


def test_plain_numbers_still_accepted():
    """Hand value H1 of the report: square plate, k = 4, a/b = 1."""
    assert plate_buckling_coefficient(1.0) == 4.0
    assert plate_buckling_coefficient(1) == 4.0


@pytest.mark.parametrize("function, arguments, field, flag", [
    (plate_buckling_coefficient, {}, "aspect_ratio", True),
    (square_plate_elastic_buckling_stress, SQUARE, "thickness", True),
    (square_plate_elastic_buckling_stress, SQUARE, "poisson_ratio", False),
    (perry_robertson_strength_ratio, RATIO, "reduced_slenderness", True),
    (perry_robertson_stress, STRESS, "imperfection_parameter", False),
    (perry_robertson_stress, STRESS, "youngs_modulus", True),
])
def test_review_282_numpy_boolean(function, arguments, field, flag):
    with pytest.raises(ValueError, match=field):
        function(**{**arguments, field: np.bool_(flag)})


def test_review_282_plate_scalar_domain():
    for function, inputs in (
        (governing_half_waves, {"aspect_ratio": 1}),
        (plate_buckling_coefficient, {"aspect_ratio": 1, "half_waves": 1}),
        (square_plate_elastic_buckling_stress, SQUARE),
        (rectangular_plate_elastic_buckling_stress, RECT),
        (perry_robertson_strength_ratio, RATIO),
        (perry_robertson_stress, STRESS),
    ):
        for name in inputs:
            for bad in (np.complex128(0.25), np.nan, np.ma.masked, np.ma.masked_all(3),
                        np.timedelta64(1, "s"), np.datetime64("2026-01-01"), "bad", True,
                        np.bool_(False), None):
                with pytest.raises((TypeError, ValueError), match=name):
                    function(**{**inputs, name: bad})
    assert plate_buckling_coefficient(np.int32(1), half_waves=np.int32(1)) == 4
