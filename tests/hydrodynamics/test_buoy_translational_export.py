"""Translational coefficient export for DNV-RP-H103 6D buoys (issue #23).

Formatting contract only: supplied values are rounded to three decimals and
written in x/y/z order. No hydrodynamic coefficient is calculated, validated or
qualified here; every input value is a synthetic sentinel, not engineering data.
The comparator is the pre-extraction method body, which was byte-identical in
the circular and rectangular classes (both at lines 106-147 on main c73997e9).
"""

from copy import deepcopy

import pytest

from digitalmodel.infrastructure.base_solvers.hydrodynamics.buoy_export import (
    update_translational_coefficients,
)
from digitalmodel.infrastructure.base_solvers.hydrodynamics.code_dnvrph103_hydrodynamics_circular import (
    DNVRPH103_hydrodynamics_circular,
)
from digitalmodel.infrastructure.base_solvers.hydrodynamics.code_dnvrph103_hydrodynamics_rectangular import (
    DNVRPH103_hydrodynamics_rectangular,
)

SHAPES = [DNVRPH103_hydrodynamics_circular, DNVRPH103_hydrodynamics_rectangular]


def make_properties():
    """Distinct per-axis and per-zone sentinels, negatives and rounding edges."""
    return {
        "translational": {
            "area_drag": {"x": 1.23449, "y": -2.0005, "z": 3.0},
            "cd": {
                "deep": {"x": 0.81251, "y": -0.4444, "z": 1.9996},
                "splash": {"x": 2.1, "y": 2.2, "z": 2.3},
            },
            "ca": {"x": 1, "y": -0.12351, "z": 0.0004},
        },
        "unrelated": "kept",
    }


DEEP = {
    # -2.0005 is stored as -2.00050000000000008 in binary, so it rounds away.
    "DragArea": [1.234, -2.001, 3.0],
    "DragForceCoefficient": [0.813, -0.444, 2.0],
    "AddedMassCoefficient": [1.0, -0.124, 0.0],
}


def test_helper_writes_expected_vectors_and_preserves_other_keys():
    properties = make_properties()
    before = deepcopy(properties)
    buoy = {"Mass": 9.9}
    assert update_translational_coefficients(properties, "deep", buoy) is None
    assert buoy == {"Mass": 9.9, **DEEP}
    assert properties == before


def test_helper_uses_zone_for_drag_coefficient_only():
    buoy = {}
    update_translational_coefficients(make_properties(), "splash", buoy)
    assert buoy["DragForceCoefficient"] == [2.1, 2.2, 2.3]
    assert buoy["DragArea"] == DEEP["DragArea"]
    assert buoy["AddedMassCoefficient"] == DEEP["AddedMassCoefficient"]


def test_added_mass_values_are_floats():
    buoy = {}
    update_translational_coefficients(make_properties(), "deep", buoy)
    assert all(type(v) is float for v in buoy["AddedMassCoefficient"])


@pytest.mark.parametrize(
    "path, present, absent",
    [
        (("area_drag", "z"), [], ["DragArea"]),
        (("cd", "deep", "y"), ["DragArea"], ["DragForceCoefficient"]),
        (("ca", "x"), ["DragArea", "DragForceCoefficient"], ["AddedMassCoefficient"]),
    ],
)
def test_missing_key_raises_keyerror_after_partial_writes(path, present, absent):
    properties = make_properties()
    node = properties["translational"]
    for key in path[:-1]:
        node = node[key]
    del node[path[-1]]
    buoy = {}
    with pytest.raises(KeyError):
        update_translational_coefficients(properties, "deep", buoy)
    assert sorted(buoy) == sorted(present)
    assert not set(absent) & set(buoy)


def test_missing_zone_raises_keyerror():
    buoy = {}
    with pytest.raises(KeyError):
        update_translational_coefficients(make_properties(), "shallow", buoy)
    assert list(buoy) == ["DragArea"]


def make_shape(cls):
    solver = cls()
    solver.cfg = {"inputs": {
        "m_air": 2500, "h": 4.5,
        "cog": {"x": -1, "y": 2, "z": -3},
        "cov": {"x": 0.5, "y": -0.5, "z": 1.5},
    }}
    # Stub dimensions so the test exercises formatting, not volume calculation.
    solver.get_x_dimensions = lambda: {"volume": 12.345678}
    return solver


@pytest.mark.parametrize("cls", SHAPES)
def test_class_method_output_order_and_values(cls):
    buoy = {"Keep": 1}
    assert make_shape(cls).update_6d_buoy_translational(
        make_properties(), "deep", buoy) is None
    assert list(buoy) == [
        "Keep", "Mass", "CentreOfMass", "Volume", "Height", "CentreOfVolume",
        "DragArea", "DragForceCoefficient", "AddedMassCoefficient",
    ]
    assert buoy["Mass"] == 2.5
    assert buoy["CentreOfMass"] == [-1, 2, -3]
    assert buoy["Volume"] == 12.34568
    assert buoy["Height"] == 4.5
    assert buoy["CentreOfVolume"] == [0.5, -0.5, 1.5]
    assert {k: buoy[k] for k in DEEP} == DEEP


@pytest.mark.parametrize("cls", SHAPES)
def test_class_method_writes_centre_of_volume_before_coefficient_error(cls):
    properties = make_properties()
    del properties["translational"]["area_drag"]["x"]
    buoy = {}
    with pytest.raises(KeyError):
        make_shape(cls).update_6d_buoy_translational(properties, "deep", buoy)
    assert "CentreOfVolume" in buoy
    assert "DragArea" not in buoy
