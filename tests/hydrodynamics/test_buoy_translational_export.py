"""Translational coefficient export contract for both buoy shapes (#23).

Synthetic supplied values only: no coefficient is calculated or qualified here.
The dimension calculation is stubbed so the tests exercise formatting alone.
Expected vectors are written literally, not computed by the code under test.
"""

from copy import deepcopy

import pytest

from digitalmodel.infrastructure.base_solvers.hydrodynamics.code_dnvrph103_hydrodynamics_circular import (
    DNVRPH103_hydrodynamics_circular,
)
from digitalmodel.infrastructure.base_solvers.hydrodynamics.code_dnvrph103_hydrodynamics_rectangular import (
    DNVRPH103_hydrodynamics_rectangular,
)

SHAPES = {
    "circular": DNVRPH103_hydrodynamics_circular,
    "rectangular": DNVRPH103_hydrodynamics_rectangular,
}
COEFFICIENT_KEYS = ["DragArea", "DragForceCoefficient", "AddedMassCoefficient"]
# Written by the class method before the coefficients; the helper never writes them.
LEADING = {
    "Mass": 1.2,
    "CentreOfMass": [1, -2, 3],
    "Volume": 12.34568,
    "Height": 2,
    "CentreOfVolume": [0.5, -0.25, 1],
}


def _class_exporter(shape):
    solver = SHAPES[shape]()
    solver.cfg = {"inputs": {
        "m_air": 1200, "h": 2,
        "cog": {"x": 1, "y": -2, "z": 3},
        "cov": {"x": 0.5, "y": -0.25, "z": 1},
    }}
    solver.get_x_dimensions = lambda: {"volume": 12.345678}
    return solver.update_6d_buoy_translational


@pytest.fixture(params=["circular", "rectangular", "shared"])
def exporter(request):
    """Return the exporter and the keys it writes ahead of the coefficients."""
    if request.param == "shared":
        from digitalmodel.infrastructure.base_solvers.hydrodynamics.buoy_export import (
            update_translational_coefficients,
        )
        return update_translational_coefficients, {}
    return _class_exporter(request.param), LEADING


@pytest.fixture
def properties():
    """Distinct axes and zones, negatives, an integer and third-decimal rounding."""
    return {
        "translational": {
            "area_drag": {"x": 1.23456, "y": -2.34567, "z": 7},
            "cd": {
                "splash": {"x": 0.98765, "y": 1.11111, "z": -0.55555},
                "deep": {"x": 0.12345, "y": -0.6789, "z": 2.22222},
            },
            "ca": {"x": 1, "y": -0.33333, "z": 0.66666},
        },
        "unrelated": {"keep": [42]},
    }


@pytest.mark.parametrize("zone, cd", [
    ("splash", [0.988, 1.111, -0.556]),
    ("deep", [0.123, -0.679, 2.222]),
])
def test_translational_export_contract(exporter, properties, zone, cd):
    """Retain axis order, rounding, scalar types, key order and unrelated entries."""
    export, leading = exporter
    before = deepcopy(properties)
    buoy = {"sentinel": {"keep": [42]}, "DragArea": [99]}
    assert export(properties, zone, buoy) is None
    assert buoy == {
        "sentinel": {"keep": [42]},
        "DragArea": [1.235, -2.346, 7],
        **leading,
        "DragForceCoefficient": cd,
        "AddedMassCoefficient": [1.0, -0.333, 0.667],
    }
    # DragArea keeps its first position because dict.update replaces in place.
    assert list(buoy) == ["sentinel", "DragArea", *leading, *COEFFICIENT_KEYS[1:]]
    assert type(buoy["DragArea"][2]) is int
    assert all(type(value) is float for value in buoy["AddedMassCoefficient"])
    assert properties == before


@pytest.mark.parametrize("group, axis, written", [
    ("area_drag", "y", []),
    ("cd", "y", ["DragArea"]),
    ("ca", "z", ["DragArea", "DragForceCoefficient"]),
])
def test_missing_key_retains_partial_updates(exporter, properties, group, axis, written):
    """A missing axis raises KeyError after the earlier vectors are written."""
    export, leading = exporter
    target = properties["translational"][group]
    del (target["deep"] if group == "cd" else target)[axis]
    before = deepcopy(properties)
    buoy = {"sentinel": 42}
    with pytest.raises(KeyError, match=axis):
        export(properties, "deep", buoy)
    assert list(buoy) == ["sentinel", *leading, *written]
    assert properties == before


def test_unknown_zone_raises_after_drag_area(exporter, properties):
    """The zone lookup is unchanged: no default zone is substituted."""
    export, leading = exporter
    buoy = {}
    with pytest.raises(KeyError, match="mid"):
        export(properties, "mid", buoy)
    assert list(buoy) == [*leading, "DragArea"]


def test_both_shapes_delegate_to_the_shared_helper(monkeypatch, properties):
    """Each class calls the helper once, after CentreOfVolume is written."""
    calls = []

    def spy(props, zone, buoy):
        calls.append((props, zone, list(buoy)))

    for shape, cls in SHAPES.items():
        monkeypatch.setattr(f"{cls.__module__}.update_translational_coefficients", spy)
        _class_exporter(shape)(properties, "splash", {})
    assert calls == [(properties, "splash", list(LEADING))] * 2
