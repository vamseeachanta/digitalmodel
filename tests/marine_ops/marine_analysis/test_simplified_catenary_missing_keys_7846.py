# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""F1 of #7846: a missing input key is refused with the documented ValueError.

Before the fix each case below escaped as KeyError.
"""

import pytest

from digitalmodel.marine_ops.marine_analysis.catenary.simplified import (
    calculate_forces_dict,
    solve_catenary_dict,
)

FORCE = {"F": 10000.0, "w": 50.0, "d": 100.0}
ANGLE = {"q": 30.0, "d": 100.0}
FORCES = {"weightPerUnitLength": 50.0, "S": 100.0, "q": 30.0}


def without(data, key):
    return {k: v for k, v in data.items() if k != key}


@pytest.mark.parametrize(
    "data, key",
    [(without(FORCE, "w"), "w"), (without(FORCE, "d"), "d"), (without(ANGLE, "d"), "d")],
)
def test_solve_refuses_a_missing_key(data, key):
    with pytest.raises(ValueError, match=f"'{key}' is required"):
        solve_catenary_dict(data)


@pytest.mark.parametrize("key", ["weightPerUnitLength", "S", "q"])
def test_forces_refuse_a_missing_key(key):
    with pytest.raises(ValueError, match=f"'{key}' is required"):
        calculate_forces_dict(without(FORCES, key))


def test_forces_refuse_missing_q_with_vertical_axis():
    data = {"weightPerUnitLength": 50.0, "S": 100.0, "q_reference_axis": "vertical"}
    with pytest.raises(ValueError, match="'q' is required"):
        calculate_forces_dict(data)


def test_complete_inputs_are_unchanged():
    # Docstring hand cases: S = 100 sqrt(3) m; Fv = w S = 5000 N.
    assert solve_catenary_dict(dict(FORCE))["S"] == pytest.approx(173.20508075688772, rel=1e-12)
    assert calculate_forces_dict(dict(FORCES))["Fv"] == pytest.approx(5000.0, rel=1e-12)


def test_forces_refuse_a_geometry_record_without_q():
    # A stored geometry record (d, X, BendRadius) takes the datum of 'q'
    # from its span; without 'q' it is refused by name, not by KeyError.
    data = {"weightPerUnitLength": 50.0, "S": 100.0, "d": 100.0, "X": 50.0, "BendRadius": 10.0}
    with pytest.raises(ValueError, match="'q' is required"):
        calculate_forces_dict(data)
