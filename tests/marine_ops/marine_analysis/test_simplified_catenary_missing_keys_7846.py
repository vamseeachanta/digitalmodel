"""Missing dictionary keys are refused with ValueError naming the key (#7846, F1).

The docstrings of solve_catenary_dict and calculate_forces_dict promise
ValueError for invalid input; before the fix a missing key escaped as KeyError.
"""
import pytest

from digitalmodel.marine_ops.marine_analysis.catenary.simplified import (
    calculate_forces_dict,
    solve_catenary_dict,
)


@pytest.mark.parametrize(
    ("data", "missing"),
    [
        ({"F": 1.0e5, "d": 100.0}, "'w'"),
        ({"F": 1.0e5, "w": 500.0}, "'d'"),
        ({"q": 30.0}, "'d'"),
        ({"angle_from_vertical_deg": 30.0}, "'d'"),
    ],
)
def test_solve_catenary_dict_names_missing_key(data, missing):
    with pytest.raises(ValueError, match=missing):
        solve_catenary_dict(dict(data))


@pytest.mark.parametrize(
    ("data", "missing"),
    [
        ({"S": 100.0, "q": 30.0}, "'weightPerUnitLength'"),
        ({"weightPerUnitLength": 50.0, "q": 30.0}, "'S'"),
        ({"weightPerUnitLength": 50.0, "S": 100.0}, "'q'"),
        ({"weightPerUnitLength": 50.0, "S": 100.0, "q_reference_axis": "vertical"}, "'q'"),
    ],
)
def test_calculate_forces_dict_names_missing_key(data, missing):
    with pytest.raises(ValueError, match=missing):
        calculate_forces_dict(dict(data))


def test_complete_inputs_unchanged():
    assert solve_catenary_dict({"F": 1.0e5, "w": 500.0, "d": 100.0})["THorizontal"] == 5.0e4
    assert calculate_forces_dict({"weightPerUnitLength": 50.0, "S": 100.0, "q": 30.0})["Fv"] == 5000.0
