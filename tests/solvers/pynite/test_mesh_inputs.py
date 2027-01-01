"""Mesh validation before solver dispatch, independent of PyNite."""
import numpy as np
import pytest

from digitalmodel.solvers.pynite.mesh_chain import _members, _rows


@pytest.mark.parametrize("row", [[[0, 1, 0]], [[0, True]], np.ma.array([[0, 1]], mask=[[0, 1]])])
def test_refuse_invalid_member(row):
    with pytest.raises(ValueError):
        _rows(f"Line {len(row[0])}", {"connectivity": row}, 2, "calculix")


def test_tip_receives_only_one_load():
    assert _members({"TIP": [1, 1]}, 2) == {"TIP": [1]}
