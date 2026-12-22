"""A null or omitted centre of volume takes the centre of gravity (#20).

The coordinates are arbitrary test values; only the copying rule is checked.
"""

import pytest

from digitalmodel.infrastructure.base_solvers.hydrodynamics.code_dnvrph103_hydrodynamics_circular import (
    DNVRPH103_hydrodynamics_circular,
)
from digitalmodel.infrastructure.base_solvers.hydrodynamics.code_dnvrph103_hydrodynamics_rectangular import (
    DNVRPH103_hydrodynamics_rectangular,
)

SHAPES = [DNVRPH103_hydrodynamics_circular, DNVRPH103_hydrodynamics_rectangular]
COG = {"x": -0.123, "y": 0.0, "z": 0.2096}


def export(cls, **cov):
    solver = cls()
    inputs = {"m_air": 169, "h": 0.654, "cog": dict(COG)}
    inputs.update(cov)
    solver.cfg = {"inputs": inputs}
    solver.get_x_dimensions = lambda: {"volume": 0.4}
    buoy = {}
    # Stop at the coefficient step: the centre of volume is written before it.
    with pytest.raises(KeyError):
        solver.update_6d_buoy_translational({"translational": {}}, "deep", buoy)
    return buoy


@pytest.mark.parametrize("cls", SHAPES)
@pytest.mark.parametrize("cov", [{"cov": None}, {}])
def test_null_or_omitted_cov_takes_cog(cls, cov):
    buoy = export(cls, **cov)
    assert buoy["CentreOfVolume"] == [-0.123, 0.0, 0.2096]
    assert buoy["CentreOfVolume"] == buoy["CentreOfMass"]
    assert buoy["CentreOfVolume"] is not buoy["CentreOfMass"]


@pytest.mark.parametrize("cls", SHAPES)
def test_supplied_cov_is_kept(cls):
    buoy = export(cls, cov={"x": 0, "y": 0, "z": 0})
    assert buoy["CentreOfVolume"] == [0, 0, 0]
    assert buoy["CentreOfMass"] == [-0.123, 0.0, 0.2096]


@pytest.mark.parametrize("cls", SHAPES)
@pytest.mark.parametrize("cov, missing", [
    ({"x": 0, "y": 0}, "['z']"),
    ({"x": None, "y": 0, "z": 0}, "['x']"),
    ({}, "['x', 'y', 'z']"),
])
def test_partial_cov_is_refused(cls, cov, missing):
    solver = cls()
    solver.cfg = {"inputs": {"m_air": 169, "h": 0.654, "cog": dict(COG), "cov": cov}}
    solver.get_x_dimensions = lambda: {"volume": 0.4}
    with pytest.raises(ValueError, match=missing.replace("[", r"\[").replace("]", r"\]")):
        solver.update_6d_buoy_translational({"translational": {}}, "deep", {})
