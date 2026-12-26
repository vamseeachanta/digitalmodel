# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Issue #6384: input domain of the DNV collapse routes.

Booleans are not real inputs: True was read as 1.0 (100 % ovality, D = 1 m).
Poisson's ratio is held to -1 < nu <= 0.5, the range of the sibling
``api_elastic_collapse_pressure``; only nu**2 entered, so 0.9 and -0.9 gave
the same p_c. Inputs are synthetic; X65 is the library grade (SMYS 450 MPa).
"""

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.pipeline_pressure import (
    MATERIAL_LIBRARY,
    dnv_collapse_pressure,
    dnv_external_collapse_check,
)

X65 = MATERIAL_LIBRARY["X65"]
D, T = 0.3239, 0.016195


@pytest.mark.parametrize("name", ["D", "t", "f_0", "E", "nu", "alpha_fab", "temp_derating"])
@pytest.mark.parametrize("flag", [True, False, np.bool_(True)])
def test_collapse_refuses_booleans(name, flag):
    inputs = dict(D=D, t=T, mat=X65, f_0=0.005)
    inputs[name] = flag
    with pytest.raises(TypeError):
        dnv_collapse_pressure(**inputs)


@pytest.mark.parametrize("name", ["D", "t", "f_0", "nu"])
@pytest.mark.parametrize("bad", [None, "0.3", [0.3]])
def test_collapse_refuses_non_numbers(name, bad):
    inputs = dict(D=D, t=T, mat=X65)
    inputs[name] = bad
    with pytest.raises(TypeError):
        dnv_collapse_pressure(**inputs)


@pytest.mark.parametrize("name", ["D", "t", "f_0", "E", "nu"])
def test_external_check_refuses_booleans(name):
    inputs = dict(depth=1000.0, D=D, t=T, mat=X65)
    inputs[name] = True
    with pytest.raises(TypeError):
        dnv_external_collapse_check(**inputs)


@pytest.mark.parametrize("nu", [0.5000001, 0.9, -1.0, 1.0, float("nan")])
def test_collapse_refuses_nu_outside_isotropic_range(nu):
    with pytest.raises(ValueError):
        dnv_collapse_pressure(D, T, X65, f_0=0.005, nu=nu)
    with pytest.raises(ValueError):
        dnv_external_collapse_check(1000.0, D, T, X65, nu=nu)


@pytest.mark.parametrize("nu", [0.5, -0.9, 0.0])
def test_collapse_accepts_nu_in_range(nu):
    assert dnv_collapse_pressure(D, T, X65, f_0=0.005, nu=nu) > 0.0


def test_numpy_scalars_match_python_floats():
    expected = dnv_collapse_pressure(1.0, 0.05, X65, f_0=0.005, E=207000.0, nu=0.3)
    got = dnv_collapse_pressure(
        np.int32(1), np.float64(0.05), X65,
        f_0=np.float64(0.005), E=np.int64(207000), nu=np.float64(0.3),
    )
    assert got == expected
    assert isinstance(got, float)
