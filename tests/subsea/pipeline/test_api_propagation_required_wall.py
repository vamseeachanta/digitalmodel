"""Limit wall for the API RP 1111 propagating buckle check (aceengineer-website#1007).

The check of ``api_propagating_buckle_check`` is ``p_water < f_p p_p`` with
``p_p = 24 SMYS (t/D)^2.4`` (API RP 1111 2009, 4.3.2.3.2, Eq. (18)) and
``f_p = 0.80``. Equality solves to ``t = D (p_water / (0.80 x 24 SMYS))^(1/2.4)``.
The check passes only strictly above this wall, since Eq. (18) includes
equality in the arrestor condition.

Hand case: D 0.3239 m, SMYS 450 MPa, 1000 m of 1025 kg/m3 seawater at
g 9.81 m/s2: p_water = 10.05525 MPa, t = 0.3239 x (10.05525 / 8640)^(1/2.4)
= 0.0194026293 m (D/t 16.69), p_p = 12.5691 MPa and 0.80 p_p = p_water.
"""

import math

import pytest

from digitalmodel.subsea.pipeline.pipeline_pressure import (
    api_propagating_buckle_check,
    api_propagation_required_wall,
)

D = 0.3239
SMYS = 450.0


def test_hand_case():
    res = api_propagation_required_wall(1000.0, D, SMYS)
    assert res["p_water"] == pytest.approx(10.05525, rel=1e-12)
    assert res["t_limit"] == pytest.approx(0.0194026293, rel=1e-8)
    assert res["p_p"] == pytest.approx(12.5690625, rel=1e-9)
    assert res["D_over_t"] == pytest.approx(16.6936, rel=1e-5)


def test_wall_above_the_limit_passes_the_check_and_the_limit_itself_fails():
    t = api_propagation_required_wall(1500.0, D, SMYS)["t_limit"]
    assert not api_propagating_buckle_check(1500.0, D, t, SMYS)["pass"]
    assert api_propagating_buckle_check(1500.0, D, t * 1.0001, SMYS)["pass"]
    assert not api_propagating_buckle_check(1500.0, D, t * 0.9999, SMYS)["pass"]


def test_corrosion_allowance_is_added():
    res = api_propagation_required_wall(1000.0, D, SMYS, t_corr=0.003)
    assert res["nominal_wall_limit"] == pytest.approx(0.0194026293 + 0.003, rel=1e-8)


def test_collapse_flag_is_carried():
    # Very deep water on a low grade needs a thick wall, D/t near 5, where
    # Eq. (18) exceeds the collapse pressure (issue #6357).
    with pytest.warns(Warning):
        res = api_propagation_required_wall(12000.0, D, 245.0)
    assert res["p_p_above_collapse"] is True
    assert res["validity"] != "in_range"
    assert api_propagation_required_wall(1000.0, D, SMYS)["validity"] == "in_range"


@pytest.mark.parametrize("depth", [0.0, -5.0, math.nan, math.inf])
def test_no_water_pressure_is_refused(depth):
    with pytest.raises(ValueError, match="depth"):
        api_propagation_required_wall(depth, D, SMYS)


@pytest.mark.parametrize(
    "kwargs, name",
    [({"D": 0.0}, "D"), ({"SMYS": -1.0}, "SMYS"), ({"t_corr": -0.001}, "t_corr")],
)
def test_bad_inputs_are_refused(kwargs, name):
    args = {"depth": 1000.0, "D": D, "SMYS": SMYS, **kwargs}
    with pytest.raises(ValueError, match=name):
        api_propagation_required_wall(**args)


def test_wall_at_half_the_diameter_is_refused():
    with pytest.raises(ValueError, match="D/2"):
        api_propagation_required_wall(200000.0, D, SMYS)
