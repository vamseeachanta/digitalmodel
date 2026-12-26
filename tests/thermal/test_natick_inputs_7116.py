"""Issue #7116 (thermal report revision B): natick refuses impossible inputs.

Before the fix, an effectiveness of 1.5 gave a cold aisle of 5.98 C below a
10 C sea, a negative cap length gave a positive cap area, and a vessel
shorter than its two end caps shrank the hull area through a negative
cylinder length.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.thermal.natick import NatickNetwork, Vessel, spheroid_cap_area

NAN, INF = math.nan, math.inf


@pytest.mark.parametrize("a", [NAN, INF, 0.0, -1.0])
def test_cap_area_refuses_bad_semi_axis(a):
    with pytest.raises(ValueError, match="cap semi-axis"):
        spheroid_cap_area(a, 1.4)


@pytest.mark.parametrize("b", [NAN, -1.4, 0.0, 0.5])
def test_cap_area_refuses_bad_radius(b):
    with pytest.raises(ValueError, match="cap radius"):
        spheroid_cap_area(0.5, b)


@pytest.mark.parametrize(
    "field, value",
    [("length", NAN), ("length", 1.5), ("diameter", 0.0), ("cap_length", -1.0),
     ("wall_t", -0.025), ("k_steel", 0.0)],
)
def test_vessel_area_refuses_impossible_geometry(field, value):
    with pytest.raises(ValueError, match=field):
        Vessel(**{field: value}).area


@pytest.mark.parametrize(
    "field, value",
    [("hx_effectiveness", 1.5), ("hx_effectiveness", 0.0), ("hx_effectiveness", NAN),
     ("h_internal", NAN), ("h_internal", 0.0), ("server_rise_k", 0.0),
     ("sw_rise_k", -1.0), ("q_it_w", 0.0), ("t_sw_c", NAN)],
)
def test_network_refuses_impossible_inputs(field, value):
    with pytest.raises(ValueError, match=field):
        NatickNetwork(**{field: value}).solve()


def test_default_network_cold_aisle_stays_above_sea():
    r = NatickNetwork().solve()
    assert r["t_cold_aisle_c"] > 10.0
