"""Follow-up to #7228 (thermal report revision B, after-merge read).

Before the fix, hx_effectiveness = 1.0 passed the input check, and whenever
e C_min/C_gas + UA/(2 C_gas) >= 1 the network returned a cold aisle below the
sea that cools it: e = 1.0 gave 9.903 C, q_it_w = 5e3 gave 8.539 C and
h_internal = 100 gave 9.695 C, all with a 10 C sea. Booleans read as numbers
(hx_effectiveness=True as 1.0), a cap depth of 1e-9 m raised a math domain
error, and a missing seawater property raised KeyError.
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.thermal.natick import NatickNetwork, Vessel, h_external_axial, spheroid_cap_area, SW

OVERCOOL = "over-cools the gas"
NETWORK_FIELDS = ("q_it_w", "t_sw_c", "server_rise_k", "hx_effectiveness", "sw_rise_k",
                  "h_internal", "current_m_s")
VESSEL_FIELDS = ("length", "diameter", "cap_length", "wall_t", "k_steel")
NOT_REAL = [True, np.bool_(True), np.ma.masked, None, datetime.timedelta(seconds=1),
            datetime.datetime(2026, 1, 1), np.timedelta64(1, "s"), 1 + 0j, "1.0"]


@pytest.mark.parametrize("kw", [{"hx_effectiveness": 1.0}, {"hx_effectiveness": 0.995},
                                {"q_it_w": 5e3}, {"h_internal": 100.0}, {"h_internal": 1e6}])
def test_network_refuses_cold_aisle_below_sea(kw):
    with pytest.raises(ValueError, match=OVERCOOL):
        NatickNetwork(**kw).solve()


# Defaults: UA = 327.66990 W/K, C_gas = 20,000 W/K. Thresholds e = 1 - UA/(2 C_gas) = 0.991808,
# q_it_w = UA * 12 / (2 * 0.2) = 9,830.1 W, h_internal = 84.05 W/(m2 K).
@pytest.mark.parametrize("kw", [{"hx_effectiveness": 0.9918}, {"q_it_w": 9831.0},
                                {"h_internal": 84.0}, {"h_internal": 10.0}])
def test_network_just_inside_threshold_stays_above_sea(kw):
    assert NatickNetwork(**kw).solve()["t_cold_aisle_c"] > 10.0


@pytest.mark.parametrize("kw", [{"hx_effectiveness": 0.9919}, {"q_it_w": 9829.0},
                                {"h_internal": 84.1}])
def test_network_just_past_threshold_is_refused(kw):
    with pytest.raises(ValueError, match=OVERCOOL):
        NatickNetwork(**kw).solve()


def test_effectiveness_one_allowed_when_seawater_side_is_c_min():
    # sw_rise_k = 24 gives C_sw = 10,000 < C_gas = 20,000, so phi = 0.5 + UA/40,000 < 1.
    assert NatickNetwork(hx_effectiveness=1.0, sw_rise_k=24.0).solve()["t_cold_aisle_c"] > 10.0


@pytest.mark.parametrize("e", [0.5, 0.9, 0.99, 1.0])
@pytest.mark.parametrize("q", [1e3, 1e4, 1e5, 240e3])
@pytest.mark.parametrize("h", [1.0, 30.0, 100.0])
def test_network_never_returns_cold_aisle_at_or_below_sea(e, q, h):
    try:
        r = NatickNetwork(hx_effectiveness=e, q_it_w=q, h_internal=h).solve()
    except ValueError as exc:
        assert OVERCOOL in str(exc)
    else:
        assert r["t_cold_aisle_c"] > 10.0


@pytest.mark.parametrize("field", NETWORK_FIELDS)
@pytest.mark.parametrize("bad", NOT_REAL, ids=repr)
def test_network_refuses_non_real_input(field, bad):
    with pytest.raises(TypeError, match=field):
        NatickNetwork(**{field: bad}).solve()


@pytest.mark.parametrize("field", VESSEL_FIELDS)
@pytest.mark.parametrize("bad", NOT_REAL, ids=repr)
def test_vessel_refuses_non_real_input(field, bad):
    with pytest.raises(TypeError, match=field):
        Vessel(**{field: bad}).area


@pytest.mark.parametrize("bad", NOT_REAL, ids=repr)
def test_cap_and_h_refuse_non_real_input(bad):
    with pytest.raises(TypeError, match="cap semi-axis"):
        spheroid_cap_area(bad, 1.4)
    with pytest.raises(TypeError, match="cap radius"):
        spheroid_cap_area(1.0, bad)
    with pytest.raises(TypeError, match="current"):
        h_external_axial(bad, 12.2)


def test_network_refuses_a_non_vessel():
    with pytest.raises(TypeError, match="vessel"):
        NatickNetwork(vessel="12.2 m").solve()


def test_numpy_integer_inputs_match_python_numbers():
    a = NatickNetwork(q_it_w=np.int64(240000), server_rise_k=np.int32(12), t_sw_c=np.int16(10),
                      vessel=Vessel(length=np.int64(12), diameter=np.int64(3))).solve()
    b = NatickNetwork(q_it_w=240000.0, server_rise_k=12.0, t_sw_c=10.0,
                      vessel=Vessel(length=12.0, diameter=3.0)).solve()
    assert a["t_cold_aisle_c"] == b["t_cold_aisle_c"]
    assert type(a["inputs"]["q_it_w"]) is float


@pytest.mark.parametrize("a", [1e-9, 1e-12, 5e-324])
def test_shallow_cap_tends_to_flat_disc(a):
    # a/b below about 1e-8 made e round to 1 and atanh(1) failed; the limit is pi b^2.
    assert spheroid_cap_area(a, 1.4) == pytest.approx(math.pi * 1.4**2, rel=1e-14)


def test_cap_area_out_of_float_range_is_refused():
    with pytest.raises(ValueError, match="cap radius"):
        spheroid_cap_area(1e200, 2e200)
    with pytest.raises(ValueError, match="cap radius"):
        spheroid_cap_area(1e-200, 2e-200)


def test_h_refuses_missing_seawater_property():
    with pytest.raises(ValueError, match="cp"):
        h_external_axial(0.5, 12.2, {k: v for k, v in SW.items() if k != "cp"})
    with pytest.raises(ValueError, match="seawater mu"):
        h_external_axial(0.5, 12.2, {**SW, "mu": math.nan})


def test_h_refuses_overflowing_result():
    with pytest.raises(ValueError, match="external h"):
        h_external_axial(1e308, 12.2)
