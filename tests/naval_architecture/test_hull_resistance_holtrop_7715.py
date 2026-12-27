# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Speed sweep shaped for the Deckhand tool hull_resistance_holtrop (issue 7715).

Comparator: H82, J. Holtrop and G.G.J. Mennen, "An approximate power prediction
method", International Shipbuilding Progress 29 (335), 1982, numerical example
p. 170: displacement 37 500 m^3, L 205 m, B 32 m, T 10 m, 25 kn,
S 7381.45 m^2, 1+k1 1.156, RF 869.63 kN, RAPP 8.83 kN, RW 557.11 kN,
RB 0.049 kN, RTR 0, Rtotal 1793.26 kN, PE 23 063 kW.
"""

import inspect
import math

import pytest

from digitalmodel.naval_architecture import holtrop_mennen as hm

H82_SHIP = {
    "length_waterline_m": 205.0,
    "beam_m": 32.0,
    "draft_m": 10.0,
    "draft_forward_m": 10.0,
    "displacement_volume_m3": 37500.0,
    "midship_coefficient": 0.98,
    "waterplane_coefficient": 0.75,
    "lcb_percent_lwl_forward": -0.75,
    "stern_shape_cstern": 10,
    "bulb_transverse_area_m2": 20.0,
    "bulb_centre_height_m": 4.0,
    "transom_area_m2": 16.0,
    "appendage_areas_m2": [50.0],
    "appendage_form_factors": [1.5],
}


def _sweep(speeds, **overrides):
    return hm.hull_resistance_holtrop(**{**H82_SHIP, **overrides}, speeds_knots=speeds)


def test_published_example_at_25_knots():
    result = _sweep([25.0])
    row = result["rows"][0]
    assert result["derived"]["wetted_surface_m2"] == pytest.approx(7381.45, rel=1e-5)
    assert result["derived"]["form_factor_1_plus_k1"] == pytest.approx(1.156, abs=5e-4)
    assert row["status"] == "computed"
    assert row["rf_n"] == pytest.approx(869.63e3, rel=1e-3)
    assert row["rapp_n"] == pytest.approx(8.83e3, rel=1e-3)
    assert row["rw_n"] == pytest.approx(557.11e3, rel=1e-3)
    assert row["rb_n"] == pytest.approx(49.0, abs=0.5)
    assert row["rtr_n"] == 0.0
    assert row["rt_n"] == pytest.approx(1793.26e3, rel=1e-3)
    assert row["pe_kw"] == pytest.approx(23063.0, rel=1e-3)
    assert row["froude_number"] == pytest.approx(
        25.0 * 1852.0 / 3600.0 / math.sqrt(9.80665 * 205.0), rel=1e-12
    )


def test_sweep_keeps_order_and_total_matches_component_function():
    speeds = [15.0, 20.0, 25.0]
    rows = _sweep(speeds)["rows"]
    assert [r["speed_knots"] for r in rows] == speeds
    totals = [r["rt_n"] for r in rows]
    assert totals == sorted(totals)
    legacy = {
        "lwl": 205.0, "beam": 32.0, "draft": 10.0,
        "cb": 37500.0 / (205.0 * 32.0 * 10.0), "cm": 0.98, "cwp": 0.75,
        "cp": 37500.0 / (205.0 * 32.0 * 10.0 * 0.98), "lcb_pct": -0.75,
        "cstern": 10, "abt": 20.0, "tf": 10.0, "hb": 4.0, "at": 16.0,
        "appendage_areas": [50.0], "appendage_factors": [1.5],
    }
    for row in rows:
        assert row["rt_n"] == pytest.approx(
            hm.total_resistance(**legacy, speed_ms=row["speed_m_s"]), rel=1e-12
        )


def test_speed_above_method_froude_limit_is_not_established_not_raised():
    # Fn = 0.4 on L = 205 m is 17.94 m/s = 34.9 kn.
    rows = _sweep([25.0, 36.0])["rows"]
    assert rows[0]["status"] == "computed"
    assert rows[1]["status"] == "not established"
    assert rows[1]["rt_n"] is None and rows[1]["pe_kw"] is None
    assert "0.4" in rows[1]["reason"]


def test_range_flags_are_returned_as_warnings():
    result = _sweep([15.0], beam_m=20.0)  # L/B = 10.25 > 9.5
    assert any("L/B" in w for w in result["warnings"])
    assert not _sweep([15.0])["warnings"]


def test_derived_coefficients_and_references():
    result = _sweep([25.0])
    assert result["derived"]["block_coefficient"] == pytest.approx(
        37500.0 / (205.0 * 32.0 * 10.0), rel=1e-12
    )
    assert result["derived"]["prismatic_coefficient"] == pytest.approx(
        37500.0 / (205.0 * 32.0 * 10.0 * 0.98), rel=1e-12
    )
    assert any("1982" in ref for ref in result["references"])


@pytest.mark.parametrize("bad", [{"speeds": []}, {"speeds": [-1.0]}, {"speeds": [float("nan")]}])
def test_invalid_speeds_are_refused(bad):
    with pytest.raises(ValueError):
        _sweep(bad["speeds"])


def test_signature_is_keyword_only_for_the_tool():
    params = inspect.signature(hm.hull_resistance_holtrop).parameters
    assert all(p.kind is inspect.Parameter.KEYWORD_ONLY for p in params.values())
    assert set(H82_SHIP) | {"speeds_knots"} == set(params)


def test_appendage_friction_cannot_be_zeroed():
    with pytest.raises(ValueError, match="appendage"):
        _sweep([25], appendage_areas_m2=[250], appendage_form_factors=[0])
    row = _sweep([25], appendage_areas_m2=[250], appendage_form_factors=[1])["rows"][0]
    # H82 p. 167, q * area * CF for k2 = 0.
    assert row["rapp_n"] == pytest.approx(29456, abs=1)
