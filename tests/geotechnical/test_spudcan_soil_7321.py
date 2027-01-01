"""Spudcan clay profiles resolved from the geotechnical database (#7321)."""

from __future__ import annotations

import math

import pytest

from digitalmodel.geotechnical.spudcan import LayeredProfile, Spudcan, penetration_curve
from digitalmodel.geotechnical.spudcan_soil import SpudcanSoilError, spudcan_clay_profile

# Caller input for these tests only; not a sourced value of the module.
GAMMA_W = 10.0
GAMMA_W_SOURCE = "test input"


def _onsoy(bottom_m: float = 5.0) -> dict:
    return spudcan_clay_profile("onsoy_soft_clay_unit_ii", bottom_m=bottom_m,
                                water_unit_weight_kn_m3=GAMMA_W,
                                water_unit_weight_source=GAMMA_W_SOURCE)


def test_onsoy_clay_layer_takes_su_and_unit_weight_from_database_rows():
    result = _onsoy()
    profile = result["profile"]
    assert isinstance(profile, LayeredProfile)
    (layer,) = profile.layers
    # Gundersen et al. (2019), AIMS Geosciences 5(3): Eq 9a (su 15.8 kPa, row P11)
    # and Sec 4.2 (total unit weight 16.2 kN/m3, row P02).
    assert (layer.kind, layer.top_m, layer.bottom_m) == ("clay", 0.0, 5.0)
    assert layer.su_kpa == pytest.approx(15.8)
    assert layer.submerged_weight_kn_m3 == pytest.approx(16.2 - GAMMA_W)
    assert result["provenance"]["su_kpa"]["row_id"] == "P11"
    assert result["provenance"]["su_kpa"]["depth_range"] == "2-5 m"
    assert result["provenance"]["water_unit_weight_kn_m3"]["source"] == GAMMA_W_SOURCE
    assert "su_above_2_m" in result["gaps"]


def test_worked_curve_matches_hand_value_on_the_database_profile():
    profile = _onsoy()["profile"]
    spudcan = Spudcan(diameter_m=10.0)
    curve = penetration_curve(profile, spudcan, [1.0, 3.0, 5.0])
    point = {round(p.depth_m, 9): p.load_kn for p in curve.points}
    # Hu 2015 Eq 5 uniform clay q = 6.34 su, plus overburden gamma' z at the bearing plane.
    area = math.pi / 4 * 10.0**2
    assert point[3.0] == pytest.approx(area * (6.34 * 15.8 + (16.2 - GAMMA_W) * 3.0))
    assert curve.punch_through_flag is None


def test_layer_below_the_su_row_is_refused_as_not_established():
    with pytest.raises(SpudcanSoilError, match="not established.*5"):
        _onsoy(bottom_m=6.0)


@pytest.mark.parametrize("soil_id, reason", [
    ("gom_generic_nc_clay", "not established"),
    ("oysand_sandy_silt", "undrained clay"),
    ("unknown_soil", "unknown soil profile"),
])
def test_profiles_the_layered_model_cannot_use_are_refused(soil_id, reason):
    with pytest.raises(SpudcanSoilError, match=reason):
        spudcan_clay_profile(soil_id, bottom_m=3.0, water_unit_weight_kn_m3=GAMMA_W,
                             water_unit_weight_source=GAMMA_W_SOURCE)


@pytest.mark.parametrize("bottom", [0.0, -1.0, math.nan, math.inf, True, "5"])
def test_bad_layer_bottom_is_refused(bottom):
    with pytest.raises(SpudcanSoilError, match="bottom_m"):
        _onsoy(bottom_m=bottom)
