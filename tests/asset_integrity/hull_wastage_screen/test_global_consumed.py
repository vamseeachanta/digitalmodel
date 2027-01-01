"""Fully consumed section members and input domains of global_screen (#7457 after-merge read).

Section (synthetic, the report's revision E shape): depth 2 m; bottom strake
2.0 m wide at z = 0, deck strake 1.0 m wide at z = 2 m, one vertical web 1.0 m
deep centred at z = 1 m. Every element is 12 mm as built with 1 mm voluntary
addition and 3 mm corrosion addition, so gross offered = 12 - 1 = 11 mm
(CSR Pt 1 Ch 3 Sec 2 [1.2.2]). A reading equal to its uncertainty gives a lower
bound max(0, m - u) = 0 mm: the member is fully consumed and the section is
RENEW (CSR Pt 1 Ch 13 Sec 2 [2.2.2]; the report's method text).
"""
import datetime
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.hull_wastage_screen.screen import assess, number

MEMBERS = [("bottom", "bottom", "horizontal", 2.0, 0.0),
           ("deck", "deck", "horizontal", 1.0, 2.0),
           ("web", "neutral_axis", "vertical", 1.0, 1.0)]


def section(measured=10.5, uncertainty=0.2):
    return {
        "rule_family": "csr",
        "limits": {"reserve_mm": 0.5, "source": "Synthetic selected limits"},
        "elements": [{"id": key, "as_built_mm": 12., "corrosion_mm": 3., "voluntary_mm": 1.,
                      "measured_mm": measured, "uncertainty_mm": uncertainty}
                     for key, *_ in MEMBERS],
        "global": {
            "complete_section": True, "depth_m": 2., "modulus_fraction": .9,
            "na_corrosion_fraction": .5, "age_years": 15., "special_survey": True,
            "source": "Synthetic section",
            "members": [{"element_id": key, "zone": zone, "orientation": orientation,
                         "span_m": span, "z_m": z, "gross_offered_mm": 11.}
                        for key, zone, orientation, span, z in MEMBERS]},
    }


@pytest.mark.parametrize("measured", [0.2, 0.1, 0.0])
def test_every_member_consumed_gives_renew(measured):
    """Lower bound max(0, measured - 0.2) = 0 mm for every member."""
    result = assess(section(measured))
    check = result["checks"]["global"]
    assert check["status"] == "RENEW"
    assert check["reason"] == "Section contains a fully consumed member"
    assert check["consumed_members"] == ["bottom", "deck", "web"]
    assert result["status"] == "RENEW"
    assert "global" in result["governing"]


def test_only_the_web_consumed_gives_renew():
    """Web 0.1 - 0.2 -> 0 mm; the strakes stay at 10.5 - 0.2 = 10.3 mm."""
    data = section()
    data["elements"][2]["measured_mm"] = 0.1
    check = assess(data)["checks"]["global"]
    assert check["status"] == "RENEW"
    assert check["consumed_members"] == ["web"]
    assert check["age_applicability"]["applicable"] is True


def test_consumed_member_keeps_geometry_and_zone_checks():
    data = section(0.2)
    data["global"]["members"][1]["z_m"] = 1.5  # deck strake below 0.9D = 1.8 m
    with pytest.raises(ValueError, match="deck zone must match"):
        assess(data)
    data = section(0.2)
    data["global"]["members"] = data["global"]["members"][:2]
    assert assess(data)["checks"]["global"]["status"] == "NOT_EVALUATED"


def test_intact_section_numbers_unchanged():
    """Lower bound 10.3 mm: I ratio (10.3/11) * 0.03025 + ... -> 0.936362; web area 0.0103 m2."""
    check = assess(section())["checks"]["global"]
    assert check["status"] == "ACCEPT"
    assert check["modulus_ratios"]["sm_deck_m3"] == pytest.approx(0.9363624045, rel=1e-9)
    assert check["na_area_m2"] == pytest.approx(0.0103)
    assert check["na_required_m2"] == pytest.approx(0.0095)


@pytest.mark.parametrize("value", [
    np.timedelta64(5), np.timedelta64(5, "D"), np.datetime64("2020-01-01"),
    datetime.timedelta(days=1), datetime.datetime(2020, 1, 1), np.ma.masked,
    np.ma.array(5.0, mask=True), 1 + 0j, np.complex128(5), np.bool_(True), True, None,
    float("nan"), np.float64("inf"), "5", "", [5.0],
])
def test_number_refuses_non_real_scalars(value):
    with pytest.raises(ValueError, match="k must be a finite number|k must be nonnegative"):
        number({"k": value}, "k")


@pytest.mark.parametrize("value", [np.int64(5), np.int32(5), np.uint8(5), np.float32(5.),
                                   Decimal("5"), np.array(5.0)])
def test_number_accepts_real_scalars(value):
    result = number({"k": value}, "k", positive=True)
    assert result == 5.0 and type(result) is float


@pytest.mark.parametrize("field", ["span_m", "z_m", "gross_offered_mm"])
@pytest.mark.parametrize("value", [np.timedelta64(1), np.bool_(True), float("nan"), None])
def test_member_numbers_refused(field, value):
    data = section()
    data["global"]["members"][2][field] = value
    with pytest.raises(ValueError, match=field):
        assess(data)


@pytest.mark.parametrize("field", ["span_m", "z_m", "gross_offered_mm", "orientation", "zone"])
def test_missing_member_field_refused(field):
    data = section(0.2)
    for member in data["global"]["members"]:
        del member[field]
    with pytest.raises(ValueError):
        assess(data)


@pytest.mark.parametrize("key", ["depth_m", "modulus_fraction", "na_corrosion_fraction",
                                 "age_years"])
@pytest.mark.parametrize("value", [np.timedelta64(1), float("nan"), "1"])
def test_section_numbers_refused_even_when_consumed(key, value):
    data = section(0.2)
    data["global"][key] = value
    with pytest.raises(ValueError, match=key):
        assess(data)


def test_unhashable_zone_is_a_value_error():
    data = section()
    data["global"]["members"][0]["zone"] = ["bottom"]
    with pytest.raises(ValueError, match="unknown section zone"):
        assess(data)


def test_numpy_integer_geometry_matches_float_geometry():
    data = section()
    for member in data["global"]["members"]:
        member["z_m"] = np.int64(member["z_m"])
        member["span_m"] = np.int32(member["span_m"])
    assert assess(data)["checks"]["global"] == assess(section())["checks"]["global"]


def test_buckling_echo_is_the_checked_float():
    data = section()
    data["buckling"] = {"source": "Synthetic", "element_id": "deck", "gamma_m": np.array(1.15),
                        "sigma_x_mpa": np.array(50.0), "sigma_y_mpa": 10., "tau_mpa": 0.}
    check = assess(data)["checks"]["buckling"]
    assert check["status"] == "NOT_EVALUATED"
    assert type(check["sigma_x_mpa"]) is float and check["sigma_x_mpa"] == 50.0
    assert type(check["gamma_m"]) is float and check["gamma_m"] == 1.15
