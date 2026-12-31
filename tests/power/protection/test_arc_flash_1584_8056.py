"""IEEE 1584-2018 VCB screening cases for #8056.

Public comparator for Annex D.1 and D.2 (including both operating times):
https://github.com/LiaungYip/arcflash/blob/2a4bd82c6cbbef533f6d7e8f120e212e91a4f7cf/arcflash/ieee_1584/tests/test_example_calcs.py
"""

import json
import math

import pytest

from digitalmodel.power.protection._ieee1584 import enclosure_factor, vcb_case
from digitalmodel.power.protection.arc_flash import arc_flash_incident_energy

D1 = dict(
    bolted_fault_current_ka=15,
    system_voltage_kv=4.16,
    gap_mm=104,
    electrode_config="VCB",
    working_distance_mm=914.4,
    clearing_time_s={"normal": 0.197, "reduced": 0.223},
    enclosure_size_mm=[762, 1143, 508],
)
D2 = dict(
    bolted_fault_current_ka=45,
    system_voltage_kv=0.48,
    gap_mm=32,
    electrode_config="VCB",
    working_distance_mm=609.6,
    clearing_time_s={"normal": 0.0613, "reduced": 0.319},
    enclosure_size_mm=[610, 610, 254],
)


@pytest.mark.parametrize(
    "case,cf,normal,reduced",
    [
        (D1, 1.284, (12.979, 12.152, 1606), (12.675, 13.343, 1704)),
        (D2, 1.085, (28.793, 11.585, 1029), (25.244, 53.156, 2669)),
    ],
)
def test_annex_examples(case, cf, normal, reduced):
    result = arc_flash_incident_energy(**case)
    assert result["enclosure_correction_factor"] == pytest.approx(cf, rel=1e-3)
    for key, expected in (("normal", normal), ("reduced", reduced)):
        point = result["cases"][key]
        assert (
            point["arcing_current_ka"],
            point["incident_energy_j_per_cm2"],
            point["arc_flash_boundary_mm"],
        ) == pytest.approx(expected, rel=1e-3)
    assert (
        result["governing_energy_case"]
        == result["governing_boundary_case"]
        == "reduced"
    )
    assert result["incident_energy_j_per_cm2"] == pytest.approx(reduced[1], rel=1e-3)
    assert result["incident_energy_cal_per_cm2"] == pytest.approx(
        reduced[1] / 4.184, rel=1e-3
    )
    assert result["arc_flash_boundary_mm"] == pytest.approx(reduced[2], rel=1e-3)
    assert result["arcing_current_ka"] == pytest.approx(reduced[0], rel=1e-3)
    assert "IEEE 1584-2018" in result["equation_set"]
    assert result["ppe_category"] is None and result["review"] == {}
    assert "not established" in str(result["warnings"])
    assert "Screening result" in str(result["warnings"])
    json.dumps(result, allow_nan=False)


def test_equal_time_assumption_and_hand_check():
    # D.2, normal current. E = 11.585 J/cm² at 61.3 ms. Doubling time
    # doubles E. With distance exponent 1.598, D_B = 609.6 (E/5.0208)^(1/1.598).
    result = arc_flash_incident_energy(**{**D2, "clearing_time_s": 0.1226})
    assert result["governing_energy_case"] == "normal"
    assert result["incident_energy_j_per_cm2"] == pytest.approx(23.170, rel=1e-3)
    assert result["arc_flash_boundary_mm"] == pytest.approx(
        609.6 * (23.170 / 5.0208) ** (1 / 1.598), rel=1e-3
    )
    assert "assumed" in str(result["assumptions"])
    assert "clearing" in str(result["warnings"])


def test_open_air_lee_fallback_above_15_kv():
    result = arc_flash_incident_energy(20, 34.5, 104, "VOA", 914.4, 0.1)
    assert result["incident_energy_j_per_cm2"] == pytest.approx(176.765, rel=1e-5)
    assert result["arc_flash_boundary_mm"] == pytest.approx(5425.6, rel=1e-5)
    assert result["arcing_current_ka"] is None and result["ppe_category"] is None
    assert "Lee" in result["equation_set"]
    json.dumps(result, allow_nan=False)


BAD = [None, True, False, "12", math.nan, math.inf, -math.inf, 0, -1, 10**400]


@pytest.mark.parametrize("field", D1)
@pytest.mark.parametrize("bad", BAD)
def test_bad_field(field, bad):
    with pytest.raises(ValueError, match=field):
        arc_flash_incident_energy(**{**D1, field: bad})


@pytest.mark.parametrize("bad", BAD)
def test_nested_quantities(bad):
    for i in range(3):
        dimensions = D1["enclosure_size_mm"].copy()
        dimensions[i] = bad
        with pytest.raises(ValueError, match="enclosure_size_mm"):
            arc_flash_incident_energy(**{**D1, "enclosure_size_mm": dimensions})
    for name in ("normal", "reduced"):
        times = {**D1["clearing_time_s"], name: bad}
        with pytest.raises(ValueError, match="clearing_time_s"):
            arc_flash_incident_energy(**{**D1, "clearing_time_s": times})


@pytest.mark.parametrize(
    "case,field,value",
    [
        (D2, "system_voltage_kv", math.nextafter(0.208, 0)),
        (D1, "bolted_fault_current_ka", 0.1999),
        (D1, "bolted_fault_current_ka", 65.01),
        (D2, "bolted_fault_current_ka", 0.4999),
        (D2, "bolted_fault_current_ka", 106.01),
        (D1, "gap_mm", 19.04),
        (D1, "gap_mm", 254.01),
        (D2, "gap_mm", 6.34),
        (D2, "gap_mm", 76.21),
        (D1, "electrode_config", "VCBB"),
        (D1, "electrode_config", ["VCB"]),
        (D1, "working_distance_mm", 304.99),
        (D1, "enclosure_size_mm", [415, 610, 254]),
        (D1, "enclosure_size_mm", [610, 610]),
        (D1, "clearing_time_s", {"normal": 1}),
        (D1, "clearing_time_s", {"normal": 1, "reduced": 2, "other": 3}),
    ],
)
def test_refuse_outside_model(case, field, value):
    with pytest.raises(ValueError, match=field):
        arc_flash_incident_energy(**{**case, field: value})


@pytest.mark.parametrize(
    "field,value",
    [
        ("clearing_time_s", 1e308),
        ("working_distance_mm", 1e300),
        ("clearing_time_s", 5e-324),
    ],
)
def test_refuse_unrepresentable_calculations(field, value):
    with pytest.raises(ValueError):
        arc_flash_incident_energy(**{**D1, field: value})


def test_d1_reduced_case_by_hand():
    # D.1, Eq. (D.62). Interpolate between the reduced 2.7 and 14.3 kV
    # energies and boundaries printed to 0.001 J/cm² and 1 mm respectively.
    weight = (4.16 - 2.7) / (14.3 - 2.7)
    result = arc_flash_incident_energy(**D1)
    assert result["incident_energy_j_per_cm2"] == pytest.approx(
        13.018 + weight * (15.602 - 13.018), abs=0.001
    )
    assert result["arc_flash_boundary_mm"] == pytest.approx(
        1678 + weight * (1884 - 1678), abs=0.5
    )


@pytest.mark.parametrize(
    "v,i,g,current,energy,boundary",
    [
        (0.208, 0.5, 6.35, 0.22884236, 0.01262477, 7.203574),
        (0.6, 0.5, 6.35, 0.41472277, 0.03992113, 14.805605),
        (1.0, 0.2, 19.05, 0.15923909, 0.03081502, 11.917093),
        (15.0, 0.2, 19.05, 0.18638632, 0.06230380, 18.560588),
    ],
)
def test_voltage_limits_and_interpolation(v, i, g, current, energy, boundary):
    # Public spreadsheet outputs in the same revision as the Annex examples,
    # additional_test_cases/ieee_1584_spreadsheet_results.csv. Normal current.
    result = arc_flash_incident_energy(i, v, g, "VCB", 305, 0.01, [200, 200, 100])
    normal = result["cases"]["normal"]
    assert normal["arcing_current_ka"] == pytest.approx(current, rel=1e-3)
    assert normal["incident_energy_j_per_cm2"] == pytest.approx(energy, rel=1e-3)
    assert normal["arc_flash_boundary_mm"] == pytest.approx(boundary, rel=1e-3)
    assert "below 305" in str(result["warnings"])


def test_maxima_can_come_from_different_currents():
    # Synthetic times on opposite sides of the two crossover points.
    result = arc_flash_incident_energy(
        15, 1, 50, "VCB", 600, {"normal": 1, "reduced": 1.355}, [500, 500, 500]
    )
    assert result["governing_energy_case"] == "reduced"
    assert result["governing_boundary_case"] == "normal"
    for key in ("incident_energy_j_per_cm2", "arc_flash_boundary_mm"):
        assert result[key] == max(point[key] for point in result["cases"].values())


@pytest.mark.parametrize(
    "overrides",
    [
        {"electrode_config": "VCB"},
        {"enclosure_size_mm": [500, 500, 500]},
        {"clearing_time_s": {"normal": 0.1, "reduced": 0.2}},
        {"system_voltage_kv": 15},
        {"system_voltage_kv": math.nextafter(15, math.inf)},
    ],
)
def test_no_silent_lee_substitution(overrides):
    case = {
        **D1,
        "system_voltage_kv": 34.5,
        "electrode_config": "HOA",
        "clearing_time_s": 0.1,
        "enclosure_size_mm": None,
    }
    with pytest.raises(ValueError):
        arc_flash_incident_energy(**{**case, **overrides})


def test_direct_enclosure_factor_requires_valid_geometry_and_voltage():
    # Synthetic shallow box, equivalent size = 0.03937 * 400 inches.
    box = dict(voltage=0.48, width=400, height=400, depth=200)
    assert enclosure_factor(**box) == pytest.approx(1.297461098)
    for field in box:
        for bad in (math.nan, math.inf, None, True, "", [], 0, -1):
            with pytest.raises(ValueError, match=field):
                enclosure_factor(**{**box, field: bad})
    for field, bad in [("voltage", 16), ("width", 1300), ("height", 1300)]:
        with pytest.raises(ValueError, match=field):
            enclosure_factor(**{**box, field: bad})


# D.2 normal operating point, using the unrounded enclosure factor.
POINT = dict(
    voltage=0.48,
    fault=45,
    gap=32,
    distance=609.6,
    seconds=0.0613,
    correction=enclosure_factor(0.48, 610, 610, 254),
)


def test_direct_vcb_case_rejects_invalid_operating_point():
    for field in POINT:
        for bad in (math.nan, math.inf, None, True, "", [], 0, -1):
            with pytest.raises(ValueError, match=field):
                vcb_case(**{**POINT, field: bad}, reduced=False)
    for changes, field in [
        (dict(voltage=16), "voltage"),
        (dict(fault=110), "fault"),
        (dict(gap=80), "gap"),
        (dict(distance=300), "distance"),
        (dict(distance=1e300), "distance"),
        (dict(correction=4), "correction"),
        (dict(voltage=4.16, fault=66), "fault"),
        (dict(voltage=4.16, gap=10), "gap"),
    ]:
        with pytest.raises(ValueError, match=field):
            vcb_case(**{**POINT, **changes}, reduced=False)


def test_direct_vcb_case_requires_boolean_selector():
    assert vcb_case(**POINT, reduced=False)[
        "incident_energy_j_per_cm2"
    ] == pytest.approx(11.585, rel=1e-3)
    for bad in ("False", None, [], 0, 1, math.nan):
        with pytest.raises(ValueError, match="reduced"):
            vcb_case(**POINT, reduced=bad)
