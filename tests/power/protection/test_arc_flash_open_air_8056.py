"""IEEE 1584-2018 open-air VOA and HOA screening cases for #8056.

Expected values are outputs of the IEEE 1584 spreadsheet calculator, published in
https://github.com/LiaungYip/arcflash/blob/2a4bd82c6cbbef533f6d7e8f120e212e91a4f7cf/arcflash/ieee_1584/additional_test_cases/ieee_1584_spreadsheet_results.csv
Rows at 20 kA, 609.6 mm and 100 ms. Each tuple is arcing current [kA],
incident energy [J/cm²] and boundary [mm], normal then reduced current.
"""

import json
import math

import numpy as np
import pytest

from digitalmodel.power.protection._ieee1584 import arc_case
from digitalmodel.power.protection.arc_flash import arc_flash_incident_energy

SHEET = [
    ("VOA", 0.208, 25, (7.37774, 2.45917, 389.998), (6.30411, 2.10230, 353.550)),
    ("VOA", 0.4, 25, (12.1341, 4.03856, 531.961), (10.5938, 3.52735, 488.762)),
    ("VOA", 0.6, 25, (15.0628, 5.01005, 608.783), (13.4062, 4.46061, 566.100)),
    ("HOA", 0.208, 25, (5.87806, 4.14921, 553.902), (4.95381, 3.47295, 506.530)),
    ("HOA", 0.4, 25, (10.1797, 7.34527, 738.036), (8.71604, 6.25019, 680.525)),
    ("HOA", 0.6, 25, (13.2712, 9.67808, 847.753), (11.5333, 8.36360, 787.793)),
    ("VOA", 0.601, 104, (11.6584, 7.20051, 763.915), (10.3771, 5.42919, 640.141)),
    ("VOA", 1.0, 104, (13.2966, 7.63554, 798.111), (12.2003, 7.53203, 786.919)),
    ("VOA", 10.0, 104, (16.8089, 11.7502, 1058.03), (16.5247, 12.0465, 1076.13)),
    ("VOA", 15.0, 104, (17.0450, 13.7438, 1176.20), (16.7280, 13.9759, 1188.93)),
    ("HOA", 0.601, 104, (9.43289, 14.6490, 1044.28), (8.19819, 13.1063, 987.473)),
    ("HOA", 1.0, 104, (11.9119, 18.4298, 1252.44), (10.6181, 18.2744, 1247.76)),
    ("HOA", 10.0, 104, (17.4198, 31.5398, 1872.26), (16.8498, 29.4536, 1797.73)),
    ("HOA", 15.0, 104, (17.8941, 35.1214, 2007.55), (17.3148, 31.4056, 1874.11)),
]
KEYS = ("arcing_current_ka", "incident_energy_j_per_cm2", "arc_flash_boundary_mm")


@pytest.mark.parametrize("config,kv,gap,normal,reduced", SHEET)
def test_open_air_matches_ieee_spreadsheet(config, kv, gap, normal, reduced):
    result = arc_flash_incident_energy(20, kv, gap, config, 609.6, 0.1)
    for name, expected in (("normal", normal), ("reduced", reduced)):
        point = result["cases"][name]
        assert tuple(point[k] for k in KEYS) == pytest.approx(expected, rel=1e-3)
    assert result["enclosure_correction_factor"] == 1
    assert result["within_ieee_1584_voltage_range"] is True
    assert result["equation_set"].startswith(f"IEEE 1584-2018 {config} ")
    assert result["ppe_category"] is None and result["review"] == {}
    json.dumps(result, allow_nan=False)


@pytest.mark.parametrize(
    "kv,row",
    [
        (15, 13),
        (math.nextafter(15, math.inf), 13),
        (math.nextafter(15, 0), 13),
        (math.nextafter(0.208, 0), 3),
        (math.nextafter(0.6, math.inf), 2),
        (0.005 + 0.203, 3),
    ],
)
def test_voltage_on_range_edge_counts_as_on_it(kv, row):
    # Within rel 1e-9 of 0.208, 0.6 or 15 kV the value counts as on that edge.
    config, _, gap, normal, _ = SHEET[row]
    result = arc_flash_incident_energy(20, kv, gap, config, 609.6, 0.1)
    assert result["cases"]["normal"]["arcing_current_ka"] == pytest.approx(
        normal[0], rel=1e-3
    )
    assert "Lee" not in result["equation_set"]


def test_other_limits_on_edge_count_as_on_them():
    # 305 mm distance, 65 kA and 254 mm gap, each one ulp outside.
    result = arc_flash_incident_energy(
        math.nextafter(65, math.inf),
        10,
        math.nextafter(254, math.inf),
        "VOA",
        math.nextafter(305, 0),
        0.01,
    )
    assert result["cases"]["normal"]["arcing_current_ka"] == pytest.approx(
        51.5232, rel=1e-3
    )


@pytest.mark.parametrize("config", ["VOA", "HOA"])
@pytest.mark.parametrize(
    "field,value",
    [
        ("enclosure_size_mm", [600, 600, 500]),
        ("electrode_config", "voa"),
        ("electrode_config", "VCBB"),
        ("gap_mm", 18.99),
        ("bolted_fault_current_ka", 65.01),
        ("bolted_fault_current_ka", np.int32(20)),
        ("bolted_fault_current_ka", np.bool_(True)),
        ("system_voltage_kv", math.nan),
        ("working_distance_mm", None),
        ("clearing_time_s", {"normal": 0.1}),
    ],
)
def test_open_air_refusals(config, field, value):
    case = dict(
        bolted_fault_current_ka=20,
        system_voltage_kv=4.16,
        gap_mm=104,
        electrode_config=config,
        working_distance_mm=609.6,
        clearing_time_s=0.1,
    )
    with pytest.raises(ValueError, match=field):
        arc_flash_incident_energy(**{**case, field: value})


def test_arc_case_refuses_unknown_config_and_open_air_correction():
    point = dict(
        voltage=4.16, fault=20, gap=104, distance=609.6, seconds=0.1, reduced=False
    )
    for bad in ("VCBB", "", None, True, ["VOA"]):
        with pytest.raises(ValueError, match="config"):
            arc_case(**point, correction=1.0, config=bad)
    with pytest.raises(ValueError, match="correction"):
        arc_case(**point, correction=1.2, config="VOA")
