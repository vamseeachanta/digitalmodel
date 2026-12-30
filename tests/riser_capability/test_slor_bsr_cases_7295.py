"""Hand balances and the public #3949 and #3950 static worked results."""

import json
import math
import shutil

import pytest
import yaml

from digitalmodel.riser_database.slor_bsr_cases import DATABASE_DIR, expand_cases, load_rows
from digitalmodel.subsea.riser.buoyancy_supported_riser import solve_equilibrium
from scripts.riser_capability.build_slor_bsr_catalogue import records

ROOT = DATABASE_DIR.parents[1]
RESULTS = ROOT / "docs/domains/risers/worked-configurations"
BAD = [None, True, False, "1", math.nan, math.inf, -math.inf, -1, 0]


@pytest.fixture(scope="module")
def cases():
    # Round-trip the actual multi-document interchange format.
    return list(yaml.safe_load_all(yaml.safe_dump_all(expand_cases())))


def test_sources_and_register():
    rows = load_rows()
    assert [{k: v for k, v in row.items() if k != "citation"} for row in rows] == list(records())
    assert all(r["status"] == "assumed" and r["citation"]["licence"] == "MIT" for r in rows)
    assert [r["inputs"].get("can_diameter_m") for r in rows[:2]] == [4.6, 5.6]
    assert [r["inputs"]["uplift_n"] for r in rows[2:]] == [9e6, 15e6, 22e6]
    register = json.loads((RESULTS.parent / "riser-input-database-register.json").read_text())
    entry, = [r for r in register["rows"] if r["path"] == "data/slor_bsr_configurations/data.json"]
    assert entry["count"] == len(rows) == 5
    assert entry["provenance"] == "citation_id per row resolved in sources.yml"


def test_worked_matrix(cases):
    assert len({c["case_id"] for c in cases}) == len(cases) == 2 * 2 + 3 * 2 * 3
    assert all(c["sources"]["status"] == "assumed" and "not established" in c["soil"]
               and "not established" in c["design_verification"] for c in cases)
    assert sum(c["screen"] == "fail" for c in cases) == 6
    for case in cases[4:]:
        geom = case["geometry"]
        assert geom["jumper_count"] == geom["riser_count"] + case["load_case"]["removed_scr"]
        assert case["load_case"]["uplift_n"] == case["hand_checks"]["uplift_n"]


def test_slor_hand_balance_and_table_a(cases):
    # Free-standing risers, rev 1, Table A. Solve the jumper independently
    # from the half projected arc b and X = 2a asinh(b/a).
    b = math.sqrt(340**2 - 130**2) / 2
    a = 104.39782444
    assert 2 * a * math.asinh(b / a) == pytest.approx(250, abs=1e-8)
    jumper_n = 300 * (340 - 130 * math.hypot(1, a / b)) / 2
    for flooded, case in enumerate(cases[:2]):
        uplift_n = (1025 * math.pi * 2.3**2 * 20 * (1 - flooded / 8) - 90000) * 9.80665
        assert case["hand_checks"]["base_tension_n"] == pytest.approx(
            uplift_n - 930 * 1360 - jumper_n, abs=1e-5)
    for case, kn in zip(cases[:4], (1166.043, 748.415, 1649.692, 937.908)):
        assert case["hand_checks"]["base_tension_n"] == pytest.approx(kn * 1000, abs=0.5)


def test_bsr_hand_balance_and_tables_1_to_3(cases):
    # Published rounded values from Subsurface buoy equilibrium and bsr-results.json.
    saved = json.loads((RESULTS / "bsr-results.json").read_text())
    trials = [trial for row in saved for trial in row["trials"]]
    for case, trial in zip(cases[4:], trials, strict=True):
        result = case["hand_checks"]
        for key in ("tension_n", "offset_m", "radius_m", "scr_n", "inclination_deg"):
            assert result[key] == pytest.approx(trial[key], rel=5e-6)
        length = case["geometry"]["tether_length_m"]
        x = result["offset_m"]
        height = math.sqrt(length**2 - x**2)
        # Force triangle and T-H=w*h, H=T*sin(departure).
        tension = result["tension_n"]
        assert tension * x / length == pytest.approx(result["sum_fx_n"], abs=1e-5)
        assert tension * height / length == pytest.approx(
            case["load_case"]["uplift_n"] + result["sum_fz_n"], abs=1e-5)
        assert result["scr_n"] == pytest.approx(600 * height / (1 - math.sin(math.radians(6))))
    assert cases[5]["hand_checks"]["tension_n"] == pytest.approx(5292030, abs=5)
    for case in cases[-6:]:
        assert case["missed_limits"] == ["scr_n"]
        assert case["screen"] == "fail"
        assert case["hand_checks"]["margins"]["scr_n"] < 0
    assert cases[17]["hand_checks"]["margins"]["scr_n"] == pytest.approx(-55720.43, abs=0.01)


def _edit(tmp_path, index, field, value):
    directory = tmp_path / "catalogue"
    shutil.copytree(DATABASE_DIR, directory)
    path = directory / "data.json"
    data = json.loads(path.read_text())
    row = data["records"][index]
    if field in row:
        row[field] = value
    else:
        row["inputs"][field] = value
    path.write_text(json.dumps(data))
    return directory


def test_bsr_can_move_farther_from_the_host_than_its_initial_span(tmp_path):
    cases = expand_cases(_edit(tmp_path, 2, "host_x_m", 50))
    assert len(cases) == 22
    # #3950 geometry with a 50 m span. Independent bisection on tether tilt
    # balances H = V tan(tilt), with span = 2a asinh(sqrt(L²-rise²)/(2a)).
    # Offset (m) and tension (kN) at 0.9, 1.0 and 1.1 uplift, then one SCR off.
    expected = [
        (-94.386, 4389.778), (-80.062, 5284.496), (-69.429, 6180.928),
        (-60.255, 5241.328), (-52.111, 6139.514), (-45.885, 7038.221),
    ]
    row = [case for case in cases if case["sources"]["row_id"] == "bsr-1500m"]
    for case, (offset, kn) in zip(row, expected, strict=True):
        assert case["missed_limits"] == []
        assert case["hand_checks"]["offset_m"] == pytest.approx(offset, abs=0.0005)
        assert case["hand_checks"]["tension_n"] == pytest.approx(kn * 1000, abs=0.5)


def test_bsr_brackets_before_the_jumper_goes_taut():
    row = list(records())[2]
    inputs = dict(**row["inputs"], **row["limits"])
    inputs.update(host_x_m=50, jumper_length_m=207)
    # Same independent tilt balance as above. At -3.5 m the chord already
    # exceeds 207 m, but the equilibrium still has 0.043 m of slack.
    result = solve_equilibrium(inputs, 0, 1)
    assert result["offset_m"] == pytest.approx(-3.193219, abs=0.000001)


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("index,field", [(0, "can_height_m"), (2, "uplift_n")])
def test_invalid_numbers(tmp_path, index, field, bad):
    with pytest.raises(ValueError):
        expand_cases(_edit(tmp_path, index, field, bad))


@pytest.mark.parametrize("index,field,value", [
    (0, "citation_id", "bsr"), (0, "status", "cited"), (0, "riser_count", True),
    (0, "flooded_compartments", [0, True]), (0, "tower_length_m", 1490),
    (0, "hang_off_depth_m", 150), (0, "jumper_length_m", 250),
    (2, "buoy_depth_m", 1500), (2, "jumper_length_m", 300), (2, "departure_deg", 90),
    (2, "jumper_count", 1.5), (2, "uplift_factors", [0.9, True, 1.1]),
    (2, "uplift_n", 1000), (0, "can_diameter_m", 1e200),
])
def test_invalid_rows(tmp_path, index, field, value):
    with pytest.raises(ValueError):
        expand_cases(_edit(tmp_path, index, field, value))


def test_no_restoring_moment_is_not_a_pass(tmp_path):
    case = expand_cases(_edit(tmp_path, 0, "can_mass_kg", 400000))[0]
    assert case["hand_checks"]["inclination_deg"] is None
    assert {"base_tension_n", "inclination_deg"} <= set(case["missed_limits"])
    assert case["screen"] == "fail"


@pytest.mark.parametrize("bad", BAD)
def test_direct_equilibrium_rejects_bad_data(bad):
    row = list(records())[2]
    inputs = {**row["inputs"], **row["limits"]}
    for key in inputs:
        with pytest.raises(ValueError, match=key):
            solve_equilibrium({**inputs, key: bad}, 0, 1)
    with pytest.raises(ValueError, match="uplift_factor"):
        solve_equilibrium(inputs, 0, bad)
    if bad != 0 or isinstance(bad, bool):
        with pytest.raises(ValueError, match="removed"):
            solve_equilibrium(inputs, bad, 1)
