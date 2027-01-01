"""Hand checks for the run manifest of a DP capability polar (#3929)."""

import datetime
import hashlib
import json
import math

import numpy as np
import pytest

from digitalmodel.marine_ops.dp_capability import CapabilityPoint, Thruster, capability_polar
from digitalmodel.marine_ops.dp_capability_table import (
    MANIFEST_SCHEMA, run_manifest, write_polar_csv, write_run_manifest)


def _layout():
    return [Thruster("T1", 30.0, 10.0, 100.0), Thruster("T2", 30.0, -10.0, 100.0),
            Thruster("T3", -30.0, 0.0, 100.0, forbidden_zones_deg=((80.0, 100.0),),
                     redundancy_group="aft")]


def _polar(thrusters, headings=(0.0, 90.0, 180.0)):
    # Surge load 1 kN per (m/s)^2: three azimuths give q = 300 at 0 and 180 deg.
    def load(h):
        return (math.cos(math.radians(h)), math.sin(math.radians(h)), 0.0)
    return capability_polar(thrusters, headings, load, n_sides=8)


def test_manifest_records_inputs_lowest_level_and_output_digest(tmp_path):
    thrusters = _layout()
    polar = _polar(thrusters)
    csv_path = write_polar_csv(tmp_path / "polar.csv", polar, thrusters)
    manifest = run_manifest(polar, thrusters, n_sides=np.int32(8),
                            environment={"hs_m": np.float32(2.5), "current_m_s": 1},
                            outputs=[csv_path])
    assert manifest["schema"] == MANIFEST_SCHEMA
    assert manifest["inputs"]["n_sides"] == 8
    assert manifest["inputs"]["environment"] == {"hs_m": 2.5, "current_m_s": 1.0}
    t3 = manifest["inputs"]["thrusters"][2]
    assert t3 == {"name": "T3", "x_m": -30.0, "y_m": 0.0, "max_thrust_kN": 100.0,
                  "azimuth": True, "direction_deg": 0.0, "reverse_fraction": 1.0,
                  "forbidden_zones_deg": [[80.0, 100.0]], "redundancy_group": "aft"}
    levels = [p.level for p in polar]
    results = manifest["results"]
    assert results["headings"] == 3 and results["feasible"] == 3
    assert results["infeasible_headings_deg"] == []
    assert results["lowest_level"] == min(levels)
    assert results["lowest_level_heading_deg"] == polar[levels.index(min(levels))].heading_deg
    data = csv_path.read_bytes()
    assert manifest["outputs"] == [{"file": "polar.csv", "bytes": len(data),
                                    "sha256": hashlib.sha256(data).hexdigest()}]
    assert {"python", "digitalmodel", "numpy", "scipy"} <= set(manifest["software"])


def test_equal_levels_give_the_first_heading_and_unlimited_is_text():
    thrusters = [Thruster("T1", 0.0, 0.0, 10.0)]
    tie = [CapabilityPoint(h, 0.1 + 0.2, True, {"T1": (0.0, 0.0)}) for h in (10.0, 20.0)]
    assert run_manifest(tie, thrusters)["results"]["lowest_level_heading_deg"] == 10.0
    # 0.1 + 0.2 is one rounding step above 0.3; the two count as equal.
    near = [CapabilityPoint(10.0, 0.1 + 0.2, True, {"T1": (0.0, 0.0)}),
            CapabilityPoint(20.0, 0.3, True, {"T1": (0.0, 0.0)})]
    results = run_manifest(near, thrusters)["results"]
    assert results["lowest_level_heading_deg"] == 10.0
    assert results["lowest_level"] == 0.1 + 0.2
    unlimited = [CapabilityPoint(0.0, math.inf, True, {"T1": (0.0, 0.0)})]
    assert run_manifest(unlimited, thrusters)["results"]["lowest_level"] == "inf"


def test_infeasible_headings_are_listed_and_none_feasible_has_no_lowest():
    thrusters = [Thruster("T1", 0.0, 0.0, 10.0)]
    points = [CapabilityPoint(0.0, 0.0, False, {}), CapabilityPoint(90.0, 0.0, False, {})]
    results = run_manifest(points, thrusters)["results"]
    assert results["feasible"] == 0
    assert results["infeasible_headings_deg"] == [0.0, 90.0]
    assert results["lowest_level"] is None and results["lowest_level_heading_deg"] is None


def test_written_manifest_is_strict_json(tmp_path):
    thrusters = [Thruster("T1", 0.0, 0.0, 10.0)]
    points = [CapabilityPoint(0.0, math.inf, True, {"T1": (0.0, 0.0)})]
    path = write_run_manifest(tmp_path / "run.json", points, thrusters)
    text = path.read_text(encoding="utf-8")
    assert "Infinity" not in text and "NaN" not in text
    assert json.loads(text) == run_manifest(points, thrusters)


@pytest.mark.parametrize("n_sides", [True, np.bool_(True), 4, 10, 72.5, math.nan, None, "72",
                                     1 + 0j, -8])
def test_n_sides_outside_its_domain_is_refused(n_sides):
    with pytest.raises((TypeError, ValueError)):
        run_manifest(_polar(_layout()), _layout(), n_sides=n_sides)


@pytest.mark.parametrize("environment", [
    {"hs_m": math.nan}, {"hs_m": math.inf}, {"hs_m": None}, {"hs_m": True},
    {"hs_m": np.bool_(False)}, {"hs_m": 1 + 2j}, {"hs_m": "2.5"},
    {"hs_m": datetime.timedelta(1)}, {"hs_m": datetime.datetime(2026, 1, 1)},
    {"hs_m": np.ma.masked}, {"": 1.0}, {3: 1.0}, [("hs_m", 1.0)],
])
def test_malformed_environment_is_refused(environment):
    with pytest.raises((TypeError, ValueError)):
        run_manifest(_polar(_layout()), _layout(), environment=environment)


def test_outputs_must_be_existing_files_with_distinct_names(tmp_path):
    thrusters = _layout()
    polar = _polar(thrusters)
    (tmp_path / "a").mkdir()
    first = write_polar_csv(tmp_path / "polar.csv", polar, thrusters)
    second = write_polar_csv(tmp_path / "a" / "polar.csv", polar, thrusters)
    for outputs in ([tmp_path / "missing.csv"], [tmp_path / "a"], [first, second],
                    [b"polar.csv"], [None], [1.0]):
        with pytest.raises((TypeError, ValueError)):
            run_manifest(polar, thrusters, outputs=outputs)


def test_no_points_and_malformed_points_are_refused():
    thrusters = [Thruster("T1", 0.0, 0.0, 10.0)]
    with pytest.raises(ValueError):
        run_manifest([], thrusters)
    with pytest.raises(ValueError):
        run_manifest([CapabilityPoint(0.0, math.nan, True, {"T1": (0.0, 0.0)})], thrusters)


def test_manifest_path_that_is_a_recorded_output_is_refused_and_kept(tmp_path):
    # Review round 2, point 1: writing the manifest over the CSV it records.
    thrusters = _layout()
    polar = _polar(thrusters)
    csv_path = write_polar_csv(tmp_path / "polar.csv", polar, thrusters)
    before = csv_path.read_bytes()
    with pytest.raises(ValueError, match="recorded output"):
        write_run_manifest(csv_path, polar, thrusters, outputs=[csv_path])
    with pytest.raises(ValueError, match="recorded output"):
        write_run_manifest(str(tmp_path / "." / "polar.csv"), polar, thrusters,
                           outputs=iter([csv_path]))
    assert csv_path.read_bytes() == before


@pytest.mark.parametrize("group", [math.nan, np.float64("nan"), 1, np.int32(1), True, b"aft",
                                   "", datetime.timedelta(0), np.timedelta64(1, "s")])
def test_malformed_redundancy_group_is_refused_and_keeps_an_existing_manifest(tmp_path, group):
    # Review round 2, point 2: a NaN group from a missing table cell.
    good = [Thruster("T1", 0.0, 0.0, 10.0)]
    point = [CapabilityPoint(0.0, 10.0, True, {"T1": (10.0, 0.0)})]
    path = write_run_manifest(tmp_path / "run.json", point, good)
    before = path.read_bytes()
    bad = [Thruster("T1", 0.0, 0.0, 10.0, redundancy_group=group)]
    with pytest.raises(TypeError, match="redundancy_group"):
        run_manifest(point, bad)
    with pytest.raises(TypeError, match="redundancy_group"):
        write_run_manifest(path, point, bad)
    assert path.read_bytes() == before
    json.loads(before)


def test_text_redundancy_group_and_none_are_recorded():
    point = [CapabilityPoint(0.0, 10.0, True, {"T1": (10.0, 0.0), "T2": (0.0, 0.0)})]
    thrusters = [Thruster("T1", 0.0, 0.0, 10.0, redundancy_group=np.str_("bus A")),
                 Thruster("T2", 0.0, 0.0, 10.0)]
    groups = [t["redundancy_group"] for t in run_manifest(point, thrusters)["inputs"]["thrusters"]]
    assert groups == ["bus A", None] and type(groups[0]) is str
