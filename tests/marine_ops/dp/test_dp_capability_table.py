"""Hand checks for the DP capability table and CSV export (#3929, second slice)."""

import csv
import math

import numpy as np
import pytest

from digitalmodel.marine_ops.dp_capability import CapabilityPoint, Thruster, capability_polar
from digitalmodel.marine_ops.dp_capability_table import polar_rows, write_polar_csv


def _four_azimuths():
    return [Thruster(name, x, y, 100.0)
            for name, x, y in (("T1", 30, 10), ("T2", 30, -10), ("T3", -30, 10), ("T4", -30, -10))]


def test_four_azimuths_at_full_load_are_fully_used():
    # Surge load 1 kN per (m/s)^2: q = 4 x 100 = 400 (m/s)^2, sqrt 20 m/s,
    # every azimuth at 100 of 100 kN.
    thrusters = _four_azimuths()
    polar = capability_polar(thrusters, [0.0], lambda h: (1.0, 0.0, 0.0))
    (row,) = polar_rows(polar, thrusters)
    assert row["heading_deg"] == 0.0
    assert row["level"] == pytest.approx(400.0, rel=1e-9)
    assert row["sqrt_level"] == pytest.approx(20.0, rel=1e-9)
    assert row["feasible"] is True
    assert row["utilisation"] == pytest.approx(1.0, rel=1e-9)
    assert row["active_thrusters"] == "T1 T2 T3 T4"


def test_fixed_thruster_reverse_uses_its_reverse_limit():
    # Tunnel at the origin pointing to port, 50 kN ahead and 0.5 x 50 = 25 kN
    # astern. A port load is opposed astern: q = 25, utilisation 25 / 25 = 1.
    tunnel = [Thruster("TT", 0.0, 0.0, 50.0, azimuth=False, direction_deg=90.0,
                       reverse_fraction=0.5)]
    polar = capability_polar(tunnel, [90.0], lambda h: (0.0, 1.0, 0.0))
    (row,) = polar_rows(polar, tunnel)
    assert row["level"] == pytest.approx(25.0, rel=1e-9)
    assert row["utilisation"] == pytest.approx(1.0, rel=1e-9)
    assert row["active_thrusters"] == "TT"


def test_partial_load_and_activity_threshold():
    # Hand-built allocation at an unlimited level: T1 at 40 of 100 kN gives
    # utilisation 0.4; T4 at 0.5 of 100 kN (ratio 0.005) is active only when
    # the threshold is below 0.005.
    thrusters = _four_azimuths()
    p = CapabilityPoint(0.0, math.inf, True,
                        {"T1": (-40.0, 0.0), "T2": (0.0, 0.0), "T3": (0.0, 0.0),
                         "T4": (-0.5, 0.0)})
    (row,) = polar_rows([p], thrusters, active_fraction=0.01)
    assert row["sqrt_level"] == math.inf
    assert row["utilisation"] == pytest.approx(0.4)
    assert row["active_thrusters"] == "T1"  # T4 at 0.005 is below 0.01
    (row,) = polar_rows([p], thrusters, active_fraction=np.int32(0))
    assert row["active_thrusters"] == "T1 T4"


def test_infeasible_point_has_no_utilisation():
    thrusters = _four_azimuths()
    polar = capability_polar(thrusters, [0.0], lambda h: (1.0, 0.0, 0.0),
                             lambda h: (500.0, 0.0, 0.0))
    (row,) = polar_rows(polar, thrusters)
    assert row["feasible"] is False and row["level"] == 0.0
    assert math.isnan(row["utilisation"]) and row["active_thrusters"] == ""


def test_csv_round_trip(tmp_path):
    thrusters = _four_azimuths()
    polar = capability_polar(thrusters, [0.0, 90.0], lambda h: (1.0, 0.0, 0.0),
                             lambda h: (500.0, 0.0, 0.0) if h == 90.0 else (0.0, 0.0, 0.0))
    path = write_polar_csv(tmp_path / "polar.csv", polar, thrusters)
    with open(path, newline="", encoding="utf-8") as handle:
        rows = list(csv.DictReader(handle))
    assert list(rows[0]) == ["heading_deg", "level", "sqrt_level", "feasible",
                             "utilisation", "active_thrusters"]
    assert float(rows[0]["sqrt_level"]) == pytest.approx(20.0, rel=1e-9)
    assert rows[0]["feasible"] == "True"
    assert rows[1]["feasible"] == "False" and rows[1]["utilisation"] == ""


@pytest.mark.parametrize("bad", [True, np.bool_(False), math.nan, math.inf, None, -0.1,
                                 1.0, "0.1", 0.1j, np.ma.masked])
def test_active_fraction_outside_its_domain_is_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        polar_rows([], _four_azimuths(), active_fraction=bad)


def _point(**kwargs):
    base = dict(heading_deg=0.0, level=1.0, feasible=True,
                thrust_kN={"T1": (0.0, 0.0), "T2": (0.0, 0.0), "T3": (0.0, 0.0),
                           "T4": (0.0, 0.0)})
    base.update(kwargs)
    return CapabilityPoint(**base)


@pytest.mark.parametrize("point", [
    _point(heading_deg=math.nan),
    _point(heading_deg=True),
    _point(heading_deg=1j),
    _point(heading_deg="0"),
    _point(level=math.nan),
    _point(level=-1.0),
    _point(level=None),
    _point(level=np.bool_(True)),
    _point(feasible=1),
    _point(feasible=None),
    _point(thrust_kN={"T1": (math.nan, 0.0), "T2": (0.0, 0.0), "T3": (0.0, 0.0),
                      "T4": (0.0, 0.0)}),
    _point(thrust_kN={"T1": (True, 0.0), "T2": (0.0, 0.0), "T3": (0.0, 0.0),
                      "T4": (0.0, 0.0)}),
    _point(thrust_kN={"T1": (0.0, 0.0)}),
    _point(thrust_kN={"X": (0.0, 0.0), "T2": (0.0, 0.0), "T3": (0.0, 0.0),
                      "T4": (0.0, 0.0)}),
    _point(feasible=False),
    _point(feasible=True, thrust_kN={}),
    (0.0, 1.0, True, {}),
])
def test_malformed_points_are_refused(point):
    with pytest.raises((TypeError, ValueError)):
        polar_rows([point], _four_azimuths())


def test_thruster_list_is_checked():
    with pytest.raises(ValueError):
        polar_rows([], [])
    with pytest.raises(ValueError):
        polar_rows([], _four_azimuths() + _four_azimuths()[:1])
    with pytest.raises(TypeError):
        polar_rows([], ["T1"])
