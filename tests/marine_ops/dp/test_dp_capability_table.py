"""Hand checks for the DP capability table and CSV export (#3929, second slice)."""

import csv
import math

import numpy as np
import pytest

from digitalmodel.marine_ops.dp_capability import (
    CapabilityPoint,
    Thruster,
    capability_polar,
    worst_case_failure_polar,
)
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
    _point(thrust_kN={"X": (0.0, 0.0), "T2": (0.0, 0.0), "T3": (0.0, 0.0),
                      "T4": (0.0, 0.0)}),
    _point(thrust_kN={"T1": (0.0, 0.0), "X": (0.0, 0.0)}),
    _point(thrust_kN=None),
    _point(feasible=False),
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


def _tunnel(reverse_fraction):
    return Thruster("TT", 0.0, 0.0, 50.0, azimuth=False, direction_deg=90.0,
                    reverse_fraction=reverse_fraction)


@pytest.mark.parametrize("reverse_fraction, thrust", [
    # 10 kN astern (along 90 deg: 0 cos 90 + (-10) sin 90 = -10) on a 0 kN
    # astern limit: not 0 (idle) but inf (impossible).
    (0.0, (0.0, -10.0)),
    (0.0, (np.int64(0), np.int64(-10))),
    # 40 kN along x, across a line that pushes only along y: across =
    # -40 sin 90 + 0 cos 90 = -40 kN, beyond the 1e-6 x 50 kN tolerance.
    (0.5, (40.0, 0.0)),
    (0.5, (np.int32(40), np.int32(0))),
])
def test_fixed_thruster_outside_its_limits_is_not_idle(reverse_fraction, thrust):
    (row,) = polar_rows([CapabilityPoint(0.0, 1.0, True, {"TT": thrust})],
                        [_tunnel(reverse_fraction)])
    assert row["utilisation"] == math.inf
    assert row["active_thrusters"] == "TT"


def test_fixed_thruster_noise_within_tolerance_is_idle():
    # -1e-9 kN astern on a zero limit is LP noise (tolerance 1e-6 x 50 = 5e-5 kN).
    (row,) = polar_rows([CapabilityPoint(0.0, 1.0, True, {"TT": (1e-9, -1e-9)})],
                        [_tunnel(0.0)])
    assert row["utilisation"] == 0.0 and row["active_thrusters"] == ""


@pytest.mark.parametrize("reverse_fraction, thrust", [
    # Exactly the stated tolerance, 1e-6 x 50 = 5e-5 kN: astern on a zero
    # astern limit (along = 0 cos 90 + (-5e-5) sin 90 = -5e-5 kN) ...
    (0.0, (0.0, -5e-5)),
    # ... and across the line (across = -5e-5 sin 90 + 0 cos 90 = -5e-5 kN).
    (0.5, (5e-5, 0.0)),
])
def test_fixed_thruster_thrust_at_the_tolerance_is_idle(reverse_fraction, thrust):
    # In floating point 1e-6 * 50.0 = 4.9999999999999996e-05 < 5e-05, so a
    # strict ">" read this wall as inf; within_limit treats it as idle. (The
    # across case keeps along = 5e-5 cos 90, about 3e-21 kN, so its ratio is
    # about 6e-23, not exactly 0.)
    (row,) = polar_rows([CapabilityPoint(0.0, 1.0, True, {"TT": thrust})],
                        [_tunnel(reverse_fraction)])
    assert row["utilisation"] < 1e-12 and row["active_thrusters"] == ""


@pytest.mark.parametrize("rating", [5.0, 10.0, 20.0, 25.0, 50.0, 100.0, 800.0])
def test_tolerance_wall_is_idle_for_every_rating(rating):
    # Thrust equal to the decimal tolerance rating / 1e6 kN, for ratings where
    # 1e-6 * rating rounds below it; just beyond the wall stays inf.
    tol = rating / 1e6
    t = Thruster("TT", 0.0, 0.0, rating, azimuth=False, direction_deg=90.0,
                 reverse_fraction=0.0)
    (idle, over) = polar_rows([CapabilityPoint(0.0, 1.0, True, {"TT": (0.0, -tol)}),
                               CapabilityPoint(0.0, 1.0, True, {"TT": (0.0, -1.0001 * tol)})],
                              [t])
    assert idle["utilisation"] == 0.0
    assert over["utilisation"] == math.inf


def test_azimuth_overload_is_reported():
    # Control: 150 kN on a 100 kN azimuth gives 150 / 100 = 1.5.
    (row,) = polar_rows([_point(thrust_kN={"T1": (150.0, 0.0), "T2": (0.0, 0.0),
                                           "T3": (0.0, 0.0), "T4": (0.0, 0.0)})],
                        _four_azimuths())
    assert row["utilisation"] == pytest.approx(1.5)


def test_reverse_zero_tunnel_polar_is_unchanged():
    # Port load at 90 deg needs astern thrust: level 0, idle. Starboard load
    # at 270 deg is opposed ahead: q = 50, utilisation 50 / 50 = 1.
    tunnel = [_tunnel(0.0)]
    polar = capability_polar(tunnel, [90.0, 270.0],
                             lambda h: (0.0, math.sin(math.radians(h)), 0.0))
    rows = polar_rows(polar, tunnel)
    assert [r["level"] for r in rows] == [0.0, pytest.approx(50.0, rel=1e-9)]
    assert rows[0]["utilisation"] == 0.0 and rows[0]["active_thrusters"] == ""
    assert rows[1]["utilisation"] == pytest.approx(1.0, rel=1e-9)
    assert rows[1]["active_thrusters"] == "TT"


def test_missing_thruster_is_lost_not_refused():
    thrusters = _four_azimuths()
    (row,) = polar_rows([_point(thrust_kN={"T2": (40.0, 0.0), "T4": (0.0, 0.0)})], thrusters)
    assert row["utilisation"] == pytest.approx(0.4) and row["active_thrusters"] == "T2"
    (row,) = polar_rows([_point(thrust_kN={})], thrusters)
    assert math.isnan(row["utilisation"]) and row["active_thrusters"] == ""


def _grouped():
    return [Thruster(t.name, t.x_m, t.y_m, t.max_thrust_kN,
                     redundancy_group="bow" if t.x_m > 0 else "stern")
            for t in _four_azimuths()]


def test_worst_case_failure_points_are_tabulated():
    # Losing the bow pair (T1, T2) or the stern pair leaves two azimuths at
    # y = +10 and -10 m: surge 2 x 100 = 200 kN with zero yaw (-10 x 100 +
    # 10 x 100 = 0), so q = 200, sqrt 14.142 m/s, the pair at 100 %.
    thrusters = _grouped()
    groups = {"bow": ["T1", "T2"], "stern": ["T3", "T4"]}
    result = worst_case_failure_polar(thrusters, groups, [0.0, 90.0],
                                      lambda h: (math.cos(math.radians(h)),
                                                 math.sin(math.radians(h)), 0.0))
    rows = polar_rows([p for p, _ in result], thrusters)
    assert rows[0]["level"] == pytest.approx(200.0, rel=1e-9)
    assert rows[0]["sqrt_level"] == pytest.approx(math.sqrt(200.0), rel=1e-9)
    assert rows[0]["utilisation"] == pytest.approx(1.0, rel=1e-9)
    for row, (_, group) in zip(rows, result):
        remaining = [n for n in ("T1", "T2", "T3", "T4") if n not in groups[group]]
        assert set(row["active_thrusters"].split()) <= set(remaining)
    assert rows[0]["active_thrusters"] == " ".join(
        n for n in ("T1", "T2", "T3", "T4") if n not in groups[result[0][1]])


@pytest.mark.parametrize("groups, scaled, level", [
    ({"bow": ["T1", "T2"], "all": ["T1", "T2", "T3", "T4"]}, (1.0, 0.0, 0.0), 0.0),
    ({"all": ["T1", "T2", "T3", "T4"]}, (0.0, 0.0, 0.0), math.inf),
])
def test_all_lost_group_gives_a_row(groups, scaled, level, tmp_path):
    # Every thruster lost: a nonzero scaled load is held at level 0 only (and
    # 0 < 200 for the bow case, so "all" governs), a zero one at every level.
    # No allocation, so utilisation NaN (an empty CSV cell).
    thrusters = _grouped()
    result = worst_case_failure_polar(thrusters, groups, [0.0], lambda h: scaled)
    assert result[0][1] == "all" and result[0][0].thrust_kN == {}
    points = [p for p, _ in result]
    (row,) = polar_rows(points, thrusters)
    assert row["level"] == level and row["feasible"] is True
    assert row["sqrt_level"] == math.sqrt(level)
    assert math.isnan(row["utilisation"]) and row["active_thrusters"] == ""
    path = write_polar_csv(tmp_path / "wc.csv", points, thrusters)
    with open(path, newline="", encoding="utf-8") as handle:
        (out,) = list(csv.DictReader(handle))
    assert out["utilisation"] == "" and out["sqrt_level"] == str(math.sqrt(level))
