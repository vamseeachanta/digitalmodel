"""Synthetic force balances, threshold crossings and operating limits."""

from datetime import datetime
from unittest.mock import Mock

import numpy as np
import pytest

from digitalmodel.marine_ops import barge_environmental_loads as barge
from digitalmodel.marine_ops.arps import arps_cumulative
from digitalmodel.marine_ops.batch_envelope import BatchOperation, ResponseCriterion, allowable_hs_table
from digitalmodel.marine_ops.dp_asog import AsogLimit
from digitalmodel.marine_ops.dp_capability import Thruster, capability_polar, worst_case_failure_polar
from digitalmodel.marine_ops.failure_sequence import FailureMode
from digitalmodel.marine_ops.floating_hosts import expand_cases
from digitalmodel.marine_ops.jackup_failure_sequence import JackupInputs
from digitalmodel.marine_ops.jackup_inputs import observation_summary, query_public_inputs
from digitalmodel.marine_ops.operation_envelope import operation_envelope
from digitalmodel.marine_ops.preload_sequence import PreloadSample
from digitalmodel.marine_ops.pretension_balance import balance_pretension
from digitalmodel.marine_ops.rudder_forces import rudder_force, yaw_moment
from digitalmodel.marine_ops.self_elevating_monitoring import AlertRule, evaluate
from tests.marine_ops.test_jackup_failure_sequence import run, trace
from tests.marine_ops.test_operation_envelope import _rao_set
from tests.marine_ops.test_preload_sequence import screen, sequence


def test_forbidden_arc_wraps_through_zero():
    # A pure sway load requires thrust at 270 degrees, inside the 170 degree arc.
    t = Thruster("T", 0, 0, 100, forbidden_zones_deg=((np.uint8(200), np.uint8(10)),))
    assert capability_polar([t], [0], lambda h: (0, 1, 0))[0].level == 0


@pytest.mark.parametrize("load", [None, lambda h: (False, 0, 0)])
def test_all_lost_needs_scaled_load(load):
    with pytest.raises((ValueError, TypeError)):
        worst_case_failure_polar([Thruster("T", 0, 0, 100)], {"all": ["T"]}, [0], load)


def test_threshold_direction_is_boolean():
    with pytest.raises(ValueError, match="rising"):
        AsogLimit("references", "count", 2, 2, 2, {"red": "stop"}, rising="false")


def test_single_pass_criteria():
    op = BatchOperation("lift", iter([ResponseCriterion("h", "heave", 1, "m")]))
    frame = allowable_hs_table(_rao_set(heave=2.), [op], tp_range_s=[8], headings=[0])
    assert frame.hs_limit_m[0] == pytest.approx(1)  # 2 * limit / gain


@pytest.fixture
def weak_promotion():
    """Exercise narrow scalar arithmetic on NumPy 1.x as well as 2.x."""
    if not hasattr(np, "_set_promotion_state"):
        yield
        return
    previous = np._get_promotion_state()
    try:
        np._set_promotion_state("weak")
        yield
    finally:
        np._set_promotion_state(previous)


def test_wind_square(weak_promotion):
    assert barge.abs_wind_pressure(np.uint8(32)) == pytest.approx(0.0623 * 32**2)


@pytest.mark.parametrize("fn,args", [(barge.block_displaced_volume, (100, 20, 4, 1.2)),
                                     (barge.waterplane_transverse_inertia, (100, 20, 1.5))])
def test_rectangle_bounds(fn, args):
    with pytest.raises(ValueError):
        fn(*args)


def test_constant_rate_volume(weak_promotion):
    assert arps_cumulative(np.uint16(1000), 0, .5, 365) == 365000


def test_wet_design_crossings():
    p = JackupInputs(dry_weight_kn=34700, draft_m=1.5, storm_hs_m=1,
                     hull_vertical_wave_area_m2=300, storm_wind_m_s=0, storm_current_m_s=0)
    result = run(inputs=p, hull_state="in_water", air_gap_m=0, load_factors=None)
    # Horizontal demand equals 0.25 times the remaining vertical reaction.
    sliding = .25 * 1517.675 / (10.8342 + .25 * 1508.2875)
    assert trace(result, "sliding").first_failure_factor == pytest.approx(sliding)
    assert trace(result, "overturning").first_failure_factor == pytest.approx(.979364)


@pytest.mark.parametrize("factor", [np.nan, -1, True])
def test_direct_utilization_factor(factor):
    mode = FailureMode("force", lambda f: max(0, 12*f), lambda f: 10, "kN")
    with pytest.raises(ValueError):
        mode.utilization(factor)


def test_distinct_depth_ids_and_duplicate_hosts():
    # A full row as load_hosts returns it: every dimension key, unknown ones null.
    dims = {"loa_m": None, "beam_m": None, "depth_m": None, "draft_m": 12,
            "displacement_t": None}
    host = dict(id="test", principal_dimensions=dims, host_type="FPSO",
                hull_library_id=None, rao_set=None, vessel_record=None, citation_ids=[])
    waves = [dict(name="sea", hs_m=2, tp_s=8, gamma=3.3, source="synthetic")]
    cases = expand_cases([host], water_depths_m=[1500, 1500.001], sea_states=waves)
    assert {c["case_id"] for c in cases} == {"test_wd1500_sea", "test_wd1500p001_sea"}
    with pytest.raises(ValueError):
        expand_cases([host, host], water_depths_m=[1500], sea_states=waves)


def test_preload_five_percent():
    samples = (PreloadSample(.1, 7000, 1), PreloadSample(.2, 7400.6, 6))
    assert screen(sequence(preload=samples), target=8012).punch_through  # 5 / 400.6 > .01


def test_roll_resonance():
    rao = _rao_set(heave=0.)
    rao.roll.frequencies.values = np.array([.1, .95, .99, .997, 1, 1.003, 1.01, 1.05, 3])
    gains = np.array([0, 1, 3, 8, 20, 8, 3, 1, 0])
    rao.roll.magnitude = np.tile(gains[:, None], (1, 5))
    point = operation_envelope(rao, "heavy_lift", tp_range_s=[6], gamma=1).points[0]
    # Independent segment-wise Gaussian integration of the PM-weighted squared gain.
    assert point.hs_limit_m == pytest.approx(2 * .85 * 2 / np.sqrt(3.317975), rel=2e-4)


def test_ambiguous_heading():
    rao = _rao_set()
    rao.heave.magnitude[:, 1] = 2
    with pytest.raises(ValueError, match="heading"):
        operation_envelope(rao, "transit", tp_range_s=[12], headings=[22.5])


def test_single_precision_maxima():
    result = observation_summary([dict(wave_height=2, wind_speed=8),
                                  dict(wave_height=np.float32(9), wind_speed=np.float32(21))])
    for key, peak in [("wave_height", 9), ("wind_speed", 21)]:
        assert result[key]["maximum"] == peak
        assert result[key]["valid_count"] == 2


def test_hourly_window():
    ocean, era, depth = Mock(), Mock(), Mock()
    depth.get_depth.return_value = 60
    ocean.query_by_date.return_value = [dict(wave_height=2, wind_speed=8)]
    era.query_by_date.return_value = [
        dict(timestamp=datetime(2024, 1, 1, h), wave_height=9 if h == 1 else 2,
             wind_speed_10m=21 if h == 1 else 8) for h in range(24)]
    result = query_public_inputs(ocean, era, depth, datetime(2024, 1, 1, 12),
                                 datetime(2024, 1, 1, 14), dict(lat=28, lon=-95), "test")["era5"]
    assert result["record_count"] == 3
    assert result["wave_height"]["maximum"] == 2
    assert result["wind_speed"]["maximum"] == 8


def test_settlement_equality():
    rule = AlertRule("rise", "z", "rise_rate", .001, "m/s", 2, 10)
    assert evaluate([0, 10, 20], {"z": [.01, .02, .03]}, [rule])[0].time_s == 20


def test_strain_difference():
    rule = AlertRule("rise", "strain", "rise_rate", 100, "microstrain/s", 1, 1)
    strain = np.array([-80, 80], dtype=np.int8)
    assert evaluate([0, 1], {"strain": strain}, [rule])[0].value == 160


def test_rudder_product():
    assert rudder_force(np.int16(580), np.int16(60), 5.) == 870000


@pytest.mark.parametrize("invalid", [False, None, np.bool_(False)])
def test_missing_tilt(invalid):
    rule = AlertRule("tilt", "tilt", "magnitude", .5, "deg", 2, 1)
    with pytest.raises(ValueError):
        evaluate([0, 1, 2], {"tilt": [.6, invalid, .6]}, [rule])


def opposed(headings):
    return balance_pretension(dict(x=[10, -10], y=[0, 0], heading_deg=headings),
                              target=100, t_min=100, t_max=100)


def test_boolean_heading():
    with pytest.raises(ValueError):
        opposed([False, 180])


def test_byte_headings(weak_promotion):
    assert opposed(np.array([0, 180], dtype=np.uint8))["residual"] == 0


def test_decimal_intervals():
    rule = AlertRule("tilt", "tilt", "magnitude", .5, "deg", 1, .1)
    alerts = evaluate([0, .1, .2, .3, .4], {"tilt": [0, 0, 0, 0, 1]}, [rule])
    assert alerts[0].time_s == .4


@pytest.mark.parametrize("fn,args", [(rudder_force, (580, 30, False)),
                                     (rudder_force, (580, 30, np.nan)), (yaw_moment, ("100", 3))])
def test_rudder_operands(fn, args):
    with pytest.raises(ValueError):
        fn(*args)
