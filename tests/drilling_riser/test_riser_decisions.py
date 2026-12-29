"""Hand checks for the riser envelope, vessel motion and beam solutions."""

import math
from dataclasses import replace
from datetime import datetime, timedelta
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.drilling_riser import operability_atlas as atlas
from digitalmodel.drilling_riser import operations_generic as generic
from digitalmodel.drilling_riser.conductor_response import solve_conductor_moment
from digitalmodel.drilling_riser.envelope import (
    EnvelopeCriteria, OperatingMode, RigEnvelopeLimits, RiserSection, SeaState,
    compute_operating_envelope,
)
from digitalmodel.drilling_riser.operability_screening import screen_operability_direct
from digitalmodel.drilling_riser.operations_events import (
    DriftVessel, Weather, simulate_drift, watch_circles,
)
from digitalmodel.drilling_riser.response_correction import flexjoint_utilisation
from digitalmodel.drilling_riser.riser_response import solve_static_response
from digitalmodel.drilling_riser.riser_response_base_spring import solve_static_response_base_spring
from digitalmodel.parametric.atlas import Atlas

LIMITS = EnvelopeCriteria(2, 4, 0.67)
SECTION = RiserSection(0.5334, 0.0254)


def envelope(**changes):
    args = dict(section=SECTION, water_depth_m=1500, length_m=1500, tension_n=5e6,
                criteria=LIMITS, constant_tension=True, offsets_pct=[0],
                current_speeds_mps=[0], seastates=[SeaState(3, 10)])
    return compute_operating_envelope(**(args | changes))


def test_outer_fibre():
    # Zero pressure. T/A + Mc/I = 296.991 + 11.741 MPa at midspan.
    result = envelope(section=RiserSection(0.5334, 0.0127), water_depth_m=300,
                      length_m=300, tension_n=6.17e6, current_speeds_mps=[2])
    assert result.per_limit_utilisation["von_mises"].item() == pytest.approx(1.02856, abs=5e-6)
    assert not result.allowable_mask.item()


def test_unrounded_capacity():
    # F_y * 0.67 * pi/4 * (OD^2 - ID^2) = 12,167,465.354 N.
    result = envelope(tension_n=12167708.703)
    assert not result.allowable_mask.item()
    assert result.per_limit_utilisation["von_mises"].item() == pytest.approx(1.00002)


def test_shorter_stroke():
    limits = RigEnvelopeLimits(tj_stroke_m=6, tensioner_stroke_m=2)
    result = envelope(offsets_pct=[2], rao_heave_m_per_m=1, rig_limits=limits)
    assert result.per_limit_utilisation["stroke"].item() == (30**2 / 3000 + 3) / 2
    assert not result.allowable_mask.item()


BAD_NUMBERS = (True, np.bool_(False), np.ma.masked, math.nan, None, timedelta(seconds=1),
               np.timedelta64(1, "s"), datetime(2026, 1, 1), np.datetime64("2026-01-01"),
               1j, "1", "bad")


def test_hang_off_requires_known_stroke_demand():
    args = dict(mode=OperatingMode.HANG_OFF, offsets_pct=np.array([6], dtype=np.int32),
                rig_limits=RigEnvelopeLimits(tj_stroke_m=6, tensioner_stroke_m=2))
    for bad in BAD_NUMBERS:
        with pytest.raises((TypeError, ValueError), match="rao_heave"):
            envelope(**args, rao_heave_m_per_m=bad)
        with pytest.raises((TypeError, ValueError), match="hs_m"):
            envelope(**args, seastates=[SeaState(bad, 10)], rao_heave_m_per_m=1)
    calm = envelope(**args, seastates=[SeaState(np.int32(0), 10)], rao_heave_m_per_m=1)
    assert calm.per_limit_utilisation["stroke"].item() == (90**2 / 3000) / 2
    assert not calm.allowable_mask.item()


@pytest.mark.parametrize("axis", ["offsets_pct", "current_speeds_mps"])
def test_sweep_refuses_invalid_or_missing_column(axis):
    for column in ([0, True], np.ma.masked_all(2), [np.nan, np.nan], [None, None]):
        with pytest.raises(ValueError, match=axis):
            envelope(**{axis: column})


def test_required_angles():
    with pytest.raises(ValueError, match="mean"):
        envelope(offsets_pct=[5], criteria=EnvelopeCriteria(math.nan, 4, 0.67))


def test_dynamic_coverage(monkeypatch):
    prediction = SimpleNamespace(in_range=False)
    outside = SimpleNamespace(predict=lambda point: prediction, atlas_id="test", provenance={})
    monkeypatch.setattr(Atlas, "load", lambda *args: outside)
    result = envelope(tension_n=13e6, dynamic=True, seastates=[SeaState(8, 10)])
    assert result.dynamic_provenance["escalated_points"] == 1
    assert not result.allowable_mask.item()


def test_conductor_peak():
    # Differentiating M(x) gives tan(beta*x) = 1/(1+2*beta*h).
    r = solve_conductor_moment(shear_n=1e5, stand_off_m=2.5, soil_modulus_n_per_m2=6.4e6,
                               ei_nm2=1e9, n_nodes=11)
    u = math.atan(0.5)
    expected = 250000 * math.exp(-u) * (math.cos(u) + 3 * math.sin(u))
    assert r.max_moment_nm == pytest.approx(expected)


@pytest.mark.parametrize("mode,key,value", [
    ("drilling", "flexjoint_angle_mean_deg", math.nan),
    ("hang_off", "tj_stroke_m", 0),
])
def test_atlas_limits(mode, key, value):
    cfg = atlas.load_config()
    row = cfg["criteria"] if mode == "drilling" else cfg["stackups"]["rsu_a"]
    row[key] = value
    point = dict(config=f"rsu_a__{mode}", offset_pct=4, current_speed_mps=0)
    with pytest.raises(ValueError, match=key):
        atlas.governing_utilisation(point, cfg=cfg)


def test_boundary_gate():
    built = atlas.build_atlas()
    validation = built.validation
    # The midpoint on the first current interval interpolates its two ends.
    point = dict(config="rsu_b__drilling", offset_pct=1, current_speed_mps=0.125)
    exact = atlas.governing_utilisation(point, cfg=atlas.load_config())
    assert exact == pytest.approx(0.816457, abs=1e-6)
    assert built.predict(point).value == pytest.approx((0.687870 + 1.202217) / 2, abs=1e-6)
    assert validation["max_rel_error"] == pytest.approx(0.1574936)
    assert not validation["passes"]
    worst = max(max(errors) for axes in validation["local_error_map"].values()
                for errors in axes.values())
    assert validation["max_rel_error"] == worst
    assert validation["passes"] == (worst <= 0.10)


CALM = Weather(0, 0, 0)
NO_DRAG = DriftVessel(1e8, 0, 0, 0, 0, 0, 0, 0)


def circles(track, radius):
    return watch_circles(track, radius, disconnect_sequence_s=60, preparation_s=20)


def test_reverse_circle():
    vessel = generic.generic_vessel(generic.load_generic(), "bow_on")
    track = simulate_drift(vessel, CALM, duration_s=120, fault_thrust_n=-3e6)
    reverse = circles(track, 100)
    assert reverse.disconnect_time_s == pytest.approx(85.88, abs=0.01)
    forward = simulate_drift(vessel, CALM, duration_s=120, fault_thrust_n=3e6)
    assert reverse == circles(forward, 100)


def test_reverse_crossing_after_off_grid_cutoff():
    cfg = generic.load_generic()
    row = cfg["station_loss"]["scenarios"]["loop_current"]
    # The 70 s cutoff is between step boundaries. The vessel crosses -25 m
    # and returns inside the circle between 90 and 105 s.
    scenario = dict(vessel=generic.generic_vessel(cfg, row["heading"]),
                    weather=generic.scenario_weather(row), duration_s=np.int32(180),
                    fault_thrust_n=-5e6, fault_duration_s=np.int32(70))
    track = simulate_drift(**scenario, step_s=np.int32(15))
    assert 70 in track.time_s
    assert np.max(np.abs(track.offset_m[track.time_s <= 105])) < 25
    first = circles(track, np.int32(25)).disconnect_time_s
    assert first == pytest.approx(91.573571, abs=1e-6)
    assert track.offset_at(first) == pytest.approx(-25, abs=1e-9)
    # Independent integration of the two thrust phases gives 91.559970 s.
    # Resolve the outbound contact and the turn separately on the finer grid.
    fine = simulate_drift(**scenario, step_s=0.5)
    assert circles(fine, 25).disconnect_time_s == pytest.approx(91.559970, abs=1e-6)
    assert fine.offset_at(95.16) == pytest.approx(-25.097301, abs=1e-6)
    assert fine.offset_at(105) > -25


def test_drift_rejects_invalid_mass_inputs_before_arithmetic():
    for name in ("displacement_kg", "added_mass_ratio", "wave_drift_coefficient"):
        for bad in BAD_NUMBERS:
            with pytest.raises((TypeError, ValueError), match=name):
                simulate_drift(replace(NO_DRAG, **{name: bad}), CALM, duration_s=1)


@pytest.mark.parametrize("cutoff", [5, 5.2])
def test_thrust_impulse(cutoff):
    track = simulate_drift(NO_DRAG, CALM, duration_s=120, fault_thrust_n=3e6,
                           fault_duration_s=cutoff)
    assert track.offset_m[-1] == pytest.approx(0.03 * cutoff * (120 - cutoff / 2))
    assert circles(track, 17.5).status == "ok"


def test_partial_step():
    track = simulate_drift(NO_DRAG, CALM, duration_s=122, step_s=5, fault_thrust_n=3e6)
    assert track.time_s[-1] == 122
    assert track.offset_m[-1] == pytest.approx(0.015 * 122**2)
    assert circles(track, 220).status == "ok"


DIRECT = dict(section=SECTION, water_depth_m=1500, tension_n=3e6, current_speed_mps=0)


def test_direct_angles():
    with pytest.raises(ValueError, match="mean"):
        screen_operability_direct(**DIRECT, offset_pct=4, bottom_tension_n=6e5,
                                  criteria=EnvelopeCriteria(math.nan, 4, 0.67))


def test_window_limits():
    cfg = generic.load_generic()
    model = generic.generic_model(cfg, 1500, "background")
    with pytest.raises(ValueError, match="mean"):
        limits = replace(generic.generic_criteria(cfg)["drilling"], mean_angle_limit_deg=math.nan)
        model.offset_window(0, limits, [60, 70])


def test_zero_tension():
    with pytest.raises(ValueError, match="tension"):
        generic.generic_model(generic.load_generic(), 1500, "background", top_tension_n=0)


def test_operating_maximum():
    assert flexjoint_utilisation(0, LIMITS, dyn_angle_deg=4.5, fj_max_limit_deg=9) == 4.5 / 4


def test_direct_selector():
    with pytest.raises(ValueError, match="constant_tension"):
        screen_operability_direct(**DIRECT, offset_pct=3, constant_tension="false")


BEAM = dict(length_m=1000, top_offset_m=30, tension_n=5e6, ei_nm2=2e8)
SPRING = dict(bottom_tension_n=5e5, line_load_n_per_m=0, base_rotational_stiffness_nm_per_rad=1e7)


def test_midspan_peak():
    r = solve_static_response(length_m=50, top_offset_m=0, tension_n=5e6, ei_nm2=5e8,
                              current_load_n_per_m=500, n_nodes=4, constant_tension=True)
    assert r.max_bending_moment_nm == pytest.approx(50000 * (1 - 1 / math.cosh(2.5)))
    assert r.peak_location_m == 25


def test_angle_warning():
    varying = solve_static_response(**BEAM, bottom_tension_n=5e5, current_load_n_per_m=0)
    mean = solve_static_response(**(BEAM | dict(tension_n=2.75e6)), constant_tension=True,
                                 current_load_n_per_m=0)
    # Independent integration of -EI*s'' + T*s = C with integral(s) = 30 m.
    assert varying.angle_lower_deg == pytest.approx(5.839349, abs=1e-5)
    assert varying.angle_lower_deg / mean.angle_lower_deg > 3.39
    assert "up to about 2" not in mean.notes[0]


def test_beam_selector():
    with pytest.raises(ValueError, match="constant_tension"):
        solve_static_response(**BEAM, current_load_n_per_m=0, constant_tension="false")


@pytest.mark.parametrize("spring", [True, False])
@pytest.mark.parametrize("offset", [True, False])
def test_finite_beam(spring, offset):
    args = BEAM | dict(bottom_tension_n=5e5)
    if offset:
        args["top_offset_m"] = math.nan
    load = 0 if offset else math.nan
    with pytest.raises(ValueError, match="offset|load"):
        if spring:
            solve_static_response_base_spring(**args, line_load_n_per_m=load,
                                              base_rotational_stiffness_nm_per_rad=1e7)
        else:
            solve_static_response(**args, current_load_n_per_m=load)


@pytest.mark.parametrize("limit", [math.nan, 90])
def test_spring_limit(limit):
    with pytest.raises(ValueError, match="small_angle_limit"):
        solve_static_response_base_spring(**BEAM, **SPRING, small_angle_limit_deg=limit)


@pytest.mark.parametrize("stiffness", [True, False])
def test_spring_stiffness(stiffness):
    with pytest.raises((TypeError, ValueError), match="stiffness"):
        solve_static_response_base_spring(
            **BEAM, **(SPRING | dict(base_rotational_stiffness_nm_per_rad=stiffness)))


@pytest.mark.parametrize("cutoff", [math.nan, -1.0, -math.inf, None, True, np.bool_(False),
                                    1j, np.timedelta64(90, "s"), "90"])
def test_bad_cutoff_is_refused(cutoff):
    # A NaN cutoff used to drop the 3 MN fault entirely (t < NaN is False).
    with pytest.raises((TypeError, ValueError)):
        simulate_drift(NO_DRAG, CALM, duration_s=120, fault_thrust_n=3e6,
                       fault_duration_s=cutoff)


def test_cutoff_domain():
    endless = simulate_drift(NO_DRAG, CALM, duration_s=10, fault_thrust_n=3e6)
    assert endless.offset_m[-1] == pytest.approx(0.015 * 10**2)
    whole = simulate_drift(NO_DRAG, CALM, duration_s=10, fault_thrust_n=3e6,
                           fault_duration_s=np.int32(5))
    assert whole.offset_m[-1] == pytest.approx(0.03 * 5 * (10 - 5 / 2))
    none = simulate_drift(NO_DRAG, CALM, duration_s=10, fault_thrust_n=3e6,
                          fault_duration_s=0)
    assert none.offset_m[-1] == 0
    with pytest.raises(ValueError):
        endless.time_to(math.nan)
