"""Checks for the separator upset level screen (#9657).

Every expected value is an independent hand or closed-form solution written in
this file; none is captured from the engine:

* geometry against the full-vessel formulas and numerical quadrature of the
  slice areas;
* constant area and constant net flow: h(t) = h0 + Q t / A;
* constant net flow in a horizontal vessel: t = (V(L) - V0) / Q, with V from
  the circular-segment formula evaluated here;
* draining a vertical vessel through a fixed valve: Q = k sqrt(h), so
  h(t) = (sqrt(h0) - k t / (2 A))^2 (Torricelli form; the density cancels);
* the IEC 60534-2-1 Kv equation evaluated by hand;
* the mass balance at every step and a halved time step (< 0.1 % change).
"""

import math

import pytest

from digitalmodel.production_engineering.separator_upset import (
    ControlValve,
    LevelController,
    LevelSwitch,
    Upset,
    Vessel,
    horizontal_head_pair_volume_m3,
    horizontal_segment_area_m2,
    separator_upset,
    valve_liquid_flow_m3_s,
)

G = 9.80665
P_SEP = 10.0e5
P_DOWN = 8.0e5


def _quad(f, a, b, n=20000):
    """Composite Simpson rule."""
    h = (b - a) / n
    s = f(a) + f(b)
    for i in range(1, n):
        s += (4 if i % 2 else 2) * f(a + i * h)
    return s * h / 3.0


def _segment(h, r):
    return r * r * math.acos((r - h) / r) - (r - h) * math.sqrt(2 * r * h - h * h)


# --------------------------------------------------------------------------
# Geometry
# --------------------------------------------------------------------------


def test_horizontal_full_and_half_volumes():
    r = 1.5
    assert horizontal_segment_area_m2(2 * r, r) == pytest.approx(
        math.pi * r * r, rel=1e-12
    )
    assert horizontal_segment_area_m2(r, r) == pytest.approx(
        0.5 * math.pi * r * r, rel=1e-12
    )
    # two 2:1 heads = ellipsoid with semi-axes r, r, r/2 -> 4/3 pi r^2 (r/2)
    assert horizontal_head_pair_volume_m3(2 * r, r) == pytest.approx(
        2 * math.pi * r**3 / 3, rel=1e-12
    )
    assert horizontal_head_pair_volume_m3(r, r) == pytest.approx(
        math.pi * r**3 / 3, rel=1e-12
    )


@pytest.mark.parametrize("h", [0.1, 0.7, 1.5, 2.4, 2.95])
def test_horizontal_slices_match_quadrature(h):
    r = 1.5
    seg = _quad(lambda z: 2 * math.sqrt(max(z * (2 * r - z), 0.0)), 0.0, h)
    assert horizontal_segment_area_m2(h, r) == pytest.approx(seg, rel=1e-6)
    # ellipsoid slice at height z: ellipse with semi-axes r*s and (r/2)*s, s^2 = 1 - ((z-r)/r)^2
    heads = _quad(lambda z: math.pi * r * (r / 2) * (1 - ((z - r) / r) ** 2), 0.0, h)
    assert horizontal_head_pair_volume_m3(h, r) == pytest.approx(heads, rel=1e-9)


# --------------------------------------------------------------------------
# Valve equation (IEC 60534-2-1, Kv form)
# --------------------------------------------------------------------------


def test_valve_kv_hand_values():
    # Kv 100 m3/h, half open linear, 4 bar on water: 100 * 0.5 * sqrt(4) = 100 m3/h
    q, choked = valve_liquid_flow_m3_s(
        kv_m3_per_h=100,
        opening=0.5,
        characteristic="linear",
        pressure_drop_pa=4e5,
        density_kg_m3=1000,
    )
    assert q == pytest.approx(100 / 3600, rel=1e-12)
    assert not choked
    # equal percentage, R = 50, x = 0.5: f = 50^-0.5; oil 850 kg/m3, 1 bar
    q, _ = valve_liquid_flow_m3_s(
        kv_m3_per_h=100,
        opening=0.5,
        characteristic="equal_percentage",
        rangeability=50,
        pressure_drop_pa=1e5,
        density_kg_m3=850,
    )
    assert q == pytest.approx(100 * 50**-0.5 * math.sqrt(1 / 0.85) / 3600, rel=1e-12)
    # shut and reverse pressure drop pass nothing
    assert valve_liquid_flow_m3_s(
        kv_m3_per_h=100,
        opening=0.0,
        characteristic="linear",
        pressure_drop_pa=1e5,
        density_kg_m3=1000,
    ) == (0.0, False)
    assert valve_liquid_flow_m3_s(
        kv_m3_per_h=100,
        opening=1.0,
        characteristic="linear",
        pressure_drop_pa=-1e5,
        density_kg_m3=1000,
    ) == (0.0, False)


def test_valve_choked_limit_by_hand():
    # p1 = 10 bar, pv = 5 bar, pc = 50 bar, FL = 0.9
    ff = 0.96 - 0.28 * math.sqrt(5 / 50)
    dp_choked = 0.81 * (10e5 - ff * 5e5)
    q, choked = valve_liquid_flow_m3_s(
        kv_m3_per_h=50,
        opening=1.0,
        characteristic="linear",
        pressure_drop_pa=9e5,
        density_kg_m3=1000,
        inlet_pressure_pa_abs=10e5,
        pressure_recovery_factor_fl=0.9,
        vapour_pressure_pa_abs=5e5,
        critical_pressure_pa_abs=50e5,
    )
    assert choked
    assert q == pytest.approx(50 * math.sqrt(dp_choked / 1e5) / 3600, rel=1e-12)


# --------------------------------------------------------------------------
# Engine: hand and closed-form checks
# --------------------------------------------------------------------------


def _shut(**kw):
    return ControlValve(
        kv_m3_per_h=50,
        characteristic="linear",
        downstream_pressure_pa_abs=P_DOWN,
        fixed_opening=0.0,
        **kw,
    )


def test_constant_area_constant_net_flow_matches_hand_solution():
    d, qo, qw, h0, h_trip = 2.0, 0.010, 0.004, 1.0, 2.6
    area = math.pi * d * d / 4
    r = separator_upset(
        vessel=Vessel("vertical", d, 4.0, "ignored"),
        oil_inflow_m3_s=qo,
        water_inflow_m3_s=qw,
        oil_density_kg_m3=850,
        water_density_kg_m3=1025,
        separator_pressure_pa_abs=P_SEP,
        initial_liquid_level_m=h0,
        initial_interface_level_m=0.4,
        oil_valve=ControlValve(
            kv_m3_per_h=50,
            characteristic="linear",
            downstream_pressure_pa_abs=P_DOWN,
            outlet_level_m=0.5,
            fixed_opening=0.6,
        ),
        water_valve=_shut(),
        upset=Upset("stuck_closed", "oil"),
        level_switches=(LevelSwitch("LAHH", "liquid", h_trip, "rising"),),
        duration_s=700,
        time_step_s=1.0,
    )
    expected = (h_trip - h0) * area / (qo + qw)
    assert r.event("LAHH").time_s == pytest.approx(expected, rel=1e-9)
    assert r.event("LAHH").time_after_upset_s == pytest.approx(expected, rel=1e-9)
    # the level is linear in time
    for t, h in zip(r.times_s[::50], r.liquid_level_m[::50]):
        assert h == pytest.approx(min(h0 + (qo + qw) * t / area, 4.0), rel=1e-9)
    assert r.event("liquid carry-over").time_s == pytest.approx(
        (4.0 - h0) * area / (qo + qw), rel=1e-9
    )


@pytest.mark.parametrize("dt", [1.0, 0.5])
def test_vertical_draining_matches_closed_form(dt):
    d, kv, x, h0, h1 = 1.5, 30.0, 0.4, 3.0, 0.75
    area = math.pi * d * d / 4
    # Q = Kv x sqrt(rho g h / 1e5 / (rho / 1000)) / 3600 = k sqrt(h)
    k = kv * x * math.sqrt(G * 1000 / 1e5) / 3600
    r = separator_upset(
        vessel=Vessel("vertical", d, 4.0, "ignored"),
        oil_inflow_m3_s=0.0,
        water_inflow_m3_s=0.0,
        oil_density_kg_m3=850,
        water_density_kg_m3=1025,
        separator_pressure_pa_abs=P_DOWN,
        initial_liquid_level_m=h0,
        initial_interface_level_m=0.0,
        oil_valve=ControlValve(
            kv_m3_per_h=kv,
            characteristic="linear",
            downstream_pressure_pa_abs=P_DOWN,
            fixed_opening=x,
        ),
        water_valve=_shut(),
        upset=Upset("none"),
        level_switches=(LevelSwitch("LAL", "liquid", h1, "falling"),),
        duration_s=3000,
        time_step_s=dt,
    )
    expected = 2 * area * (math.sqrt(h0) - math.sqrt(h1)) / k
    assert r.event("LAL").time_s == pytest.approx(expected, rel=1e-5)
    for t, h in zip(r.times_s[::100], r.liquid_level_m[::100]):
        if t < 2 * area * math.sqrt(h0) / k * 0.95:
            assert h == pytest.approx(
                (math.sqrt(h0) - k * t / (2 * area)) ** 2, rel=1e-6
            )
    assert r.event("LAL").time_after_upset_s is None  # no upset applied


def _weir_case(upset, dt=1.0, duration=3600, switches=()):
    ctrl_o = LevelController(
        setpoint_m=0.9, gain_per_m=2.0, bias_opening=0.5, integral_time_s=300.0
    )
    ctrl_w = LevelController(
        setpoint_m=0.8, gain_per_m=2.0, bias_opening=0.5, integral_time_s=300.0
    )
    return separator_upset(
        vessel=Vessel(
            "horizontal",
            3.0,
            12.0,
            "2:1 ellipsoidal",
            weir_position_m=9.0,
            weir_height_m=1.8,
        ),
        oil_inflow_m3_s=0.05,
        water_inflow_m3_s=0.02,
        oil_density_kg_m3=850,
        water_density_kg_m3=1025,
        separator_pressure_pa_abs=P_SEP,
        initial_liquid_level_m=1.8,
        initial_interface_level_m=0.8,
        initial_bucket_level_m=0.9,
        oil_valve=ControlValve(
            kv_m3_per_h=150,
            characteristic="linear",
            downstream_pressure_pa_abs=P_DOWN,
            controller=ctrl_o,
        ),
        water_valve=ControlValve(
            kv_m3_per_h=80,
            characteristic="equal_percentage",
            rangeability=50,
            downstream_pressure_pa_abs=P_DOWN,
            controller=ctrl_w,
        ),
        upset=upset,
        level_switches=switches,
        duration_s=duration,
        time_step_s=dt,
    )


def test_water_valve_stuck_closed_horizontal_hand_solution():
    """Water in at a constant rate with the water valve shut: V_w = V0 + Qw t."""
    r_shell, lw, qw, start = 1.5, 9.0, 0.02, 600.0

    def v_inlet(
        h,
    ):  # inlet compartment: shell to the weir plus one 2:1 head (half the ellipsoid)
        head_pair = (
            0.5 * math.pi * (r_shell**2 * h - ((h - r_shell) ** 3 + r_shell**3) / 3)
        )
        return _segment(h, r_shell) * lw + 0.5 * head_pair

    res = _weir_case(
        Upset("stuck_closed", "water", start_s=start),
        switches=(LevelSwitch("LAHH interface", "interface", 1.5, "rising"),),
    )
    # the PI loop holds the interface near 0.8 m before the upset; start the hand
    # solution from the interface the run reports at the upset start
    i0 = res.times_s.index(start)
    v_start = v_inlet(res.interface_level_m[i0])
    assert res.event("LAHH interface").time_s == pytest.approx(
        start + (v_inlet(1.5) - v_start) / qw, rel=1e-6
    )
    # water reaches the crest when the inlet compartment holds no oil: resolved to one step
    assert res.event("water over weir").time_s == pytest.approx(
        start + (v_inlet(1.8) - v_start) / qw, abs=1.0
    )
    assert res.water_valve_opening[-1] == 0.0
    assert res.mass_balance_max_relative < 1e-10


def test_healthy_pi_control_holds_setpoints():
    res = _weir_case(Upset("none"), duration=7200)
    assert res.interface_level_m[-1] == pytest.approx(0.8, abs=1e-3)
    assert res.bucket_level_m[-1] == pytest.approx(0.9, abs=1e-3)
    assert not any(e.reached for e in res.events)
    assert all(e.status.startswith("not reached") for e in res.events)
    assert res.oil_retention_initial_s is not None and res.oil_retention_initial_s > 0
    assert res.choked_flow_checked["oil"].startswith("not checked")


@pytest.mark.parametrize(
    "upset",
    [
        Upset("stuck_closed", "water", start_s=600),
        Upset("stuck_open", "oil", start_s=600),
        Upset("stuck_at", "oil", start_s=600),
        Upset("stuck_at", "water", opening=0.2, start_s=300),
        Upset("inflow_step", start_s=300, oil_inflow_after_m3_s=0.09),
    ],
)
def test_mass_balance_closes_every_step(upset):
    res = _weir_case(upset)
    assert res.mass_balance_max_relative < 1e-10


def test_stuck_open_oil_valve_drains_bucket_and_blows_gas():
    res = _weir_case(
        Upset("stuck_open", "oil", start_s=600),
        switches=(LevelSwitch("LALL bucket", "bucket", 0.3, "falling"),),
    )
    lall = res.event("LALL bucket")
    blow = res.event("gas blow-by at oil outlet")
    assert lall.reached and blow.reached
    assert 600 < lall.time_s < blow.time_s
    assert lall.time_after_upset_s == pytest.approx(lall.time_s - 600)
    assert res.oil_retention_minimum_s < res.oil_retention_initial_s


def test_stuck_at_freezes_current_opening():
    res = _weir_case(Upset("stuck_at", "oil", start_s=600))
    i = res.times_s.index(600.0)
    assert set(res.oil_valve_opening[i + 1 :]) == {res.oil_valve_opening[i]}


def test_halving_time_step_changes_answers_by_less_than_0p1_percent():
    sw = (LevelSwitch("LALL bucket", "bucket", 0.3, "falling"),)
    a = _weir_case(Upset("stuck_open", "oil", start_s=600), dt=1.0, switches=sw)
    b = _weir_case(Upset("stuck_open", "oil", start_s=600), dt=0.5, switches=sw)
    ta, tb = (
        a.event("LALL bucket").time_after_upset_s,
        b.event("LALL bucket").time_after_upset_s,
    )
    assert abs(ta - tb) / tb < 1e-3
    sw = (LevelSwitch("LAHH interface", "interface", 1.5, "rising"),)
    a = _weir_case(Upset("stuck_closed", "water", start_s=600), dt=1.0, switches=sw)
    b = _weir_case(Upset("stuck_closed", "water", start_s=600), dt=0.5, switches=sw)
    ta, tb = (
        a.event("LAHH interface").time_after_upset_s,
        b.event("LAHH interface").time_after_upset_s,
    )
    assert abs(ta - tb) / tb < 1e-3


def test_results_carry_limits_and_references():
    res = _weir_case(Upset("none"), duration=10)
    assert any("not a HAZOP" in s for s in res.limits)
    assert any("60534-2-1" in s for s in res.method_references)


@pytest.mark.parametrize(
    "change",
    [
        {"initial_interface_level_m": 2.0},  # interface above liquid
        {"oil_density_kg_m3": 1100.0},  # oil heavier than water
        {"time_step_s": 0.0},
        {"initial_liquid_level_m": 5.0},  # above the vessel
        {"oil_inflow_m3_s": float("nan")},
    ],
)
def test_bad_inputs_raise(change):
    kw = dict(
        vessel=Vessel("vertical", 2.0, 4.0),
        oil_inflow_m3_s=0.01,
        water_inflow_m3_s=0.0,
        oil_density_kg_m3=850,
        water_density_kg_m3=1025,
        separator_pressure_pa_abs=P_SEP,
        initial_liquid_level_m=1.0,
        initial_interface_level_m=0.2,
        oil_valve=_shut(),
        water_valve=_shut(),
        upset=Upset("none"),
        duration_s=10,
        time_step_s=1.0,
    )
    kw.update(change)
    with pytest.raises(ValueError):
        separator_upset(**kw)


def test_weir_needs_horizontal_vessel_and_valve_needs_one_mode():
    with pytest.raises(ValueError):
        separator_upset(
            vessel=Vessel("vertical", 2.0, 4.0, weir_position_m=1.0, weir_height_m=1.0),
            oil_inflow_m3_s=0.01,
            water_inflow_m3_s=0.0,
            oil_density_kg_m3=850,
            water_density_kg_m3=1025,
            separator_pressure_pa_abs=P_SEP,
            initial_liquid_level_m=1.0,
            initial_interface_level_m=0.2,
            oil_valve=_shut(),
            water_valve=_shut(),
            upset=Upset("none"),
            duration_s=10,
            time_step_s=1.0,
        )
    with pytest.raises(ValueError):
        separator_upset(
            vessel=Vessel("vertical", 2.0, 4.0),
            oil_inflow_m3_s=0.01,
            water_inflow_m3_s=0.0,
            oil_density_kg_m3=850,
            water_density_kg_m3=1025,
            separator_pressure_pa_abs=P_SEP,
            initial_liquid_level_m=1.0,
            initial_interface_level_m=0.2,
            oil_valve=ControlValve(
                kv_m3_per_h=10,
                characteristic="linear",
                downstream_pressure_pa_abs=P_DOWN,
            ),
            water_valve=_shut(),
            upset=Upset("none"),
            duration_s=10,
            time_step_s=1.0,
        )
