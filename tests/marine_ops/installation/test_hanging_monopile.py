# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Hanging monopile coupled with a jack-up: balance, limits, trends and independent checks."""

import copy
import math
from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation import hanging_monopile as hm
from digitalmodel.marine_ops.installation.hanging_monopile_checks import (
    PUBLISHED_SWING_S,
    beam_periods,
    published_pile,
    published_system,
    run_checks,
    swing_period_hand,
)
from digitalmodel.marine_ops.installation.hanging_monopile_lowering import (
    Lowering,
    lowering_profile,
    simulate,
    time_near_resonance,
)
from digitalmodel.marine_ops.installation.hanging_monopile_report import calculate, sweep_depths
from digitalmodel.solvers.openfoam.validation.maccamy_fuchs import maccamy_fuchs_force

ROOT = Path(__file__).resolve().parents[3]
CONFIG = yaml.safe_load(
    (ROOT / "examples/workflows/hanging-monopile/input.yml").read_text(encoding="utf-8"))["hanging_monopile"]


@pytest.fixture(scope="module")
def system():
    return hm.System.from_mapping(CONFIG)


@pytest.mark.parametrize("depth", [0.0, 20.0, 40.0, 41.0, 45.0, 50.0, 75.0])
def test_vertical_loads_balance_and_hook_lets_go(system, depth):
    place = hm.position(system, depth)
    weight = system.pile.mass_kg * hm.GRAVITY
    assert place.hook_load_N + place.soil_load_N + place.buoyancy_N == pytest.approx(weight)
    assert place.penetration_m == pytest.approx(max(depth - 40.0, 0.0))
    assert (place.hook_load_N == pytest.approx(0.0, abs=1e-6)) == (place.penetration_m >= 10.0)


@pytest.mark.parametrize("draft", sorted(PUBLISHED_SWING_S))
def test_swing_period_matches_published_curve(draft):
    # The closed form and the matrices each against values read from the published plot.
    pile, crane = published_pile()
    assert swing_period_hand(pile, crane, draft, buoyancy=False) == pytest.approx(PUBLISHED_SWING_S[draft], rel=0.01)
    periods = hm.natural_modes(published_system(1e12), draft).pile_alone_s
    assert periods[0] == pytest.approx(PUBLISHED_SWING_S[draft], rel=0.01)


def test_every_independent_check_passes(system):
    rows = run_checks(system, [float(value) for value in CONFIG["check_tip_depths_m"]])
    assert [row for row in rows if not row["passed"]] == []
    assert {row["check"].split(",")[0] for row in rows} == {"beam model", "hand formula", "published curve"}


def test_a_wrong_model_fails_the_beam_check(system):
    # The check has to be able to fail: a gripper 20% softer must show.
    softer = replace(system, crane=replace(system.crane, gripper_stiffness_N_m=2.4e7))
    reference = beam_periods(system, 45.0, element_m=5.0, pile_bending_factor=30.0)
    assert abs(hm.natural_modes(softer, 45.0).coupled_s[1] / reference[1] - 1.0) > 0.01


def test_two_body_limit_is_the_closed_form(system):
    # Rigid gripper, no water, pile centre of gravity at the gripper and almost no gravity
    # restoring: the hull simply carries the pile mass as well.
    light = replace(system, crane=hm.Crane(1e7, 55.0, 1e12), site=replace(system.site, water_density_kg_m3=1e-6))
    modes = hm.natural_modes(light, 0.0)
    jackup = hm.jackup_properties(light)
    expected = 2.0 * math.pi * math.sqrt((jackup["mass_kg"] + light.pile.mass_kg) / jackup["stiffness_N_m"])
    assert np.min(np.abs(modes.coupled_s - expected)) < 1e-3 * expected


def test_public_trend(system):
    depths = np.arange(0.0, 41.0, 2.0)
    modes = [hm.natural_modes(system, depth) for depth in depths]
    coupling = np.array([mode.coupling for mode in modes])
    swing = np.array([mode.pile_alone_s[0] for mode in modes])
    # In the water: strongest coupling in the first 10 m, then a longer pile period and separation.
    assert depths[coupling.argmax()] < 10.0
    assert coupling[depths >= 12.0].max() < 0.1 < 0.5 < coupling.max()
    assert np.all(np.diff(swing) > 0.0)
    # In the soil: every period shortens with penetration.
    buried = np.array([hm.natural_modes(system, depth).coupled_s for depth in np.arange(42.0, 76.0, 3.0)])
    assert np.all(np.diff(buried, axis=0) < 0.0)
    assert hm.natural_modes(system, 42.0).pile_alone_s[0] < 0.2 * swing[-1]


@pytest.mark.parametrize("depth", [5.0, 30.0, 40.3, 60.0])
def test_mode_shares_and_references(system, depth):
    modes = hm.natural_modes(system, depth)
    assert modes.jackup_share.sum() == pytest.approx(1.0)
    assert 0.0 <= modes.coupling <= 1.0
    assert np.all(np.diff(modes.coupled_s) < 0.0)
    # Holding the hull still is a constraint, so the pile periods interlace the coupled ones.
    assert modes.coupled_s[0] >= modes.pile_alone_s[0] >= modes.coupled_s[1]


def test_pile_wave_load_is_maccamy_fuchs_at_the_seabed(system):
    waves = hm.wave_field(system, [0.6, 0.9, 1.4])
    load = hm.wave_load(system, hm.position(system, system.site.water_depth_m), waves)
    for i, omega in enumerate(waves.omega_rad_s):
        expected = maccamy_fuchs_force(2.0, 2 * math.pi / omega, 40.0, 11.0, rho=1025.0, g=hm.GRAVITY)
        assert abs(load[i, 1]) == pytest.approx(expected["F_amplitude"], rel=1e-6)


def test_base_shear_meets_horizontal_equilibrium(system):
    # All horizontal load and inertia of hull, legs and hanging pile must arrive at the spudcans.
    quiet = replace(system, damping_ratio=1e-9)
    waves = hm.wave_field(quiet, [0.35, 0.8, 1.3])
    place = hm.position(quiet, 30.0)
    result = hm.response(quiet, place, waves)
    mass = hm.mass_matrix(quiet, place)
    omega2 = waves.omega_rad_s**2
    inertia = omega2 * (hm.jackup_properties(quiet)["direct_mass_kg"] * result.motion[:, 0]
                        + result.motion[:, 1:] @ mass[1, 1:])
    applied = waves.legs_total_N + hm.wave_load(quiet, place, waves)[:, 1]
    np.testing.assert_allclose(result.base_shear_N_m, applied + inertia, rtol=1e-5)


def test_time_domain_agrees_with_the_spectrum_at_a_fixed_depth(system):
    time, depth = lowering_profile([{"from_m": 17.0, "to_m": 17.0, "hold_s": 1600.0}], 0.2)
    run = simulate(system, time, depth, hs_m=1.5, tp_s=8.0, seeds=range(1, 19))
    omega = np.linspace(0.25, 3.5, 900)
    spectrum = hm.jonswap(omega, 1.5, 8.0)
    result = hm.response(system, hm.position(system, 17.0), hm.wave_field(system, omega))
    expected = hm.standard_deviation(result.gripper_force_N_m, spectrum, omega)
    settled = run.time_s > 200.0
    assert 4.0 * run.elevation_m[settled].std() == pytest.approx(1.5, rel=0.05)
    assert run.gripper_force_N[settled].std() == pytest.approx(expected, rel=0.08)


def test_time_near_resonance_counts_each_mode():
    periods = np.array([[8.0, 6.0, 2.0], [9.0, 6.9, 2.0], [12.0, 8.0, 2.0], [12.0, 5.0, 2.0]])
    run = Lowering(np.arange(4) * 0.5, np.zeros(4), np.zeros((4, 1)), np.zeros((4, 3, 1)), np.zeros((4, 1)), periods)
    result = time_near_resonance(run, 8.0, 0.15)
    assert result == {"mode_1_s": 1.0, "mode_2_s": 1.0, "mode_3_s": 0.0, "any_mode_s": 1.5}


def test_unstable_pile_is_reported(system):
    # Hook slack, no soil stiffness: only the gripper holds a pile that stands on its tip.
    site = replace(system.site, soil_stiffness_N_m2=0.0, soil_stiffness_gradient_N_m3=0.0,
                   self_weight_penetration_m=0.5)
    with pytest.raises(ValueError, match="statically unstable"):
        hm.natural_modes(replace(system, site=site), 42.0)


@pytest.mark.parametrize("table, key, value, message", [
    ("pile", "mass_kg", -1.0, "mass_kg must be positive"),
    ("pile", "mass_kg", True, "mass_kg must be a finite number"),
    ("pile", "lenght_m", 1.0, "does not match"),
    ("jackup", "leg_count", 2, "leg_count"),
    ("jackup", "leg_positions_m", [0.0], "leg_positions_m"),
    ("jackup", "leg_bending_stiffness_Nm2", 1.0e10, "P-delta"),
    ("site", "water_depth_m", float("nan"), "water_depth_m"),
    ("model", "damping_ratio", 1.0, "damping_ratio"),
])
def test_bad_inputs_are_rejected(table, key, value, message):
    config = {name: dict(CONFIG[name]) for name in ("pile", "crane", "jackup", "site", "model")}
    config[table][key] = value
    with pytest.raises(ValueError, match=message):
        hm.natural_modes(hm.System.from_mapping(config), 5.0)


def test_positions_outside_the_crane_are_rejected(system):
    with pytest.raises(ValueError, match="below the gripper"):
        hm.position(system, 93.0)
    with pytest.raises(ValueError, match="above the crane tip"):
        hm.position(replace(system, crane=replace(system.crane, tip_elevation_m=100.0)), 5.0)
    with pytest.raises(ValueError, match="zero or positive"):
        hm.position(system, -1.0)


def test_sweep_and_stage_inputs():
    depths = sweep_depths([{"start_m": 0, "stop_m": 1, "step_m": 0.5}, {"start_m": 1, "stop_m": 1.2, "step_m": 0.1}])
    np.testing.assert_allclose(depths, [0, 0.5, 1.0, 1.1, 1.2])
    with pytest.raises(ValueError, match="whole number"):
        sweep_depths([{"start_m": 0, "stop_m": 1, "step_m": 0.3}])
    with pytest.raises(ValueError, match="cannot raise"):
        lowering_profile([{"from_m": 5, "to_m": 1, "speed_m_s": 0.1}], 0.1)
    with pytest.raises(ValueError, match="where the last one ended"):
        lowering_profile([{"from_m": 1, "to_m": 5, "speed_m_s": 1}, {"from_m": 6, "to_m": 7, "speed_m_s": 1}], 0.1)
    config = copy.deepcopy(CONFIG)
    config["typo"] = {}
    with pytest.raises(ValueError, match="typo"):
        calculate(config)


@pytest.fixture
def lowering_system():
    base = published_system()
    return replace(base, pile=replace(base.pile, steel_density_kg_m3=7850),
                   jackup=replace(base.jackup, leg_mass_per_length_kg_m=10000))


def test_hold_at_soil_entry(lowering_system):
    time, depths = lowering_profile([
        dict(from_m=49.5, to_m=50.03, speed_m_s=.01),
        dict(from_m=50.03, to_m=50.03, hold_s=60),
        dict(from_m=50.03, to_m=50.5, speed_m_s=.01)], .2)
    run = simulate(lowering_system, time, depths, hs_m=1.5, tp_s=17, components=30)
    # Direct generalised eigenvalue at 0.03 m penetration.
    assert run.coupled_periods_s[300, 0] == pytest.approx(2*math.pi/math.sqrt(.1305264))
    assert time_near_resonance(run, 17, .05)["any_mode_s"] == pytest.approx(61.6)


def test_stationary_at_crane_limit(lowering_system):
    time = np.arange(51) * .2
    run = simulate(lowering_system, time, np.full_like(time, 98.8), hs_m=1.5, tp_s=10, components=30)
    assert run.coupled_periods_s[0] == pytest.approx([5.34431, .99750, .07788], abs=5e-6)


def test_elapsed_resonance():
    run = Lowering(np.arange(51) * .2, None, None, None, None, np.full((51, 3), 10.))
    assert time_near_resonance(run, 10, .1)["any_mode_s"] == pytest.approx(10)
    with pytest.raises(ValueError, match="tp_s"):
        time_near_resonance(run, np.nan, .1)


def test_short_wave_profile(lowering_system):
    waves = hm.wave_field(lowering_system, [1, 3.5])
    load = hm.wave_load(lowering_system, hm.position(lowering_system, 50), waves)
    # Integral of cosh(k*z) through the water column.
    integral = np.sinh(50 * waves.wave_number_rad_m) / waves.wave_number_rad_m
    np.testing.assert_allclose(load[:, 1], waves.pile_seabed_load_N_m * integral)
    np.testing.assert_allclose(waves.legs_total_N, 4 * waves.leg_seabed_load_N_m * integral)


def test_rigid_gripper_added_inertia(lowering_system):
    rows = run_checks(replace(lowering_system, added_mass_coefficient=.5), [20])
    row = next(r for r in rows if r["check"].startswith("hand formula, pile") and r["tip_depth_m"] == 50)
    # Rod and internal water plus half the external cylinder, I = 1.98412e10 kg m².
    assert [row["model_s"], row["reference_s"]] == pytest.approx([19.1545]*2, abs=.0001)


@pytest.mark.parametrize("transfer,spectrum,omega", [([], [], []), ([1, 2], [1, 1], [1, 2, 3])])
def test_spectral_shape(transfer, spectrum, omega):
    with pytest.raises(ValueError):
        hm.standard_deviation(transfer, spectrum, omega)


@pytest.fixture
def partial_sweep(lowering_system):
    from dataclasses import asdict
    data = asdict(lowering_system)
    data["model"] = {k: data.pop(k) for k in ("damping_ratio", "added_mass_coefficient")}
    return calculate(dict(data, sweep=[dict(start_m=10, stop_m=30, step_m=10)],
                          waves=dict(frequency=dict(start_rad_s=.2, stop_rad_s=2.2, count=201),
                                     sea_states=[dict(hs_m=h, tp_s=8) for h in [3, 1]]),
                          check_tip_depths_m=[20], rao_tip_depths_m=[20], sensitivity=[]))


def test_equal_peak_periods(partial_sweep):
    row = partial_sweep["rows"][1]
    # Linear response triples at three times Hs.
    for name, small in (("gripper", .84214), ("base_shear", 3.29451)):
        values = sorted(v for k, v in row.items() if k.startswith(name + "_sig_"))
        assert values == pytest.approx([small, 3*small], abs=.00002)


def test_actual_seabed(partial_sweep):
    from digitalmodel.marine_ops.installation.hanging_monopile_report import summarise
    expected = 2 * math.pi / math.sqrt(.08091822)
    assert summarise(partial_sweep)["pile_alone_s"]["at_seabed"] == pytest.approx(expected)
    assert partial_sweep["sensitivity"][0]["pile_alone_at_seabed_s"] == pytest.approx(expected)
