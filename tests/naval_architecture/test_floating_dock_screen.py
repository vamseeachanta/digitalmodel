"""Floating-dock lift screen against closed-form box hydrostatics (#5868).

Comparator class: closed-form. Every expected value below is worked by hand from
box geometry (volume, centroid, b**3 / 12 and the parallel-axis term) in the test,
not read back from the module.
"""

import math

import pytest

from digitalmodel.naval_architecture.floating_dock_screen import (
    DockedShip,
    FloatingDock,
    dock_stage,
    free_surface_moment_rectangular,
    screen_lift,
)

RHO = 1.025  # t/m3, the repository's seawater density


@pytest.fixture
def dock():
    return FloatingDock(length_m=200.0, breadth_m=40.0, pontoon_depth_m=4.0,
                        wall_width_m=4.0, wall_top_m=16.0,
                        lightship_t=8000.0, lightship_kg_m=7.0)


@pytest.fixture
def ship():
    return DockedShip(length_m=150.0, breadth_m=28.0, mass_t=12000.0,
                      kg_above_keel_m=9.0, block_height_m=1.5)


def test_pontoon_stage_is_a_plain_box(dock, ship):
    s = dock_stage(dock, ship, 3.0, ballast_kg_m=1.0, free_surface_moment_t_m=0.0)
    assert s.waterplane == "pontoon"
    assert s.kb_m == pytest.approx(1.5)
    assert s.bm_m == pytest.approx(40.0**2 / (12.0 * 3.0))  # B^2 / 12T
    assert s.displacement_t == pytest.approx(RHO * 200 * 40 * 3)
    assert s.ballast_t == pytest.approx(24600.0 - 8000.0 - 12000.0)
    assert s.block_reaction_t == pytest.approx(12000.0)


def test_walls_only_stage_hand_calculation(dock, ship):
    s = dock_stage(dock, ship, 5.0, ballast_kg_m=1.0, free_surface_moment_t_m=0.0)
    assert s.waterplane == "walls only"
    v = 200 * 40 * 4 + 2 * 200 * 4 * 1  # pontoon + 1 m of walls
    kb = (32000 * 2.0 + 1600 * 4.5) / v
    i_walls = 2 * (200 * 4**3 / 12 + 200 * 4 * 18.0**2)
    disp = RHO * v
    ballast = disp - 8000 - 12000
    kg = (8000 * 7 + 12000 * (4 + 1.5 + 9) + ballast * 1.0) / disp
    assert s.kb_m == pytest.approx(kb)
    assert s.bm_m == pytest.approx(i_walls / v)
    assert s.kg_m == pytest.approx(kg)
    assert s.gm_fluid_m == pytest.approx(kb + i_walls / v - kg)
    assert s.gm_fluid_m == pytest.approx(10.5136, abs=5e-4)


def test_weight_equals_displacement(dock, ship):
    """Conservation: dock, ship and ballast weigh what the boxes displace."""
    for draft in (3.0, 5.0, 8.0):
        s = dock_stage(dock, ship, draft, 1.0, 0.0)
        assert 8000 + 12000 + s.ballast_t == pytest.approx(s.displacement_t)


def test_walls_and_ship_stage_adds_ship_waterplane(dock, ship):
    s = dock_stage(dock, ship, 8.0, 1.0, 0.0)
    assert s.waterplane == "walls and ship"
    v_ship = 150 * 28 * 2.5
    assert s.block_reaction_t == pytest.approx(12000 - RHO * v_ship)
    v = 32000 + 2 * 200 * 4 * 4 + v_ship
    i = 2 * (200 * 4**3 / 12 + 200 * 4 * 18.0**2) + 150 * 28**3 / 12
    assert s.bm_m == pytest.approx(i / v)
    assert s.feasible


def test_ship_floating_off_the_blocks_is_infeasible(dock, ship):
    s = dock_stage(dock, ship, 10.0, 1.0, 0.0)
    assert not s.feasible
    assert "floats off" in s.note


def test_free_surface_correction(dock, ship):
    fsm = free_surface_moment_rectangular([(25.0, 8.0)] * 4)
    assert fsm == pytest.approx(RHO * 4 * 25 * 8**3 / 12)
    clean = dock_stage(dock, ship, 5.0, 1.0, 0.0)
    slack = dock_stage(dock, ship, 5.0, 1.0, fsm)
    assert clean.gm_fluid_m - slack.gm_fluid_m == pytest.approx(fsm / clean.displacement_t)


def test_screen_finds_walls_only_band_and_applies_caller_limit(dock, ship):
    stages = [(8.0, 1.5, 0.0), (5.0, 1.0, 0.0), (3.0, 0.5, 0.0)]
    result = screen_lift(dock, ship, stages, gm_limit_m=1.0)
    assert result.governing.waterplane == "walls only"
    assert result.passes is True
    assert screen_lift(dock, ship, stages, gm_limit_m=20.0).passes is False


@pytest.mark.parametrize("bad", [math.nan, math.inf, -1.0, True])
def test_rejects_bad_draft(dock, ship, bad):
    with pytest.raises(ValueError):
        dock_stage(dock, ship, bad, 1.0, 0.0)


def test_rejects_draft_above_walls_and_wide_ship(dock, ship):
    with pytest.raises(ValueError):
        dock_stage(dock, ship, 17.0, 1.0, 0.0)
    wide = DockedShip(150.0, 33.0, 12000.0, 9.0, 1.5)
    with pytest.raises(ValueError):
        dock_stage(dock, wide, 5.0, 1.0, 0.0)


def test_pontoon_awash_needs_transition_analysis(dock, ship):
    with pytest.raises(ValueError, match="awash"):
        dock_stage(dock, ship, 4, 1, 0)
