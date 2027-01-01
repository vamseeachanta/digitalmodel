"""Hogging and sagging load strips for the box barge shell model (#9477 slice 2).

The stepped wave buoyancy is balanced on its own pieces, so it passes the
1e-9 balance of ``still_water_from_strips`` and the shell model carries it.
It converges to the cosine balance of ``box_barge_wave_bending``.
"""

from __future__ import annotations

from math import pi

import numpy as np
import pytest

from digitalmodel.naval_architecture.box_barge_shell_model import (
    BoxBargeShellInput,
    build_box_barge_shell_model,
)
from digitalmodel.naval_architecture.box_barge_wave_bending import (
    WeightStrip,
    box_barge_wave_bending,
    box_barge_wave_load_strips,
)
from digitalmodel.naval_architecture.hull_girder_screening import still_water_from_strips

RHO, B, D, L, H = 1.025, 20.0, 8.0, 100.0, 5.0
UNIFORM = (WeightStrip(L, RHO * B * 4.0),)  # 4 m draft, 8 m depth
# Closed form for a uniform box on a cosine wave of its own length:
# M_mid = rho B H L^2 / (4 pi^2), hogging positive.
M_CLOSED = RHO * B * H * L**2 / (4 * pi**2)
STEPPED = tuple(  # uneven weight, four strips
    WeightStrip(end, w) for end, w in ((20, 70.0), (50, 95.0), (80, 90.0), (100, 75.0))
)


def _strips(case, weights=UNIFORM, pieces=50):
    return box_barge_wave_load_strips(
        weights, breadth_m=B, depth_m=D, water_density_t_m3=RHO,
        wave_height_m=H, wave_length_m=L, case=case, pieces_per_strip=pieces,
    )


@pytest.mark.parametrize("case,sign", [("hogging", 1.0), ("sagging", -1.0)])
def test_uniform_barge_midship_moment_approaches_closed_form(case, sign):
    result = still_water_from_strips(_strips(case, pieces=200))
    m_mid = float(np.interp(L / 2, np.asarray(result.x_m), np.asarray(result.bending_moment_t_m)))
    assert m_mid == pytest.approx(sign * M_CLOSED, rel=1e-4)


def test_still_case_gives_uniform_buoyancy_equal_to_weight():
    strips = _strips("still", pieces=3)
    assert len(strips) == 3
    for s in strips:
        assert s.buoyancy_t_per_m == pytest.approx(RHO * B * 4.0, rel=1e-12)
        assert s.weight_t_per_m == RHO * B * 4.0


def test_weight_steps_are_kept_and_pieces_are_even():
    strips = _strips("hogging", weights=STEPPED, pieces=8)
    ends = [s.x_end_m for s in strips]
    assert len(strips) == 32
    assert ends[7] == 20 and ends[15] == 50 and ends[23] == 80 and ends[-1] == 100
    assert [s.weight_t_per_m for s in strips[:8]] == [70.0] * 8


@pytest.mark.parametrize("case", ["hogging", "sagging"])
def test_uneven_barge_converges_to_the_cosine_balance(case):
    exact = box_barge_wave_bending(
        STEPPED, breadth_m=B, depth_m=D, water_density_t_m3=RHO,
        wave_height_m=H, wave_length_m=L, case=case, stations_per_strip=2000,
    )
    stepped = still_water_from_strips(_strips(case, weights=STEPPED, pieces=100))
    peak = float(np.max(np.abs(np.asarray(exact.bending_moment_t_m))))
    on_exact_x = np.interp(exact.x_m, np.asarray(stepped.x_m), np.asarray(stepped.bending_moment_t_m))
    assert float(np.max(np.abs(on_exact_x - np.asarray(exact.bending_moment_t_m)))) < 1e-3 * peak


@pytest.mark.parametrize("case", ["hogging", "sagging"])
def test_shell_model_carries_the_wave_strips(case):
    strips = _strips(case, weights=STEPPED, pieces=10)
    barge = BoxBargeShellInput(
        length_m=L, breadth_m=B, depth_m=D, deck_thickness_m=0.014,
        bottom_thickness_m=0.016, side_thickness_m=0.012,
        end_bulkhead_thickness_m=0.010, youngs_modulus_pa=2.06e11,
        poissons_ratio=0.3, strips=strips,
    )
    model = build_box_barge_shell_model(barge, 1, 4, 2)  # stations at strip ends
    assert model.load_balance["force_fraction"] < 1e-9
    assert model.load_balance["moment_fraction"] < 1e-9
    result = still_water_from_strips(strips)
    expected = np.interp(model.station_x_m, np.asarray(result.x_m), np.asarray(result.bending_moment_t_m))
    peak = float(np.max(np.abs(np.asarray(result.bending_moment_t_m))))
    assert np.allclose(model.station_moment_t_m, expected, rtol=0, atol=1e-9 * peak)


def test_trough_that_uncovers_the_bottom_is_refused():
    with pytest.raises(ValueError, match="uncovers the bottom"):
        box_barge_wave_load_strips(
            UNIFORM, breadth_m=B, depth_m=D, water_density_t_m3=RHO,
            wave_height_m=9.0, wave_length_m=L, case="hogging",
        )


def test_crest_over_the_deck_is_refused():
    with pytest.raises(ValueError, match="deck edge"):
        box_barge_wave_load_strips(
            UNIFORM, breadth_m=B, depth_m=5.0, water_density_t_m3=RHO,
            wave_height_m=3.0, wave_length_m=L, case="sagging",
        )


@pytest.mark.parametrize("bad", [
    {"case": "storm"}, {"pieces_per_strip": 0}, {"wave_height_m": -1.0},
    {"breadth_m": 0.0}, {"wave_length_m": float("nan")},
])
def test_bad_inputs_are_refused(bad):
    kwargs = dict(breadth_m=B, depth_m=D, water_density_t_m3=RHO,
                  wave_height_m=H, wave_length_m=L, case="hogging")
    kwargs.update(bad)
    with pytest.raises(ValueError):
        box_barge_wave_load_strips(UNIFORM, **kwargs)


def test_single_piece_is_refused_by_name():
    # One piece has its midpoint at midlength: trim is undetermined (#9762 review).
    with pytest.raises(ValueError, match="at least two pieces"):
        box_barge_wave_load_strips(
            UNIFORM, breadth_m=B, depth_m=D, water_density_t_m3=RHO,
            wave_height_m=0.0, wave_length_m=L, case="still", pieces_per_strip=1,
        )


def test_pieces_that_cannot_resolve_the_wave_are_refused():
    # 20 pieces of 5 m on a 5 m wave average the wave out (#9762 review).
    with pytest.raises(ValueError, match="pieces per wave length"):
        box_barge_wave_load_strips(
            UNIFORM, breadth_m=B, depth_m=D, water_density_t_m3=RHO,
            wave_height_m=1.0, wave_length_m=5.0, case="hogging", pieces_per_strip=20,
        )


def test_default_pieces_on_a_wave_as_long_as_the_barge_are_accepted():
    # 99 m / 20 gives 4.950000000000003 m by linspace; the floor is 4.95 m (#9763 review).
    strips = box_barge_wave_load_strips(
        (WeightStrip(99.0, 80.0),), breadth_m=B, depth_m=D, water_density_t_m3=RHO,
        wave_height_m=2.0, wave_length_m=99.0, case="hogging",
    )
    assert len(strips) == 20
