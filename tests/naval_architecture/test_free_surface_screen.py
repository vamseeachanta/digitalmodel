"""Golden cases for the slack-tank free-surface screen (digitalmodel #9269)."""

import math

import pytest

from digitalmodel.naval_architecture.free_surface_screen import (
    slack_tank_free_surface_screen,
)
from digitalmodel.naval_architecture.semisub_stability import (
    Tank,
    free_surface_correction as semisub_free_surface_correction,
)

# Issue #9269 hand check: tank 20 m x 16 m, liquid 0.85 t/m3, water
# 1.025 t/m3, 20,000 m3 displaced, solid GM 1.00 m.
TANK = {"name": "3C", "length_m": 20.0, "breadth_m": 16.0,
        "liquid_density_t_m3": 0.85, "fill_state": "slack"}
SHIP = {"displaced_volume_m3": 20_000.0, "water_density_t_m3": 1.025,
        "solid_gm_m": 1.0}
LOSS_ONE = (0.85 / 1.025) * (20 * 16**3 / 12) / 20_000


def test_one_slack_tank_matches_issue_hand_check():
    out = slack_tank_free_surface_screen(tanks=[TANK], **SHIP)
    assert out["tanks"][0]["gm_loss_m"] == pytest.approx(0.283, abs=5e-4)
    assert out["tanks"][0]["gm_loss_m"] == pytest.approx(LOSS_ONE, rel=1e-12)
    assert out["effective_gm_m"] == pytest.approx(0.717, abs=5e-4)
    assert out["gm_effective_positive"] is True


def test_centreline_bulkhead_divides_loss_by_four():
    out = slack_tank_free_surface_screen(
        tanks=[{**TANK, "compartments": 2}], **SHIP)
    assert out["tanks"][0]["gm_loss_m"] == pytest.approx(LOSS_ONE / 4, rel=1e-12)
    assert out["effective_gm_m"] == pytest.approx(0.929, abs=5e-4)
    # The one-bulkhead option on an undivided tank gives the same figure.
    single = slack_tank_free_surface_screen(tanks=[TANK], **SHIP)
    option = single["tanks"][0]["options"]["one_more_lengthwise_bulkhead"]
    assert option["gm_loss_m"] == pytest.approx(LOSS_ONE / 4, rel=1e-12)
    assert option["gm_regained_m"] == pytest.approx(LOSS_ONE * 3 / 4, rel=1e-12)


@pytest.mark.parametrize("n", [3, 5])
def test_n_compartments_divide_loss_by_n_squared(n):
    out = slack_tank_free_surface_screen(
        tanks=[{**TANK, "compartments": n}], **SHIP)
    assert out["tanks"][0]["gm_loss_m"] == pytest.approx(LOSS_ONE / n**2, rel=1e-12)


@pytest.mark.parametrize("state", ["empty", "pressed_full"])
def test_full_and_empty_tanks_lose_nothing(state):
    out = slack_tank_free_surface_screen(
        tanks=[{**TANK, "fill_state": state}], **SHIP)
    assert out["tanks"][0]["gm_loss_m"] == 0.0
    assert out["effective_gm_m"] == pytest.approx(1.0)


def test_pressed_up_and_emptied_options_regain_the_whole_loss():
    out = slack_tank_free_surface_screen(tanks=[TANK], **SHIP)
    options = out["tanks"][0]["options"]
    for key in ("pressed_full", "emptied"):
        assert options[key]["gm_loss_m"] == 0.0
        assert options[key]["gm_regained_m"] == pytest.approx(LOSS_ONE)


def test_tanks_ranked_by_loss_and_summed():
    small = {**TANK, "name": "small", "breadth_m": 8.0}
    out = slack_tank_free_surface_screen(tanks=[small, TANK], **SHIP)
    assert out["ranking"] == ["3C", "small"]
    assert out["total_gm_loss_m"] == pytest.approx(LOSS_ONE * (1 + 1 / 8))


@pytest.mark.parametrize("count, heights", [
    (1, {"km_m": 8.3, "kg_m": 8.0}),
    (3, {"solid_gm_m": 0.9}),
])
def test_neutral_gm_is_not_positive_after_rounding(count, heights):
    # EN400 §4.8.3.1. Each tank costs 0.9 * 12 * 10**3 / (12 * 3000) = 0.3 m.
    tank = dict(TANK, length_m=12, breadth_m=10, liquid_density_t_m3=0.9, compartments=1)
    out = slack_tank_free_surface_screen(
        tanks=[tank] * count, displacement_t=3000, **heights)
    assert out["total_gm_loss_m"] == (0.3 if count == 1 else 0.9)
    assert out["effective_gm_m"] == 0.0
    assert out["gm_effective_positive"] is False
    assert out["warnings"]


def test_single_precision_heights_at_neutral_gm():
    import numpy as np

    tank = dict(TANK, length_m=12, breadth_m=10, liquid_density_t_m3=0.9, compartments=1)
    for heights in (dict(km_m=np.float32(8.3), kg_m=8), dict(solid_gm_m=np.float32(0.3))):
        out = slack_tank_free_surface_screen(tanks=[tank], displacement_t=3000, **heights)
        assert out["effective_gm_m"] == 0
        assert out["gm_effective_positive"] is False


def test_km_kg_and_displacement_mass_route_agree():
    out = slack_tank_free_surface_screen(
        tanks=[TANK], displacement_t=20_500.0, km_m=9.0, kg_m=8.0)
    assert out["solid_gm_m"] == pytest.approx(1.0)
    assert out["effective_gm_m"] == pytest.approx(1.0 - LOSS_ONE)


def test_zero_or_negative_effective_gm_is_said_plainly():
    out = slack_tank_free_surface_screen(
        tanks=[TANK], **{**SHIP, "solid_gm_m": 0.2})
    assert out["gm_effective_positive"] is False
    assert any("zero or negative" in w for w in out["warnings"])


def test_matches_semisub_stability_transverse_correction():
    tank = Tank("P1", x_m=(0.0, 20.0), y_m=(0.0, 16.0), z_m=(0.0, 10.0),
                density_t_m3=0.85)

    class _Semi:
        tanks = (tank,)

    trans, _ = semisub_free_surface_correction(_Semi(), 0.5, 20_500.0)
    out = slack_tank_free_surface_screen(
        tanks=[TANK], displacement_t=20_500.0, solid_gm_m=1.0)
    assert out["total_gm_loss_m"] == pytest.approx(trans, rel=1e-12)


@pytest.mark.parametrize("bad", [
    {"solid_gm_m": None},                                  # no GM at all
    {"km_m": 9.0, "kg_m": 8.0},                            # GM given twice
    {"water_density_t_m3": None},                          # volume without density
    {"displacement_t": 20_500.0},                          # displacement twice
])
def test_missing_or_double_inputs_are_refused(bad):
    kwargs = {**SHIP, **bad}
    kwargs = {k: v for k, v in kwargs.items() if v is not None}
    with pytest.raises(ValueError):
        slack_tank_free_surface_screen(tanks=[TANK], **kwargs)


@pytest.mark.parametrize("tanks", [None, True])
def test_invalid_tank_collection_names_the_input(tanks):
    with pytest.raises(ValueError, match="tanks"):
        slack_tank_free_surface_screen(tanks=tanks, **SHIP)


def test_tank_inputs_are_checked():
    with pytest.raises(ValueError):
        slack_tank_free_surface_screen(tanks=[], **SHIP)
    with pytest.raises(ValueError):
        slack_tank_free_surface_screen(tanks=[TANK] * 21, **SHIP)
    with pytest.raises(ValueError):
        slack_tank_free_surface_screen(
            tanks=[{k: v for k, v in TANK.items() if k != "fill_state"}], **SHIP)
    with pytest.raises(ValueError):
        slack_tank_free_surface_screen(
            tanks=[{**TANK, "compartments": 0}], **SHIP)
    with pytest.raises(ValueError):
        slack_tank_free_surface_screen(
            tanks=[{**TANK, "liquid_density_t_m3": math.nan}], **SHIP)


# One more bulkhead bisects ONE existing compartment and keeps the rest:
# (n - 1) parts of B/n and 2 parts of B/(2n), so the loss is
# LOSS_ONE * ((n - 1) / n**3 + 2 / (2 n)**3) = LOSS_ONE * (n - 3/4) / n**3
# (review thread on #9274). n = 2 gives 5/32 of the undivided loss.
@pytest.mark.parametrize("n, fraction", [
    (1, 1 / 4), (2, 5 / 32), (3, 9 / 4 / 27), (5, 17 / 4 / 125)])
def test_one_more_bulkhead_bisects_one_existing_compartment(n, fraction):
    out = slack_tank_free_surface_screen(
        tanks=[{**TANK, "compartments": n}], **SHIP)
    option = out["tanks"][0]["options"]["one_more_lengthwise_bulkhead"]
    assert option["gm_loss_m"] == pytest.approx(LOSS_ONE * fraction, rel=1e-12)
    assert option["gm_regained_m"] == pytest.approx(
        LOSS_ONE / n**2 - LOSS_ONE * fraction, rel=1e-12)
    assert option["compartments"] == n + 1
