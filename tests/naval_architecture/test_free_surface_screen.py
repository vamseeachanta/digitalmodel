"""Golden cases for the slack-tank free-surface screen (digitalmodel #9269)."""

import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.naval_architecture.free_surface_screen import (
    _loss_one_more_bulkhead,
    slack_tank_free_surface_screen,
)
from digitalmodel.naval_architecture.semisub_stability import (
    Tank,
    free_surface_correction as semisub_free_surface_correction,
)

# Issue #9269 hand check: tank 20 m x 16 m, liquid 0.85 t/m3, water
# 1.025 t/m3, 20,000 m3 displaced, solid GM 1.00 m.
TANK = {"name": "3C", "length_m": 20.0, "breadth_m": 16.0,
        "liquid_density_t_m3": 0.85, "fill_state": "slack", "compartments": 1}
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


def test_fill_options_remove_only_the_free_surface_correction():
    out = slack_tank_free_surface_screen(tanks=[TANK], **SHIP)
    options = out["tanks"][0]["options"]
    for key in ("pressed_full", "emptied"):
        assert options[key]["gm_loss_m"] == 0.0
        assert options[key]["free_surface_correction_removed_m"] == pytest.approx(LOSS_ONE)
        assert "gm_regained_m" not in options[key]
    limits = " ".join(out["limits"])
    assert "unchanged loading" in limits
    assert "recalculate displacement, KM and KG" in limits


def test_high_tank_can_reduce_gm_when_pressed_full():
    # USNA EN400, chapters 3–4. Freshwater box, 100 x 20 m, draft 4 m.
    tank = dict(TANK, breadth_m=8.0)
    out = slack_tank_free_surface_screen(tanks=[tank], displacement_t=8000, solid_gm_m=1)
    full = out["tanks"][0]["options"]["pressed_full"]
    assert full["free_surface_correction_removed_m"] == pytest.approx(0.090666667)
    # Add the upper metre of liquid at 11.5 m above keel.
    added = 20 * 8 * 1 * 0.85
    draft = (8000 + added) / (100 * 20)
    kg = 4 / 2 + 20**2 / (12 * 4) - 1
    full_kg = (8000 * kg + added * 11.5) / (8000 + added)
    full_gm = draft / 2 + 20**2 / (12 * draft) - full_kg
    assert full_gm - out["effective_gm_m"] == pytest.approx(-0.050850, abs=5e-7)


def test_compartments_required_even_for_an_undivided_tank():
    tank = TANK.copy()
    del tank["compartments"]
    with pytest.raises(ValueError, match="compartments"):
        slack_tank_free_surface_screen(tanks=[tank], **dict(SHIP, solid_gm_m=0.2))
    divided = slack_tank_free_surface_screen(
        tanks=[dict(tank, compartments=2)], **dict(SHIP, solid_gm_m=0.2))
    assert divided["effective_gm_m"] == pytest.approx(0.129236, abs=5e-7)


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


def test_zero_effective_gm_requires_the_gz_curve():
    out = slack_tank_free_surface_screen(
        tanks=[TANK], displacement_t=20_500.0, solid_gm_m=0.2830569105691057)
    assert out["effective_gm_m"] == 0.0
    assert out["gm_effective_positive"] is False
    warning = " ".join(out["warnings"])
    assert "zero initial slope" in warning and "GZ curve" in warning
    assert "negative" not in warning and "will loll" not in warning


def test_negative_effective_gm_is_said_plainly():
    out = slack_tank_free_surface_screen(
        tanks=[TANK], **{**SHIP, "solid_gm_m": 0.2})
    assert out["gm_effective_positive"] is False
    assert any("negative" in w and "unstable" in w for w in out["warnings"])
    assert all("will loll" not in w for w in out["warnings"])


def test_limits_cite_is_code_part_b_3_1_opened_and_checked():
    # 2008 IS Code free-surface paragraph is Part B, 3.1 (IMO copy of
    # MSC.267(85), annex p. 38); Part B, 3.3 is the loading conditions.
    limits = " ".join(slack_tank_free_surface_screen(
        tanks=[TANK], **SHIP)["limits"])
    assert "MSC.267(85)) Part B, 3.1 " in limits
    assert "3.1.2" in limits and "3.1.8" in limits
    assert "Part B, 3.3" not in limits
    assert "paragraph assumed" not in limits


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


def test_bulkhead_density_conversion_for_both_compartment_widths():
    # Synthetic tank, length 12 m. Widths 2, 1, 1 m give 8 + 1 + 1 m^4.
    # 0.85 t/m³ gives 850 kg/m³, hence 8500 kg m / 10000 kg = 0.85 m.
    loss = _loss_one_more_bulkhead(
        12, 4, Decimal("0.85"), "slack", np.int32(2), 10_000)
    assert loss == pytest.approx(0.85)


def test_bulkhead_rejects_invalid_inputs_before_arithmetic():
    inputs = dict(length=12, breadth=4, density_t_m3=0.85, fill_state="slack",
                  compartments=2, displacement_kg=10_000)
    for name in inputs:
        for bad in (np.bool_(True), True, np.ma.masked, math.nan, math.inf, None,
                    np.timedelta64(1, "D"), np.datetime64("NaT"), 1j, "bad", 0, -1):
            with pytest.raises((TypeError, ValueError), match=name):
                _loss_one_more_bulkhead(**{**inputs, name: bad})
    with pytest.raises(ValueError, match="compartments"):
        _loss_one_more_bulkhead(**{**inputs, "compartments": 1.5})


# Large-angle mode (#9269 item "heel-dependent moment with the filling").
# A wall-sided box tank whose free surface neither reaches the top nor
# uncovers the bottom shifts its liquid centroid by b**2 tan(phi) / (12 h)
# across and b**2 tan(phi)**2 / (24 h) up (h = fill height). Projected on the
# heeled horizontal this gives the heeling moment
#   rho * l * b**3 / 12 * sin(phi) * (1 + tan(phi)**2 / 2),
# derived here by hand; the engine integrates the mesh instead.
HEELED = {**TANK, "height_m": 10.0, "fill_height_m": 5.0}
DELTA_T = 20_500.0


def _wall_sided_moment(phi_deg, breadth=16.0, compartments=1):
    phi = math.radians(phi_deg)
    i = 20.0 * (breadth / compartments) ** 3 / 12.0 * compartments
    return 0.85 * i * math.sin(phi) * (1.0 + math.tan(phi) ** 2 / 2.0)


def test_heel_mode_matches_wall_sided_box_by_hand():
    out = slack_tank_free_surface_screen(
        tanks=[HEELED], displacement_t=DELTA_T, solid_gm_m=1.0, heel_deg=10.0)
    at = out["tanks"][0]["at_heel"]
    assert at["heeling_moment_t_m"] == pytest.approx(_wall_sided_moment(10.0), rel=1e-9)
    assert at["gz_reduction_m"] == pytest.approx(_wall_sided_moment(10.0) / DELTA_T, rel=1e-9)
    assert at["touches_top"] is False and at["uncovers_bottom"] is False
    assert out["heel_deg"] == 10.0
    assert out["total_gz_reduction_m"] == pytest.approx(at["gz_reduction_m"], rel=1e-12)
    assert not any("heel" in w for w in out["warnings"])


def test_heel_mode_splits_by_compartments():
    out = slack_tank_free_surface_screen(
        tanks=[{**HEELED, "compartments": 2}], displacement_t=DELTA_T,
        solid_gm_m=1.0, heel_deg=10.0)
    at = out["tanks"][0]["at_heel"]
    assert at["heeling_moment_t_m"] == pytest.approx(
        _wall_sided_moment(10.0, compartments=2), rel=1e-9)
    assert at["heeling_moment_t_m"] == pytest.approx(_wall_sided_moment(10.0) / 4, rel=1e-9)


@pytest.mark.parametrize("fill, flag", [(9.0, "touches_top"), (1.0, "uncovers_bottom")])
def test_heel_mode_flags_top_touch_and_bottom_uncover(fill, flag):
    # Half breadth 8 m x tan 10 deg = 1.411 m: 9 + 1.411 > 10 and 1 - 1.411 < 0.
    out = slack_tank_free_surface_screen(
        tanks=[{**HEELED, "fill_height_m": fill}], displacement_t=DELTA_T,
        solid_gm_m=1.0, heel_deg=10.0)
    at = out["tanks"][0]["at_heel"]
    assert at[flag] is True
    # The pocketed surface is narrower than the full breadth: less moment
    # than the wall-sided value.
    assert at["heeling_moment_t_m"] < _wall_sided_moment(10.0)
    assert any(out["tanks"][0]["name"] in w and "heel" in w for w in out["warnings"])


def test_heel_mode_needs_height_and_fill_and_skips_unslack_tanks():
    with pytest.raises(ValueError):
        slack_tank_free_surface_screen(
            tanks=[TANK], displacement_t=DELTA_T, solid_gm_m=1.0, heel_deg=10.0)
    with pytest.raises(ValueError):
        slack_tank_free_surface_screen(
            tanks=[{**HEELED, "fill_height_m": 10.0}], displacement_t=DELTA_T,
            solid_gm_m=1.0, heel_deg=10.0)
    with pytest.raises(ValueError):
        slack_tank_free_surface_screen(
            tanks=[HEELED], displacement_t=DELTA_T, solid_gm_m=1.0, heel_deg=90.0)
    out = slack_tank_free_surface_screen(
        tanks=[{**TANK, "fill_state": "empty"}], displacement_t=DELTA_T,
        solid_gm_m=1.0, heel_deg=10.0)
    assert out["tanks"][0]["at_heel"] is None
    plain = slack_tank_free_surface_screen(tanks=[TANK], displacement_t=DELTA_T, solid_gm_m=1.0)
    assert "at_heel" not in plain["tanks"][0] and "heel_deg" not in plain


# Codex finding on #9292: past the first contact the surface no longer passes
# through the upright fill at mid-breadth. Filled to 1 m at 50 deg, the liquid
# is a wedge of area 16 x 1 whose high side reaches sqrt(2 x 16 x 1 x tan 50)
# = 6.175 m, below the 10 m roof; filled to 9 m the 1 m air wedge leaves the
# low side at 10 - 6.175 = 3.825 m, above the bottom. At 80 deg a 5 m fill
# (80 m2) exceeds the 8.8 m2 corner triangle 10 x 10 / tan 80 / 2, so the
# surface crosses both the roof and the bottom.
@pytest.mark.parametrize("fill, heel, top, bottom", [
    (1.0, 50.0, False, True), (9.0, 50.0, True, False), (5.0, 80.0, True, True)])
def test_heel_flags_follow_the_volume_conserving_surface(fill, heel, top, bottom):
    assert math.sqrt(2 * 16 * 1 * math.tan(math.radians(50.0))) == pytest.approx(6.175, abs=5e-4)
    out = slack_tank_free_surface_screen(
        tanks=[{**HEELED, "fill_height_m": fill}], displacement_t=DELTA_T,
        solid_gm_m=1.0, heel_deg=heel)
    at = out["tanks"][0]["at_heel"]
    assert (at["touches_top"], at["uncovers_bottom"]) == (top, bottom)


def test_screen_accepts_numpy_integer_compartments():
    out = slack_tank_free_surface_screen(
        tanks=[dict(TANK, compartments=np.int32(2))], **SHIP)
    assert out["total_gm_loss_m"] == pytest.approx(LOSS_ONE / 4)
    assert type(out["tanks"][0]["compartments"]) is int


def test_screen_checks_tank_fields_before_conversion():
    for field in HEELED:
        for bad in (True, np.bool_(True), np.ma.masked, math.nan, None,
                    np.timedelta64(1, "D"), np.datetime64("NaT"), 1j, " "):
            with pytest.raises((TypeError, ValueError), match=field):
                slack_tank_free_surface_screen(
                    tanks=[{**HEELED, field: bad}], heel_deg=10, **SHIP)


def test_screen_checks_ship_inputs_before_conversion():
    for ship in (SHIP, dict(displacement_t=DELTA_T, km_m=9, kg_m=8, heel_deg=10)):
        for field in ship:
            for bad in (True, np.bool_(True), np.ma.masked, math.nan, np.timedelta64(1, "D"),
                        np.datetime64("NaT"), 1j, "1"):
                with pytest.raises((TypeError, ValueError), match=field):
                    slack_tank_free_surface_screen(tanks=[HEELED], **{**ship, field: bad})
