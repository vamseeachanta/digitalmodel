# ABOUTME: Fail-closed regressions for naval_architecture group NA (issue #4979).
# ABOUTME: Each test names the finding ID (NA-NN) it guards.
"""Fail-closed regressions for issue #4979, group NA (job PRO-05).

Every input below is synthetic. Each test reproduces a fail-open path that
existed at origin/main 97aa6a69: an invalid or unevaluated input yielded a
"pass" verdict or a plausible number. The guard now raises ValueError or
returns a status that is not "pass".
"""

import math

import pytest

from digitalmodel.naval_architecture import holtrop_mennen as hm
from digitalmodel.naval_architecture.floating_platform_stability import (
    compute_wind_heel,
)
from digitalmodel.naval_architecture.hull_girder_smith import HullGirderElement
from digitalmodel.naval_architecture.hull_girder_strength import (
    combined_bending_moment,
    hull_girder_ultimate_moment,
    ultimate_strength_check,
    wave_bending_moment,
    wave_shear_force,
)
from digitalmodel.naval_architecture.loading_computer import (
    BoxHull,
    DamageCase,
    WeightItem,
    damage_stability,
    intact_stability,
    longitudinal_strength,
    run_loading_computer,
    solve_equilibrium,
)

NAN = math.nan

# Deep, narrow box: T = 5 m, B = 10 m, D = 12 m. Bilge emergence is at
# atan(2T/B) = 45 deg and deck-edge immersion at atan(2(D-T)/B) = 54.5 deg,
# so the wall-sided curve covers the 40 deg IMO range.
DEEP_HULL = {"length_m": 100.0, "beam_m": 10.0, "depth_m": 12.0}
DEEP_ITEMS = [
    {
        "name": "lightship",
        "weight_t": 4125.0,
        "lcg_m": 50.0,
        "vcg_m": 3.0,
        "length_m": 100.0,
    },
    {
        "name": "cargo",
        "weight_t": 1000.0,
        "lcg_m": 50.0,
        "vcg_m": 3.0,
        "length_m": 20.0,
    },
]


def _deep_settings(**extra) -> dict:
    return {
        "hull": DEEP_HULL,
        "weight_items": DEEP_ITEMS,
        "downflooding_not_limiting": "test hull, no openings",
        **extra,
    }


# --------------------------------------------------------------------------- #
# loading_computer
# --------------------------------------------------------------------------- #
def test_na01_longitudinal_strength_without_allowable_is_not_a_pass():
    hull = BoxHull(100.0, 20.0, 8.0)  # accommodate the trimmed forward draft
    items = [
        WeightItem("lightship", 8000.0, 50.0, 4.0, length_m=100.0),
        WeightItem("cargo", 2000.0, 95.0, 4.0, length_m=10.0),
    ]
    eq = solve_equilibrium(hull, items)
    assert longitudinal_strength(hull, items, eq).screening_status == "not_evaluated"

    # Overall verdict: every other component passes on the deep hull, so the
    # missing allowable alone keeps the loadicator from reporting "pass".
    unevaluated = run_loading_computer(_deep_settings())
    assert unevaluated["intact_stability"]["screening_status"] == "pass"
    assert unevaluated["screening_status"] == "not_evaluated"
    evaluated = run_loading_computer(
        _deep_settings(longitudinal_strength={"allowable_bending_t_m": 1e9})
    )
    assert evaluated["screening_status"] == "pass"


def test_na02_wall_sided_gz_beyond_deck_edge_is_not_a_pass():
    hull = BoxHull(100.0, 20.0, 6.0)
    eq = solve_equilibrium(hull, [WeightItem("light", 8000.0, 50.0, 6.0, 100.0)])
    result = intact_stability(eq)
    # Draft 3.902 m: deck edge immerses at atan(2*2.098/20) = 11.8 deg.
    assert result.screening_status == "not_evaluated"
    assert result.wall_sided_limit_deg == pytest.approx(
        math.degrees(math.atan(2.0 * (6.0 - eq.draft_m) / 20.0)), rel=1e-12
    )


@pytest.mark.parametrize(
    "build",
    [
        lambda: WeightItem("cargo", 4000.0, NAN, 4.0, 10.0),  # NaN LCG
        lambda: WeightItem("light", 8000.0, 50.0, NAN, 100.0),  # NaN VCG
        lambda: WeightItem("x", NAN, 50.0, 4.0),  # NaN weight
        lambda: BoxHull(NAN, 20.0, 6.0),
        lambda: solve_equilibrium(
            BoxHull(100.0, 20.0, 6.0), [WeightItem("l", 8000.0, 50.0, 4.0)], NAN
        ),
    ],
    ids=["lcg", "vcg", "weight", "hull", "rho"],
)
def test_na03_non_finite_loading_inputs_are_refused(build):
    with pytest.raises(ValueError):
        build()


def test_na04_negative_compartment_length_is_refused():
    with pytest.raises(ValueError):
        DamageCase("neg", -20.0, 50.0, 0.95)


def test_na04_compartment_outside_hull_is_refused():
    hull = BoxHull(100.0, 20.0, 6.0)
    eq = solve_equilibrium(hull, [WeightItem("light", 8000.0, 50.0, 4.0, 100.0)])
    with pytest.raises(ValueError, match="outside the hull length"):
        damage_stability(hull, eq, DamageCase("long", 500.0, 50.0, 1.0))


def test_na04_off_centre_compartment_trim_is_not_a_pass():
    hull = BoxHull(**DEEP_HULL)
    items = [WeightItem(**it) for it in DEEP_ITEMS]
    eq = solve_equilibrium(hull, items)
    centred = damage_stability(hull, eq, DamageCase("mid", 10.0, 50.0, 0.95))
    aft = damage_stability(hull, eq, DamageCase("aft", 10.0, 10.0, 0.95))
    assert centred.screening_status == "pass"
    assert aft.screening_status == "not_evaluated"


# --------------------------------------------------------------------------- #
# floating_platform_stability
# --------------------------------------------------------------------------- #
@pytest.mark.parametrize(
    "args",
    [
        (0.5, 2000.0, 20.0, 10000.0, -1.0),  # negative GM
        (-0.5, 2000.0, 20.0, 10000.0, 0.5),  # negative wind pressure
        (0.5, -2000.0, 20.0, 10000.0, 0.5),  # negative area
        (0.5, 2000.0, NAN, 10000.0, 0.5),  # NaN arm
    ],
    ids=["gm", "pressure", "area", "arm"],
)
def test_na05_wind_heel_with_invalid_input_is_refused(args):
    with pytest.raises(ValueError):
        compute_wind_heel(*args)


# --------------------------------------------------------------------------- #
# holtrop_mennen
# --------------------------------------------------------------------------- #
HM_BASE = dict(
    lwl=200.0,
    beam=32.0,
    draft=10.0,
    cb=0.6,
    cm=0.98,
    cwp=0.75,
    cp=0.6 / 0.98,
    lcb_pct=-0.75,
    cstern=0,
    speed_ms=12.0,
    abt=20.0,
    tf=10.0,
    hb=4.0,
    at=16.0,
)


@pytest.mark.parametrize(
    "override",
    [
        {"cb": NAN},
        {"cp": NAN},
        {"lwl": NAN},
        {"speed_ms": 0.8 * math.sqrt(hm.G * 200.0)},  # Fn = 0.8 > 0.4
    ],
    ids=["cb_nan", "cp_nan", "lwl_nan", "fn_0.8"],
)
def test_na07_wave_resistance_invalid_input_is_refused(override):
    assert hm.wave_resistance(**HM_BASE) > 0.0
    with pytest.raises(ValueError):
        hm.wave_resistance(**{**HM_BASE, **override})


def test_na08_appendage_areas_without_factors_are_refused():
    with pytest.raises(ValueError, match="one-to-one"):
        hm.appendage_resistance(12.0, [30.0, 20.0], [], 200.0)
    with pytest.raises(ValueError, match="one-to-one"):
        hm.total_resistance(**HM_BASE, appendage_areas=[30.0, 20.0])


# --------------------------------------------------------------------------- #
# hull_girder_strength
# --------------------------------------------------------------------------- #
@pytest.mark.parametrize("length_m", [30.0, 600.0])
def test_na09_wave_bending_moment_outside_s11_range_is_flagged(length_m):
    assert getattr(wave_bending_moment(200.0, 40.0, 0.8), "length_applicable", True)
    result = wave_bending_moment(length_m, 40.0, 0.8)
    assert getattr(result, "length_applicable", True) is False


def test_na09_negative_wave_coefficient_is_refused():
    with pytest.raises(ValueError):
        wave_bending_moment(1500.0, 40.0, 0.8)


@pytest.mark.parametrize(
    "args",
    [(30.0, 40.0, 0.8, 0.5), (600.0, 40.0, 0.8, 0.5), (200.0, NAN, 0.8, 0.5)],
    ids=["L30", "L600", "beam_nan"],
)
def test_na09_wave_shear_force_outside_s11_range_is_refused(args):
    with pytest.raises(ValueError):
        wave_shear_force(*args)


@pytest.mark.parametrize("gamma_w", [0.0, -1.2, NAN])
def test_na10_ultimate_check_invalid_partial_factor_is_refused(gamma_w):
    with pytest.raises(ValueError, match="gamma_w"):
        ultimate_strength_check(1e6, 3e6, 3.0e6, gamma_w=gamma_w)


def test_na10_negative_ultimate_stress_is_refused():
    with pytest.raises(ValueError, match="ultimate_stress_mpa"):
        hull_girder_ultimate_moment(1.0, -300.0)


def test_na10_positive_still_water_sag_is_refused():
    wave = wave_bending_moment(200.0, 32.0, 0.8)
    with pytest.raises(ValueError, match="msw_sagging_kn_m"):
        combined_bending_moment(1e5, 2e5, wave)
    with pytest.raises(ValueError, match="msw_sagging_kn_m"):
        combined_bending_moment(1e5, NAN, wave)


def test_na10_ship_hogging_in_every_condition_is_accepted():
    # Review of #5002: the still-water extremes need only be ordered; a
    # sagging extreme above zero (hogging in every condition) is valid.
    wave = wave_bending_moment(200.0, 32.0, 0.8)
    env = combined_bending_moment(1e5, 5e4, wave)
    assert env.hogging_kn_m == pytest.approx(1e5 + wave.hogging_kn_m)
    assert env.sagging_kn_m == pytest.approx(5e4 + wave.sagging_kn_m)


# --------------------------------------------------------------------------- #
# hull_girder_smith
# --------------------------------------------------------------------------- #
@pytest.mark.parametrize(
    "kwargs",
    [
        dict(area_m2=0.2, z_m=20.0, fy_mpa=NAN, sigma_u_mpa=315.0),
        dict(
            area_m2=0.5,
            z_m=20.0,
            fy_mpa=315.0,
            sigma_u_mpa=200.0,
            post_buckling_residual=3.0,
        ),
        dict(area_m2=-0.5, z_m=20.0, fy_mpa=315.0, sigma_u_mpa=315.0),
        dict(area_m2=0.5, z_m=NAN, fy_mpa=315.0, sigma_u_mpa=315.0),
    ],
    ids=["fy_nan", "residual_3", "area_negative", "z_nan"],
)
def test_na11_invalid_smith_element_is_refused(kwargs):
    with pytest.raises(ValueError):
        HullGirderElement(**kwargs)
