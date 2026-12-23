# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Hand volume balances for a synthetic, uniform cementing interval."""

import math
from dataclasses import replace

import pytest

from digitalmodel.well.drilling.cementing import PrimaryCementing


@pytest.fixture
def geometry():
    return PrimaryCementing(
        hole_diameter_in=10.0,
        casing_od_in=8.0,
        casing_id_in=6.0,
        shoe_depth_ft=1000.0,
        float_collar_depth_ft=900.0,
        annular_excess_fraction=0.25,
    )


def test_hand_checked_slurry_spacer_and_bump_volumes(geometry):
    # Both nominal annular and bore areas are 9*pi square inches.
    # A foot holds 108*pi cubic inches = 6*pi/539 barrels (9702 in^3/bbl).
    # Cement: 600 nominal annular feet + 150 excess feet + 100 bore feet.
    # Spacer: 100 nominal annular feet + 25 excess feet.
    # Displacement from casing entrance to collar: 900 bore feet.
    volumes = geometry.plan(target_top_of_cement_ft=400.0, spacer_length_ft=100.0)
    assert volumes.nominal_annular_slurry_bbl == pytest.approx(3600 * math.pi / 539)
    assert volumes.annular_excess_bbl == pytest.approx(900 * math.pi / 539)
    assert volumes.shoe_track_bbl == pytest.approx(600 * math.pi / 539)
    assert volumes.total_slurry_bbl == pytest.approx(5100 * math.pi / 539)
    assert volumes.spacer_bbl == pytest.approx(750 * math.pi / 539)
    assert volumes.displacement_to_bump_bbl == pytest.approx(5400 * math.pi / 539)


@pytest.mark.parametrize("excess, expected_slurry", [
    (0.0, 4200 * math.pi / 539),
    (0.25, 5100 * math.pi / 539),
    (1.0, 7800 * math.pi / 539),
])
def test_excess_changes_annular_budget_only(geometry, excess, expected_slurry):
    volumes = replace(geometry, annular_excess_fraction=excess).plan(
        target_top_of_cement_ft=400.0, spacer_length_ft=100.0,
    )
    assert volumes.total_slurry_bbl == pytest.approx(expected_slurry)
    assert volumes.shoe_track_bbl == pytest.approx(600 * math.pi / 539)
    assert volumes.displacement_to_bump_bbl == pytest.approx(5400 * math.pi / 539)


def test_top_of_cement_from_independently_supplied_volume(geometry):
    assert geometry.top_of_cement_ft(5100 * math.pi / 539) == pytest.approx(400.0)
    # Same slurry with nominal annular capacity reaches 250 ft instead.
    nominal = replace(geometry, annular_excess_fraction=0.0)
    assert nominal.top_of_cement_ft(5100 * math.pi / 539) == pytest.approx(250.0)


@pytest.mark.parametrize("target", [0.0, 250.0, 1000.0])
def test_planned_slurry_recovers_requested_top(geometry, target):
    volumes = geometry.plan(target_top_of_cement_ft=target, spacer_length_ft=0.0)
    assert geometry.top_of_cement_ft(volumes.total_slurry_bbl) == pytest.approx(target)
    assert volumes.spacer_bbl == 0.0


def test_shoe_track_only_and_full_annulus_boundaries(geometry):
    assert geometry.top_of_cement_ft(600 * math.pi / 539) == pytest.approx(1000.0)
    assert geometry.top_of_cement_ft(8100 * math.pi / 539) == pytest.approx(0.0)


def test_zero_shoe_track(geometry):
    case = replace(geometry, float_collar_depth_ft=1000.0)
    volumes = case.plan(target_top_of_cement_ft=1000.0, spacer_length_ft=0.0)
    assert volumes.shoe_track_bbl == 0.0
    assert volumes.total_slurry_bbl == 0.0
    assert volumes.displacement_to_bump_bbl == pytest.approx(6000 * math.pi / 539)
    assert case.top_of_cement_ft(0.0) == 1000.0


@pytest.mark.parametrize("collar", [0.0, 500.0, 1000.0])
def test_casing_volume_partitions_at_collar(geometry, collar):
    volumes = replace(geometry, float_collar_depth_ft=collar).plan(
        target_top_of_cement_ft=400.0, spacer_length_ft=0.0,
    )
    assert volumes.shoe_track_bbl + volumes.displacement_to_bump_bbl == pytest.approx(
        6000 * math.pi / 539,
    )


@pytest.mark.parametrize("field", [
    "hole_diameter_in", "casing_od_in", "casing_id_in", "shoe_depth_ft",
    "float_collar_depth_ft", "annular_excess_fraction",
])
@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf, -1.0, True])
def test_invalid_geometry_scalars_are_rejected(geometry, field, value):
    with pytest.raises(ValueError, match=field):
        replace(geometry, **{field: value})


@pytest.mark.parametrize("field", [
    "hole_diameter_in", "casing_od_in", "casing_id_in", "shoe_depth_ft",
])
def test_positive_dimensions_cannot_be_zero(geometry, field):
    with pytest.raises(ValueError, match=field):
        replace(geometry, **{field: 0.0})


@pytest.mark.parametrize("changes, message", [
    ({"casing_id_in": 8.0}, "casing_id_in"),
    ({"casing_id_in": 9.0}, "casing_id_in"),
    ({"hole_diameter_in": 8.0}, "hole_diameter_in"),
    ({"hole_diameter_in": 7.0}, "hole_diameter_in"),
    ({"float_collar_depth_ft": 1001.0}, "float_collar_depth_ft"),
])
def test_geometry_ordering_is_checked(geometry, changes, message):
    with pytest.raises(ValueError, match=message):
        replace(geometry, **changes)


@pytest.mark.parametrize("field", ["target_top_of_cement_ft", "spacer_length_ft"])
@pytest.mark.parametrize("value", [-1.0, 1001.0, math.nan, math.inf, True])
def test_plan_rejects_invalid_lengths(geometry, field, value):
    arguments = {"target_top_of_cement_ft": 400.0, "spacer_length_ft": 100.0}
    arguments[field] = value
    with pytest.raises(ValueError, match=field):
        geometry.plan(**arguments)


@pytest.mark.parametrize("volume", [-1.0, 0.0, 100.0, math.nan, math.inf, True])
def test_volume_outside_model_is_rejected(geometry, volume):
    with pytest.raises(ValueError, match="slurry_volume_bbl"):
        geometry.top_of_cement_ft(volume)


def test_smaller_bore_changes_displacement_without_changing_annulus(geometry):
    volumes = replace(geometry, casing_id_in=3.0).plan(
        target_top_of_cement_ft=400.0, spacer_length_ft=100.0,
    )
    assert volumes.nominal_annular_slurry_bbl == pytest.approx(3600 * math.pi / 539)
    assert volumes.shoe_track_bbl == pytest.approx(150 * math.pi / 539)
    assert volumes.displacement_to_bump_bbl == pytest.approx(1350 * math.pi / 539)


# ---------------------------------------------------------------------------
# Static placement pressures (#3831)
# ---------------------------------------------------------------------------

_FLUIDS = dict(mud_ppg=10.0, spacer_ppg=11.0, slurry_ppg=15.0,
               displacement_ppg=9.0, fracture_gradient_ppg=14.0)


def test_psi_per_ppg_ft_is_exact():
    # 1 lb/gal over 1 ft: 12 in / 231 in^3 = 0.051948 psi; the rounded field factor is 0.052.
    from digitalmodel.well.drilling.cementing import PSI_PER_PPG_FT
    from digitalmodel.well.hydrostatics import KG_M3_PER_PPG, PA_PER_PSI, STANDARD_GRAVITY_M_S2
    from digitalmodel.hydrostatics.fluid_column import FT_TO_M

    assert PSI_PER_PPG_FT == pytest.approx(0.051948052, rel=1e-9)
    si = KG_M3_PER_PPG * STANDARD_GRAVITY_M_S2 * FT_TO_M / PA_PER_PSI
    assert PSI_PER_PPG_FT == pytest.approx(si, rel=1e-12)


def test_hand_checked_placement_pressures(geometry):
    # TOC 400 ft, spacer 100 ft: annulus mud 0-300, spacer 300-400, slurry 400-1000.
    # Shoe: 10*300 + 11*100 + 15*600 = 13100 ppg.ft x 12/231 = 680.519 psi.
    # Fracture: 14*1000 = 14000 ppg.ft = 727.273 psi; margin 46.753 psi.
    # Collar 900 ft: annulus 3000 + 1100 + 15*500 = 11600 -> 602.597 psi;
    # casing 9*900 = 8100 -> 420.779 psi; bump differential 3500 -> 181.818 psi.
    p = geometry.placement_pressures(target_top_of_cement_ft=400.0, spacer_length_ft=100.0, **_FLUIDS)
    assert p.annulus_shoe_psi == pytest.approx(680.519, abs=1e-3)
    assert p.fracture_shoe_psi == pytest.approx(727.273, abs=1e-3)
    assert p.fracture_margin_psi == pytest.approx(46.753, abs=1e-3)
    assert p.annulus_collar_psi == pytest.approx(602.597, abs=1e-3)
    assert p.casing_collar_psi == pytest.approx(420.779, abs=1e-3)
    assert p.bump_differential_psi == pytest.approx(181.818, abs=1e-3)
    # Slurry fills the annulus from collar to shoe, so the shoe balance gives the
    # collar annulus pressure: 13100 - 15*100 = 11600 ppg.ft.
    assert p.plug_underside_psi == pytest.approx(p.annulus_collar_psi, rel=1e-12)


def test_cement_top_below_collar_balances_the_u_tube_at_the_shoe():
    """#3831 review: TOC 950 ft below the 900 ft collar, zero spacer.

    Annulus: mud 0-950, slurry 950-1000; shoe 10*950 + 15*50 = 10250 ppg.ft.
    Shoe track holds 100 ft of slurry: 1500 ppg.ft. Under the plug 8750 ppg.ft
    = 454.545 psi; casing above it 9.9*900 = 8910 ppg.ft = 462.857 psi.
    Bump differential (10250 - 1500 - 8910) x 12/231 = -160 x 12/231 = -8.312 psi.
    The collar annulus (mud only, 10*900 = 9000 ppg.ft = 467.532 psi) gave +4.675.
    """
    p = PrimaryCementing(10, 8, 6, 1000, 900).placement_pressures(
        target_top_of_cement_ft=950.0, spacer_length_ft=0.0, mud_ppg=10.0, spacer_ppg=11.0,
        slurry_ppg=15.0, displacement_ppg=9.9, fracture_gradient_ppg=14.0)
    assert p.annulus_shoe_psi == pytest.approx(10250 * 12 / 231, rel=1e-12)
    assert p.annulus_collar_psi == pytest.approx(9000 * 12 / 231, rel=1e-12)
    assert p.plug_underside_psi == pytest.approx(8750 * 12 / 231, rel=1e-12)
    assert p.casing_collar_psi == pytest.approx(8910 * 12 / 231, rel=1e-12)
    assert p.bump_differential_psi == pytest.approx(-160 * 12 / 231, rel=1e-9)
    assert p.bump_differential_psi == pytest.approx(-8.312, abs=1e-3)


def test_cement_to_surface_exceeds_fracture(geometry):
    # Slurry over the full 1000 ft: 15000 ppg.ft = 779.221 psi > 727.273 psi; margin -51.948 psi.
    p = geometry.placement_pressures(target_top_of_cement_ft=0.0, spacer_length_ft=0.0, **_FLUIDS)
    assert p.annulus_shoe_psi == pytest.approx(779.221, abs=1e-3)
    assert p.fracture_margin_psi == pytest.approx(-51.948, abs=1e-3)


def test_heavier_casing_column_gives_negative_bump_differential(geometry):
    # Slurry-weight displacement fluid: casing 15*900 = 13500 > annulus 11600 -> -98.701 psi.
    fluids = {**_FLUIDS, "displacement_ppg": 15.0}
    p = geometry.placement_pressures(target_top_of_cement_ft=400.0, spacer_length_ft=100.0, **fluids)
    assert p.bump_differential_psi == pytest.approx(-98.701, abs=1e-3)


@pytest.mark.parametrize("kwargs", [
    dict(target_top_of_cement_ft=50.0, spacer_length_ft=100.0),
    dict(target_top_of_cement_ft=1200.0, spacer_length_ft=0.0),
    dict(target_top_of_cement_ft=400.0, spacer_length_ft=100.0, mud_ppg=0.0),
    dict(target_top_of_cement_ft=400.0, spacer_length_ft=100.0, slurry_ppg=float("nan")),
])
def test_placement_pressures_reject_bad_inputs(geometry, kwargs):
    with pytest.raises(ValueError):
        geometry.placement_pressures(**{**_FLUIDS, **kwargs})
