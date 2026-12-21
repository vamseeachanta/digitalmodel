"""Hand balances for synthetic loads and a public solver workbook regression."""

import math
from pathlib import Path

import openpyxl
import pytest

from digitalmodel.naval_architecture.effective_rotational_inertia import (
    effective_rotational_inertia,
    submerged_cylinder_inertia,
)
from digitalmodel.naval_architecture.gyradius import (
    TYPICAL_GYRADIUS_RATIOS,
    gyradius_from_mass_distribution,
    gyradius_from_point_masses,
)
from digitalmodel.naval_architecture.mass_properties import BodyInput
from digitalmodel.naval_architecture.seakeeping import (
    natural_pitch_period,
    natural_roll_period,
)


def _loaded():
    return gyradius_from_mass_distribution(
        iter([BodyInput(12000, (-1, 0, 1), 6, 4, 2)]),
        cargo=[BodyInput(6000, (5, 2, 3), 4, 2, 2)],
        ballast=[BodyInput(6000, (1, -2, -1), 2, 2, 0)],
    )


def test_loaded_centroid_and_periods():
    # About the combined CG, transfers are (96, 192, 192) t m².
    # Cuboids contribute (20, 40, 52), (4, 10, 10), (2, 2, 4) t m².
    rigid = _loaded()
    assert rigid.mass_kg == 24000
    assert rigid.centroid_m == (1, 0, 1)
    assert (rigid.ixx, rigid.iyy, rigid.izz) == (122000, 244000, 258000)
    assert (rigid.kxx, rigid.kyy, rigid.kzz) == pytest.approx(
        [math.sqrt(i / 24) for i in (122, 244, 258)], rel=1e-12
    )
    assert natural_roll_period(10, 2, inertia=rigid) == pytest.approx(
        2 * math.pi * math.sqrt(122 / (24 * 9.81 * 2)), rel=1e-12
    )
    assert natural_pitch_period(30, 8, 24, inertia=rigid) == pytest.approx(
        2 * math.pi * math.sqrt(244 / (24 * 9.81 * 8)), rel=1e-12
    )


def test_point_limit_and_translated_datum():
    rigid = gyradius_from_mass_distribution(
        [BodyInput(2, (10, 4, 2), 0, 0, 0)],
        cargo=[BodyInput(6, (14, 2, 3), 0, 0, 0)],
    )
    points = gyradius_from_point_masses([2, 6], [(0, 0, 0), (4, -2, 1)])
    assert rigid.centroid_m == (13, 2.5, 2.75)
    assert (rigid.ixx, rigid.iyy, rigid.izz) == (points.ixx, points.iyy, points.izz)


@pytest.mark.parametrize("bodies", [[], [BodyInput(0, (0, 0, 0), 2, 2, 2)], [None]])
def test_invalid_mass_distribution(bodies):
    with pytest.raises(ValueError):
        gyradius_from_mass_distribution(bodies)


def test_vessel_reference_ratios_use_beam_and_length_between_perpendiculars():
    # Equal distances in y and z give equal pitch and yaw radii.
    yz = 7 / math.sqrt(2)
    x = math.sqrt(25**2 - yz**2)
    rigid = gyradius_from_point_masses([1, 1], [(x, yz, yz), (-x, -yz, -yz)])
    ratios = rigid.ratios(beam_m=20, lpp_m=100)
    assert ratios == pytest.approx((0.35, 0.25, 0.25), rel=1e-12)
    assert ratios == pytest.approx(TYPICAL_GYRADIUS_RATIOS["oil_tanker"]["full_load"])
    assert TYPICAL_GYRADIUS_RATIOS["oil_tanker"]["ballast"] == (0.45, 0.25, 0.25)
    assert TYPICAL_GYRADIUS_RATIOS["bulk_carrier"]["heavy_ballast"] == (
        0.40,
        0.25,
        0.25,
    )
    with pytest.raises(ValueError, match="lpp_m"):
        rigid.ratios(beam_m=20, lpp_m=0)


def test_period_rejects_ambiguous_or_zero_radius():
    with pytest.raises(ValueError, match="kxx_m"):
        natural_roll_period(10, 2, kxx_m=1, inertia=_loaded())
    with pytest.raises(ValueError, match="kyy_m"):
        natural_pitch_period(30, 8, 24, kyy_m=1, inertia=_loaded())
    point = gyradius_from_point_masses([1], [(0, 0, 0)])
    with pytest.raises(ValueError, match="positive"):
        natural_roll_period(10, 2, inertia=point)


def _cylinder(**overrides):
    kwargs = dict(
        length_m=60,
        breadth_m=4,
        height_m=2,
        density_kg_m3=1000,
        centre_m=(1, 0, 1),
        frequency_rad_s=0.5,
    )
    return submerged_cylinder_inertia(_loaded(), **{**kwargs, **overrides})


def test_submerged_elliptical_section_and_explicit_effective_periods():
    # a=2, b=1. Per metre, roll adds 1125 pi kg m, heave 4000 pi kg,
    # sway 1000 pi kg. Integral of x² from -30 to 30 is 18000 m³.
    wet = _cylinder()
    assert wet.mass_kg == 24000
    assert wet.frequency_rad_s == 0.5
    assert "D-1" in wet.source_id
    assert wet.added_ixx_kg_m2 == pytest.approx(67500 * math.pi, rel=1e-12)
    assert wet.added_iyy_kg_m2 == pytest.approx(72e6 * math.pi, rel=1e-12)
    assert wet.added_izz_kg_m2 == pytest.approx(18e6 * math.pi, rel=1e-12)
    assert wet.effective_yaw_m == pytest.approx(
        math.sqrt((258000 + 18e6 * math.pi) / 24000)
    )
    assert natural_roll_period(10, 2, inertia=wet) == pytest.approx(
        2 * math.pi * math.sqrt((122000 + 67500 * math.pi) / (24000 * 9.81 * 2)),
        rel=1e-12,
    )
    assert natural_pitch_period(60, 8, 24, inertia=wet) == pytest.approx(
        2 * math.pi * math.sqrt((244000 + 72e6 * math.pi) / (24000 * 9.81 * 8)),
        rel=1e-12,
    )


def test_submerged_circle_adds_no_roll_inertia():
    wet = _cylinder(height_m=4)
    assert wet.effective_roll_m == wet.rigid.roll
    assert wet.added_iyy_kg_m2 == wet.added_izz_kg_m2


@pytest.mark.parametrize(
    "bad",
    [
        {"length_m": 0},
        {"height_m": -1},
        {"density_kg_m3": True},
        {"breadth_m": math.nan},
        {"centre_m": (0, 0, 0)},
        {"length_m": 1e200},
    ],
)
def test_invalid_cylinder(bad):
    with pytest.raises(ValueError):
        _cylinder(**bad)


def test_public_cylinder_workbook_diagonal_inertias():
    """Match the public Test01 solver export, using SI units throughout.

    Its prescribed radii are 1 m about each axis. A synthetic uniform cube
    of side sqrt(6) m has this mass matrix. The cube represents the inertia
    only, while the hydrodynamic moments come from the cylinder workbook.
    """
    path = Path(__file__).parents[1] / "fixtures" / "solver" / "L00_test01.xlsx"
    with path.open("rb") as stream:
        book = openpyxl.load_workbook(stream, read_only=True, data_only=True)
        assert book["Summary"]["B7"].value == "te"
        hydro = book["Hydrostatics"]
        mass = 1000 * hydro["B13"].value
        centre = tuple(hydro[cell].value for cell in ("B14", "C14", "D14"))
        moments = [1000 * hydro[cell].value for cell in ("E18", "F19", "G20")]
        added = book["Added mass"]
        assert added["B4"].value == "Added mass for frequency 0.1rad/s"
        a44, a55, a66 = [1000 * added[cell].value for cell in ("E12", "F13", "G14")]
        book.close()

    side = math.sqrt(6)
    rigid = gyradius_from_mass_distribution([BodyInput(mass, centre, side, side, side)])
    assert (rigid.ixx, rigid.iyy, rigid.izz) == pytest.approx(moments, rel=1e-12)
    wet = effective_rotational_inertia(
        rigid,
        added_ixx_kg_m2=a44,
        added_iyy_kg_m2=a55,
        added_izz_kg_m2=a66,
        origin_m=(0, 0, 0),
        frequency_rad_s=0.1,
        source_id=path.name,
    )
    # Independent sqrt((I+A)/M) from the workbook diagonals at 0.1 rad/s.
    assert (wet.effective_roll_m, wet.effective_pitch_m, wet.effective_yaw_m) == (
        pytest.approx((1.0679779130316933, 1.0679779312833995, 1.0), rel=1e-12)
    )


def test_hull_seakeeping_uses_the_loaded_vessel_for_both_periods():
    from dataclasses import asdict

    import yaml

    from digitalmodel.naval_architecture.workflow_calculations import (
        run_hull_seakeeping,
    )

    example = Path(__file__).parents[2] / "examples/workflows/hull-seakeeping/input.yml"
    case = yaml.safe_load(example.read_text())["naval_arch"]["hull_seakeeping"]
    vessel = case["vessel"]
    vessel["displacement_tonnes"] = 24
    vessel["mass_distribution"] = {
        "lightship": [asdict(BodyInput(12000, (-1, 0, 1), 6, 4, 2))],
        "cargo": [asdict(BodyInput(6000, (5, 2, 3), 4, 2, 2))],
        "ballast": [asdict(BodyInput(6000, (1, -2, -1), 2, 2, 0))],
    }
    result = run_hull_seakeeping(case)
    assert result["natural_roll_period_s"] == pytest.approx(
        2 * math.pi * math.sqrt(122 / (24 * 9.81 * vessel["gm_m"]))
    )
    assert result["natural_pitch_period_s"] == pytest.approx(
        2 * math.pi * math.sqrt(244 / (24 * 9.81 * vessel["gml_m"]))
    )
    assert result["gyradii_m"]["yaw"] == pytest.approx(math.sqrt(258 / 24))
    vessel["displacement_tonnes"] = 12
    with pytest.raises(ValueError, match="displacement"):
        run_hull_seakeeping(case)
