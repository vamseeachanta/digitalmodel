"""Generic rectangular barge. No solver, spreadsheet or private cases required."""

from dataclasses import replace
from pathlib import Path

import pytest

from digitalmodel.hydrodynamics.diffraction.aqwa_deck_basis import (
    AqwaBasis,
    read_aqwa_basis,
)
from digitalmodel.hydrodynamics.diffraction.aqwa_deck_writer import (
    write_decks_3_4_5,
    write_ocimf_blocks,
)

HULL = dict(length_m=80, beam_m=20, depth_m=8, draft_m=5)
MASS = 80 * 20 * 5 * 1025
BARGE = AqwaBasis(
    mass=MASS,
    cog_node=91001,
    inertia=(MASS * 7**2, 0, 0, MASS * 20**2, 0, MASS * 21**2),
    water_depth=40,
    water_density=1025,
    gravity=9.8065,
)


def test_barge_basis_exact_and_readable(tmp_path):
    # Include the empty fields on the header and both early END cards.
    expected = (
        "          MATE" + " " * 11 + "\n"
        "     1         91001 8.200E+06\n"
        " END" + " " * 10 + "\n"
        "          GEOM\n"
        "     1PMAS     91001 4.018E+08        0.        0. 3.280E+09        0. 3.616E+09\n"
        " END" + " " * 32 + "\n"
        "          GLOB\n"
        "      DPTH 4.000E+01\n"
        "      DENS      1025\n"
        "      ACCG    9.8065\n"
        " END\n"
    )
    text = write_decks_3_4_5(BARGE)
    assert text == expected
    deck = tmp_path / "barge.dat"
    deck.write_bytes(text.encode("ascii"))
    parsed = read_aqwa_basis(deck)
    assert parsed.mass == MASS
    assert parsed.cog_node == BARGE.cog_node
    assert parsed.inertia == pytest.approx(BARGE.inertia, rel=1e-4)
    assert parsed.water_depth == 40
    assert parsed.water_density == 1025
    assert parsed.gravity == 9.8065


def test_barge_all_six_blocks_exact():
    # Independent calculation at 25 headings, 1.225 kg/m³ air, WD/T = 8.
    # AT = 20*(3 + 0.8*8*0.8), AL = 80*(3 + 0.8*8*0.2).
    golden = Path(__file__).with_name("generic_barge_ocimf.txt")
    assert write_ocimf_blocks(BARGE, **HULL) == golden.read_text(encoding="ascii")


@pytest.mark.parametrize(
    "ratio, surge, sway, yaw",
    [
        (1.05, 0, -3.26, 0.115),
        (1.10, 0, -2.86, 0.095),
        (1.20, -0.006, -2.32, 0.055),
        (1.50, 0.02, -1.68, 0.035),
        (2.99, 0.02, -1.68, 0.035),
        (3.00, 0.01, -0.99, 0.025),
        (4.40, 0.01, -0.99, 0.025),
        (6.00, 0.01, -0.60, 0.020),
    ],
)
def test_current_bands(ratio, surge, sway, yaw):
    case = replace(BARGE, water_depth=5 * ratio, headings_deg=(-90,))
    cards = write_ocimf_blocks(case, **HULL).splitlines()
    q = 0.5 * 1025 * 80 * 5
    assert [float(card[20:]) for card in cards[7::2]] == pytest.approx(
        [q * surge, q * sway, q * 80 * yaw], rel=5e-4
    )


def test_surge_changes_band_before_sway_and_yaw():
    shallow = replace(BARGE, water_depth=21.99, headings_deg=(-90,))
    deep = replace(shallow, water_depth=22)
    a = write_ocimf_blocks(shallow, **HULL, bow="cylindrical").splitlines()
    b = write_ocimf_blocks(deep, **HULL, bow="cylindrical").splitlines()
    assert float(a[7][20:]) == 6560  # 205000 * 0.032
    assert float(b[7][20:]) == 3690  # 205000 * 0.018
    assert a[8:] == b[8:]


def test_ballast_cylindrical_interpolates_signed_headings():
    case = replace(BARGE, headings_deg=(-172.5, -90))
    text = write_ocimf_blocks(case, **HULL, loading="ballast", bow="cylindrical")
    cards = text.splitlines()
    assert float(cards[1][20:]) == pytest.approx(0.6125 * 162.4 * -0.77, rel=5e-4)
    assert float(cards[2][20:]) == 0
    assert float(cards[11][20:]) == 4305  # 0.021 * 205000
    assert float(cards[14][20:]) == -102500
    assert float(cards[17][20:]) == 393600


def test_rounds_halves_away_from_zero():
    assert "1.235E+06" in write_decks_3_4_5(replace(BARGE, mass=1234500))


@pytest.mark.parametrize(
    "changes",
    [
        dict(mass=None),
        dict(cog_node=100000),
        dict(water_density=float("nan")),
        dict(inertia=(1, 2, 0, 3, 0, 4)),
    ],
)
def test_invalid_basis(changes):
    with pytest.raises(ValueError):
        write_decks_3_4_5(replace(BARGE, **changes))


@pytest.mark.parametrize(
    "changes",
    [dict(draft_m=0), dict(depth_m=4), dict(bow="unknown"), dict(loading="partial")],
)
def test_invalid_hull(changes):
    with pytest.raises(ValueError):
        write_ocimf_blocks(BARGE, **(HULL | changes))


def test_yaw_moment_moves_to_the_centre_of_gravity():
    # M_cog = M_midships - x_cog * F_y at 90 degrees, WD/T = 8.
    case = replace(BARGE, headings_deg=(90,))
    mid = [float(c[20:]) for c in write_ocimf_blocks(case, **HULL).splitlines()[1::2]]
    cog = [
        float(c[20:])
        for c in write_ocimf_blocks(case, **HULL, cog_from_midships_m=-4).splitlines()[1::2]
    ]
    assert cog[0::3] == mid[0::3] and cog[1::3] == mid[1::3]
    assert cog[2] == pytest.approx(mid[2] + 4 * mid[1], rel=2e-3)
    assert cog[5] == pytest.approx(mid[5] + 4 * mid[4], rel=2e-3)
    with pytest.raises(ValueError, match="within the hull"):
        write_ocimf_blocks(case, **HULL, cog_from_midships_m=41)


@pytest.mark.parametrize("headings", [(0, 0), (10, 0), tuple(range(42))])
def test_headings_follow_the_direction_cards(headings):
    with pytest.raises(ValueError, match="headings"):
        write_ocimf_blocks(replace(BARGE, headings_deg=headings), **HULL)


def test_long_constants_stay_readable(tmp_path):
    deck = tmp_path / "long.dat"
    basis = replace(BARGE, water_density=1025.12345, gravity=9.80654321)
    deck.write_text(write_decks_3_4_5(basis), encoding="ascii")
    parsed = read_aqwa_basis(deck)
    assert parsed.water_density == pytest.approx(1025.12345, rel=1e-6)
    assert parsed.gravity == pytest.approx(9.80654321, rel=1e-6)


def test_no_heading_extrapolation():
    with pytest.raises(ValueError):
        write_ocimf_blocks(replace(BARGE, headings_deg=(181,)), **HULL)


def test_impossible_principal_moments():
    with pytest.raises(ValueError, match="triangle"):
        write_decks_3_4_5(replace(BARGE, inertia=(1e9, 0, 0, 2e9, 0, 4e9)))


def test_mass_property_groups_are_not_nodes(tmp_path):
    deck = tmp_path / "mass.dat"
    deck.write_text(
        "          COOR\n     198000                  2         0         5\n"
        "     1   20                 30         0        -4\n END\n"
        "          ELM1\n     1PMAS        19(1)(98000)(10)(20)\n END\n"
        "          MATE\n     1             9 1.0\n     1            10 8200\n END\n"
        "          GEOM\n     1PMAS        20" + "".join(f"{x:10}" for x in BARGE.inertia)
        + "\n     1PMAS        21" + f"{1:10}" * 6 + "\n END\n"
    )
    b = read_aqwa_basis(deck)
    assert (b.cog_node, b.centre_of_gravity) == (98000, (2, 0, 5))
    assert (b.mass, b.inertia) == (8200, BARGE.inertia)


def test_trailing_dot_exponent(tmp_path):
    deck = tmp_path / "power.dat"
    deck.write_text("          MATE\n     1         98000 1.E+07\n END\n      DPTH 6.D+01\n")
    b = read_aqwa_basis(deck)
    assert (b.mass, b.water_depth) == (10_000_000, 60)


def test_waterline_by_body(tmp_path):
    deck = tmp_path / "lines.dat"
    deck.write_text("          ELM1\n      ZLWL (8)\n END\n          ELM2\n      ZLWL (2)\n END\n")
    assert read_aqwa_basis(deck, structure=1).waterline_z == 8


def test_generated_grid_and_direction_list(tmp_path):
    from math import pi

    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n     1HRTZ    0    3       0.1       0.3\n"
                    "     1DIRN    1    3         0        45        90\n END\n")
    b = read_aqwa_basis(deck)
    assert b.frequencies_rad_s == pytest.approx([2*pi*f for f in (0.1, 0.2, 0.3)])
    assert b.headings_deg == (0, 45, 90)


@pytest.mark.parametrize("count", [0, 2])
def test_refuse_generated_point_masses(tmp_path, count):
    deck = tmp_path / "mass.dat"
    deck.write_text(f"          ELM1\n     1PMAS        19({count})(98000)(10)(20)\n END\n"
                    "          MATE\n     1            10 8200\n END\n")
    with pytest.raises(ValueError, match="PMAS"):
        read_aqwa_basis(deck)


@pytest.mark.parametrize("keyword", ["PERD", "HRTZ", "FREQ"])
@pytest.mark.parametrize("value", [0, -1])
def test_refuse_nonpositive_grid(tmp_path, keyword, value):
    deck = tmp_path / "grid.dat"
    deck.write_text(f"          FDR1\n     1{keyword}    1    1{value:10}\n END\n")
    with pytest.raises(ValueError, match="positive"):
        read_aqwa_basis(deck)


def test_deck7_frequency_reference_keeps_grid(tmp_path):
    from math import pi

    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n     1HRTZ    1    1       0.1\n END\n"
                    "          WFS1\n      HRTZ         1       0.1\n END\n")
    assert read_aqwa_basis(deck).frequencies_rad_s == pytest.approx([2 * pi * 0.1])
