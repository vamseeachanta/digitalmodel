"""Reading a physical basis out of an AQWA deck.

Checked against the shipped ship-RAO example deck and a small synthetic deck
pair that differs only in additional roll and pitch damping. A project deck
pair with the same property is kept out of this public repository; set
DM_AQWA_DAMPING_DECK_DIR to the folder holding F_FST1_L00_DAMPAD.dat and
F_FST1_L00_DAMPNO.dat to also run the check against it.
"""

from __future__ import annotations

import math
import os
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.aqwa_deck_basis import (
    read_aqwa_basis,
)

REPO = Path(__file__).resolve().parents[3]
SHIP = (REPO / "docs" / "domains" / "aqwa" / "examples" / "03_dat"
        / "001_ship_raos" / "001_ship_raos.dat")
# Private project data: absent unless DM_AQWA_DAMPING_DECK_DIR points at it.
_DAMPING_DIR = os.environ.get("DM_AQWA_DAMPING_DECK_DIR", "")
DAMPAD = (Path(_DAMPING_DIR) / "F_FST1_L00_DAMPAD.dat") if _DAMPING_DIR else None
DAMPNO = (Path(_DAMPING_DIR) / "F_FST1_L00_DAMPNO.dat") if _DAMPING_DIR else None

ship_only = pytest.mark.skipif(not SHIP.exists(), reason="ship deck absent")


@ship_only
def test_ship_mass_and_inertia():
    b = read_aqwa_basis(SHIP)
    assert b.mass == pytest.approx(45184268.0)
    assert b.inertia is not None
    ixx, ixy, ixz, iyy, iyz, izz = b.inertia
    assert ixx == pytest.approx(8.35728e9, rel=1e-9)
    assert iyy == pytest.approx(1.1296e11, rel=1e-9)
    assert izz == pytest.approx(1.2218e11, rel=1e-9)
    assert (ixy, ixz, iyz) == (0.0, 0.0, 0.0)


@ship_only
def test_ship_centre_of_gravity():
    b = read_aqwa_basis(SHIP)
    assert b.cog_node == 98000
    assert b.centre_of_gravity is not None
    x, y, z = b.centre_of_gravity
    assert x == pytest.approx(108.882)
    assert y == pytest.approx(1.6289e-3)
    assert z == pytest.approx(8.5)


@ship_only
def test_ship_environment():
    b = read_aqwa_basis(SHIP)
    assert b.water_depth == pytest.approx(500.0)
    assert b.water_density == pytest.approx(1025.0)
    assert b.gravity == pytest.approx(9.80665)
    assert b.waterline_z == pytest.approx(0.0)


@ship_only
def test_ship_frequency_grid_converted_from_hz():
    """The deck carries HRTZ cards in Hz; the basis reports rad/s."""
    b = read_aqwa_basis(SHIP)
    assert len(b.frequencies_rad_s) == 8
    assert min(b.frequencies_rad_s) == pytest.approx(0.1, abs=1e-3)
    assert max(b.frequencies_rad_s) == pytest.approx(2.2521, abs=1e-3)
    # 1.5915e-2 Hz is 0.1 rad/s
    assert b.frequencies_rad_s[0] == pytest.approx(
        2 * math.pi * 1.5915e-2, rel=1e-6)


@ship_only
def test_ship_headings():
    b = read_aqwa_basis(SHIP)
    assert b.headings_deg == pytest.approx(
        (-180.0, -135.0, -90.0, -45.0, 0.0, 45.0, 90.0, 135.0, 180.0))


@ship_only
def test_ship_has_no_additional_damping():
    """Deck 7 is empty in this example; it is pure potential flow."""
    b = read_aqwa_basis(SHIP)
    assert not b.has_additional_damping
    assert b.additional_damping is None


@ship_only
def test_ship_derived_quantities():
    b = read_aqwa_basis(SHIP)
    rx, ry, rz = b.radii_of_gyration
    assert rx == pytest.approx(13.60, abs=0.01)
    assert ry == pytest.approx(50.00, abs=0.01)
    assert rz == pytest.approx(52.00, abs=0.01)
    # Mass over density is the volume the hull must displace to float here.
    assert b.displaced_volume_if_balanced == pytest.approx(44082.21, abs=0.02)


@ship_only
def test_ship_panels_and_options():
    b = read_aqwa_basis(SHIP)
    assert b.panel_count > 5000
    assert "LHFR" in b.options
    assert b.unit_system is not None and "kg" in b.unit_system


@ship_only
def test_volume_as_mass_is_the_trap_this_guards():
    """The L01 OrcaWave companion used 44082.20 as a mass in tonnes.

    That number is the displaced volume in cubic metres. Reading the deck gives
    the mass directly and makes the substitution visible.
    """
    b = read_aqwa_basis(SHIP)
    mass_tonnes = b.mass / 1000.0
    volume = b.displaced_volume_if_balanced
    assert mass_tonnes == pytest.approx(45184.268, abs=1e-3)
    assert volume == pytest.approx(44082.21, abs=0.02)
    # They differ by the density factor, which is what was dropped.
    assert mass_tonnes / volume == pytest.approx(1.025, rel=1e-4)


def _fidp_deck(tmp_path, name: str, roll: float, pitch: float):
    """A one-structure deck whose only body data is a Deck 7 FIDP matrix.

    Generic values, not taken from any project: the record layout is the
    AQWA fixed-column one (keyword in columns 7-10, ten-column fields).
    """
    diag = {4: roll, 5: pitch}
    cards = []
    for mode in range(1, 7):
        row = [0.0] * 6
        if mode in diag:
            row[mode - 1] = diag[mode]
        cards.append("      FIDP" + f"{mode:10d}"
                     + "".join(f"{v:10.3e}" for v in row))
    text = "\n".join([
        "          JOB AQWA  LINE",
        "          FDR1",
        *cards,
        "          END",
        "",
    ])
    deck = tmp_path / name
    deck.write_text(text, encoding="ascii")
    return deck


def test_additional_damping_is_read_from_a_synthetic_pair(tmp_path):
    """Same property as the project pair: FIDP differs on roll and pitch."""
    added = read_aqwa_basis(_fidp_deck(tmp_path, "ad.dat", 2.0e9, -5.0e10))
    none = read_aqwa_basis(_fidp_deck(tmp_path, "no.dat", 1.0e5, -1.0e6))
    assert added.has_additional_damping
    assert none.has_additional_damping
    assert added.additional_damping[3][3] == pytest.approx(2.0e9)
    assert added.additional_damping[4][4] == pytest.approx(-5.0e10)
    assert added.additional_damping[0][0] == 0.0
    assert added.additional_damping[3][3] > 100 * none.additional_damping[3][3]


@pytest.mark.skipif(
    not (DAMPAD and DAMPNO and DAMPAD.exists() and DAMPNO.exists()),
    reason="private damping deck pair absent (set DM_AQWA_DAMPING_DECK_DIR)")
def test_additional_damping_is_read_when_present():
    """The pair differs in FIDP on roll and pitch; both are read."""
    added = read_aqwa_basis(DAMPAD)
    none = read_aqwa_basis(DAMPNO)
    assert added.has_additional_damping
    assert none.has_additional_damping
    # Row 4 is roll. The two decks carry very different values there.
    roll_added = added.additional_damping[3][3]
    roll_none = none.additional_damping[3][3]
    assert roll_added > 100 * roll_none, (
        f"expected a large roll damping difference, got {roll_added} "
        f"against {roll_none}")


def test_missing_fields_are_reported_not_guessed(tmp_path):
    deck = tmp_path / "bare.dat"
    deck.write_text("JOB AQWA  LINE\n          GLOB\n      DPTH      100.\n"
                    "  END\n")
    b = read_aqwa_basis(deck)
    assert b.water_depth == pytest.approx(100.0)
    assert b.mass is None
    assert b.inertia is None
    assert any("MATE" in w for w in b.warnings)
    assert any("PMAS" in w for w in b.warnings)
    assert b.radii_of_gyration is None
    assert b.displaced_volume_if_balanced is None


def test_describe_runs_on_a_sparse_deck(tmp_path):
    deck = tmp_path / "bare.dat"
    deck.write_text("JOB AQWA  LINE\n")
    text = read_aqwa_basis(deck).describe()
    assert "AQWA basis" in text



def test_multiple_generated_point_masses_are_unsupported(tmp_path):
    # AQWA Reference Manual 2025 R2, section 6.3. Two elements share a material.
    deck = tmp_path / "mass.dat"
    deck.write_text("          ELM1\n     1PMAS        19(2)(98000)(10)(20)\n END\n"
                    "          MATE\n     1            10 8200\n END\n")
    with pytest.raises(ValueError, match="PMAS"):
        read_aqwa_basis(deck)


@pytest.mark.parametrize("card", ["HRTZ", "FREQ", "PERD"])
@pytest.mark.parametrize("value", [0, -1])
def test_nonpositive_frequency_or_period(tmp_path, card, value):
    deck = tmp_path / "grid.dat"
    deck.write_text(f"          FDR1\n     1{card}    1    1{value:10}\n END\n")
    with pytest.raises(ValueError, match=card):
        read_aqwa_basis(deck)


def test_zero_second_period_is_refused(tmp_path):
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n     1PERD    1    2        10         0\n END\n")
    with pytest.raises(ValueError, match="PERD"):
        read_aqwa_basis(deck)


@pytest.mark.parametrize("card, value", [("PERD", 10), ("HRTZ", 0.1), ("FREQ", 0.62831853)])
def test_ten_second_frequency_cards(tmp_path, card, value):
    # omega = 2*pi/T = 2*pi*f for T = 10 s.
    deck = tmp_path / "grid.dat"
    deck.write_text(f"          FDR1\n     1{card}    1    1{value:10}\n END\n")
    assert read_aqwa_basis(deck).frequencies_rad_s == pytest.approx([math.pi / 5])


def test_blank_indexed_frequency_is_refused(tmp_path):
    # Second-reader round 2, point 1: FREQ 2 declares no value.
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n"
                    "     1FREQ    1    1       0.3\n"
                    "     1FREQ    2    2\n"
                    "     1DIRN    1    1         0\n END\n")
    with pytest.raises(ValueError, match="Deck-6 card"):
        read_aqwa_basis(deck)


def test_deck7_frequency_cross_check_is_not_a_declaration(tmp_path):
    # Second-reader round 2, point 2: AQWA 2025 R1 section 11.5.1.
    # 0.1 Hz * 2 pi = 0.628318531 rad/s.
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n"
                    "     1HRTZ    1    1       0.1\n"
                    " END  DIRN    1    3         0        90       180\n"
                    "          WFS1\n"
                    "      HRTZ         1       0.1\n END\n")
    basis = read_aqwa_basis(deck)
    assert basis.frequencies_rad_s == pytest.approx([0.628318531])


@pytest.mark.parametrize("structure", [
    True, np.bool_(True), float("nan"), 0, -1, 1.5, 1 + 0j, "1",
    np.timedelta64(1, "s"), np.ma.masked])
def test_structure_domain_is_refused(tmp_path, structure):
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n     1HRTZ    1    1       0.1\n END\n")
    with pytest.raises((TypeError, ValueError)):
        read_aqwa_basis(deck, structure=structure)


@pytest.mark.parametrize("structure", [1, np.int32(1), 1.0])
def test_structure_accepts_whole_numbers(tmp_path, structure):
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n     1HRTZ    1    1       0.1\n END\n")
    assert read_aqwa_basis(deck, structure=structure).frequencies_rad_s == \
        pytest.approx([0.628318531])


@pytest.mark.parametrize("marker", ["*", "!", "/"])
def test_comment_cannot_end_frequency_block(tmp_path, marker):
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n"
                    "      HRTZ    1    1       0.1\n"
                    f"{marker}END OF LOW FREQUENCY RANGE\n"
                    "      HRTZ    2    2       0.2\n"
                    " END  DIRN    1    1         0\n")
    assert read_aqwa_basis(deck).frequencies_rad_s == pytest.approx(
        [math.tau / 10, math.tau / 5])


@pytest.mark.parametrize("first,last,fields", [
    (1, 1, ["", 0.1]),
    (1, 2, [0.1, "", 0.2]),
    (0, 3, ["", 0.1, 0.3]),
    (1, 1, ["0.1_0"]),
    (1, 7, [1, 2, 3, 4, 5, 6, 7]),
])
def test_required_frequency_fields_keep_their_positions(tmp_path, first, last, fields):
    deck = tmp_path / "grid.dat"
    values = "".join(f"{value:10}" for value in fields)
    deck.write_text(f"          FDR1\n      HRTZ{first:5}{last:5}{values}\n END\n")
    with pytest.raises(ValueError, match="Deck-6 card"):
        read_aqwa_basis(deck)


@pytest.mark.parametrize("first,last,fields,expected", [
    (1, 1, [0.1, 0, 0, 0, 0, 0], [math.tau / 10]),
    (0, 3, [0.1, 0.3, "NaN"], [math.tau / 10, math.tau / 5, 3 * math.tau / 10]),
])
def test_unused_frequency_fields_are_ignored(tmp_path, first, last, fields, expected):
    deck = tmp_path / "grid.dat"
    values = "".join(f"{value:10}" for value in fields)
    deck.write_text(f"          FDR1\n      HRTZ{first:5}{last:5}{values}\n END\n")
    assert read_aqwa_basis(deck).frequencies_rad_s == pytest.approx(expected)


def test_numeric_identifier_cannot_move_frequency_between_blocks(tmp_path):
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n"
                    "      FREQ    1    1       0.3\n"
                    "    02FREQ    2    2       0.6\n"
                    " END  DIRN    1    1         0\n"
                    "          FDR2\n"
                    "    01FREQ    1    1       0.9\n END\n")
    assert read_aqwa_basis(deck, np.int32(1)).frequencies_rad_s == (0.3, 0.6)
    assert read_aqwa_basis(deck, 2).frequencies_rad_s == (0.9,)


@pytest.mark.parametrize("value", ["", "NaN", "bad"])
def test_numeric_identifier_cannot_hide_invalid_frequency(tmp_path, value):
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n"
                    "      FREQ    1    1       0.3\n"
                    f"    02FREQ    2    2{value:10}\n END\n")
    with pytest.raises(ValueError, match="Deck-6 card"):
        read_aqwa_basis(deck)


@pytest.mark.parametrize("header", ["    06    FDR1", "          fdr1", "    xy    FdR1    Title"])
def test_frequency_header_uses_keyword_columns(tmp_path, header):
    deck = tmp_path / "grid.dat"
    deck.write_text(f"{header}\n"
                    "      HRTZ    1    1       0.1\n"
                    " END  DIRN    1    1         0\n")
    assert read_aqwa_basis(deck).frequencies_rad_s == pytest.approx([math.tau / 10])


@pytest.mark.parametrize("header, structure", [
    ("          FD10", np.int32(10)),
    ("    01    fd11    Title", 11),
    ("          FD50", 50),
])
def test_two_digit_frequency_block_owns_its_grid(tmp_path, header, structure):
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n"
                    " END  FREQ    1    1       0.3\n"
                    f"{header}\n"
                    "      HRTZ    1    1       0.1\n"
                    "      DIRN    1    1      -180\n"
                    "      DIRN    2    2         0\n"
                    " END  DIRN    3    3       180\n")
    basis = read_aqwa_basis(deck, structure=structure)
    assert basis.frequencies_rad_s == pytest.approx([math.tau / 10])
    assert basis.headings_deg == (-180, 0, 180)
    assert read_aqwa_basis(deck, structure=1).frequencies_rad_s == (0.3,)


@pytest.mark.parametrize("value", ["", "NaN", "bad"])
def test_two_digit_frequency_block_refuses_invalid_values(tmp_path, value):
    deck = tmp_path / "grid.dat"
    deck.write_text(f"          FD10\n END01HRTZ    1    1{value:>10}\n")
    with pytest.raises(ValueError, match="Deck-6 card"):
        read_aqwa_basis(deck, structure=10)


def test_lowercase_end_stops_frequency_readback(tmp_path):
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n"
                    "      FREQ    1    1       0.3\n"
                    "          end\n"
                    "      FREQ    2    2       0.6\n")
    assert read_aqwa_basis(deck).frequencies_rad_s == (0.3,)


def test_overflow_in_hertz_conversion_is_refused(tmp_path):
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n      HRTZ    1    1     1e308\n END\n")
    with pytest.raises(ValueError, match="HRTZ"):
        read_aqwa_basis(deck)


@pytest.mark.parametrize("second", ["", "NaN", "None", "bad", "QPPL", "180.1"])
def test_labelled_dirn_checks_second_field(tmp_path, second):
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n"
                    f" END06DIRN    1    2         0{second:>10}\n")
    with pytest.raises(ValueError, match="DIRN"):
        read_aqwa_basis(deck)


def test_generated_directions_belong_only_to_selected_block(tmp_path):
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n"
                    " END10DIRN    1    1        45\n"
                    "          FD10\n"
                    " END01DIRN    0    3      -180       180\n"
                    "          WFS1\n"
                    "    10DIRN    1    1        90\n END\n")
    assert read_aqwa_basis(deck, np.int32(10)).headings_deg == (-180, 0, 180)


def test_explicit_null_structure_is_refused(tmp_path):
    deck = tmp_path / "grid.dat"
    deck.write_text("          FDR1\n END06DIRN    1    1         0\n")
    with pytest.raises(TypeError, match="structure"):
        read_aqwa_basis(deck, structure=None)
