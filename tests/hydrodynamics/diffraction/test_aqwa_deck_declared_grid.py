# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Check AQWA listings against the Deck 6 grid of their own input deck (#2107).

Synthetic decks and listings only; ordinal values carry no physical meaning.
The shipped 001_ship_raos deck and listing pair is the one real-format check.
"""

from decimal import Decimal
from math import pi
from pathlib import Path

import pytest

from digitalmodel.hydrodynamics.aqwa.dat_frequency import read_frequency_grid_file
from digitalmodel.hydrodynamics.diffraction.aqwa_converter import AQWAConverter
from digitalmodel.hydrodynamics.diffraction.aqwa_lis_parser import (
    AQWALISParser,
    parse_aqwa_lis_file,
)

REPO = Path(__file__).resolve().parents[3]
SHIP_DIR = REPO / "docs" / "domains" / "aqwa" / "examples" / "03_dat" / "001_ship_raos"
SHIP_DAT = SHIP_DIR / "001_ship_raos.dat"
SHIP_LIS = SHIP_DIR / "001_SHIP_RAOS.LIS"
ship_pair = pytest.mark.skipif(
    not (SHIP_DAT.exists() and SHIP_LIS.exists()), reason="shipped AQWA example absent")

FREQUENCIES = [(Decimal(100) + 50 * j) / Decimal(1000) for j in range(4)]
HEADINGS = (-90, 0, 90)


def _listing(tmp_path, frequencies=FREQUENCIES, headings=HEADINGS):
    """Consistent coefficient and RAO tables over one frequency/heading grid."""
    coefficients = " ".join(f"{k + 1:.4E}" for k in range(12))
    lines = []
    for name in ("ADDED MASS", "DAMPING"):
        lines.append(f"{name}-VARIATION WITH WAVE PERIOD/FREQUENCY")
        lines.extend(f"  {2 * pi / float(f):.6f} {f:.3f} {coefficients}" for f in frequencies)
    lines.append("R.A.O.S-VARIATION WITH WAVE PERIOD/FREQUENCY")
    for heading in headings:
        for j, f in enumerate(frequencies):
            pairs = " ".join(f"{10 * j + k + 1:.4f} 0.0000" for k in range(6))
            lines.append(f"  {2 * pi / float(f):.6f} {f:.3f} {heading:.2f} {pairs}")
    path = tmp_path / "ORDINAL.LIS"
    path.write_text("\n".join(lines), encoding="utf-8")
    return path


def _card(keyword, index, value, prefix="     1"):
    """Fixed-column Deck 6 card: keyword in columns 7-10, I5 I5, then F10."""
    return f"{prefix}{keyword}{index:5d}{index:5d}{value:10.4f}"


def _deck(tmp_path, frequencies=FREQUENCIES, headings=HEADINGS, *, end_on_last=False,
          header="          FDR1"):
    cards = [_card("FREQ", i + 1, float(f)) for i, f in enumerate(frequencies)]
    cards += [_card("DIRN", i + 1, float(h)) for i, h in enumerate(headings)]
    tail = []
    if end_on_last:
        cards[-1] = " END" + cards[-1][4:]
    else:
        tail = [" END"]
    text = "\n".join([
        "*********************************** DECK  6 ************************************",
        header, *cards, *tail,
        "*********************************** DECK  7 ************************************",
        "          WFS1", " END", ""])
    path = tmp_path / "ordinal.dat"
    path.write_text(text, encoding="ascii")
    return path


@pytest.mark.parametrize("end_on_last", [False, True])
def test_matching_deck_returns_full_grid(tmp_path, end_on_last):
    result = parse_aqwa_lis_file(
        _listing(tmp_path), dat_file=_deck(tmp_path, end_on_last=end_on_last))
    assert result["frequencies"] == [float(f) for f in FREQUENCIES]
    assert result["headings"] == [float(h) for h in HEADINGS]
    assert len(result["added_mass"]) == len(result["damping"]) == len(FREQUENCIES)
    assert len(result["raos"]) == len(FREQUENCIES) * len(HEADINGS)


def test_frequency_absent_from_every_table_is_rejected(tmp_path):
    listing = _listing(tmp_path, frequencies=FREQUENCIES[:-1])
    with pytest.raises(ValueError, match=r"frequency .*declared 4, observed 3"):
        parse_aqwa_lis_file(listing, dat_file=_deck(tmp_path))


def test_equal_size_substituted_frequency_is_rejected(tmp_path):
    substituted = FREQUENCIES[:-1] + [Decimal("0.900")]
    with pytest.raises(ValueError, match=r"declared but not listed \[0\.25\]"):
        parse_aqwa_lis_file(_listing(tmp_path, frequencies=substituted),
                            dat_file=_deck(tmp_path))


def test_heading_absent_from_listing_is_rejected(tmp_path):
    """Observation-only parsing cannot see a missing heading group; the deck can."""
    listing = _listing(tmp_path, headings=HEADINGS[:-1])
    assert AQWALISParser(listing).parse_all()["headings"] == [-90.0, 0.0]
    with pytest.raises(ValueError, match=r"heading .*declared but not listed \[90\.0\]"):
        parse_aqwa_lis_file(listing, dat_file=_deck(tmp_path))


def test_listed_heading_not_declared_is_rejected(tmp_path):
    with pytest.raises(ValueError, match=r"listed but not declared \[90\.0\]"):
        parse_aqwa_lis_file(_listing(tmp_path),
                            dat_file=_deck(tmp_path, headings=HEADINGS[:-1]))


def test_printed_rounding_is_tolerated(tmp_path):
    parser = AQWALISParser(_listing(tmp_path))
    result = parser.parse_all(
        expected_frequencies_rad_s=[float(f) + 0.0004 for f in FREQUENCIES],
        expected_headings_deg=[h + 0.004 for h in HEADINGS])
    assert len(result["frequencies"]) == len(FREQUENCIES)
    with pytest.raises(ValueError, match="frequency"):
        parser.parse_all(expected_frequencies_rad_s=[float(f) + 0.0006 for f in FREQUENCIES])


@pytest.mark.parametrize("kwargs, message", [
    ({"expected_frequencies_rad_s": []}, "must not be empty"),
    ({"expected_frequencies_rad_s": "0.1"}, "sequence of numbers"),
    ({"expected_frequencies_rad_s": [0.1, True]}, "only numbers"),
    ({"expected_frequencies_rad_s": [0.1, float("nan")]}, "finite"),
    ({"expected_frequencies_rad_s": [0.1, -0.2]}, "positive"),
    ({"expected_frequencies_rad_s": [0.1, 0.1]}, "duplicate"),
    ({"expected_headings_deg": [0.0, float("inf")]}, "finite"),
    ({"expected_frequency_count": 3,
      "expected_frequencies_rad_s": [float(f) for f in FREQUENCIES]}, "disagree"),
])
def test_invalid_declarations_fail_before_parsing(tmp_path, kwargs, message):
    parser = AQWALISParser(_listing(tmp_path))
    with pytest.raises(ValueError, match=message):
        parser.parse_all(**kwargs)


def test_negative_heading_declaration_is_valid(tmp_path):
    result = AQWALISParser(_listing(tmp_path)).parse_all(
        expected_headings_deg=[-90, 0, 90])
    assert result["headings"] == [-90.0, 0.0, 90.0]


def test_deck_reader_handles_hrtz_perd_and_titles(tmp_path):
    deck = tmp_path / "units.dat"
    deck.write_text("\n".join([
        "          FDR1      Title",
        _card("HRTZ", 1, 0.1),
        _card("PERD", 2, 5.0),
        _card("DIRN", 1, 45.0),
        " END",
    ]), encoding="ascii")
    frequencies, directions = read_frequency_grid_file(deck)
    assert frequencies == pytest.approx([2 * pi * 0.1, 2 * pi / 5.0])
    assert directions == [45.0]


@pytest.mark.parametrize("body, message", [
    (["          WFS1", " END"], "No Deck 6 FDR block"),
    (["          FDR1", "     1FILE", " END"], "declares no frequency"),
    (["          FDR1", _card("FREQ", 1, 0.2), " END"], "no direction"),
    (["          FDR1", _card("FREQ", 1, 0.2), _card("XXXX", 1, 0.2), " END"],
     "Unknown deck-6 card"),
])
def test_deck_reader_fails_closed(tmp_path, body, message):
    deck = tmp_path / "bad.dat"
    deck.write_text("\n".join(body), encoding="ascii")
    with pytest.raises(ValueError, match=message):
        read_frequency_grid_file(deck)


def test_absent_structure_is_rejected(tmp_path):
    with pytest.raises(ValueError, match="structure"):
        parse_aqwa_lis_file(_listing(tmp_path), dat_file=_deck(tmp_path), structure=2)


def test_converter_passes_the_deck_to_every_parse(tmp_path):
    listing = _listing(tmp_path, headings=HEADINGS[:-1])
    converter = AQWAConverter(tmp_path, "ORDINAL", dat_file=_deck(tmp_path))
    assert converter.lis_file == listing
    with pytest.raises(ValueError, match="heading"):
        converter._extract_rao_data()
    with pytest.raises(ValueError, match="heading"):
        converter._extract_added_mass_data()


@ship_pair
def test_shipped_example_matches_its_deck():
    """8 HRTZ frequencies and 9 DIRN headings (-180 to 180 by 45) in the deck."""
    frequencies, directions = read_frequency_grid_file(SHIP_DAT)
    assert len(frequencies) == 8
    assert directions == [-180.0, -135.0, -90.0, -45.0, 0.0, 45.0, 90.0, 135.0, 180.0]
    result = parse_aqwa_lis_file(SHIP_LIS, dat_file=SHIP_DAT)
    assert len(result["frequencies"]) == 8
    assert result["headings"] == directions
    assert len(result["added_mass"]) == len(result["damping"]) == 8
