"""Find the input deck of an AQWA listing and check the listing against it (#2107).

The listing parser checks its tables only against each other unless it is
given the run's own deck. This module lets callers that hold only a listing
(the diffraction command line, the batch processor and the run extractor)
find that deck and report, with every parse, whether the listed frequency
and heading grids were compared with it.

Statuses:

``checked``
    Listed frequencies and headings equal the deck's Deck 6 declaration.
``frequencies checked``
    Listed frequencies equal the declaration; headings were not compared.
``not checked against the deck``
    No comparison was made; ``reason`` says why.

A mismatch is never a status: it raises ``ValueError`` and no result is
returned.
"""

from __future__ import annotations

import re
from pathlib import Path
from typing import Dict, Optional

from loguru import logger

CHECKED = "checked"
FREQUENCIES_CHECKED = "frequencies checked"
NOT_CHECKED = "not checked against the deck"

_DECK_SUFFIX = ".dat"
_STRUCTURE_HEADER = re.compile(r"(?:ELM|FDR)(\d+)", re.I)


def find_companion_deck(lis_file: Path) -> Optional[Path]:
    """Return the ``.dat`` deck beside *lis_file* with the same stem.

    AQWA names its listing after the input deck and may change the case of
    both, so the stem and suffix are compared without case. Returns None when
    no such deck exists.

    Raises:
        ValueError: More than one file matches, for example ``RUN.DAT``
            beside ``run.dat``; the deck of the run cannot be told apart.
    """
    lis_file = Path(lis_file)
    folder = lis_file.parent
    if not folder.is_dir():
        return None
    stem = lis_file.stem.casefold()
    matches = sorted(
        p
        for p in folder.iterdir()
        if p.is_file()
        and p.suffix.casefold() == _DECK_SUFFIX
        and p.stem.casefold() == stem
    )
    if len(matches) > 1:
        raise ValueError(
            f"Ambiguous AQWA deck for {lis_file.name}: "
            f"{[p.name for p in matches]} all match its stem"
        )
    return matches[0] if matches else None


def deck_layout(dat_file: Path) -> Dict:
    """Return the structures and symmetry options an AQWA deck declares.

    Structures are the numbers ``n`` of the ``ELMn`` (Deck 2) and ``FDRn``
    (Deck 6) block headers and of the Deck 1 ``STRC n`` cards. A multi-body
    deck from ``aqwa_backend`` declares each body with a ``STRC`` card under
    one shared ``ELM1`` and ``FDR1`` header, so the headers alone would show
    one structure. A symmetry option is a ``SYMX`` or ``SYMY`` card. Both
    card names sit in columns 7-10, the layout ``aqwa_backend`` writes.
    Comment lines (first character ``*``) are skipped.
    """
    structures = set()
    symmetry = set()
    text = Path(dat_file).read_text(encoding="utf-8", errors="replace")
    for raw in text.splitlines():
        stripped = raw.strip()
        if not stripped or stripped.startswith("*"):
            continue
        header = _STRUCTURE_HEADER.fullmatch(stripped.split()[0])
        if header and len(stripped.split()) == 1:
            structures.add(int(header[1]))
            continue
        card = raw[6:10].strip().upper()
        if card == "STRC":
            fields = raw[10:].split()
            if not fields or not fields[0].isdigit():
                raise ValueError(f"{dat_file}: STRC card without a structure number: {raw!r}")
            structures.add(int(fields[0]))
            continue
        if card in {"SYMX", "SYMY"}:
            symmetry.add(card)
    return {"structures": sorted(structures), "symmetry": sorted(symmetry)}


def _record(
    status: str,
    deck: Optional[Path],
    reason: str,
    parsed: Optional[Dict] = None,
    declared: tuple = (None, None),
) -> Dict:
    frequencies, headings = declared
    return {
        "status": status,
        "deck": str(deck) if deck is not None else None,
        "reason": reason,
        "declared_frequency_count": None if frequencies is None else len(frequencies),
        "declared_heading_count": None if headings is None else len(headings),
        "listed_frequency_count": None
        if parsed is None
        else len(parsed["frequencies"]),
        "listed_heading_count": None if parsed is None else len(parsed["headings"]),
    }


def parse_listing_with_deck(
    lis_file: Path,
    dat_file: Optional[Path] = None,
    *,
    structure: int = 1,
    strict: bool = False,
) -> Dict:
    """Parse an AQWA listing and compare its grid with the run's deck.

    Args:
        lis_file: AQWA ``.LIS`` listing.
        dat_file: The run's ``.dat`` deck, or None when none was found.
        structure: Deck 6 ``FDRn`` structure number to compare.
        strict: True when the caller named the deck itself. Every limit
            below then raises instead of being reported, and the deck's
            grid for ``structure`` is compared whatever its layout
            (the behaviour of ``parse_aqwa_lis_file(dat_file=...)``).

    Returns:
        The parse of ``AQWALISParser.parse_all`` with a ``deck_check`` entry
        holding ``status``, ``deck``, ``reason`` and the declared and listed
        frequency and heading counts.

    Raises:
        ValueError: The listed grid differs from the deck, the deck is
            malformed, or ``strict`` is set and no comparison can be made.

    Without strict, these decks are reported, not compared, because the
    listing parser reads one table per quantity and does not attribute it to
    a structure, and the listed heading set under a symmetry option has not
    been checked against a real listing:

    - more than one structure (``ELMn``/``FDRn`` numbers): not checked;
    - a ``SYMX`` or ``SYMY`` option: frequencies checked, headings not;
    - a structure that declares no frequency or no direction cards (its
      grid is in an external ``FILE``/``CSTR``/``CPDB`` database): not
      checked.
    """
    from digitalmodel.hydrodynamics.aqwa.dat_frequency import (
        read_frequency_grid_file,
    )
    from digitalmodel.hydrodynamics.diffraction.aqwa_lis_parser import (
        AQWALISParser,
    )

    parser = AQWALISParser(lis_file)
    if dat_file is None:
        parsed = parser.parse_all()
        parsed["deck_check"] = _record(
            NOT_CHECKED, None, "no input deck with the listing's stem was found", parsed
        )
        logger.warning(f"{Path(lis_file).name}: {NOT_CHECKED} (no deck found)")
        return parsed

    dat_file = Path(dat_file)
    if strict:
        frequencies, headings = read_frequency_grid_file(dat_file, structure=structure)
        parsed = parser.parse_all(
            expected_frequencies_rad_s=frequencies, expected_headings_deg=headings
        )
        parsed["deck_check"] = _record(
            CHECKED,
            dat_file,
            f"structure {structure} frequencies and headings match",
            parsed,
            (frequencies, headings),
        )
        return parsed

    layout = deck_layout(dat_file)
    if len(layout["structures"]) > 1:
        reason = (
            f"deck declares structures {layout['structures']}; the listing "
            "parser does not attribute tables to a structure"
        )
        parsed = parser.parse_all()
        parsed["deck_check"] = _record(NOT_CHECKED, dat_file, reason, parsed)
        logger.warning(f"{Path(lis_file).name}: {NOT_CHECKED} ({reason})")
        return parsed

    try:
        frequencies, headings = read_frequency_grid_file(dat_file, structure=structure)
    except ValueError as exc:
        if "declares no frequency or no direction" not in str(exc):
            raise
        reason = (
            f"structure {structure} declares no frequency or no direction "
            "cards; its external FILE/CSTR/CPDB database is not read"
        )
        parsed = parser.parse_all()
        parsed["deck_check"] = _record(NOT_CHECKED, dat_file, reason, parsed)
        logger.warning(f"{Path(lis_file).name}: {NOT_CHECKED} ({reason})")
        return parsed

    if layout["symmetry"]:
        parsed = parser.parse_all(expected_frequencies_rad_s=frequencies)
        reason = (
            f"frequencies match; headings not compared because the deck "
            f"declares {'/'.join(layout['symmetry'])}"
        )
        parsed["deck_check"] = _record(
            FREQUENCIES_CHECKED, dat_file, reason, parsed, (frequencies, None)
        )
        logger.warning(f"{Path(lis_file).name}: {reason}")
        return parsed

    parsed = parser.parse_all(
        expected_frequencies_rad_s=frequencies, expected_headings_deg=headings
    )
    parsed["deck_check"] = _record(
        CHECKED,
        dat_file,
        f"structure {structure} frequencies and headings match",
        parsed,
        (frequencies, headings),
    )
    return parsed


def describe(deck_check: Dict) -> str:
    """One line for logs, notes and command output."""
    line = f"Deck check: {deck_check['status']}"
    if deck_check.get("deck"):
        line += f" ({Path(deck_check['deck']).name})"
    if deck_check.get("reason"):
        line += f"; {deck_check['reason']}"
    return line
