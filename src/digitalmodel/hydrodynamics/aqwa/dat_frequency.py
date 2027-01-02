"""Deck 6 records: AQWA Reference Manual 2025 R1, sections 10.3 and 10.4."""
import math
import re
from typing import Iterable

import numpy as np

from digitalmodel.common import validate


def parse_frequency_records(
    lines: Iterable[str], structure: int = 1,
) -> tuple[list[float], list[float]]:
    """Select one FDR grid; FILE/CSTR/CPDB reference external database data."""
    grids = parse_frequency_grids(lines)
    if structure not in grids:
        raise ValueError("Requested deck-6 structure is absent")
    return grids[structure]


def parse_frequency_grids(lines: Iterable[str]) -> dict[int, tuple[list[float], list[float]]]:
    """Read an iterable of Deck 6 text lines, with independent FDRn grids.

    Each grid accepts up to 100 positive frequencies in increasing rad/s
    and 41 strictly increasing directions in [-180, 180] degrees.
    """
    if isinstance(lines, (str, bytes)):
        raise TypeError("Deck-6 records must be an iterable of text lines")
    grids: dict[int, tuple[list[float], list[float]]] = {}
    structure = 1
    frequencies: list[float] = []
    directions: list[float] = []
    for line in lines:
        if not isinstance(line, str):
            raise TypeError("Deck-6 card must be text")
        stripped = line.strip()
        if not stripped or stripped.startswith("*") or stripped == "END":
            continue
        marker = re.fullmatch(r"FDR(\d+)", stripped, re.I)
        if marker:
            structure = int(marker[1])
            if structure in grids:
                raise ValueError("Duplicate deck-6 structure")
            frequencies, directions = [], []
            grids[structure] = (frequencies, directions)
            continue
        grids.setdefault(structure, (frequencies, directions))
        card = line[6:10].strip().upper()
        if card in {"FILE", "CSTR", "CPDB"}:
            continue
        target = directions if card == "DIRN" else frequencies
        values = record_values(line, len(target))
        for value in values:
            if card == "DIRN":
                if directions and value <= directions[-1]:
                    raise ValueError("DIRN directions must be strictly increasing")
                directions.append(value)
                continue
            omega = value * 2*math.pi if card == "HRTZ" else value
            if card == "PERD":
                omega = 2*math.pi / value
            if frequencies and omega <= frequencies[-1]:
                raise ValueError("Frequency cards must be strictly increasing in rad/s")
            frequencies.append(validate.positive(f"{card} angular frequency", omega))
    return grids or {1: ([], [])}


def record_values(line: str, previous_count: int) -> list[float]:
    """Read a fixed-width Deck 6 text card after a nonnegative whole count.

    I5 indices select one to six consecutive finite F10 values, or two
    endpoints for a generated range. Frequencies and periods must be positive.
    Directions must lie in [-180, 180] degrees. The terminal index includes
    prior cards and is at most 41 for directions or 100 for frequencies.
    """
    previous = validate.non_negative("previous_count", previous_count)
    if not previous.is_integer():
        raise ValueError("previous_count must be a whole number")
    if not isinstance(line, str):
        raise TypeError("Deck-6 card must be text")
    card = line[6:10].upper()
    if card not in {"HRTZ", "FREQ", "PERD", "DIRN"}:
        raise ValueError(f"Unknown deck-6 card: {line.strip()}")
    indices = line[10:20]
    if not indices.isascii() or "_" in indices:
        raise ValueError("Deck-6 card requires integer indices")
    try:
        first, last = int(indices[:5].strip() or "0"), int(indices[5:])
    except ValueError as exc:
        raise ValueError("Deck-6 card requires integer indices") from exc

    count = last - int(previous)
    if count <= 0 or (first != 0 and (first != previous + 1 or count > 6)):
        raise ValueError("Deck-6 card indices must be contiguous and match value count")
    # With contiguous one-based indices, last is the expanded grid size
    # (AQWA 2025 R1 sections 10.3(d) and 10.4(f)), even across cards.
    limit = 41 if card == "DIRN" else 100
    if last > limit:
        raise ValueError(f"Deck-6 card {card} exceeds the grid limit of {limit}")

    # Section 10.3 assigns each index a field. Never shift a later value
    # into a blank or parse padding beyond the final required field.
    required = 2 if first == 0 else count
    values = []
    for start in range(20, 20 + 10 * required, 10):
        field = line[start:start + 10].strip()
        if not field.isascii() or "_" in field:
            raise ValueError(f"Deck-6 card has invalid {card} field: {field!r}")
        try:
            value = float(field.upper().replace("D", "E"))
        except ValueError as exc:
            raise ValueError(f"Deck-6 card requires a {card} value in columns "
                             f"{start + 1}-{start + 10}") from exc
        if card == "DIRN":
            values.append(validate.in_range("Deck-6 card DIRN", value, -180, 180))
        else:
            values.append(validate.positive(f"Deck-6 card {card}", value))
    if first == 0:
        return np.linspace(values[0], values[1], count).tolist()
    return values


_FDR_HEADER = re.compile(r"FDR\d+", re.I)


def read_frequency_grid_file(path, structure: int = 1) -> tuple[list[float], list[float]]:
    """Return one structure's Deck 6 grid (rad/s, degrees) from an AQWA .DAT file.

    Only ``FDRn`` blocks are read; each runs to its ``END`` record. A last
    data card that carries ``END`` in columns 2-4 is kept as data. Deck 6
    records follow AQWA Reference Manual 2025 R1, sections 10.3 and 10.4.

    Raises:
        ValueError: The file has no FDR block, the requested structure is
            absent, a card is malformed, or the structure declares no
            frequencies or no directions (for example FILE/CSTR/CPDB cards,
            whose external database is not followed here).
    """
    from pathlib import Path

    lines: list[str] = []
    inside = False
    for raw in Path(path).read_text(encoding="utf-8", errors="replace").splitlines():
        stripped = raw.strip()
        header = stripped.split()[0] if stripped else ""
        if _FDR_HEADER.fullmatch(header):
            inside = True
            lines.append(header)
            continue
        if not inside:
            continue
        if raw[1:4].upper() == "END" or stripped.upper() == "END":
            inside = False
            card = raw[6:10].strip()
            if card:
                lines.append(raw[:1] + "   " + raw[4:])
            continue
        lines.append(raw)
    if not lines:
        raise ValueError(f"No Deck 6 FDR block in {Path(path).name}")
    frequencies, directions = parse_frequency_records(lines, structure=structure)
    if not frequencies or not directions:
        raise ValueError(
            f"Deck 6 structure {structure} in {Path(path).name} declares no "
            "frequency or no direction cards; external FILE/CSTR/CPDB data "
            "are not read")
    return frequencies, directions
