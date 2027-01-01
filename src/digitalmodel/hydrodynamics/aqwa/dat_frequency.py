"""Deck 6 records: AQWA Reference Manual 2025 R1, sections 10.3 and 10.4."""
import math
import re
from typing import Iterable

import numpy as np

from digitalmodel.common.validate import finite_values, positive


def parse_frequency_records(
    lines: Iterable[str], structure: int = 1,
) -> tuple[list[float], list[float]]:
    """Select one FDR grid; FILE/CSTR/CPDB reference external database data."""
    grids = parse_frequency_grids(lines)
    if structure not in grids:
        raise ValueError("Requested deck-6 structure is absent")
    return grids[structure]


def parse_frequency_grids(lines: Iterable[str]) -> dict[int, tuple[list[float], list[float]]]:
    """Read text records with positive FDR indices and finite real grid values.

    In a mixed deck only inline frequencies or an explicit CPDB import
    establish a frequency grid for the structure (Aqwa 2025 R1 §10.11).
    """
    if isinstance(lines, (str, bytes)):
        raise TypeError("Expected Deck 6 text records")
    database_copies = set()
    grids: dict[int, tuple[list[float], list[float]]] = {}
    structure = 1
    frequencies: list[float] = []
    directions: list[float] = []
    for line in lines:
        if not isinstance(line, str):
            raise TypeError("Expected a Deck 6 text record")
        stripped = line.strip()
        if not stripped or stripped.startswith("*"):
            continue
        if stripped.upper() == "END":
            structure = None
            continue
        marker = re.fullmatch(r"FDR(\d+)", stripped, re.I)
        if marker:
            structure = int(marker[1])
            positive("FDR structure", structure)
            if structure in grids:
                raise ValueError("Duplicate deck-6 structure")
            frequencies, directions = [], []
            grids[structure] = (frequencies, directions)
            continue
        if structure is None:
            raise ValueError("Missing FDR header after Deck 6 END")
        owner = structure
        if line[1:4].upper() == "END":
            structure = None
        grids.setdefault(owner, (frequencies, directions))
        card = line[6:10].strip().upper()
        if card == "CPDB":
            database_copies.add(owner)
            continue
        if card in {"FILE", "CSTR"}:
            continue
        if card not in {"HRTZ", "FREQ", "PERD", "DIRN"}:
            raise ValueError(f"Unknown deck-6 card: {stripped}")
        target = directions if card == "DIRN" else frequencies
        values = finite_values(card, record_values(line, len(target))).tolist()
        if card == "DIRN":
            if any(abs(v) > 180 for v in values):
                raise ValueError("DIRN directions must be in [-180, 180] degrees")
            for direction in values:
                if directions and direction <= directions[-1]:
                    raise ValueError("DIRN directions must be strictly increasing")
                directions.append(direction)
            continue
        for value in values:
            positive(card, value)
            omega = value * 2*math.pi if card == "HRTZ" else value
            if card == "PERD":
                omega = 2*math.pi / value
            if frequencies and omega <= frequencies[-1]:
                raise ValueError("Frequency cards must be strictly increasing in rad/s")
            frequencies.append(positive("angular frequency", omega))
    if any(freq for freq, _ in grids.values()):
        return {sid: grid for sid, grid in grids.items() if grid[0] or sid in database_copies}
    return grids or {1: ([], [])}


def record_values(line, previous_count):
    """Read I5/I5 indices and up to six F10 values; support generated ranges."""
    try:
        first, last = int(line[10:15].strip() or "0"), int(line[15:20])
        limit = 41 if line[6:10].strip().upper() == "DIRN" else 100
        if last > limit or len(line.rstrip()) > 80:
            raise ValueError("Deck-6 grid or field count exceeds card limits")
        values = [float(line[i:i+10].replace("D", "E"))
                  for i in range(20, len(line.rstrip()), 10)]
    except ValueError as exc:
        raise ValueError(f"Malformed deck-6 card: {line.strip()}") from exc
    if not values or not all(math.isfinite(v) for v in values):
        raise ValueError("Deck-6 card requires finite values")
    if first == 0:
        count = last - previous_count
        if count <= 0 or len(values) != 2:
            raise ValueError("Generated deck-6 card requires two endpoints and increasing index")
        return np.linspace(values[0], values[1], count).tolist()
    if first != previous_count + 1 or last < first or len(values) != last-first+1:
        raise ValueError("Deck-6 card indices must be contiguous and match value count")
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
