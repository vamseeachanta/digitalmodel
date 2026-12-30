"""ABOUTME: Read the physical basis out of an AQWA .dat deck so another solver can be set up from the same numbers.

Reproducing an AQWA case in a second solver starts with knowing what the deck
actually says, rather than what a summary of it says. The L01 benchmark in this
repository is the cautionary example: its OrcaWave companion carries a mass of
44 082.20 t against the deck's 45 184.268 t, because the displaced volume in
cubic metres was entered as a mass in tonnes and the 1.025 t/m^3 factor was
dropped. A 2.44% mass error moves every natural frequency and every response.

This module reads the deck and returns the numbers, so the comparison can be
built from the source rather than from a transcription.

What it reads
-------------
Deck 3 ``MATE``    structure mass
Deck 4 ``GEOM PMAS``  the six inertia values, ordered Ixx Ixy Ixz Iyy Iyz Izz
Deck 1 ``COOR``    the coordinates of the node the mass is attached to
Deck 5 ``GLOB``    water depth, density, gravitational acceleration
Deck 6 ``FDR1``    frequencies (HRTZ, FREQ or PERD) and headings
Deck 2 ``ELM1``    the waterline z from ``ZLWL``
Deck 7 ``WFS1``    additional damping and stiffness, if any

Units are whatever the deck declares. AQWA works in a user-consistent set, so a
deck stating "Metric: kg, m [N]" yields mass in kg and inertia in kg.m^2, and
nothing here converts them.
"""

from __future__ import annotations

import math
import re
from dataclasses import dataclass, field
from pathlib import Path

from digitalmodel.common import validate

__all__ = [
    "AmbiguousDeck",
    "AqwaBasis",
    "read_aqwa_basis",
    "structures_in_deck",
]


@dataclass(frozen=True)
class AqwaBasis:
    """The physical basis a deck declares."""

    mass: float | None = None
    inertia: tuple[float, float, float, float, float, float] | None = None
    centre_of_gravity: tuple[float, float, float] | None = None
    cog_node: int | None = None
    water_depth: float | None = None
    water_density: float | None = None
    gravity: float | None = None
    waterline_z: float | None = None
    frequencies_rad_s: tuple[float, ...] = ()
    headings_deg: tuple[float, ...] = ()
    additional_damping: tuple[tuple[float, ...], ...] | None = None
    additional_stiffness: tuple[tuple[float, ...], ...] | None = None
    unit_system: str | None = None
    options: tuple[str, ...] = ()
    panel_count: int = 0
    source: str | None = None
    warnings: tuple[str, ...] = field(default=())
    #: The structure this basis was read from. Every field above belongs to it.
    structure: int | None = None

    @property
    def radii_of_gyration(self) -> tuple[float, float, float] | None:
        """Radii about the mass node, from the diagonal inertia terms."""
        if self.mass is None or not self.mass or self.inertia is None:
            return None
        ixx, _, _, iyy, _, izz = self.inertia
        return (math.sqrt(ixx / self.mass), math.sqrt(iyy / self.mass),
                math.sqrt(izz / self.mass))

    @property
    def displaced_volume_if_balanced(self) -> float | None:
        """Volume the hull must displace for mass to equal displacement."""
        if self.mass is None or not self.water_density:
            return None
        return self.mass / self.water_density

    @property
    def has_additional_damping(self) -> bool:
        return self.additional_damping is not None

    def describe(self) -> str:
        lines = [f"AQWA basis from {self.source or 'deck'}"]
        if self.unit_system:
            lines.append(f"  units                  {self.unit_system}")
        if self.mass is not None:
            lines.append(f"  mass                   {self.mass:,.3f}")
        if self.centre_of_gravity is not None:
            x, y, z = self.centre_of_gravity
            lines.append(f"  centre of gravity      ({x}, {y}, {z})"
                         f"  node {self.cog_node}")
        if self.inertia is not None:
            ixx, ixy, ixz, iyy, iyz, izz = self.inertia
            lines.append(f"  inertia Ixx Iyy Izz    {ixx:.6g} {iyy:.6g} {izz:.6g}")
            if any(v for v in (ixy, ixz, iyz)):
                lines.append(f"  products Ixy Ixz Iyz   {ixy:.6g} {ixz:.6g} {iyz:.6g}")
        r = self.radii_of_gyration
        if r:
            lines.append(f"  radii of gyration      {r[0]:.4f} {r[1]:.4f} {r[2]:.4f}")
        for label, value in (("water depth", self.water_depth),
                             ("water density", self.water_density),
                             ("gravity", self.gravity),
                             ("waterline z", self.waterline_z)):
            if value is not None:
                lines.append(f"  {label:22s} {value}")
        v = self.displaced_volume_if_balanced
        if v is not None:
            lines.append(f"  volume if balanced     {v:,.3f}")
        if self.frequencies_rad_s:
            lines.append(f"  frequencies rad/s      "
                         f"{[round(f, 4) for f in self.frequencies_rad_s]}")
        if self.headings_deg:
            lines.append(f"  headings deg           {list(self.headings_deg)}")
        lines.append(f"  panels                 {self.panel_count}")
        lines.append(f"  additional damping     "
                     f"{'yes' if self.has_additional_damping else 'none'}")
        if self.options:
            lines.append(f"  options                {' '.join(self.options)}")
        for w in self.warnings:
            lines.append(f"  NOTE: {w}")
        return "\n".join(lines)


_NUM = r"[-+]?\d*\.?\d+(?:[eEdD][-+]?\d+)?"

#: An AQWA data record is column positional, not whitespace delimited: six
#: columns of structure number, four of keyword, then seven fields of ten.
#: A value that fills its field abuts the one before it -- the shipped
#: ``F_FST1_L00_DAMPAD.dat`` writes ``0.000e+00-9.332e+10`` -- so a record read
#: by splitting on spaces loses a field, and one read by a free-form number
#: regex fuses two into a single wrong number.
_STRUCT_COLS = slice(0, 6)
_KEYWORD_COLS = slice(6, 10)
_FIELD_WIDTH = 10
_FIRST_FIELD = 10


class AmbiguousDeck(ValueError):
    """The deck does not identify one body, or not the body that was asked for.

    Raised rather than returning a basis assembled from more than one
    structure, because a mixed basis is a plausible-looking wrong answer: it
    was returning a 45,225 t hull's mass beside a turret's inertia, and radii
    of gyration of 1.22 m, with nothing to say so.
    """


def _floats(text: str) -> list[float]:
    """Free-form numbers, for the single-value records that are not columnar."""
    out = []
    for token in re.findall(_NUM, text):
        try:
            out.append(float(token.replace("d", "e").replace("D", "E")))
        except ValueError:
            continue
    return out


def _structure_of(raw: str) -> int | None:
    """The structure a record belongs to, or None when the field is blank."""
    field = raw[_STRUCT_COLS].strip()
    if not field:
        return None
    try:
        return int(field)
    except ValueError:
        return None


#: A per-structure block header: a name in columns 11-14 ending in the
#: structure number. Columns 5-6 may hold a user identifier (AQWA 2025 R1
#: section 10.2). Records inside the block may leave the structure field blank;
#: AQWA takes it from the header. ``COOR``, ``MATE``, ``GEOM`` and ``GLOB`` carry
#: no number, and their records name the structure themselves. A header may
#: carry a title after the keyword (``          ELM1      ShipHull``).
_BLOCK_HEADER = re.compile(r"^ {4}.. {4}([A-Z]{2,3})(\d{1,2})(?:\s.*)?$", re.I)
_COMMENTS = ("*", "!", "/")  # AQWA Reference Manual 2025 R2, section 3.1.4


def _block_structure(raw: str) -> int | None | bool:
    """The structure a block header opens, None for an unnumbered header,
    False when the line is not a header at all."""
    m = _BLOCK_HEADER.match(raw.rstrip("\r\n"))
    if m:
        return int(m.group(2))
    body = raw.strip()
    if raw.startswith(" " * 10) and re.match(r"[A-Z]{4}(\s|$)", body):
        return None
    return False


def _is_block_end(raw: str) -> bool:
    return raw.strip().upper() in ("END", "FINI")


#: Record keywords that carry per-structure physical data. Structure detection
#: keys on these rather than on "any record with a number in columns 1-6",
#: because a coordinate card's node number spills into the keyword columns --
#: node 13905 on structure 1 reads as keyword "1390" -- and counting those
#: reported fourteen structures in a deck that defines one.
_BODY_KEYWORDS = frozenset({"PMAS", "FIDP", "FISK", "SSTF"})

#: Records read per structure. A blank-owner one of these that no block
#: assigns cannot be credited to a body in a multi-structure deck.
_PER_STRUCTURE = _BODY_KEYWORDS | {"HRTZ", "FREQ", "PERD", "DIRN"}


def _keyword_of(raw: str) -> str:
    """The four-column record keyword, or "" when those columns are not one.

    A keyword begins with a letter. Anything else in those columns is another
    field bleeding into them, and must not be mistaken for a record type.
    """
    field = raw[_KEYWORD_COLS].strip().upper()
    if not field or not field[0].isalpha():
        return ""
    return field


def _column_fields(raw: str, count: int) -> list[float] | None:
    """``count`` ten-column fields, read by position.

    Returns None when any field is not a number, which is how a record of a
    different shape is rejected instead of being partly believed.
    """
    out: list[float] = []
    for i in range(count):
        start = _FIRST_FIELD + i * _FIELD_WIDTH
        chunk = raw[start:start + _FIELD_WIDTH].strip()
        if not chunk:
            return None
        try:
            out.append(float(chunk.replace("d", "e").replace("D", "E")))
        except ValueError:
            return None
    return out


def _matrix_from_cards(cards: dict[int, list[float]]) -> tuple[tuple[float, ...], ...]:
    rows = []
    for i in range(1, 7):
        row = cards.get(i, [0.0] * 6)
        rows.append(tuple((row + [0.0] * 6)[:6]))
    return tuple(rows)


def structures_in_deck(path: str | Path) -> tuple[int, ...]:
    """Every structure number the deck's records carry, in order.

    A deck with more than one entry here cannot be read without saying which
    body is wanted.
    """
    found: set[int] = set()
    in_mate = False
    block: int | None = None
    for raw in Path(path).read_text(errors="replace").splitlines():
        if raw.lstrip().startswith(_COMMENTS):
            continue
        header = _block_structure(raw)
        if header is not False:
            block = header
        elif _is_block_end(raw):
            block = None
        body = raw.strip()
        if body == "MATE":
            in_mate = True
            continue
        if in_mate:
            if body in ("END", "FINI"):
                in_mate = False
            else:
                s = _structure_of(raw)
                if s is not None and len(_floats(body)) >= 3:
                    found.add(s)
            continue
        if _keyword_of(raw) in _BODY_KEYWORDS:
            s = _structure_of(raw)
            if s is None:
                s = block
            if s is not None:
                found.add(s)
    return tuple(sorted(found))


def _find_node_coordinates(
    lines: list[str], node: int, structure: int | None = None
) -> tuple[float, float, float] | None:
    """Locate a node's coordinates on a fixed-column AQWA coordinate card.

    Deck 1 coordinate cards are column positional, not whitespace delimited:
    columns 1-6 hold the structure number and 7-11 the node, so a structure 1
    node 98000 is written ``     198000`` and reads as the single number 198000
    if the line is split on whitespace. The three coordinates occupy columns
    21-30, 31-40 and 41-50.
    """
    target = f"{node:>5d}"
    for raw in lines:
        if len(raw) < 50 or raw.lstrip().startswith("*"):
            continue
        if raw[6:11] != target:
            continue
        # Without this the node column alone decides, and a second structure's
        # node of the same number wins on file order.
        if structure is not None and _structure_of(raw) not in (None, structure):
            continue
        if _keyword_of(raw) in ("PMAS", "QPPL", "TPPL", "ELM"):
            continue
        try:
            x = float(raw[20:30])
            y = float(raw[30:40])
            z = float(raw[40:50])
        except ValueError:
            continue
        return (x, y, z)
    return None


def read_aqwa_basis(
    path: str | Path, structure: int | None = None
) -> AqwaBasis:
    """Read one structure's physical basis from an AQWA deck.

    Fields the deck does not define come back as ``None`` rather than a guess,
    and anything ambiguous is recorded in ``warnings`` rather than resolved
    silently.

    Parameters
    ----------
    path:
        String or Path naming a readable AQWA text deck.
    structure:
        Which body to read. A deck defining exactly one structure needs no
        argument. A deck defining several raises :class:`AmbiguousDeck` unless
        one is named, because every field below -- mass, inertia, mass node,
        coordinates, additional damping -- is per structure, and assembling
        them across bodies produces a basis that looks valid and is not.
        Use :func:`structures_in_deck` to see what a deck offers.
        Accepted: ``None`` or a positive whole number (Python or NumPy
        integer, or a whole-valued float). Booleans, NaN, complex, timedelta
        and text are refused through :mod:`digitalmodel.common.validate`.

    Frequencies come only from ``HRTZ``, ``FREQ`` and ``PERD`` cards inside
    ``FDRn`` blocks (Deck 6); every such card, including one with a blank
    required field, is checked by position. The block number selects the
    structure regardless of the user identifier in columns 5-6. Deck 7 records with
    the same names cross-check an existing frequency and are not read here.
    """
    path = Path(path)
    text = path.read_text(errors="replace")
    lines = text.splitlines()

    present = structures_in_deck(path)
    if structure is not None:
        number = validate.positive("structure", structure)
        if not number.is_integer():
            raise ValueError(f"structure must be a whole number, got {structure!r}")
        structure = int(number)
    if structure is None:
        if len(present) > 1:
            raise AmbiguousDeck(
                f"{path.name} defines {len(present)} structures {present}; "
                f"mass, inertia and coordinates are per structure, so pass "
                f"structure=<n> to say which body to read"
            )
        structure = present[0] if present else 1
    elif present and structure not in present:
        raise AmbiguousDeck(
            f"{path.name} defines structures {present}, not "
            f"structure={structure}"
        )

    mass = inertia = cog = cog_node = None
    depth = density = gravity = waterline = None
    unit_system = None
    frequency_cards: list[str] = []
    headings: list[float] = []
    options: list[str] = []
    damping_cards: dict[int, list[float]] = {}
    stiffness_cards: dict[int, list[float]] = {}
    panels = 0
    notes: list[str] = []
    several = len(present) > 1
    block: int | None = None
    # Deck 6 frequency declarations live only in FDRn blocks (AQWA Reference
    # Manual 2025 R1, section 10.3); Deck 7 HRTZ/FREQ/PERD cross-check them.
    in_fdr = False

    for raw in lines:
        line = raw.rstrip()
        body = line.lstrip()
        if body.startswith(_COMMENTS):
            if "Unit System" in line:
                unit_system = line.split(":", 1)[-1].strip()
            continue
        header = _block_structure(raw)
        if header is not False:
            block = header
            in_fdr = header is not None and raw[10:13].upper() == "FDR"
            continue
        if _is_block_end(raw):
            block = None
            in_fdr = False
            continue
        # END in columns 2-4 closes the block after this last data card.
        closes = raw[1:4].upper() == "END"
        fdr_card = in_fdr
        if closes:
            in_fdr = False
        if body.startswith("OPTIONS"):
            options.extend(body.split()[1:])
            continue
        if "QPPL" in line or "TPPL" in line:
            panels += 1
            continue

        token = body.split()[0] if body.split() else ""
        keyword = _keyword_of(raw)
        # Deck 6 columns 5-6 are a user label even when both are digits.
        owner = block if fdr_card else _structure_of(raw)
        # A record with a blank structure field belongs to the structure whose
        # block it sits in (WFS2, FDR1, ...), not to whichever body was asked
        # for. With one body in the deck there is no one else it can belong to.
        if owner is None:
            owner = block
        # Unassignable: blank owner, no numbered block, several bodies. Only an
        # error if the record carries a value that would be applied -- a bare
        # keyword such as the Deck 13 spectrum-units flag ``HRTZ`` is not data.
        stray = owner is None and several and keyword in _PER_STRUCTURE
        mine = owner is None or owner == structure

        def refuse() -> None:
            raise AmbiguousDeck(
                f"{path.name}: a {keyword} record carries data but names no "
                f"structure and sits in no numbered block, in a deck defining "
                f"structures {present}; it cannot be assigned to a body")

        if keyword == "PMAS" and mine and "(" in line:
            # AQWA Reference Manual 2025 R2, section 6.3. Only one mass is read.
            count = re.match(r"\s*(\d+)\s*\)", line.split("(", 1)[1])
            if count is None or int(count[1]) != 1:
                raise AmbiguousDeck("PMAS requires a single point mass")
        elif keyword == "PMAS" and mine:
            # node, then six inertia terms, in ten-column fields.
            fields = _column_fields(raw, 7)
            if fields is not None:
                if stray:
                    refuse()
                cog_node = int(fields[0])
                inertia = tuple(fields[1:7])
        if token == "DPTH":  # nosec B105 # Input-deck grammar keyword, not authentication data.
            v = _floats(body)
            depth = v[0] if v else None
        elif token == "DENS":  # nosec B105 # Input-deck grammar keyword, not authentication data.
            v = _floats(body)
            density = v[0] if v else None
        elif token == "ACCG":  # nosec B105 # Input-deck grammar keyword, not authentication data.
            v = _floats(body)
            gravity = v[0] if v else None
        elif token == "ZLWL":  # nosec B105 # Input-deck grammar keyword, not authentication data.
            v = _floats(body)
            waterline = v[0] if v else None
        elif keyword in ("HRTZ", "FREQ", "PERD") and mine and fdr_card:
            # Blank values go on too, so the shared reader refuses them.
            if stray:
                refuse()
            frequency_cards.append(raw)
        elif keyword == "DIRN" and mine:
            # Two five-column index fields, then the value in columns 21-30.
            chunk = raw[20:30].strip()
            if chunk:
                try:
                    value = float(chunk.replace("d", "e").replace("D", "E"))
                except ValueError:
                    value = None
                if value is not None:
                    if stray:
                        refuse()
                    headings.append(value)
        # SSTF: AQWA Reference Manual 2025 R1, section 11.7.1. Retain
        # legacy FISK readback for existing repository evidence only.
        elif keyword in ("FIDP", "FISK", "SSTF") and mine:
            if keyword == "SSTF":
                second_structure = int(raw[10:15].strip() or 0)
                if second_structure not in (0, structure):
                    raise AmbiguousDeck("coupled SSTF readback is unsupported")
            fields = _column_fields(raw, 7)
            if fields is not None:
                if stray:
                    refuse()
                mode = int(fields[0])
                if 1 <= mode <= 6:
                    target = (damping_cards if keyword == "FIDP"
                              else stiffness_cards)
                    if keyword == "SSTF" and mode in target:
                        target[mode] = [a + b for a, b in zip(target[mode], fields[1:7])]
                    else:
                        target[mode] = fields[1:7]
                else:
                    notes.append(
                        f"{keyword} record carries mode index {mode}, outside "
                        f"1 to 6; the record was not applied")
            elif raw[_FIRST_FIELD:].strip():
                notes.append(
                    f"{keyword} record could not be read and was not applied: "
                    f"{raw.strip()!r}")

    # Mass sits on a bare MATE data card: structure, node, mass. The scan stops
    # at the deck's END so it cannot run on into the next deck and take the
    # first number it finds there as a mass.
    in_mate = False
    for raw in lines:
        body = raw.strip()
        if body == "MATE":
            in_mate = True
            continue
        if not in_mate:
            continue
        if body in ("END", "FINI") or body.startswith("*"):
            in_mate = False
            continue
        owner = _structure_of(raw)
        if owner not in (None, structure):
            continue
        v = _floats(body)
        if len(v) >= 3:
            mass = v[2]
            if cog_node is None:
                cog_node = int(v[1])
            in_mate = False

    if cog_node is not None:
        cog = _find_node_coordinates(lines, cog_node, structure)

    if mass is None:
        notes.append("no MATE mass card found")
    if inertia is None:
        notes.append("no GEOM PMAS inertia card found")
    if cog is None and cog_node is not None:
        notes.append(f"mass node {cog_node} has no coordinate card in this deck")
    if damping_cards and not stiffness_cards:
        notes.append("deck carries additional damping (FIDP) but no SSTF/FISK")

    for label, cards in (("FIDP", damping_cards), ("SSTF/FISK", stiffness_cards)):
        absent = [str(i) for i in range(1, 7) if i not in cards]
        if cards and absent:
            notes.append(
                f"the deck has no {label} record for mode(s) {', '.join(absent)}; "
                "those matrix rows read as zero")

    # Share Deck 6 validation, including every value on generated cards.
    from digitalmodel.hydrodynamics.aqwa.dat_frequency import parse_frequency_records

    freqs, _ = parse_frequency_records(frequency_cards)
    return AqwaBasis(
        mass=mass, inertia=inertia, centre_of_gravity=cog, cog_node=cog_node,
        water_depth=depth, water_density=density, gravity=gravity,
        waterline_z=waterline,
        frequencies_rad_s=tuple(sorted(set(round(f, 9) for f in freqs))),
        headings_deg=tuple(sorted(set(headings))),
        additional_damping=_matrix_from_cards(damping_cards) if damping_cards else None,
        additional_stiffness=_matrix_from_cards(stiffness_cards) if stiffness_cards else None,
        unit_system=unit_system, options=tuple(options), panel_count=panels,
        source=str(path), warnings=tuple(notes), structure=structure,
    )
