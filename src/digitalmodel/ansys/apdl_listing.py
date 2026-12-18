# ABOUTME: Parsers for ANSYS MAPDL text output listings (.out): mass summary, ACEL, PRRSOL totals, FSUM
# ABOUTME: Streaming, no ANSYS needed; handles fixed-width fields that run together ("-0.31E+07-0.27E+08")

"""
APDL output listing parsers
===========================

Reads the plain-text solver/post-processor listing that MAPDL writes with
``/OUTPUT`` or in batch mode. Recognised blocks::

    TOTAL MASS =  1520.4
    CENTER OF MASS (X,Y,Z)=    41250.       0.12345E-03    8820.0
    ACEL=    0.0000     -9.8100      0.0000

    TOTAL VALUES
     VALUE  -0.31416E+07-0.27183E+08-0.11111E-05  0.0000      0.0000      0.0000

     ***** SUMMATION OF TOTAL    FORCES AND MOMENTS IN THE GLOBAL COORDINATE SYSTEM *****
      FX  = -0.1234567E-05
      FY  =  -12345.67
      ...

Numbers use a complete grammar (sign, integer part with optional trailing
dot, fraction, exponent), so ``12000.`` and run-together fixed-width fields parse.
"""

from __future__ import annotations

import re
from dataclasses import dataclass, field
from pathlib import Path
from typing import Iterable, Iterator

NUMBER = r"[-+]?(?:\d+\.?\d*|\.\d+)(?:[EeDd][-+]?\d+)?"
_NUM = re.compile(NUMBER)
_MASS = re.compile(r"TOTAL MASS\s*=\s*(" + NUMBER + ")")
_COG = re.compile(r"CENTER OF MASS \(X,Y,Z\)\s*=\s*(.*)")
_ACEL = re.compile(r"^\s*ACEL\s*=\s*(.*)")
_FSUM_ITEM = re.compile(r"^\s*(FX|FY|FZ|MX|MY|MZ)\s*=\s*(" + NUMBER + r")\s*$")
_COMPONENTS = ("FX", "FY", "FZ", "MX", "MY", "MZ")


def numbers(text: str) -> list[float]:
    """All numbers in a line, in order (Fortran D exponents accepted)."""
    return [float(t.replace("D", "E").replace("d", "e")) for t in _NUM.findall(text)]


@dataclass
class MassSummary:
    total: float
    cog: tuple[float, float, float] | None


@dataclass
class ListingSummary:
    mass: list[MassSummary] = field(default_factory=list)
    acel: list[tuple[float, ...]] = field(default_factory=list)
    reaction_totals: list[dict[str, float]] = field(default_factory=list)
    fsum: list[dict[str, float]] = field(default_factory=list)
    solves: int = 0
    warnings: int = 0
    errors: int = 0


def _lines(source: str | Path | Iterable[str]) -> Iterator[str]:
    if isinstance(source, Path) or (isinstance(source, str) and "\n" not in source and len(source) < 4096
                                    and Path(source).exists()):
        with open(source, encoding="utf-8", errors="replace") as f:
            yield from f
    elif isinstance(source, str):
        yield from source.splitlines()
    else:
        yield from source


def parse_listing(source: str | Path | Iterable[str]) -> ListingSummary:
    """Parse one listing (path, text, or iterable of lines) in a single streaming pass."""
    out = ListingSummary()
    pending_mass: float | None = None
    expect_total = False
    fsum: dict[str, float] | None = None
    for line in _lines(source):
        if "ANSYS SOLVE" in line and "COMMAND" in line:
            out.solves += 1
        if line.lstrip().startswith("*** WARNING ***"):
            out.warnings += 1
        elif line.lstrip().startswith("*** ERROR ***"):
            out.errors += 1
        m = _MASS.search(line)
        if m:
            if pending_mass is not None:
                out.mass.append(MassSummary(pending_mass, None))
            pending_mass = float(m.group(1))
            continue
        c = _COG.search(line)
        if c and pending_mass is not None:
            v = numbers(c.group(1))
            out.mass.append(MassSummary(pending_mass, tuple(v[:3]) if len(v) >= 3 else None))
            pending_mass = None
            continue
        a = _ACEL.match(line)
        if a:
            out.acel.append(tuple(numbers(a.group(1))[:3]))
            continue
        if line.strip() == "TOTAL VALUES":
            expect_total = True
            continue
        if expect_total:
            if line.strip().startswith("VALUE"):
                vals = numbers(line.split("VALUE", 1)[1])
                out.reaction_totals.append(dict(zip(_COMPONENTS, vals)))
                expect_total = False
            elif line.strip():
                expect_total = False
            continue
        if "SUMMATION OF TOTAL" in line and "FORCES" in line:
            fsum = {}
            continue
        if fsum is not None:
            f = _FSUM_ITEM.match(line)
            if f:
                fsum[f.group(1)] = float(f.group(2))
                if len(fsum) == 6:
                    out.fsum.append(fsum)
                    fsum = None
            elif line.strip() and fsum:
                out.fsum.append(fsum)
                fsum = None
    if pending_mass is not None:
        out.mass.append(MassSummary(pending_mass, None))
    return out
