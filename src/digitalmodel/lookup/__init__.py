"""Analysis as lookup tables: sweep, refine, interpolate, show spread, check invariants.

A pilot (batch c143). Any calculation that maps keyword inputs to outputs can be
swept over a rectilinear grid with :func:`sweep`. :func:`lookup` interpolates
and says when a point is outside the grid or across a flag boundary.
:func:`spread` gives the range over the neighbouring cells, which is the
variation a reader should see next to a single value. :func:`check` runs
declared invariants and names the cells that break them.

The worked examples are :mod:`digitalmodel.lookup.f101` (DNV-RP-F101 Part A
single longitudinal defect) and :mod:`digitalmodel.lookup.f101_collapse`
(DNV-ST-F101 system collapse, propagation buckling and combined loading).
"""

from digitalmodel.lookup.invariants import (
    CheckReport,
    Invariant,
    MaxJump,
    Monotone,
    NoNaN,
    NotAbove,
    RowRule,
    Violation,
    check,
)
from digitalmodel.lookup.table import LookupResult, Table, lookup, read_csv, save, spread, sweep

__all__ = [
    "CheckReport",
    "Invariant",
    "LookupResult",
    "MaxJump",
    "Monotone",
    "NoNaN",
    "NotAbove",
    "RowRule",
    "Table",
    "Violation",
    "check",
    "lookup",
    "read_csv",
    "save",
    "spread",
    "sweep",
]
