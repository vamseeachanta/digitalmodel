# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""AGS4 CPT reader: SCPG and SCPT groups to :class:`CPTData` (#5935).

Units come from each group's UNIT row; a blank or unknown unit is refused,
never assumed. Depth is SCPT_DPTH (m), cone resistance SCPT_RES, sleeve
friction SCPT_FRES and pore pressure behind the cone SCPT_PWP2. The cone
area ratio is SCPG_CAR or the ``area_ratio`` argument; it is never defaulted.

python-ags4 (LGPL-3.0, AGS data-format working group) is optional. It is
imported only inside :func:`read_ags4_cpt` and is not vendored.
:func:`cpt_from_ags4_tables` takes the tables it returns, so it runs without it.
"""

from __future__ import annotations

from decimal import Decimal
from math import isfinite
from numbers import Integral, Real
from typing import Any, Mapping

from .cpt import CPTData

#: SI prefix and unit definitions, not empirical coefficients.
PRESSURE_TO_PA = {
    "MN/m2": 1e6, "MPa": 1e6, "kN/m2": 1e3, "kPa": 1e3, "N/m2": 1.0, "Pa": 1.0,
}
REQUIRED = ("SCPT_DPTH", "SCPT_RES", "SCPT_FRES")
PORE = "SCPT_PWP2"


class AGS4CPTError(ValueError):
    """An AGS4 table cannot be read as one CPT sounding without guessing."""


TEST_KEY = "SCPG_TESN"
#: SCPG_CAR is a dimensionless fraction; the dictionary gives a blank unit.
RATIO_UNITS = ("",)


_MISSING = object()


def _unwrap(value: Any) -> Any:
    """A zero-dimensional NumPy value as its own scalar, without ``.item()``.

    A masked entry (``np.ma``) is missing, so its hidden value is never read.
    ``value[()]`` keeps the NumPy scalar type, so float32(0.1) stays text
    "0.1"; ``.item()`` would widen it to 0.10000000149011612.
    """
    if getattr(value, "ndim", None) != 0 or not hasattr(value, "dtype"):
        return value
    if bool(getattr(value, "mask", False)):
        return _MISSING
    return value[()]


def _key(value: Any) -> str:
    """Identifier text; NumPy integers and plain ints give the same key.

    None, pandas NA, a masked entry and any numeric NaN (float, NumPy
    float16/32/64; a blank cell as pandas writes it), a Decimal NaN (quiet or
    signalling) and a zero-dimensional NumPy array holding NaN give the blank
    key. They are caught before text conversion, so they never match the
    literal identifiers "nan" or "NaN".
    """
    value = _unwrap(value)
    if _null(value):
        return ""
    if isinstance(value, Decimal):
        return "" if value.is_nan() else str(value).strip()
    if isinstance(value, Real) and not isinstance(value, bool) and value != value:
        return ""
    return str(value).strip()


def _selector(test_id: Any) -> str:
    """Key of the ``test_id`` argument; refuses what is not one identifier.

    Accepted: text, integers (Python or NumPy), real numbers, Decimal, None-like
    nulls and zero-dimensional NumPy arrays of these; a masked entry is a null.
    Arrays with one or more dimensions, lists, tuples, sets, mappings, bytes,
    booleans and NumPy dates and durations are refused, since their text or
    integer form could match an identifier by accident.
    """
    value = _unwrap(test_id)
    if _temporal(value) or isinstance(value, bool) or not (
        _null(value) or isinstance(value, (str, Integral, Real, Decimal))
    ):
        raise AGS4CPTError(f"test_id {test_id!r} is not one text or number identifier")
    return _key(value)


def _temporal(value: Any) -> bool:
    """A NumPy date or duration (dtype kind M or m), NaT included.

    ``np.timedelta64`` is registered as a NumPy integer, so it passes the
    ``Integral`` and ``Real`` checks; its count of time units is not a pressure.
    """
    return getattr(getattr(value, "dtype", None), "kind", "") in ("m", "M")


def _null(value: Any) -> bool:
    """None, pandas NA or a masked entry."""
    return value is None or value is _MISSING or type(value).__name__ == "NAType"


def _cell(heading: str, value: Any) -> float | None:
    """Number in a cell, or None when blank, NaN, None or pandas NA.

    NumPy dates and durations are refused before numeric conversion.
    """
    if _temporal(value):
        raise AGS4CPTError(f"{heading}: {value!r} is not a number (date or duration)")
    if isinstance(value, str):
        text = value.strip()
        if not text:
            return None
        try:
            if "_" in text:
                raise ValueError
            number = float(text)
        except ValueError as error:
            raise AGS4CPTError(f"{heading}: {value!r} is not a number") from error
    elif isinstance(value, Real) and not isinstance(value, bool):
        try:
            number = float(value)
        except OverflowError:
            raise AGS4CPTError(f"{heading}: integer too large for a float") from None
    elif _null(value):
        return None
    else:
        raise AGS4CPTError(f"{heading}: {value!r} is not a number")
    if number != number:  # NaN is a missing value, as pandas writes it.
        return None
    if not isfinite(number):
        raise AGS4CPTError(f"{heading}: {value!r} is not finite")
    return number


def _records(frame, group: str) -> list[dict]:
    """Rows as dicts holding each original cell; repeated headings are refused.

    A dict keeps only the last of two equal keys, so a repeated heading would
    silently drop one column; pandas allows repeated column labels.

    ``DataFrame.to_dict("records")`` turns a NumPy float32 0.1 into the Python
    float 0.10000000149011612, so a key cell would not match its own selector.
    Each column's own array (``Series.array``) is indexed per cell, which keeps
    NumPy scalar types (float32, int32), object cells, and nullable Int64 values
    with pandas NA as they are. ``to_numpy()`` would turn Int64 2 into 2.0.
    """
    names = list(frame.columns)
    repeated = sorted({str(n) for n in names if names.count(n) > 1})
    if repeated:
        raise AGS4CPTError(f"{group} repeats heading {', '.join(repeated)}; each heading must be unique")
    columns = [frame.iloc[:, j].array for j in range(len(names))]
    return [dict(zip(names, (c[i] for c in columns))) for i in range(len(frame))]


def _group(tables: Mapping[str, Any], name: str) -> tuple[dict, list[dict]]:
    """UNIT row and DATA rows of one group, as python-ags4 lays them out."""
    if name not in tables:
        raise AGS4CPTError(f"group {name} is not in the AGS4 tables")
    records = _records(tables[name], name)
    for row in records:
        marker = _key(row.get("HEADING"))
        if marker not in ("UNIT", "TYPE", "DATA") and any(_key(v) for v in row.values()):
            raise AGS4CPTError(f"{name} invalid HEADING {marker!r} on populated row")
        row["HEADING"] = marker
    units = [{h: _key(v) for h, v in r.items()} for r in records if r.get("HEADING") == "UNIT"]
    if not units:
        raise AGS4CPTError(f"group {name} has no UNIT row")
    if any(u != units[0] for u in units[1:]):
        raise AGS4CPTError(f"group {name} has conflicting UNIT rows")
    return units[0], [r for r in records if r.get("HEADING") == "DATA"]


def cpt_from_ags4_tables(
    tables: Mapping[str, Any],
    *,
    loca_id: str,
    test_id: Any = None,
    area_ratio: float | None = None,
) -> CPTData:
    """One sounding from AGS4 tables (``python_ags4.AGS4.AGS4_to_dataframe``).

    ``test_id`` (SCPG_TESN) is required when the location holds more than one
    test. A blank or NaN required cell is refused; a blank or NaN SCPT_PWP2
    cell, or no SCPT_PWP2 column, gives a missing u2 (not zero).
    """
    if not isinstance(loca_id, str) or not loca_id.strip():
        raise AGS4CPTError("loca_id must be a nonblank string")
    unit, rows = _group(tables, "SCPT")
    for heading in (TEST_KEY, *REQUIRED):
        if heading not in unit:
            raise AGS4CPTError(f"SCPT has no {heading} column")
    rows = [r for r in rows if _key(r.get("LOCA_ID")) == loca_id.strip()]
    if not rows:
        raise AGS4CPTError(f"LOCA_ID {loca_id} has no SCPT rows")
    tests = sorted({_key(r.get(TEST_KEY)) for r in rows})
    if test_id is None:
        if len(tests) > 1:
            raise AGS4CPTError(f"{loca_id} holds tests {tests}; give test_id")
        test = tests[0]
    else:
        test = _selector(test_id)
        rows = [r for r in rows if _key(r.get(TEST_KEY)) == test]
        if not rows:
            raise AGS4CPTError(f"{loca_id} has no SCPT rows for test {test}")

    if unit["SCPT_DPTH"] != "m":
        raise AGS4CPTError(f"SCPT_DPTH unit {unit['SCPT_DPTH']!r} is not m")
    pressures = [h for h in ("SCPT_RES", "SCPT_FRES", PORE) if h in unit]
    factor = {}
    for heading in pressures:
        label = unit[heading]
        if label not in PRESSURE_TO_PA:
            raise AGS4CPTError(f"{heading} unit {label!r} is not one of {sorted(PRESSURE_TO_PA)}")
        factor[heading] = PRESSURE_TO_PA[label]

    columns: dict[str, list[float | None]] = {h: [] for h in (*REQUIRED, PORE)}
    for row in rows:
        for heading in REQUIRED:
            value = _cell(heading, row.get(heading))
            if value is None:
                raise AGS4CPTError(f"{heading} is blank at depth {row.get('SCPT_DPTH')!r}")
            columns[heading].append(value)
        u2 = _cell(PORE, row.get(PORE)) if PORE in unit else None
        columns[PORE].append(None if u2 is None else u2 * factor[PORE])

    return CPTData(
        columns["SCPT_DPTH"],
        [q * factor["SCPT_RES"] for q in columns["SCPT_RES"]],
        [f * factor["SCPT_FRES"] for f in columns["SCPT_FRES"]],
        u2=columns[PORE],
        area_ratio=_area_ratio(tables, loca_id.strip(), test, area_ratio),
        pressure_unit="Pa",
    )


def _area_ratio(tables, loca_id: str, test: str, given: float | None) -> float:
    """SCPG_CAR of the one SCPG parent, checked against ``given``.

    SCPG is SCPT's parent group (AGS 4.1.1 Rule 10c), so the SCPG group and
    exactly one parent record (LOCA_ID, SCPG_TESN) are required, whether or
    not ``given`` is supplied. A blank SCPG_CAR in that record, or no SCPG_CAR
    column, leaves ``given`` as the fallback.
    """
    stated = None
    unit, rows = _group(tables, "SCPG")
    if TEST_KEY not in unit:
        raise AGS4CPTError(f"SCPG has no {TEST_KEY} column")
    parents = [r for r in rows if _key(r.get("LOCA_ID")) == loca_id and _key(r.get(TEST_KEY)) == test]
    if not parents:
        raise AGS4CPTError(f"{loca_id} test {test!r} has no SCPG parent record")
    if len(parents) > 1:
        raise AGS4CPTError(f"{loca_id} test {test!r} has {len(parents)} SCPG records; the key must be unique")
    if "SCPG_CAR" in unit:
        if unit["SCPG_CAR"] not in RATIO_UNITS:
            raise AGS4CPTError(f"SCPG_CAR unit {unit['SCPG_CAR']!r} is not blank (dimensionless fraction)")
        stated = _cell("SCPG_CAR", parents[0].get("SCPG_CAR"))
    if given is not None:
        given = _cell("area_ratio", given)
    if stated is None and given is None:
        raise AGS4CPTError(f"{loca_id}: no SCPG_CAR in the file; give area_ratio")
    if stated is not None and given is not None and abs(stated - given) > 1e-9:
        raise AGS4CPTError(f"area_ratio {given} differs from SCPG_CAR {stated}")
    return stated if stated is not None else given


def read_ags4_cpt(path, **kwargs) -> CPTData:
    """Read one sounding from an AGS4 file with python-ags4 (optional)."""
    try:
        from python_ags4 import AGS4
    except ImportError as error:
        raise ImportError(
            "read_ags4_cpt needs the optional python-ags4 package (LGPL-3.0): "
            "pip install python-ags4"
        ) from error
    # The default renames a repeated heading (SCPG_CAR -> SCPG_CAR_1), which
    # would hide the repeat from the heading check and keep the first value.
    try:
        tables, _ = AGS4.AGS4_to_dataframe(
            str(path), only_groups=["SCPG", "SCPT"], rename_duplicate_headers=False
        )
    except AGS4.AGS4Error as error:
        raise AGS4CPTError(f"{path}: {error}") from error
    return cpt_from_ags4_tables(tables, **kwargs)
