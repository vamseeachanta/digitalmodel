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

from math import isfinite
from numbers import Real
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


def _key(value: Any) -> str:
    """Identifier text; NumPy integers and plain ints give the same key."""
    return str(value).strip()


def _cell(heading: str, value: Any) -> float | None:
    """Number in a cell, or None when blank or NaN."""
    if isinstance(value, str):
        text = value.strip()
        if not text:
            return None
        try:
            number = float(text)
        except ValueError as error:
            raise AGS4CPTError(f"{heading}: {value!r} is not a number") from error
    elif isinstance(value, Real) and not isinstance(value, bool):
        number = float(value)
    elif value is None:
        return None
    else:
        raise AGS4CPTError(f"{heading}: {value!r} is not a number")
    if number != number:  # NaN is a missing value, as pandas writes it.
        return None
    if not isfinite(number):
        raise AGS4CPTError(f"{heading}: {value!r} is not finite")
    return number


def _group(tables: Mapping[str, Any], name: str) -> tuple[dict, list[dict]]:
    """UNIT row and DATA rows of one group, as python-ags4 lays them out."""
    if name not in tables:
        raise AGS4CPTError(f"group {name} is not in the AGS4 tables")
    records = tables[name].to_dict("records")
    units = [r for r in records if r.get("HEADING") == "UNIT"]
    if not units:
        raise AGS4CPTError(f"group {name} has no UNIT row")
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
    for heading in REQUIRED:
        if heading not in unit:
            raise AGS4CPTError(f"SCPT has no {heading} column")
    rows = [r for r in rows if _key(r.get("LOCA_ID")) == loca_id.strip()]
    if not rows:
        raise AGS4CPTError(f"LOCA_ID {loca_id} has no SCPT rows")
    tests = sorted({_key(r.get("SCPG_TESN", "")) for r in rows})
    if test_id is None:
        if len(tests) > 1:
            raise AGS4CPTError(f"{loca_id} holds tests {tests}; give test_id")
        test = tests[0]
    else:
        test = _key(test_id)
        rows = [r for r in rows if _key(r.get("SCPG_TESN", "")) == test]
        if not rows:
            raise AGS4CPTError(f"{loca_id} has no SCPT rows for test {test}")

    if _key(unit["SCPT_DPTH"]) != "m":
        raise AGS4CPTError(f"SCPT_DPTH unit {unit['SCPT_DPTH']!r} is not m")
    pressures = [h for h in ("SCPT_RES", "SCPT_FRES", PORE) if h in unit]
    factor = {}
    for heading in pressures:
        label = _key(unit[heading])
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
    stated = None
    if "SCPG" in tables:
        _, rows = _group(tables, "SCPG")
        for row in rows:
            if _key(row.get("LOCA_ID")) == loca_id and _key(row.get("SCPG_TESN", "")) == test:
                stated = _cell("SCPG_CAR", row.get("SCPG_CAR"))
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
    tables, _ = AGS4.AGS4_to_dataframe(str(path), only_groups=["SCPG", "SCPT"])
    return cpt_from_ags4_tables(tables, **kwargs)
