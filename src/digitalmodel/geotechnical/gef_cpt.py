# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""GEF (and BRO XML) CPT reader: one sounding to :class:`CPTData` (#6964).

Moved from the pilot ``scripts/oss_pilots/pygef_cpt_reader.py`` (#5774).

pygef (https://github.com/cemsbv/pygef, MIT, PyPI ``pygef``) is optional. It
is imported only inside :func:`read_gef_cpt` and is not vendored. Tested with
pygef 0.14.2. :func:`cpt_from_gef_columns` takes column arrays and their
units, so it runs without pygef.

Mapping, stated rather than inferred:

* depth (m, positive down from the start of the sounding) is pygef's
  ``penetrationLength``. No inclination correction is applied.
* qc, fs and u2 are pygef's ``coneResistance``, ``localFriction`` and
  ``porePressureU2``. Each column's unit is required; pygef returns MPa.
* the net cone area ratio is the file's ``cone_surface_quotient``; when the
  file holds none the caller supplies it. It is never defaulted.

Voids. pygef by default replaces a void by interpolation, which invents a
reading. This reader keeps voids, drops every row whose depth, qc or fs is
void (or NaN) and records the dropped row indices. A void u2 becomes ``None``
(corrected resistance then stays unavailable for that row, as ``CPTData``
documents). Pressures are stored in Pa.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from pathlib import Path
from typing import Mapping, Sequence

from digitalmodel.common import validate

from .cpt import CPTData

PYGEF_VERSION_TESTED = "0.14.2"

DEPTH = "penetrationLength"
QC = "coneResistance"
FS = "localFriction"
U2 = "porePressureU2"
REQUIRED = (DEPTH, QC, FS)

#: SI prefix and unit definitions, not empirical coefficients.
PRESSURE_TO_PA = {"MPa": 1e6, "kPa": 1e3, "Pa": 1.0}


class GEFCPTError(ValueError):
    """GEF columns cannot be read as one CPT sounding without guessing."""


@dataclass(frozen=True)
class GEFCPTRead:
    """A sounding, where its area ratio came from, and the void rows dropped."""

    cpt: CPTData
    area_ratio_source: str
    dropped_void_rows: tuple[int, ...]


def _checked(check, label: str, value, *bounds) -> float:
    """Run a :mod:`digitalmodel.common.validate` check on ``value``.

    A refusal becomes a GEFCPTError that starts with ``label``; the messages of
    revision D (not a number, integer too large for a float) are kept.
    """
    try:
        return check(label, value, *bounds)
    except TypeError:
        raise GEFCPTError(f"{label} {value!r} is not a number") from None
    except ValueError as error:
        if isinstance(value, int) and "fit in a float" in str(error):
            raise GEFCPTError(f"{label} integer too large for a float") from None
        raise GEFCPTError(str(error)) from None


def _void_value(name: str, void) -> float | None:
    """A column's void value: None or a finite real number."""
    return None if void is None else _checked(validate.finite, f"{name}: void value", void)


def _cell(name: str, value, void: float | None) -> float | None:
    """A cell as a float, or None when void.

    None, a Python float NaN (``np.float64`` included) and a value equal to the column's void value are
    void. Any other cell must be a finite real number (validate.finite), so
    booleans, text, dates, durations, complex numbers, masked entries, pandas
    NA and integers too large for a float are refused, before the void test.
    """
    if value is None or (isinstance(value, float) and math.isnan(value)):
        return None
    number = _checked(validate.finite, f"{name}:", value)
    return None if void is not None and number == void else number


def _area_ratio(file_ratio, given) -> tuple[float, str]:
    """The area ratio and its source; each given value must be finite and in [0, 1]."""
    checked = {}
    for key, label, value in (("file", "file cone surface quotient", file_ratio),
                              ("given", "given area ratio", given)):
        if value is not None:
            checked[key] = _checked(validate.in_range, f"area ratio: the {label}", value, 0, 1)
    file_ratio, given = checked.get("file"), checked.get("given")
    if file_ratio is not None and given is not None and not math.isclose(file_ratio, given):
        raise GEFCPTError(
            f"area ratio {given} conflicts with the file's cone surface quotient {file_ratio}"
        )
    if file_ratio is not None:
        return file_ratio, "file cone_surface_quotient"
    if given is not None:
        return given, "caller"
    raise GEFCPTError("the file holds no cone surface quotient; supply area_ratio")


def cpt_from_gef_columns(
    columns: Mapping[str, Sequence[float | None]],
    *,
    units: Mapping[str, str],
    voids: Mapping[str, float] | None = None,
    file_area_ratio: float | None = None,
    area_ratio: float | None = None,
) -> GEFCPTRead:
    """One sounding from pygef-named columns, their units and void values.

    ``columns`` holds ``penetrationLength``, ``coneResistance`` and
    ``localFriction``, and optionally ``porePressureU2``. ``units`` names each
    present column's unit: depth ``m``; pressures Pa, kPa or MPa. ``voids``
    maps a column to its void value. ``file_area_ratio`` is the file's cone
    surface quotient; ``area_ratio`` is used only when the file has none, and
    a different value from the file's is refused.

    Accepted domain, checked with :mod:`digitalmodel.common.validate`: a cell
    is None or a Python float NaN, ``np.float64`` included (void), or a finite real number; a cell
    equal to its column's void value is void. A void value is None or a finite
    real number. Each area ratio is None (not given) or a finite real number in
    [0, 1]. Booleans (Python or NumPy), text, bytes, NumPy dates and
    durations, ``datetime`` values, complex numbers, masked entries, pandas NA
    and integers too large for a float are refused with :class:`GEFCPTError`.
    Depth order and sign, and the qc and fs sign, are checked by ``CPTData``.
    """
    ratio, ratio_source = _area_ratio(file_area_ratio, area_ratio)
    for name in REQUIRED:
        if name not in columns:
            raise GEFCPTError(f"the file has no {name} column")
    present = [name for name in (*REQUIRED, U2) if name in columns]
    for name in present:
        if name not in units:
            raise GEFCPTError(f"no unit for {name}")
    if units[DEPTH] != "m":
        raise GEFCPTError(f"{DEPTH} unit {units[DEPTH]!r} is not m")
    factor = {}
    for name in present[1:]:
        if units[name] not in PRESSURE_TO_PA:
            raise GEFCPTError(f"{name} unit {units[name]!r} is not one of {sorted(PRESSURE_TO_PA)}")
        factor[name] = PRESSURE_TO_PA[units[name]]

    voids = voids or {}
    size = len(columns[DEPTH])
    pores = list(columns[U2]) if U2 in columns else [None] * size
    for name in (QC, FS):
        if len(columns[name]) != size:
            raise GEFCPTError(f"{name} has {len(columns[name])} rows, {DEPTH} has {size}")
    if len(pores) != size:
        raise GEFCPTError(f"{U2} has {len(pores)} rows, {DEPTH} has {size}")

    void = {name: _void_value(name, voids.get(name)) for name in (*REQUIRED, U2)}
    depth, qc, fs, u2, dropped = [], [], [], [], []
    for i, (d, q, f, p) in enumerate(zip(columns[DEPTH], columns[QC], columns[FS], pores)):
        d, q, f, p = (_cell(name, value, void[name])
                      for name, value in ((DEPTH, d), (QC, q), (FS, f), (U2, p)))
        if d is None or q is None or f is None:
            dropped.append(i)
            continue
        depth.append(d)
        qc.append(q * factor[QC])
        fs.append(f * factor[FS])
        u2.append(None if p is None else p * factor[U2])
    if not depth:
        raise GEFCPTError("no row without a void depth, qc or fs")
    cpt = CPTData(depth, qc, fs, area_ratio=ratio, pressure_unit="Pa", u2=u2)
    return GEFCPTRead(cpt=cpt, area_ratio_source=ratio_source, dropped_void_rows=tuple(dropped))


def read_gef_cpt(path: Path | str, *, area_ratio: float | None = None) -> GEFCPTRead:
    """Read one GEF or BRO XML CPT file with pygef (optional).

    pygef returns pressures in MPa and depth in m. Rows above a pre-drilled
    depth are removed by pygef.
    """
    try:
        from pygef import read_cpt
    except ImportError as error:
        raise ImportError(
            "read_gef_cpt needs the optional pygef package (MIT): pip install pygef"
        ) from error

    raw = read_cpt(path, replace_column_voids=False)
    data = raw.data
    columns = {name: data[name].to_list() for name in (*REQUIRED, U2) if name in data.columns}
    units = {name: ("m" if name == DEPTH else "MPa") for name in columns}
    return cpt_from_gef_columns(
        columns,
        units=units,
        voids=raw.column_void_mapping or {},
        file_area_ratio=raw.cone_surface_quotient,
        area_ratio=area_ratio,
    )
