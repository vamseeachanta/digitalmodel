# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Optional pygef (MIT) reader: one GEF or BRO XML CPT file into the
# ABOUTME: geotechnical.cpt.CPTData input structure, with void rows refused.
"""pygef CPT reader pilot (#5774).

pygef (https://github.com/cemsbv/pygef, MIT, PyPI ``pygef``) is an optional
reader, not a dependency of digitalmodel. Tested with pygef 0.14.2 (polars
2.2). Install it into the test environment only:

    pip install pygef==0.14.2

Mapping, stated rather than inferred:

* depth (m, positive down from the start of the sounding) = pygef
  ``penetrationLength``. No inclination correction is applied; a file that
  holds a corrected depth column is not used for it here.
* qc, fs and u2 are pygef's ``coneResistance``, ``localFriction`` and
  ``porePressureU2``, in MPa as pygef returns them (``pressure_unit="MPa"``).
* the net cone area ratio is the file's ``cone_surface_quotient``. When the
  file holds none the caller supplies it; nothing is assumed.

Voids. By default pygef replaces a void value by interpolation, which invents a
reading. This reader asks pygef to keep voids and then drops every row whose
depth, qc or fs is void and records the dropped depths. A void u2 becomes
``None`` (corrected resistance then stays unavailable for that row, as
``CPTData`` documents). Rows above a pre-drilled depth are removed by pygef.
"""

from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path

import math

from digitalmodel.geotechnical.cpt import CPTData

PYGEF_VERSION_TESTED = "0.14.2"


@dataclass(frozen=True)
class CPTRead:
    cpt: CPTData
    area_ratio_source: str
    dropped_void_rows: tuple[int, ...]


def _is_void(value, void) -> bool:
    return value is None or (isinstance(value, float) and math.isnan(value)) or (
        void is not None and value == void
    )


def read_cpt_file(path: Path | str, *, area_ratio: float | None = None) -> CPTRead:
    """Read one GEF or BRO XML CPT file into ``CPTData``.

    ``area_ratio`` is used only when the file holds no cone surface quotient;
    a file value and a different caller value are refused as a conflict.
    """
    from pygef import read_cpt  # optional; ImportError reaches the caller

    raw = read_cpt(path, replace_column_voids=False)
    file_ratio = raw.cone_surface_quotient
    if file_ratio is not None and area_ratio is not None and not math.isclose(file_ratio, area_ratio):
        raise ValueError(
            f"area ratio {area_ratio} conflicts with the file's cone surface quotient {file_ratio}"
        )
    if file_ratio is not None:
        ratio, ratio_source = float(file_ratio), "file cone_surface_quotient"
    elif area_ratio is not None:
        ratio, ratio_source = float(area_ratio), "caller"
    else:
        raise ValueError("the file holds no cone surface quotient; supply area_ratio")

    data = raw.data
    for column in ("penetrationLength", "coneResistance", "localFriction"):
        if column not in data.columns:
            raise ValueError(f"the file has no {column} column")
    voids = raw.column_void_mapping or {}
    depth_col = data["penetrationLength"].to_list()
    qc_col = data["coneResistance"].to_list()
    fs_col = data["localFriction"].to_list()
    u2_col = (
        data["porePressureU2"].to_list() if "porePressureU2" in data.columns else [None] * len(depth_col)
    )
    depth, qc, fs, u2, dropped = [], [], [], [], []
    for i, (d, q, f, p) in enumerate(zip(depth_col, qc_col, fs_col, u2_col)):
        if (
            _is_void(d, voids.get("penetrationLength"))
            or _is_void(q, voids.get("coneResistance"))
            or _is_void(f, voids.get("localFriction"))
        ):
            dropped.append(i)
            continue
        depth.append(d)
        qc.append(q)
        fs.append(f)
        u2.append(None if _is_void(p, voids.get("porePressureU2")) else p)
    if not depth:
        raise ValueError("no row without a void depth, qc or fs")
    cpt = CPTData(depth, qc, fs, area_ratio=ratio, pressure_unit="MPa", u2=u2)
    return CPTRead(cpt=cpt, area_ratio_source=ratio_source, dropped_void_rows=tuple(dropped))
