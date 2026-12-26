# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""AGS4 GEOL group to shared :class:`SoilProfile` layers (#261, slice 2).

GEOL_TOP and GEOL_BASE are depths below the location's ground level; their
UNIT row entry must be ``m``. A blank or other unit is refused, never assumed.
GEOL_LEG (legend code) and GEOL_DESC (description) are kept beside the
profile as supplied text. The soil kind is never inferred from either: it is
``unknown`` unless the caller maps a legend code to a :class:`SoilType`.

Strata must be contiguous from zero depth, as :class:`SoilProfile` requires;
a gap, an overlap or a first stratum that does not start at zero is refused, not filled.

python-ags4 (LGPL-3.0) is optional and imported only inside
:func:`read_ags4_geol`. :func:`profile_from_ags4_geol` takes the tables it
returns, so it runs without it.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Any, Mapping

from .ags4_cpt import AGS4CPTError, _cell, _group, _key
from .soil_profile import SoilLayer, SoilProfile, SoilType

DEPTHS = ("GEOL_TOP", "GEOL_BASE")
TEXT = ("GEOL_LEG", "GEOL_DESC")


class AGS4GeolError(AGS4CPTError):
    """A GEOL table cannot be read as one contiguous soil profile without guessing."""


@dataclass(frozen=True)
class AGS4Borehole:
    """One location's strata: the shared profile plus each layer's supplied text."""

    loca_id: str
    profile: SoilProfile
    legend: tuple[str, ...]
    description: tuple[str, ...]


def profile_from_ags4_geol(
    tables: Mapping[str, Any],
    *,
    loca_id: str,
    kinds: Mapping[str, SoilType | str] | None = None,
) -> AGS4Borehole:
    """Strata of one LOCA_ID from AGS4 tables (``AGS4.AGS4_to_dataframe``).

    ``kinds`` maps a GEOL_LEG code to a soil kind; a code it does not name gives
    ``unknown``. A blank GEOL_TOP or GEOL_BASE cell is refused.
    """
    if not isinstance(loca_id, str) or not loca_id.strip():
        raise AGS4GeolError("loca_id must be a nonblank string")
    loca = loca_id.strip()
    try:
        unit, rows = _group(tables, "GEOL")
    except AGS4CPTError as error:
        raise AGS4GeolError(str(error)) from error
    for heading in DEPTHS:
        if heading not in unit:
            raise AGS4GeolError(f"GEOL has no {heading} column")
        if unit[heading] != "m":
            raise AGS4GeolError(f"{heading} unit {unit[heading]!r} is not m")
    kind_of = {}
    for code, kind in (kinds or {}).items():
        try:
            kind_of[_key(code)] = SoilType(kind)
        except ValueError as error:
            raise AGS4GeolError(f"kinds[{code!r}] = {kind!r} is not a SoilType") from error

    rows = [r for r in rows if _key(r.get("LOCA_ID")) == loca]
    if not rows:
        raise AGS4GeolError(f"LOCA_ID {loca} has no GEOL rows")
    strata = []
    for row in rows:
        try:
            top, base = (_cell(h, row.get(h)) for h in DEPTHS)
        except AGS4CPTError as error:
            raise AGS4GeolError(str(error)) from error
        if top is None or base is None:
            raise AGS4GeolError(f"{loca}: GEOL_TOP or GEOL_BASE is blank in a stratum")
        legend, description = (_key(row.get(h)) for h in TEXT)
        strata.append((top, base, legend, description))
    strata.sort(key=lambda s: s[0])

    layers, expected = [], 0.0
    for top, base, legend, _ in strata:
        if not layers and top != 0:
            raise AGS4GeolError(f"{loca}: first stratum starts at {top} m, not 0 m")
        if top != expected:
            where = "gap" if top > expected else "overlap"
            raise AGS4GeolError(f"{loca}: {where} at {expected} m; GEOL_TOP is {top} m")
        try:
            layers.append(SoilLayer(kind_of.get(legend, SoilType.UNKNOWN), top, base))
        except ValueError as error:
            raise AGS4GeolError(f"{loca}: stratum {top}-{base} m: {error}") from error
        expected = base
    return AGS4Borehole(
        loca,
        SoilProfile(tuple(layers)),
        tuple(s[2] for s in strata),
        tuple(s[3] for s in strata),
    )


def read_ags4_geol(path, **kwargs) -> AGS4Borehole:
    """Read one location's strata from an AGS4 file with python-ags4 (optional)."""
    try:
        from python_ags4 import AGS4
    except ImportError as error:
        raise ImportError(
            "read_ags4_geol needs the optional python-ags4 package (LGPL-3.0): "
            "pip install python-ags4"
        ) from error
    try:
        tables, _ = AGS4.AGS4_to_dataframe(
            str(path), only_groups=["GEOL"], rename_duplicate_headers=False
        )
    except AGS4.AGS4Error as error:
        raise AGS4GeolError(f"{path}: {error}") from error
    return profile_from_ags4_geol(tables, **kwargs)
