"""Required download for a buried pipe: one input form, read in N/m.

Shared by ``upheaval_buckling.py`` (``pipeline.required_download``) and the
buried pipe cover screen (``cover_screen.py``), so a demand given to one is read
the same way by the other. The input is ``{value: ..., unit: N/m}`` or
``unit: lbf/in``. The caller supplies an assumed total download including
submerged pipe weight. Add that weight to a soil-only requirement before
entry. That soil resistance is a separate term in DNV-RP-F110 (October 2007)
App. B.2 is an assumed reading, not checked against an official copy.

No pandas or plotting imports, so a Deckhand tool can use it.
"""

from __future__ import annotations

from typing import Mapping

from digitalmodel.common import validate as _v

#: 1 lbf = 4.4482216152605 N and 1 in = 0.0254 m, both exact.
LBF_PER_IN_TO_N_PER_M = 4.4482216152605 / 0.0254

#: Units accepted for a required download, with their factor to N/m.
DOWNLOAD_UNITS = {"N/m": 1.0, "lbf/in": LBF_PER_IN_TO_N_PER_M}


def required_download_n_per_m(
    demand: Mapping | None, name: str = "required_download"
) -> float | None:
    """Return the demand ``{value, unit}`` in N/m, or None when it is not given.

    The mapping takes a finite positive real scalar and the unit N/m or
    lbf/in. Leave the demand out if it has not been calculated. ``name``
    must be a nonblank text label for error messages.
    """
    if not isinstance(name, str) or not name.strip():
        raise ValueError("name must be nonblank text")
    if demand is None:
        return None
    if not isinstance(demand, Mapping) or set(demand) != {"value", "unit"}:
        raise ValueError(
            f"{name} must hold a value and a unit, for example {{value: 5000, unit: N/m}}"
        )
    unit = demand["unit"]
    if not isinstance(unit, str) or unit not in DOWNLOAD_UNITS:
        raise ValueError(
            f"{name}.unit {unit!r} is not supported; use one of {list(DOWNLOAD_UNITS)}"
        )
    try:
        value = _v.positive(f"{name}.value", demand["value"])
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    return _v.positive(f"{name}.value in N/m", value * DOWNLOAD_UNITS[unit])
