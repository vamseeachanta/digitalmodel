"""Rig-interface rows for the drilling riser stack-ups (#7293).

Each row is read from the cited rig records in
``data/drilling_rigs/udw_rig_fleet_external.yml`` (contractor spec sheets and
securities filings, keys S1 to S5); no value is copied into this module or
the stack-up catalogue. A row gives the rig's designed and outfitted water
depth, its BOP stacks (highest rating and number of stacks) and its hookload,
with the source key of each field.

Unit conversions use exact definitions (NIST SP 811, 2008, Appendix B.9 and
its footnote 22): 1 ft = 0.3048 m (bold, exact, in B.9) and 1 short ton =
2000 lb = 907.18474 kg (B.9 prints the short ton rounded; it is exact by
derivation from 2000 lb and footnote 22, 1 lb = 0.45359237 kg). The hookload
is given as a mass; no value of gravity is assumed.

The rig records give no riser joint types, buoyancy modules, tensioner
capacity, LMRP mass or mud density; each row names these as not
established. ``outfitted_water_depth_range_m`` is the span of the cited rows
for drift-off and connected study ranges; the records cover nine drillships
of one contractor and are not a census of the fleet.
"""

from __future__ import annotations

from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common.validate import positive

ROOT = Path(__file__).resolve().parents[3]
RIG_FILE = ROOT / "data" / "drilling_rigs" / "udw_rig_fleet_external.yml"

M_PER_FT = 0.3048  # exact, international foot
KG_PER_SHORT_TON = 2000 * 0.45359237  # exact, 2000 lb

_GAP = ("not established: the rig record (data/drilling_rigs/"
        "udw_rig_fleet_external.yml) does not give it")
GAP_ITEMS = ("riser_joint_types", "buoyancy_modules", "tensioner_capacity",
             "lmrp_mass", "mud_density")
_FIELDS = ("rig_type", "water_depth_designed_ft", "water_depth_outfitted_ft",
           "bop_stacks", "hookload_short_tons")


def _value(rig: dict[str, Any], field: str) -> Any:
    entry = rig.get(field)
    if not isinstance(entry, dict) or entry.get("value") is None:
        raise ValueError(f"rig record has no {field} value")
    return entry["value"]


def _number(rig: dict[str, Any], field: str) -> float:
    """Return the field's value as a float.

    Accepted domain: a real, finite scalar greater than zero (a Python or
    NumPy integer or float; checked by ``digitalmodel.common.validate.positive``).
    NaN, infinity, zero, negatives, booleans (Python and NumPy), None, masked
    entries, text, complex, date, datetime and timedelta values (including
    ``np.timedelta64``) are refused with ValueError.
    """
    value = _value(rig, field)
    try:
        return positive(f"rig record {field}", value)
    except TypeError as exc:
        raise ValueError(f"rig record {field} must be a real number, got {value!r}") from exc


def _row(rig: dict[str, Any]) -> dict[str, Any]:
    stacks = _value(rig, "bop_stacks")
    if not isinstance(stacks, list) or not stacks:
        raise ValueError("rig record has no bop_stacks value")
    designed = _number(rig, "water_depth_designed_ft")
    outfitted = _number(rig, "water_depth_outfitted_ft")
    hookload = _number(rig, "hookload_short_tons")
    return {
        "rig": _value(rig, "name"),
        "rig_type": _value(rig, "rig_type"),
        "water_depth_designed_ft": designed,
        "water_depth_outfitted_ft": outfitted,
        "water_depth_designed_m": designed * M_PER_FT,
        "water_depth_outfitted_m": outfitted * M_PER_FT,
        "bop_max_rating_psi": max(int(s["rating_psi"]) for s in stacks),
        "bop_stack_count": sum(int(s["count"]) for s in stacks),
        "hookload_short_tons": hookload,
        "hookload_mass_kg": hookload * KG_PER_SHORT_TON,
        "sources": {field: rig[field]["source_key"] for field in _FIELDS},
        "gaps": {item: _GAP for item in GAP_ITEMS},
    }


def load_rig_interfaces(path: str | Path = RIG_FILE) -> list[dict[str, Any]]:
    """Return one rig-interface row per rig record, in source order.

    Raises:
        ValueError: a record lacks a water depth, BOP stack or hookload value,
            or a water depth or hookload is not a finite number above zero.
    """
    data = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    return [_row(rig) for rig in data["rigs"]]


def rig_interface(name: str, path: str | Path = RIG_FILE) -> dict[str, Any]:
    """Return the rig-interface row of one named rig."""
    rows = {row["rig"]: row for row in load_rig_interfaces(path)}
    if name not in rows:
        raise ValueError(f"no rig {name!r}; known: {sorted(rows)}")
    return rows[name]


def outfitted_water_depth_range_m(path: str | Path = RIG_FILE) -> dict[str, Any]:
    """Span of outfitted water depth over the cited rig rows, in m."""
    depths = [row["water_depth_outfitted_m"] for row in load_rig_interfaces(path)]
    return {
        "min_m": min(depths),
        "max_m": max(depths),
        "rig_count": len(depths),
        "limit": ("cited drillships of one contractor only (data/drilling_rigs/README.md); "
                  "not a census of the fleet"),
    }
