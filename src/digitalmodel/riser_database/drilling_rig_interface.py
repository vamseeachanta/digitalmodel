"""Rig-interface rows for the drilling riser stack-ups (#7293).

Each row is read from the cited rig records in
``data/drilling_rigs/udw_rig_fleet_external.yml`` (contractor spec sheets and
securities filings, keys S1 to S5); no value is copied into this module or
the stack-up catalogue. A row gives the rig's designed and outfitted water
depth, its BOP stacks (highest rating and number of stacks) and its hookload,
with the source key of each field. The S3 to S5 stack records give an
18.75 in nominal BOP bore. Usable clearance is not established, and the
interface supplies no bore dimension to the stack-up model.

Unit conversions use exact definitions (NIST SP 811, 2008, Appendix B.9 and
its footnote 22): 1 ft = 0.3048 m (bold, exact, in B.9) and 1 short ton =
2000 lb = 907.18474 kg (B.9 prints the short ton rounded; it is exact by
derivation from 2000 lb and footnote 22, 1 lb = 0.45359237 kg). The hookload
is given as a mass; no value of gravity is assumed.

Each row also carries the rig's marine riser and riser tensioners, read from
``data/drilling_rigs/udw_rig_riser_systems.yml``: the same spec sheets (S3 to
S5), retrieved 2026-12-26, with each sheet's row text kept beside its
numbers. Capacities are given in kips and kN (1 kip = 1000 lbf, 1 short
ton-force = 2000 lbf, 1 lbf = 0.45359237 kg x 9.80665 m/s^2, NIST SP 811,
2008, Appendix B.9 and footnote 22). On every sheet the combined capacity is
twice the count times the rating "each"; ``combined_over_count_times_rating``
reports that ratio and the stated combined figure is the one used.

The records give no buoyancy modules, LMRP mass or mud density; each row
names these as not established. ``outfitted_water_depth_range_m`` is the span of the cited rows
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
SYSTEMS_FILE = ROOT / "data" / "drilling_rigs" / "udw_rig_riser_systems.yml"

M_PER_FT = 0.3048  # exact, international foot
KG_PER_SHORT_TON = 2000 * 0.45359237  # exact, 2000 lb
N_PER_LBF = 0.45359237 * 9.80665  # exact, standard gravity
KIPS_PER_UNIT = {"kips": 1.0, "st": 2.0}  # short ton-force = 2000 lbf

_GAP = ("not established: the rig record (data/drilling_rigs/"
        "udw_rig_fleet_external.yml) does not give it")
GAP_ITEMS = ("buoyancy_modules", "lmrp_mass", "mud_density")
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
    for stack in stacks:
        count = stack.get("count")
        if type(count) is not int or count <= 0:
            raise ValueError("BOP stack count must be a positive integer")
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
        "bop_stack_count": sum(s["count"] for s in stacks),
        "hookload_short_tons": hookload,
        "hookload_mass_kg": hookload * KG_PER_SHORT_TON,
        "sources": {field: rig[field]["source_key"] for field in _FIELDS},
        "gaps": {item: _GAP for item in GAP_ITEMS},
    }


def _kips(entry: Any, field: str) -> float:
    if not isinstance(entry, dict) or entry.get("unit") not in KIPS_PER_UNIT:
        raise ValueError(f"{field} unit must be one of {sorted(KIPS_PER_UNIT)}, got "
                         f"{entry.get('unit') if isinstance(entry, dict) else entry!r}")
    try:
        value = positive(field, entry.get("value"))
    except TypeError as exc:
        raise ValueError(f"{field} must be a real number, got {entry.get('value')!r}") from exc
    return value * KIPS_PER_UNIT[entry["unit"]]


def _optional_ft_to_m(value: Any, field: str) -> float | None:
    if value is None:
        return None
    try:
        return positive(field, value) * M_PER_FT
    except TypeError as exc:
        raise ValueError(f"{field} must be a real number, got {value!r}") from exc


def _systems(rec: dict[str, Any]) -> dict[str, Any]:
    riser = dict(rec["marine_riser"])
    riser["joint_length_m"] = _optional_ft_to_m(riser.get("joint_length_ft"), "joint_length_ft")
    t = dict(rec["riser_tensioners"])
    count = t.get("count")
    if isinstance(count, bool) or not isinstance(count, int) or count <= 0:
        raise ValueError("riser_tensioners count must be a positive integer")
    each = _kips(t.get("rating_each"), "rating_each")
    combined = _kips(t.get("combined_capacity"), "combined_capacity")
    t.update({
        "rating_each_kips": each,
        "combined_capacity_kips": combined,
        "combined_capacity_kN": combined * N_PER_LBF,  # kip -> kN: x 1000 lbf, / 1000 N
        "combined_over_count_times_rating": combined / (count * each),
        "stroke_m": _optional_ft_to_m(t.get("stroke_ft"), "stroke_ft"),
        "max_stroke_m": _optional_ft_to_m(t.get("max_stroke_ft"), "max_stroke_ft"),
    })
    return {"marine_riser": riser, "riser_tensioners": t}


class _RigLoader(yaml.SafeLoader):
    """Keep YAML 1.1 base-60 scalars such as 12:30 out of numeric fields."""

    def resolve(self, kind, value, implicit):
        tag = super().resolve(kind, value, implicit)
        if tag in ("tag:yaml.org,2002:int", "tag:yaml.org,2002:float") and ":" in value:
            return self.DEFAULT_SCALAR_TAG
        return tag


def load_rig_interfaces(path: str | Path = RIG_FILE,
                        systems_path: str | Path = SYSTEMS_FILE) -> list[dict[str, Any]]:
    """Return one rig-interface row per rig record, in source order.

    Raises:
        ValueError: a record lacks a water depth, BOP stack or hookload value,
            or a water depth or hookload is not a finite number above zero;
            the riser-system file does not name each rig once, the count is
            not a positive integer, or a tensioner rating or capacity is not
            above zero or not in kips or st.
    """
    data = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    rows = [_row(rig) for rig in data["rigs"]]
    systems = yaml.load(Path(systems_path).read_text(encoding="utf-8"), Loader=_RigLoader)
    by_rig = {}
    for rec in systems["rigs"]:
        name = rec["rig"]
        if name in by_rig:
            raise ValueError(f"duplicate riser-system rig {name!r}")
        by_rig[name] = rec
    names = [row["rig"] for row in rows]
    if sorted(by_rig) != sorted(names):
        raise ValueError(f"riser-system rigs {sorted(by_rig)} differ from the rig file {names}")
    for row in rows:
        rec = by_rig[row["rig"]]
        row.update(_systems(rec))
        row["sources"]["marine_riser"] = rec["source_key"]
        row["sources"]["riser_tensioners"] = rec["source_key"]
    return rows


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
