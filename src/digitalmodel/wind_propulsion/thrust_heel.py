# ABOUTME: Thrust, side force and heeling moment of a rotor or wing sail at every row of
# ABOUTME: the caller's lift/drag table; the setting with most thrust and the worst heel.
"""Thrust and heel over the caller's sail table (aceengineer-website#901).

One apparent wind, one rig (``count`` identical units) and the caller's table of
lift and drag coefficients against the setting: spin ratio for a rotor sail,
wing angle for a wing sail. Each row goes through :func:`aero.sail_forces`
unchanged::

    L = 0.5 rho AWS^2 A CL,   D = 0.5 rho AWS^2 A CD
    X = L sin(AWA) - D cos(AWA),   Y = s (L cos(AWA) + D sin(AWA)),   M = Y z_lever

The table is searched at its rows only: no interpolation between settings and no
extrapolation beyond them. ``best_thrust`` is the row with the largest X and
``worst_heel`` the row with the largest ``abs(M)`` (first row on a tie).

With displacement and GM, the small-angle heel ``asin(M / (Delta g GM))`` of
:func:`aero.heel_angle_deg` is given for each row. It is never a pass on
stability: the stability booklet of the ship governs (MEPC.1/Circ.896 2.4.4.4).

Limits: no interaction between sails or with the hull, no hull windage, no wind
gradient over the sail (one reference height), steady wind, coefficients not
corrected for heel or leeway.
"""

from __future__ import annotations

import math
from typing import Any, Mapping, Sequence

from digitalmodel.wind_propulsion.aero import (
    RHO_AIR_CIRC896,
    AngleCoefficients,
    Rig,
    RotorCoefficients,
    apparent_wind,
    fold_angle,
    heel_angle_deg,
    sail_forces,
    side_sign,
    wind_at_height,
)
from digitalmodel.wind_propulsion.sources import Source

RIG_SETTINGS = {"rotor_sail": "spin_ratio", "wing_sail": "wing_angle_deg"}
WIND_REFERENCES = ("apparent", "true_at_rig", "true_10m")

LIMITS = (
    "No interaction between sails, or between the sails and the hull.",
    "No hull windage.",
    "No wind gradient over the sail: one reference height for the whole rig.",
    "Steady wind; coefficients are not corrected for heel or leeway.",
    "The table is searched at its rows only: no interpolation between settings, no extrapolation.",
)

HEEL_CAUTION = (
    "The heel is the small-angle value asin(M / (Delta g GM)); the stability booklet of the ship "
    "governs (MEPC.1/Circ.896 2.4.4.4). Never a pass on stability."
)


def _number(name: str, value: Any, *, minimum: float | None = None, strict: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    value = float(value)
    if minimum is not None and (value <= minimum if strict else value < minimum):
        relation = ">" if strict else ">="
        raise ValueError(f"{name} must be {relation} {minimum:g}, got {value}")
    return value


def _rows(rig_type: str, table: Sequence[Mapping[str, Any]]) -> list[dict[str, float]]:
    if not isinstance(table, (list, tuple)) or len(table) < 2:
        raise ValueError("table needs at least 2 rows of setting, cl and cd")
    rows = []
    has_cp = [isinstance(row, Mapping) and "cp" in row for row in table]
    if any(has_cp) and (rig_type != "rotor_sail" or not all(has_cp)):
        raise ValueError("cp is a rotor sail input, given on every row or on none")
    for i, row in enumerate(table):
        if not isinstance(row, Mapping):
            raise ValueError(f"table[{i}] must be a mapping of setting, cl and cd")
        for key in ("setting", "cl", "cd"):
            if key not in row:
                raise ValueError(f"table[{i}].{key} is required")
        out = {key: _number(f"table[{i}].{key}", row[key]) for key in ("setting", "cl", "cd")}
        if "cp" in row:
            out["cp"] = _number(f"table[{i}].cp", row["cp"])
        rows.append(out)
    settings = [row["setting"] for row in rows]
    if any(b <= a for a, b in zip(settings, settings[1:])):
        raise ValueError("table settings must be strictly increasing")
    return rows


def thrust_and_heel_screen(
    *,
    rig_type: str,
    area_m2: float,
    count: int,
    heel_lever_m: float,
    table: Sequence[Mapping[str, Any]],
    table_source: str,
    table_locator: str,
    ship_speed_mps: float,
    wind_reference: str,
    wind_speed_mps: float,
    wind_angle_deg: float,
    z_ref_m: float | None = None,
    rho: float = RHO_AIR_CIRC896,
    displacement_t: float | None = None,
    gm_m: float | None = None,
) -> dict[str, Any]:
    """Thrust, side force and heeling moment at each table row, with the best and worst rows.

    ``area_m2`` is per unit (sail area of a wing; height x diameter of a rotor).
    ``heel_lever_m`` is the height of the side force above the heel reference.
    ``wind_reference``: ``apparent`` (speed and angle from the bow of the apparent
    wind), ``true_at_rig`` (true wind at the rig height) or ``true_10m`` (true wind
    at 10 m, raised to ``z_ref_m`` by the Circ.896 2.4.3.1.3 power law).
    Angles are from the bow; above 180 deg the wind is from port and the side
    force and moment are negative.
    """
    if rig_type not in RIG_SETTINGS:
        raise ValueError(f"rig_type must be one of {tuple(RIG_SETTINGS)}, got {rig_type!r}")
    if wind_reference not in WIND_REFERENCES:
        raise ValueError(f"wind_reference must be one of {WIND_REFERENCES}, got {wind_reference!r}")
    source = Source(table_source, table_locator) if isinstance(table_source, str) else Source("", "")
    rows = _rows(rig_type, table)
    area_m2 = _number("area_m2", area_m2, minimum=0.0, strict=True)
    heel_lever_m = _number("heel_lever_m", heel_lever_m)
    if isinstance(count, bool) or not isinstance(count, int) or count < 1:
        raise ValueError(f"count must be an integer >= 1, got {count!r}")
    ship_speed_mps = _number("ship_speed_mps", ship_speed_mps, minimum=0.0)
    wind_speed_mps = _number("wind_speed_mps", wind_speed_mps, minimum=0.0)
    wind_angle_deg = _number("wind_angle_deg", wind_angle_deg)
    rho = _number("rho", rho, minimum=0.0, strict=True)
    if (displacement_t is None) != (gm_m is None):
        raise ValueError("displacement_t and gm_m are given together or not at all")
    if displacement_t is not None:
        displacement_t = _number("displacement_t", displacement_t, minimum=0.0, strict=True)
        gm_m = _number("gm_m", gm_m, minimum=0.0, strict=True)

    if wind_reference == "apparent":
        aws, awa_signed = wind_speed_mps, wind_angle_deg
    else:
        tws = wind_speed_mps
        if wind_reference == "true_10m":
            if z_ref_m is None:
                raise ValueError("z_ref_m is required with wind_reference 'true_10m'")
            tws = wind_at_height(wind_speed_mps, _number("z_ref_m", z_ref_m, minimum=0.0, strict=True))
        aw = apparent_wind(ship_speed_mps, tws, wind_angle_deg)
        aws, awa_signed = aw.speed_mps, side_sign(wind_angle_deg) * aw.angle_deg
    # Rig.z_ref_m sets only the height correction of sail_forces_true_wind, not used here.
    z_rig = 10.0 if z_ref_m is None else z_ref_m

    warnings: list[str] = []
    heel_failed = False
    out_rows = []
    settings = tuple(row["setting"] for row in rows)
    for row in rows:
        if rig_type == "rotor_sail":
            cp = tuple(r["cp"] for r in rows) if "cp" in row else None
            coeffs: AngleCoefficients | RotorCoefficients = RotorCoefficients(
                settings, tuple(r["cl"] for r in rows), tuple(r["cd"] for r in rows), source, cp)
            rig = Rig("rotor_sail", area_m2, coeffs, z_rig, heel_lever_m, count, spin_ratio=row["setting"])
        else:
            coeffs = AngleCoefficients((0.0, 180.0), (row["cl"],) * 2, (row["cd"],) * 2, source)
            rig = Rig("wing_sail", area_m2, coeffs, z_rig, heel_lever_m, count)
        f = sail_forces(rig, aws, awa_signed, rho)
        entry: dict[str, Any] = {
            "setting": row["setting"],
            "cl": f.cl,
            "cd": f.cd,
            "thrust_n": f.thrust_n,
            "side_force_n": f.side_force_n,
            "heel_moment_nm": f.heel_moment_nm,
        }
        if rig_type == "rotor_sail" and "cp" in row:
            entry["drive_power_w"] = f.drive_power_w
        if displacement_t is not None:
            try:
                entry["heel_deg"] = heel_angle_deg(f.heel_moment_nm, displacement_t, gm_m)
            except ValueError:
                entry["heel_deg"] = None
                heel_failed = True
        out_rows.append(entry)

    best = max(range(len(out_rows)), key=lambda i: (out_rows[i]["thrust_n"], -i))
    worst = max(range(len(out_rows)), key=lambda i: (abs(out_rows[i]["heel_moment_nm"]), -i))
    if out_rows[best]["thrust_n"] <= 0.0:
        warnings.append("No setting in the table gives forward thrust in this wind.")
    if displacement_t is not None:
        warnings.append(HEEL_CAUTION)
    if heel_failed:
        warnings.append("At one or more settings the heeling moment exceeds the linear righting-moment "
                        "range (Delta g GM): heel_deg is not given there.")

    return {
        "rig_type": rig_type,
        "setting_name": RIG_SETTINGS[rig_type],
        "total_area_m2": area_m2 * count,
        "aws_mps": aws,
        "awa_deg": fold_angle(awa_signed),
        "rows": out_rows,
        "best_thrust": dict(out_rows[best]),
        "worst_heel": dict(out_rows[worst]),
        "same_setting": best == worst,
        "table_source": source.cite(),
        "warnings": warnings,
        "limits": list(LIMITS),
    }
