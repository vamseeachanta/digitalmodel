# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Floater marine-systems screen: line hydraulics and ballast duty (#7720).

MCP-ready functions over plain JSON numbers, SI units (flow in m3/h at the
interface, m3/s inside). They wrap the existing engines and add no new
correlation:

* ``line_pressure_drop``: Darcy-Weisbach head loss
  ``h = (f L / D + sum K) V^2 / (2 g)`` through
  ``process_piping.hydraulics.pipe_head_loss``. f is Colebrook-White, with
  Swamee-Jain (1976) reported as an explicit check, and 64/Re below Re = 2300.
  The minor-loss sum K is an input: no K-factor table is held, so fitting K
  values must come from the user's cited public table. A velocity limit by
  service is also an input; without one the check is "not established".
* ``ballast_time``: time = V / (n Q), or the duty per pump n Q = V / t, for one
  tank set at a constant pump flow (no pump curve or head-dependent flow).
  When suction data are given, NPSH available comes from
  ``process_piping.npsh.npsh_available``, with the suction-line loss from
  ``line_pressure_drop``. The margin required on NPSHr is not established
  here; it is the user's basis (for example the pump maker's).

Not established in this slice: list and trim at fill steps, and fire-water
demand (deluge and hydrant application rates need clause-located values).
"""

from __future__ import annotations

import json
import math
from typing import Any

from digitalmodel.process_piping.hydraulics import (
    GRAVITY_M_S2,
    LAMINAR_LIMIT_RE,
    TURBULENT_LIMIT_RE,
    Pipe,
    pipe_head_loss,
)
from digitalmodel.process_piping.npsh import npsh_available
from digitalmodel.water_pipelines.rising_main import Fluid

REFERENCES = (
    "Darcy-Weisbach with Colebrook-White friction factor (process_piping.hydraulics)",
    "Swamee and Jain (1976), J. Hydraulics Div. 102(5), 657-664, doi:10.1061/JYCEAJ.0004542",
    "Laminar f = 64/Re (Hagen-Poiseuille)",
)


def _number(name: str, value: object, *, positive: bool = True, allow_zero: bool = False,
            allow_negative: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number, got {value!r}")
    x = float(value)
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if allow_negative:
        return x
    if x < 0 or (x == 0 and positive and not allow_zero):
        raise ValueError(f"{name} must be {'>= 0' if allow_zero else '> 0'}, got {value!r}")
    return x


def line_pressure_drop(
    *, flow_m3_h: float, inner_diameter_m: float, length_m: float, roughness_m: float,
    density_kg_m3: float, kinematic_viscosity_m2_s: float, minor_loss_k: float = 0.0,
    elevation_change_m: float = 0.0, velocity_limit_m_s: float | None = None,
) -> dict[str, Any]:
    """Head loss, pressure drop and velocity of one line at a steady flow."""
    q = _number("flow_m3_h", flow_m3_h) / 3600.0
    d = _number("inner_diameter_m", inner_diameter_m)
    length = _number("length_m", length_m)
    eps = _number("roughness_m", roughness_m, allow_zero=True)
    rho = _number("density_kg_m3", density_kg_m3)
    nu = _number("kinematic_viscosity_m2_s", kinematic_viscosity_m2_s)
    k = _number("minor_loss_k", minor_loss_k, allow_zero=True)
    dz = _number("elevation_change_m", elevation_change_m, allow_negative=True)
    # Bulk modulus is unused by steady head loss; infinity marks it as not given.
    fluid = Fluid(density=rho, bulk_modulus=math.inf, kinematic_viscosity=nu)
    pipe = Pipe("in", "out", length, d, roughness_m=eps, minor_loss_k=k)
    flow = pipe_head_loss(pipe, q, fluid=fluid, method="colebrook")
    check = pipe_head_loss(pipe, q, fluid=fluid, method="swamee_jain")
    if flow.reynolds < LAMINAR_LIMIT_RE:
        regime = "laminar"
    elif flow.reynolds < TURBULENT_LIMIT_RE:
        regime = "transitional"
    else:
        regime = "turbulent"
    warnings = []
    if regime == "transitional":
        warnings.append("transitional flow (2300 <= Re < 4000): turbulent correlation used")
    if velocity_limit_m_s is None:
        velocity_check = {"status": "not established",
                          "gap": "velocity limit by service not supplied; no public table held"}
    else:
        limit = _number("velocity_limit_m_s", velocity_limit_m_s)
        velocity_check = {"status": "exceeds" if flow.velocity_m_s > limit else "within",
                          "limit_m_s": limit, "utilisation": flow.velocity_m_s / limit}
    total = flow.head_loss_m + dz
    result = {
        "tool": "line_pressure_drop",
        "velocity_m_s": flow.velocity_m_s, "reynolds": flow.reynolds, "regime": regime,
        "friction_factor": flow.friction_factor,
        "swamee_jain_friction_factor": check.friction_factor,
        "swamee_jain_spread_percent": 100 * (check.friction_factor / flow.friction_factor - 1),
        "friction_head_m": flow.friction_head_m, "minor_head_m": flow.minor_head_m,
        "head_loss_m": flow.head_loss_m, "elevation_change_m": dz, "total_head_m": total,
        "pressure_drop_kpa": rho * GRAVITY_M_S2 * flow.head_loss_m / 1000.0,
        "total_pressure_drop_kpa": rho * GRAVITY_M_S2 * total / 1000.0,
        "velocity_check": velocity_check, "warnings": warnings,
        "references": list(REFERENCES),
    }
    json.dumps(result, allow_nan=False)
    return result


def ballast_time(
    *, volume_m3: float, number_of_pumps: int = 1, pump_flow_m3_h: float | None = None,
    target_time_h: float | None = None, density_kg_m3: float | None = None,
    surface_pressure_pa_abs: float | None = None, vapour_pressure_pa_abs: float | None = None,
    surface_height_m: float | None = None, suction_line: dict[str, float] | None = None,
    npshr_m: float | None = None,
) -> dict[str, Any]:
    """Ballast or deballast time for a pump duty, or duty for a target time.

    Give exactly one of ``pump_flow_m3_h`` (per pump) and ``target_time_h``.
    The suction check runs when density, surface and vapour pressures (absolute),
    surface height above the pump datum and ``suction_line`` (keywords of
    ``line_pressure_drop`` except flow and density) are all given.
    """
    volume = _number("volume_m3", volume_m3)
    if isinstance(number_of_pumps, bool) or not isinstance(number_of_pumps, int) \
            or number_of_pumps < 1:
        raise ValueError(f"number_of_pumps must be a positive integer, got {number_of_pumps!r}")
    if (pump_flow_m3_h is None) == (target_time_h is None):
        raise ValueError("give exactly one of pump_flow_m3_h and target_time_h")
    if pump_flow_m3_h is not None:
        per_pump = _number("pump_flow_m3_h", pump_flow_m3_h)
        hours = volume / (number_of_pumps * per_pump)
    else:
        hours = _number("target_time_h", target_time_h)
        per_pump = volume / (number_of_pumps * hours)
    result: dict[str, Any] = {
        "tool": "ballast_time", "volume_m3": volume, "number_of_pumps": number_of_pumps,
        "pump_flow_m3_h": per_pump, "time_h": hours,
        "basis": "constant flow per pump; no pump curve, tank venting or head change",
        "list_and_trim": {"status": "not established", "gap": "not in this slice"},
    }
    suction_inputs = (density_kg_m3, surface_pressure_pa_abs, vapour_pressure_pa_abs,
                      surface_height_m, suction_line)
    if all(v is not None for v in suction_inputs):
        rho = _number("density_kg_m3", density_kg_m3)
        line = line_pressure_drop(flow_m3_h=per_pump, density_kg_m3=rho, **suction_line)
        npsha = npsh_available(
            surface_pressure_pa_abs=_number("surface_pressure_pa_abs", surface_pressure_pa_abs),
            vapour_pressure_pa_abs=_number("vapour_pressure_pa_abs", vapour_pressure_pa_abs),
            density_kg_m3=rho,
            surface_height_m=_number("surface_height_m", surface_height_m, allow_negative=True),
            suction_loss_m=line["head_loss_m"])
        suction: dict[str, Any] = {"npsha_m": npsha, "suction_loss_m": line["head_loss_m"],
                                   "suction_velocity_m_s": line["velocity_m_s"]}
        if npshr_m is not None:
            npshr = _number("npshr_m", npshr_m)
            suction.update(npshr_m=npshr, margin_m=npsha - npshr, margin_ratio=npsha / npshr,
                           required_margin="not established")
        result["suction"] = suction
    elif any(v is not None for v in suction_inputs):
        raise ValueError("suction check needs density_kg_m3, surface_pressure_pa_abs, "
                         "vapour_pressure_pa_abs, surface_height_m and suction_line")
    json.dumps(result, allow_nan=False)
    return result
