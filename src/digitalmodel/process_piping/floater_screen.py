# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Floater marine-systems screen: line hydraulics, ballast duty, list and trim (#7720).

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

* ``fire_water_demand``: deluge demand ``Q = sum(A_i r_i)`` over the zones
  of one design fire area, plus a hydrant allowance ``n q``. Application rates
  and the hydrant flow are inputs, each with a cited basis (standard, edition,
  clause); no rate table is held. For a simple ring main fed at one node with
  the demand at the far node, the flow splits between the two paths so both
  have the same Darcy-Weisbach head loss (bisection on the split). The pump
  discharge pressure is the remote required pressure plus rho g (loss + rise).
  Pump duty and redundancy go through
  ``foam_system.pump_redundancy.screen_pump_redundancy`` with caller-supplied,
  cited criteria (``status="project"``).

* ``ballast_list_trim``: list, trim and draft change at fill steps of a tank
  set, by the small-weight method. Hydrostatic particulars (displacement, KG,
  TCG, KM_T, LCF, MCT 1 m, tonnes per metre immersion, LBP) are inputs for the
  condition with the tank set empty; nothing is derived from a hull. At fill
  fraction f each tank adds ``w_i = f V_i rho_i`` at its fixed centroid:
  sinkage ``w / TPM``; trim change by the stern ``-sum w_i (x_i - LCF) / MCT``;
  ``KG1 = (D KG + sum w_i z_i) / D1``; free-surface correction
  ``sum rho_i i_i / D1`` for part-filled tanks with a given free-surface
  inertia; ``tan(list) = TCG1 / GM1`` (the same relation as
  ``naval_architecture.stability.list_angle_deg``). KM_T, LCF and MCT stay at
  the reference draft and the tank centroid does not move with level, so the
  result is an estimate; the wall-sided box comparator in the tests gives the
  spread. ``ballast_time`` reports these steps, with the elapsed time at each
  step, when it is given ``list_trim``.

Not established in this slice: a ring main with
more than one offtake or with sectioning valves closed; hose-stream demand
beyond the hydrant allowance.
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
from digitalmodel.foam_system.pump_redundancy import (
    FireWaterDemand,
    FireWaterPumpSystem,
    PumpRedundancyCriteria,
    screen_pump_redundancy,
)
from digitalmodel.foam_system.sizing import Citation
from digitalmodel.process_piping.npsh import npsh_available
from digitalmodel.water_pipelines.rising_main import Fluid

REFERENCES = (
    "Darcy-Weisbach with Colebrook-White friction factor (process_piping.hydraulics)",
    "Swamee and Jain (1976), J. Hydraulics Div. 102(5), 657-664, doi:10.1061/JYCEAJ.0004542",
    "Laminar f = 64/Re (Hagen-Poiseuille)",
)

FIRE_WATER_REFERENCES = (
    "Deluge demand = sum(area x application rate); rates from the caller's cited basis",
    "Ring main split by equal Darcy-Weisbach head loss on the two paths (line_pressure_drop)",
    "Pump redundancy: foam_system.pump_redundancy.screen_pump_redundancy",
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
    npshr_m: float | None = None, list_trim: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Ballast or deballast time for a pump duty, or duty for a target time.

    Give exactly one of ``pump_flow_m3_h`` (per pump) and ``target_time_h``.
    The suction check runs when density, surface and vapour pressures (absolute),
    surface height above the pump datum and ``suction_line`` (keywords of
    ``line_pressure_drop`` except flow and density) are all given.
    ``list_trim`` takes the keywords of ``ballast_list_trim``; each fill step
    then carries the elapsed time ``f t`` at the constant flow.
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
        "list_and_trim": {"status": "not established",
                          "gap": "list_trim (hydrostatics, tanks, fill_fractions) not supplied"},
    }
    if list_trim is not None:
        if not isinstance(list_trim, dict):
            raise ValueError("list_trim must be a dict of ballast_list_trim keywords")
        lt = ballast_list_trim(**list_trim)
        for step in lt["steps"]:
            step["time_h"] = hours * step["fill_fraction"]
        result["list_and_trim"] = lt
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


HYDROSTATIC_KEYS = ("displacement_t", "kg_m", "tcg_m", "km_t_m", "lcf_m", "mct_t_m_per_m",
                    "tonnes_per_m_immersion", "lbp_m")

LIST_TRIM_REFERENCES = (
    "Small-weight method: sinkage w / TPM, trim change w (x - LCF) / MCT 1 m",
    "tan(list) = TCG / GM with free-surface-corrected GM "
    "(naval_architecture.stability.list_angle_deg; EN400 3.4, 4.8.5)",
    "Free-surface correction rho i / displacement (naval_architecture.stability"
    ".free_surface_correction)",
)


def ballast_list_trim(
    *, hydrostatics: dict[str, float], tanks: list[dict[str, Any]],
    fill_fractions: list[float],
) -> dict[str, Any]:
    """List, trim and draft change of a tank set at fill steps (small-weight estimate).

    ``hydrostatics`` gives the condition with every tank of the set empty:
    displacement_t [t], kg_m, tcg_m (+ starboard), km_t_m, lcf_m (from the aft
    perpendicular, + forward), mct_t_m_per_m [t m per m of trim],
    tonnes_per_m_immersion [t/m] and lbp_m. Each tank gives capacity_m3,
    density_t_m3 and centroid x_m, y_m, z_m on the same axes, and optionally
    free_surface_inertia_m4 (transverse second moment of its free surface).
    Trim is positive by the stern; list is positive to starboard.
    """
    if not isinstance(hydrostatics, dict):
        raise ValueError("hydrostatics must be a dict")
    missing = [k for k in HYDROSTATIC_KEYS if k not in hydrostatics]
    if missing:
        raise ValueError(f"hydrostatics missing {', '.join(missing)}")
    h = {k: _number(k, hydrostatics[k],
                    allow_negative=k in ("kg_m", "tcg_m"))
         for k in HYDROSTATIC_KEYS}
    if not 0 <= h["lcf_m"] <= h["lbp_m"]:
        raise ValueError(f"lcf_m must lie between 0 and lbp_m, got {h['lcf_m']!r}")
    if not isinstance(tanks, list) or not tanks:
        raise ValueError("tanks must be a non-empty list")
    parsed = []
    for i, tank in enumerate(tanks):
        if not isinstance(tank, dict):
            raise ValueError(f"tanks[{i}] must be a dict")
        name = str(tank.get("name", f"tank {i + 1}"))
        try:
            entry = {
                "name": name,
                "mass_full_t": _number(f"tanks[{i}].capacity_m3", tank["capacity_m3"])
                * _number(f"tanks[{i}].density_t_m3", tank["density_t_m3"]),
                "density": float(tank["density_t_m3"]),
                "x": _number(f"tanks[{i}].x_m", tank["x_m"], allow_negative=True),
                "y": _number(f"tanks[{i}].y_m", tank["y_m"], allow_negative=True),
                "z": _number(f"tanks[{i}].z_m", tank["z_m"], allow_negative=True),
            }
        except KeyError as exc:
            raise ValueError(f"tanks[{i}] missing {exc.args[0]}") from None
        inertia = tank.get("free_surface_inertia_m4")
        entry["inertia"] = None if inertia is None else _number(
            f"tanks[{i}].free_surface_inertia_m4", inertia, allow_zero=True)
        parsed.append(entry)
    if not isinstance(fill_fractions, list) or not fill_fractions:
        raise ValueError("fill_fractions must be a non-empty list")
    fractions = []
    for f in fill_fractions:
        x = _number("fill_fractions", f, allow_zero=True)
        if x > 1:
            raise ValueError(f"fill_fractions must lie in [0, 1], got {f!r}")
        fractions.append(x)

    disp0, lcf, length = h["displacement_t"], h["lcf_m"], h["lbp_m"]
    steps = []
    for f in fractions:
        masses = [f * t["mass_full_t"] for t in parsed]
        w = sum(masses)
        disp1 = disp0 + w
        kg1 = (disp0 * h["kg_m"] + sum(m * t["z"] for m, t in zip(masses, parsed))) / disp1
        tcg1 = (disp0 * h["tcg_m"] + sum(m * t["y"] for m, t in zip(masses, parsed))) / disp1
        part = 0 < f < 1
        fsc = sum(t["density"] * t["inertia"] for t in parsed
                  if part and t["inertia"] is not None) / disp1
        gm1 = h["km_t_m"] - kg1 - fsc
        trim = -sum(m * (t["x"] - lcf) for m, t in zip(masses, parsed)) / h["mct_t_m_per_m"]
        sinkage = w / h["tonnes_per_m_immersion"]
        step: dict[str, Any] = {
            "fill_fraction": f, "added_mass_t": w, "displacement_t": disp1,
            "kg_m": kg1, "tcg_m": tcg1, "free_surface_correction_m": fsc, "gm_t_m": gm1,
            "sinkage_m": sinkage, "trim_change_m": trim,
            "draft_change_aft_m": sinkage + trim * lcf / length,
            "draft_change_fwd_m": sinkage - trim * (length - lcf) / length,
            "mass_ratio": w / disp0,
        }
        if gm1 > 0:
            step["list_deg"] = math.degrees(math.atan2(tcg1, gm1))
            step["list_status"] = "estimate"
        else:
            step["list_deg"] = None
            step["list_status"] = "not established"
            step["gap"] = "GM <= 0: the upright small-angle relation does not apply"
        steps.append(step)

    warnings = []
    if any(s["gm_t_m"] <= 0 for s in steps):
        warnings.append("GM <= 0 at one or more fill steps")
    if any(t["inertia"] is None for t in parsed) and any(0 < f < 1 for f in fractions):
        warnings.append("free-surface inertia not given for a part-filled tank: "
                        "its free-surface correction is not included")
    result = {
        "tool": "ballast_list_trim", "steps": steps,
        "tanks": [t["name"] for t in parsed],
        "assumptions": [
            "hydrostatics are for the condition with the tank set empty",
            "KM_T, LCF, MCT and TPM held at the reference draft (small-weight method)",
            "tank centroids fixed at the given points; no shift with fill level",
            "longitudinal free-surface effect on trim not included",
            "trim + by the stern, list + to starboard, x from the aft perpendicular",
        ],
        "warnings": warnings, "references": list(LIST_TRIM_REFERENCES),
    }
    json.dumps(result, allow_nan=False)
    return result


def _basis(name: str, value: object) -> Citation:
    if not isinstance(value, dict) or not all(
            isinstance(value.get(k), str) and value[k].strip()
            for k in ("standard", "edition", "clause")):
        raise ValueError(f"{name} needs non-empty standard, edition and clause")
    return Citation(standard=value["standard"], edition=value["edition"],
                    clause=value["clause"], note=str(value.get("note", "")))


_RING_KEYS = {"inner_diameter_m", "roughness_m", "density_kg_m3", "kinematic_viscosity_m2_s",
              "path_a_length_m", "path_b_length_m", "minor_loss_k_a", "minor_loss_k_b",
              "elevation_change_m"}


def _ring_split(ring: dict[str, float], flow_m3_h: float) -> dict[str, Any]:
    unknown = set(ring) - _RING_KEYS
    if unknown:
        raise ValueError(f"ring_main has unknown keys {sorted(unknown)}")
    common = {k: ring[k] for k in ("inner_diameter_m", "roughness_m", "density_kg_m3",
                                   "kinematic_viscosity_m2_s")}
    la = _number("path_a_length_m", ring.get("path_a_length_m"))
    lb = _number("path_b_length_m", ring.get("path_b_length_m"))
    ka = ring.get("minor_loss_k_a", 0.0)
    kb = ring.get("minor_loss_k_b", 0.0)

    def heads(qa: float) -> tuple[dict, dict]:
        a = line_pressure_drop(flow_m3_h=qa, length_m=la, minor_loss_k=ka, **common)
        b = line_pressure_drop(flow_m3_h=flow_m3_h - qa, length_m=lb, minor_loss_k=kb,
                               **common)
        return a, b

    lo, hi = flow_m3_h * 1e-9, flow_m3_h * (1 - 1e-9)
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        a, b = heads(mid)
        if a["head_loss_m"] > b["head_loss_m"]:
            hi = mid
        else:
            lo = mid
        if hi - lo <= 1e-13 * flow_m3_h:
            break
    qa = 0.5 * (lo + hi)
    a, b = heads(qa)
    return {"status": "computed", "path_a_flow_m3_h": qa, "path_b_flow_m3_h": flow_m3_h - qa,
            "path_a_velocity_m_s": a["velocity_m_s"], "path_b_velocity_m_s": b["velocity_m_s"],
            "head_loss_m": 0.5 * (a["head_loss_m"] + b["head_loss_m"]),
            "elevation_change_m": _number("elevation_change_m",
                                          ring.get("elevation_change_m", 0.0),
                                          allow_negative=True),
            "basis": "one supply node and one remote offtake; both paths open"}


def fire_water_demand(
    *, deluge_zones: list[dict[str, Any]], rate_basis: dict[str, str],
    hydrant_count: int = 0, hydrant_flow_m3_h: float = 0.0,
    hydrant_basis: dict[str, str] | None = None, ring_main: dict[str, float] | None = None,
    remote_pressure_required_kpa: float | None = None,
    pump_systems: list[dict[str, Any]] | None = None,
    redundancy: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Fire-water demand of one design fire area, ring-main head and pump check.

    ``deluge_zones`` are the simultaneously discharging zones, each
    ``{"name", "area_m2", "application_rate_lpm_m2"}``; ``rate_basis`` and
    (with hydrants) ``hydrant_basis`` are ``{"standard", "edition", "clause"}``.
    ``ring_main`` gives the pipe (``inner_diameter_m``, ``roughness_m``,
    ``density_kg_m3``, ``kinematic_viscosity_m2_s``), the two path lengths
    ``path_a_length_m`` and ``path_b_length_m``, optional ``minor_loss_k_a``,
    ``minor_loss_k_b`` and the rise ``elevation_change_m`` to the remote node.
    ``pump_systems`` are ``{"name", "flow_m3_h", "head_m", "common_mode"}``;
    ``redundancy`` is ``{"required_independent_systems", "capacity_fraction",
    "standard", "edition", "clause"}``.
    """
    rate_cite = _basis("rate_basis", rate_basis)
    if not isinstance(deluge_zones, list) or not deluge_zones:
        raise ValueError("deluge_zones must be a non-empty list")
    zones = []
    for i, zone in enumerate(deluge_zones):
        if not isinstance(zone, dict):
            raise ValueError(f"deluge_zones[{i}] must be a mapping")
        area = _number(f"deluge_zones[{i}].area_m2", zone.get("area_m2"))
        rate = _number(f"deluge_zones[{i}].application_rate_lpm_m2",
                       zone.get("application_rate_lpm_m2"))
        zones.append({"name": str(zone.get("name", f"zone {i + 1}")), "area_m2": area,
                      "application_rate_lpm_m2": rate,
                      "flow_m3_h": area * rate * 60.0 / 1000.0})
    deluge = sum(z["flow_m3_h"] for z in zones)
    if isinstance(hydrant_count, bool) or not isinstance(hydrant_count, int) \
            or hydrant_count < 0:
        raise ValueError(f"hydrant_count must be a non-negative integer, got {hydrant_count!r}")
    hydrant = hydrant_count * _number("hydrant_flow_m3_h", hydrant_flow_m3_h, allow_zero=True)
    references = [rate_cite.label()]
    if hydrant > 0:
        references.append(_basis("hydrant_basis", hydrant_basis).label())
    demand = deluge + hydrant
    result: dict[str, Any] = {
        "tool": "fire_water_demand", "zones": zones, "deluge_flow_m3_h": deluge,
        "hydrant_flow_m3_h": hydrant, "demand_m3_h": demand,
        "ring_main": {"status": "not established", "gap": "ring_main not supplied"},
    }
    if ring_main is not None:
        if not isinstance(ring_main, dict):
            raise ValueError("ring_main must be a mapping")
        ring = _ring_split(ring_main, demand)
        result["ring_main"] = ring
        if remote_pressure_required_kpa is not None:
            rho = float(ring_main["density_kg_m3"])
            p_remote = _number("remote_pressure_required_kpa", remote_pressure_required_kpa)
            p_pump = p_remote + rho * GRAVITY_M_S2 * (
                ring["head_loss_m"] + ring["elevation_change_m"]) / 1000.0
            result["pump_discharge_pressure_kpa"] = p_pump
            result["pump_head_m"] = p_pump * 1000.0 / (rho * GRAVITY_M_S2)
    if pump_systems is not None or redundancy is not None:
        if "pump_head_m" not in result:
            raise ValueError("pump check needs ring_main and remote_pressure_required_kpa "
                             "to set the pump head")
        if not isinstance(redundancy, dict):
            raise ValueError("redundancy must be a mapping")
        criteria = PumpRedundancyCriteria(
            standard=redundancy.get("standard", ""), edition=redundancy.get("edition", ""),
            status="project",
            required_independent_systems=redundancy.get("required_independent_systems"),
            capacity_fraction=redundancy.get("capacity_fraction"),
            citation=_basis("redundancy", redundancy))
        systems = [FireWaterPumpSystem.from_units(
            name=p.get("name"), flow=p.get("flow_m3_h"), flow_unit="m3/h", head=p.get("head_m"),
            head_unit="m", common_mode=p.get("common_mode"),
            citation=Citation("caller pump data", "project", "pump curve"))
            for p in (pump_systems or [])]
        check = screen_pump_redundancy(
            FireWaterDemand.from_units(flow=demand, flow_unit="m3/h", head=result["pump_head_m"],
                                       head_unit="m", citation=rate_cite),
            systems, criteria)
        result["pump_redundancy"] = {
            "required_flow_m3_h": check.required_flow_lpm * 60.0 / 1000.0,
            "required_head_m": result["pump_head_m"],
            "independent_set": list(check.independent_set),
            "meets_requirement": check.meets_requirement, "shortfall": check.shortfall,
            "common_mode_pairs": [[a, b, list(c)] for a, b, c in check.common_mode_pairs],
            "criteria": criteria.citation.label(),
        }
    result["references"] = references + list(FIRE_WATER_REFERENCES)
    json.dumps(result, allow_nan=False)
    return result
