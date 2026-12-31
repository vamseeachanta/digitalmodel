# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Floater marine-systems screen: line hydraulics, ballast duty, list and trim (#7720).

MCP-ready functions over plain JSON numbers, SI units (flow in m3/h at the
interface, m3/s inside). They wrap the existing engines and add no new
correlation:

* ``line_pressure_drop``: Darcy-Weisbach head loss
  ``h = (f L / D + sum K) V^2 / (2 g)`` through
  ``process_piping.hydraulics.pipe_head_loss``. f is Colebrook-White, with
  Swamee-Jain (1976) as a check at Re >= 2300. Below 2300 only 64/Re applies.
  The port takes numeric K and velocity limit inputs. For fitting counts and
  a named water service use ``service_line_pressure_drop``. The suction line,
  ring segments and mesh pipes accept the same ``fittings`` and ``service``
  keys in place of ``minor_loss_k`` and ``velocity_limit_m_s`` respectively.
* ``ballast_time``: time = V / (n Q), or the duty per pump Q = V / (n t), for one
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
  ``naval_architecture.stability.list_angle_deg``). With a longitudinal
  free-surface inertia i_L, MCT 1 m = D GM_L / L falls to
  ``MCT - sum rho_i i_L,i / L`` for part-filled tanks (the virtual rise
  ``sum rho_i i_L,i / D`` of G applied to GM_L) and the trim uses that value;
  trim is not established when it is <= 0. KM_T, LCF and MCT stay at
  the reference draft unless a ``hydrostatic_table`` (rows of displacement,
  draft, KM_T, LCF and MCT 1 m) is given: then KM_T, LCF and MCT are
  interpolated linearly at the final displacement of each step and the sinkage
  is the table draft difference. The buoyancy moment integrates LCF over
  the added displacement. A tank's centroid stays at x_m, y_m, z_m
  unless it has a ``centroid_table`` (liquid centroid against fill fraction,
  from the caller's tank tables), interpolated linearly at f. Its free-surface
  inertias stay fixed unless it has a ``free_surface_table`` (i_T and/or i_L
  against fill fraction), also interpolated linearly at f. The result is an
  estimate; the wall-sided box comparator in the tests gives the spread. ``ballast_time`` reports these steps, with the elapsed time at each
  step, when it is given ``list_trim``.

* ``ring_main_network``: a single-loop ring main with offtakes at several
  nodes and optional closed sectioning valves. With all segments open the
  circulating flow is set by bisection so the signed head losses around the
  loop sum to zero; a closed valve leaves two branches whose flows follow from
  continuity. ``fire_water_demand`` uses it when ``ring_main`` has
  ``segments``. Hagen-Poiseuille (laminar) gives the closed-form comparator
  in the tests.

* ``ring_main_mesh``: a ring main given as pipes between named nodes, with
  cross-connections (several loops), closed valves and further supply nodes
  at stated flows, at a fixed head (``supply_heads_m``) or on a pump curve the
  caller supplies (``supply_pump_curves``); the flow of each fixed-head or
  pump-curve node is found by Newton iteration around the Hardy Cross balance. The loops are
  balanced by Hardy Cross through ``process_piping.hydraulics.solve_network``;
  a laminar network solved as a linear Kirchhoff system is the comparator in
  the tests.

Not established in this slice: pump operation outside the supplied curve; hose-stream demand
beyond the hydrant allowance; marine-specific velocity criteria.
"""

from __future__ import annotations

from dataclasses import dataclass
import json
import math
from numbers import Integral
from typing import Any

import numpy as np

from digitalmodel.common import validate as _v
from digitalmodel.process_piping.hydraulics import (
    GRAVITY_M_S2,
    LAMINAR_LIMIT_RE,
    TURBULENT_LIMIT_RE,
    Pipe,
    pipe_head_loss,
    solve_network,
)
from digitalmodel.foam_system.pump_redundancy import (
    FireWaterDemand,
    FireWaterPumpSystem,
    PumpRedundancyCriteria,
    screen_pump_redundancy,
)
from digitalmodel.foam_system.sizing import Citation
from digitalmodel.process_piping.line_sizing import service_velocity_limit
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
    "Ring main with several offtakes: single-loop head balance (ring_main_network)",
    "Ring main with cross-connections: Hardy Cross loop balance (ring_main_mesh)",
    "Pump redundancy: foam_system.pump_redundancy.screen_pump_redundancy",
)


def _number(name: str, value: object, *, allow_zero: bool = False,
            allow_negative: bool = False) -> float:
    """Finite positive scalar by default, nonnegative or signed where specified."""
    try:
        if allow_negative:
            return _v.finite(name, value)
        if allow_zero:
            return _v.non_negative(name, value)
        return _v.positive(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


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
    try:
        flow = pipe_head_loss(pipe, q, fluid=fluid, method="colebrook")
    except ArithmeticError:
        raise ValueError("flow_m3_h or pipe dimensions outside numerical range") from None
    if flow.friction_head_m <= 0 or (k > 0 and flow.minor_head_m <= 0):
        raise ValueError("line head loss outside numerical range")
    if flow.reynolds < LAMINAR_LIMIT_RE:
        regime = "laminar"
    elif flow.reynolds < TURBULENT_LIMIT_RE:
        regime = "transitional"
    else:
        regime = "turbulent"
    swamee_jain = spread = None
    if regime != "laminar":
        try:
            swamee_jain = pipe_head_loss(pipe, q, fluid=fluid, method="swamee_jain").friction_factor
        except ArithmeticError:
            raise ValueError("flow_m3_h or pipe dimensions outside numerical range") from None
        spread = 100 * (swamee_jain / flow.friction_factor - 1)
    warnings = []
    if regime == "transitional":
        warnings.append("transitional flow (2300 <= Re < 4000): turbulent correlation used")
    if velocity_limit_m_s is None:
        velocity_check = {"status": "not established",
                          "gap": "velocity limit not supplied"}
    else:
        limit = _number("velocity_limit_m_s", velocity_limit_m_s)
        velocity_check = {"status": "exceeds" if flow.velocity_m_s > limit else "within",
                          "limit_m_s": limit, "utilisation": flow.velocity_m_s / limit}
    total = flow.head_loss_m + dz
    result = {
        "tool": "line_pressure_drop",
        "velocity_m_s": flow.velocity_m_s, "reynolds": flow.reynolds, "regime": regime,
        "friction_factor": flow.friction_factor,
        "swamee_jain_friction_factor": swamee_jain,
        "swamee_jain_spread_percent": spread,
        "friction_head_m": flow.friction_head_m, "minor_head_m": flow.minor_head_m,
        "head_loss_m": flow.head_loss_m, "elevation_change_m": dz, "total_head_m": total,
        "pressure_drop_kpa": rho * GRAVITY_M_S2 * flow.head_loss_m / 1000.0,
        "total_pressure_drop_kpa": rho * GRAVITY_M_S2 * total / 1000.0,
        "velocity_check": velocity_check, "warnings": warnings,
        "references": list(REFERENCES),
    }
    json.dumps(result, allow_nan=False)
    return result


# US EPA, EPANET 2.2 §3.1, Table 3.3. Only fully open valves.
_FITTING_K = {
    "globe_open": 10.0, "angle_open": 5.0, "gate_open": 0.2,
    "elbow_short": 0.9, "elbow_medium": 0.8, "elbow_long": 0.6, "elbow_45": 0.4,
    "tee_run": 0.6, "tee_branch": 1.8,
}
_K_SOURCE = "EPANET 2.2 §3.1 Table 3.3 (water, fitting geometry assumed)"
_SCREEN_KEYS = {"minor_loss_k", "fittings", "service", "velocity_limit_m_s"}
# Convergence tolerances for the individual balances.
RING_BALANCE_REL_TOL = 1e-9   # single-loop balance, relative to the summed |head loss|
MESH_HEAD_TOL_M = 1e-10       # Hardy Cross loop head imbalance (m)
SUPPLY_HEAD_TOL_M = 1e-9      # Newton: fixed-head or pump-curve node off its target head (m)


def _fitting_loss(fittings: object) -> float:
    """Sum K for known fittings with integer counts from 1 through 2**53 - 1."""
    if not isinstance(fittings, dict):
        raise ValueError("fittings must map fitting names to positive integer counts")
    terms = []
    for name, count in fittings.items():
        if name not in _FITTING_K:
            raise ValueError(f"unknown fittings key {name!r}, choose from {tuple(_FITTING_K)}")
        # Preserve integral counts across the JSON / JavaScript boundary.
        if not isinstance(count, Integral) or _number(f"fittings[{name!r}]", count) > 2**53 - 1:
            raise ValueError(f"fittings[{name!r}] must be a positive JSON-safe integer")
        terms.append(int(count) * _FITTING_K[name])
    return math.fsum(terms)


@dataclass(frozen=True)
class _LineBasis:
    k: float
    k_source: str
    limit: float | None
    basis: str

    @classmethod
    def parse(cls, spec: dict[str, Any], name: str, suffix: str = "") -> _LineBasis:
        fittings, loss = "fittings" + suffix, "minor_loss_k" + suffix
        if fittings in spec:
            if loss in spec:
                raise ValueError(f"{name}: give either {fittings} or {loss}")
            k = _fitting_loss(spec[fittings])
            source = _K_SOURCE
        else:
            k = _number(f"{name}.{loss}", spec.get(loss, 0.0), allow_zero=True)
            source = "caller K" if loss in spec else "assumed zero fitting loss"

        if "service" in spec:
            service = spec["service"]
            if not isinstance(service, str) or "velocity_limit_m_s" in spec:
                raise ValueError(f"{name}: give a named service or velocity_limit_m_s")
            cited = service_velocity_limit(service)
            ref = cited.citation
            return cls(k, source, cited.value,
                       f"{service}: {ref.publisher} Fundamentals {ref.revision}, {ref.section} "
                       "(marine applicability assumed)")
        if "velocity_limit_m_s" in spec:
            limit = _number(f"{name}.velocity_limit_m_s", spec["velocity_limit_m_s"])
            return cls(k, source, limit, "caller upper bound")
        return cls(k, source, None, "velocity limit by service not supplied")

    def check(self, speed: float, stagnant: bool = False) -> dict[str, Any]:
        """Screen finite nonnegative speed in m/s with a boolean stagnation flag."""
        speed = _number("velocity_m_s", speed, allow_zero=True)
        if not isinstance(stagnant, bool):
            raise ValueError("stagnant must be true or false")
        if speed == 0 or stagnant or self.limit is None:
            return {"status": "not established",
                    "gap": "no flow" if speed == 0 or stagnant else self.basis}
        return {"status": "exceeds" if speed > self.limit else "within",
                "basis": self.basis, "limit_m_s": self.limit,
                "margin_m_s": self.limit - speed, "utilisation": speed / self.limit}

    def report(self, row: dict[str, Any], stagnant_head_m: float | None = None) -> None:
        stagnant = stagnant_head_m is not None and abs(row["head_loss_m"]) <= stagnant_head_m
        row.update(minor_loss_k=self.k, minor_loss_basis=self.k_source,
                   velocity_check=self.check(row["velocity_m_s"], stagnant))


def _water_line(spec: dict[str, Any]) -> dict[str, Any]:
    basis = _LineBasis.parse(spec, "line")
    inputs = {k: v for k, v in spec.items() if k not in _SCREEN_KEYS}
    try:
        line = line_pressure_drop(**inputs, minor_loss_k=basis.k)
    except TypeError as exc:
        raise ValueError(f"invalid line arguments: {exc}") from exc
    basis.report(line)
    if basis.k_source == _K_SOURCE:
        line["references"].append(_K_SOURCE)
    if basis.limit is not None:
        line["references"].append(basis.basis)
    if line["velocity_check"]["status"] == "exceeds":
        line["warnings"].append("line velocity exceeds the selected upper bound")
    json.dumps(line, allow_nan=False)
    return line


def service_line_pressure_drop(
    *, flow_m3_h: float, inner_diameter_m: float, length_m: float, roughness_m: float,
    density_kg_m3: float, kinematic_viscosity_m2_s: float, service: str,
    fittings: dict[str, int], elevation_change_m: float = 0.0,
) -> dict[str, Any]:
    """Screen a water line with EPANET 2.2 §3.1 Table 3.3 fitting counts.

    Use general_water or pump_suction_water for the ASHRAE Fundamentals 2017
    Ch. 22 Table 22 upper bound. Marine suitability is assumed. A mapping
    such as {"elbow_long": 2, "gate_open": 1} gives K = 1.4. Use {} for none.
    """
    line = _water_line(dict(flow_m3_h=flow_m3_h, inner_diameter_m=inner_diameter_m,
                            length_m=length_m, roughness_m=roughness_m,
                            density_kg_m3=density_kg_m3, elevation_change_m=elevation_change_m,
                            kinematic_viscosity_m2_s=kinematic_viscosity_m2_s,
                            service=service, fittings=fittings))
    line["tool"] = "service_line_pressure_drop"
    line["notice"] = "Screening result. Verify with a qualified engineer before use."
    return line


def _fill_fraction(value: object, name: str = "fill_fractions") -> float:
    f = _number(name, value, allow_negative=True)
    for edge in (0.0, 1.0):
        if abs(f - edge) <= 4 * math.ulp(1.0):
            return edge
    if not 0 < f < 1:
        raise ValueError(f"{name} must lie in [0, 1], got {value!r}")
    return f


def ballast_time(
    *, volume_m3: float, number_of_pumps: int = 1, pump_flow_m3_h: float | None = None,
    target_time_h: float | None = None, density_kg_m3: float | None = None,
    surface_pressure_pa_abs: float | None = None, vapour_pressure_pa_abs: float | None = None,
    surface_height_m: float | None = None, suction_line: dict[str, Any] | None = None,
    npshr_m: float | None = None, list_trim: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Ballast or deballast time for a pump duty, or duty for a target time.

    Give exactly one of ``pump_flow_m3_h`` (per pump) and ``target_time_h``.
    The suction check runs when density, surface and vapour pressures (absolute),
    surface height above the pump datum and ``suction_line`` (keywords of
    ``line_pressure_drop`` except flow and density) are all given. Use
    ``fittings`` in place of K and ``service`` in place of a velocity limit.
    ``list_trim`` takes the keywords of ``ballast_list_trim`` and optionally
    ``initial_fill_fraction``. The default start is empty for filling and
    full for descending steps. Time is volume moved divided by total flow.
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
        inputs = dict(list_trim)
        initial = inputs.pop("initial_fill_fraction", None)
        lt = ballast_list_trim(**inputs)
        steps = lt["steps"]
        if "initial_fill_fraction" in list_trim:
            start = _fill_fraction(initial, "initial_fill_fraction")
        else:
            start = 1.0 if steps[0]["fill_fraction"] > steps[-1]["fill_fraction"] else 0.0
        capacity = sum(float(t["capacity_m3"]) for t in inputs["tanks"])
        for step in steps:
            moved = abs(step["fill_fraction"] - start) * capacity
            if moved > volume + 4 * math.ulp(capacity):
                raise ValueError("fill_fractions require a transfer beyond volume_m3")
            step["time_h"] = moved / (number_of_pumps * per_pump)
        result["list_and_trim"] = lt
    suction_inputs = (density_kg_m3, surface_pressure_pa_abs, vapour_pressure_pa_abs,
                      surface_height_m, suction_line)
    if all(v is not None for v in suction_inputs):
        rho = _number("density_kg_m3", density_kg_m3)
        if not isinstance(suction_line, dict) or {"flow_m3_h", "density_kg_m3"} & suction_line.keys():
            raise ValueError("suction_line must be a mapping without flow or density")
        line = _water_line(dict(suction_line, flow_m3_h=per_pump, density_kg_m3=rho))
        npsha = npsh_available(
            surface_pressure_pa_abs=_number("surface_pressure_pa_abs", surface_pressure_pa_abs),
            vapour_pressure_pa_abs=_number("vapour_pressure_pa_abs", vapour_pressure_pa_abs),
            density_kg_m3=rho,
            surface_height_m=_number("surface_height_m", surface_height_m, allow_negative=True),
            suction_loss_m=line["head_loss_m"])
        suction: dict[str, Any] = {"npsha_m": npsha, "suction_loss_m": line["head_loss_m"],
                                   "suction_velocity_m_s": line["velocity_m_s"]}
        for key in ("minor_loss_k", "minor_loss_basis", "velocity_check", "warnings"):
            suction[key] = line[key]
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
    "Small-weight method: sinkage w / TPM, trim change -w (x - LCF) / MCT 1 m",
    "tan(list) = TCG / GM with free-surface-corrected GM "
    "(naval_architecture.stability.list_angle_deg; EN400 3.4, 4.8.5 assumed)",
    "Free-surface correction rho i / displacement (naval_architecture.stability"
    ".free_surface_correction)",
    "Longitudinal free surface: MCT 1 m = D GM_L / L reduced by sum rho i_L / L",
    "Hydrostatic table: linear interpolation in displacement, mean LCF for added "
    "buoyancy and final LCF for end drafts",
)

TABLE_KEYS = ("displacement_t", "draft_m", "km_t_m", "lcf_m", "mct_t_m_per_m")


def _hydrostatic_table(rows: object, lbp: float) -> list[dict[str, float]]:
    if not isinstance(rows, list) or len(rows) < 2:
        raise ValueError("hydrostatic_table must be a list of at least two rows")
    table = []
    for i, row in enumerate(rows):
        if not isinstance(row, dict):
            raise ValueError(f"hydrostatic_table[{i}] must be a dict")
        missing = [k for k in TABLE_KEYS if k not in row]
        if missing:
            raise ValueError(f"hydrostatic_table[{i}] missing {', '.join(missing)}")
        entry = {k: _number(f"hydrostatic_table[{i}].{k}", row[k], allow_zero=k == "lcf_m")
                 for k in TABLE_KEYS}
        if entry["lcf_m"] > lbp:
            raise ValueError(f"hydrostatic_table[{i}].lcf_m must not exceed lbp_m")
        if table and entry["displacement_t"] <= table[-1]["displacement_t"]:
            raise ValueError("hydrostatic_table displacement_t must increase strictly")
        if table and entry["draft_m"] <= table[-1]["draft_m"]:
            raise ValueError("hydrostatic_table draft_m must increase strictly")
        table.append(entry)
    return table


def _table_at(table: list[dict[str, float]], disp: float) -> dict[str, float]:
    lo, hi = table[0]["displacement_t"], table[-1]["displacement_t"]
    if disp < lo and lo - disp <= 4 * math.ulp(lo):
        return table[0]
    if disp > hi and disp - hi <= 4 * math.ulp(hi):
        return table[-1]
    if not lo <= disp <= hi:
        raise ValueError(f"displacement {disp!r} t lies outside the hydrostatic_table "
                         f"range [{lo!r}, {hi!r}] t")
    for a, b in zip(table, table[1:]):
        if disp <= b["displacement_t"]:
            u = (disp - a["displacement_t"]) / (b["displacement_t"] - a["displacement_t"])
            return {k: a[k] + u * (b[k] - a[k]) for k in TABLE_KEYS}
    raise AssertionError("unreachable")


def _table_slack(table: list[dict[str, float]], disp: float, key: str) -> float:
    """Bound on the error of ``key`` interpolated at ``disp`` from displacement roundoff.

    The final displacement is a rounded sum and the table displacements are rounded
    inputs, so the interpolation fraction can be off by a few units in the last place
    of the displacement; the interpolated value is then off by that much times the
    segment slope. Zero checks on GM and effective MCT add this bound to their
    tolerance so that splitting a segment at an exact intermediate row cannot change
    their outcome.
    """
    pairs = list(zip(table, table[1:]))
    a, b = next(((a, b) for a, b in pairs if disp <= b["displacement_t"]), pairs[-1])
    span = b["displacement_t"] - a["displacement_t"]
    d_err = 4 * math.ulp(max(abs(disp), b["displacement_t"]))
    return abs(b[key] - a[key]) / span * d_err


def _mean_lcf(table: list[dict[str, float]], start: dict[str, float],
              end: dict[str, float]) -> float:
    """Centre of added buoyancy from the integral of piecewise linear LCF over displacement."""
    lo, hi = start["displacement_t"], end["displacement_t"]
    if hi == lo:
        return start["lcf_m"]
    rows = [start] + [r for r in table if lo < r["displacement_t"] < hi] + [end]
    moment = math.fsum((b["displacement_t"] - a["displacement_t"]) *
                       (a["lcf_m"] + b["lcf_m"]) / 2 for a, b in zip(rows, rows[1:]))
    return moment / (hi - lo)


CENTROID_KEYS = ("fill_fraction", "x_m", "y_m", "z_m")


def _centroid_table(name: str, rows: object) -> list[dict[str, float]]:
    """Rows of liquid centroid against fill fraction, from 0 to 1, strictly increasing."""
    if not isinstance(rows, list) or len(rows) < 2:
        raise ValueError(f"{name} must be a list of at least two rows")
    table = []
    for j, row in enumerate(rows):
        missing = [k for k in CENTROID_KEYS if not isinstance(row, dict) or k not in row]
        if missing:
            raise ValueError(f"{name}[{j}] must give {', '.join(missing)}")
        try:  # finite real scalars; TypeError kept as ValueError, as for the other inputs
            table.append({k: _v.finite(f"{name}[{j}].{k}", row[k]) for k in CENTROID_KEYS})
        except TypeError as exc:
            raise ValueError(str(exc)) from None
        if j and table[j]["fill_fraction"] <= table[j - 1]["fill_fraction"]:
            raise ValueError(f"{name} fill_fraction must increase strictly")
    for row, edge in ((table[0], 0.0), (table[-1], 1.0)):
        if not math.isclose(row["fill_fraction"], edge, rel_tol=1e-9, abs_tol=1e-9):
            raise ValueError(f"{name} must run from fill_fraction 0 to 1, "
                             f"got {row['fill_fraction']!r} at an end")
        row["fill_fraction"] = edge
    if any(b["fill_fraction"] <= a["fill_fraction"] for a, b in zip(table, table[1:])):
        raise ValueError(f"{name} fill_fraction must increase strictly")
    return table


def _centroid_at(tank: dict[str, Any], f: float) -> dict[str, float]:
    if tank["centroids"] is None:
        return {"x_m": tank["x"], "y_m": tank["y"], "z_m": tank["z"]}
    for row in tank["centroids"]:
        if f == row["fill_fraction"]:
            return {k: row[k] for k in CENTROID_KEYS[1:]}
    for a, b in zip(tank["centroids"], tank["centroids"][1:]):
        if math.isclose(f, b["fill_fraction"], rel_tol=1e-9, abs_tol=1e-12):
            return {k: b[k] for k in CENTROID_KEYS[1:]}
        if f < b["fill_fraction"]:
            u = (f - a["fill_fraction"]) / (b["fill_fraction"] - a["fill_fraction"])
            return {k: a[k] + u * (b[k] - a[k]) for k in CENTROID_KEYS[1:]}
    raise AssertionError("unreachable: fill fractions lie in [0, 1]")


FREE_SURFACE_KEYS = ("free_surface_inertia_m4", "free_surface_inertia_long_m4")


def _free_surface_table(name: str, rows: object) -> list[dict[str, float]]:
    """Rows of free-surface second moments against fill fraction, 0 to 1."""
    if not isinstance(rows, list) or len(rows) < 2:
        raise ValueError(f"{name} must be a list of at least two rows")
    if not all(isinstance(row, dict) for row in rows):
        raise ValueError(f"{name} rows must be dicts")
    columns = [k for k in FREE_SURFACE_KEYS if k in rows[0]]
    if not columns:
        raise ValueError(f"{name}[0] must give free_surface_inertia_m4, "
                         "free_surface_inertia_long_m4 or both")
    table = []
    for j, row in enumerate(rows):
        if "fill_fraction" not in row:
            raise ValueError(f"{name}[{j}] must give fill_fraction")
        if [k for k in FREE_SURFACE_KEYS if k in row] != columns:
            raise ValueError(f"{name}: every row must give the same inertia columns "
                             f"({', '.join(columns)}); row {j} differs")
        try:
            entry = {"fill_fraction": _v.finite(f"{name}[{j}].fill_fraction",
                                                row["fill_fraction"])}
        except TypeError as exc:
            raise ValueError(str(exc)) from None
        entry.update({k: _number(f"{name}[{j}].{k}", row[k], allow_zero=True)
                      for k in columns})
        table.append(entry)
    for row, edge in ((table[0], 0.0), (table[-1], 1.0)):
        if not math.isclose(row["fill_fraction"], edge, rel_tol=1e-9, abs_tol=1e-9):
            raise ValueError(f"{name} must run from fill_fraction 0 to 1, "
                             f"got {row['fill_fraction']!r} at an end")
        row["fill_fraction"] = edge
    if any(b["fill_fraction"] <= a["fill_fraction"] for a, b in zip(table, table[1:])):
        raise ValueError(f"{name} fill_fraction must increase strictly")
    return table


def _row_at(table: list[dict[str, float]], f: float, key: str) -> float:
    for a, b in zip(table, table[1:]):
        if math.isclose(f, b["fill_fraction"], rel_tol=1e-9, abs_tol=1e-12):
            return b[key]
        if f < b["fill_fraction"]:
            u = (f - a["fill_fraction"]) / (b["fill_fraction"] - a["fill_fraction"])
            return a[key] + u * (b[key] - a[key])
    raise AssertionError("unreachable: fill fractions lie in [0, 1]")


def _inertia_at(tank: dict[str, Any], f: float, key: str, short: str) -> float | None:
    table = tank["fs_table"]
    if table is None or key not in table[0]:
        return tank[short]
    return _row_at(table, f, key)


def ballast_list_trim(
    *, hydrostatics: dict[str, float], tanks: list[dict[str, Any]],
    fill_fractions: list[float], hydrostatic_table: list[dict[str, float]] | None = None,
) -> dict[str, Any]:
    """List, trim and draft change of a tank set at fill steps (small-weight estimate).

    ``hydrostatics`` gives the condition with every tank of the set empty:
    displacement_t [t], kg_m, tcg_m (+ starboard), km_t_m, lcf_m (from the aft
    perpendicular, + forward), mct_t_m_per_m [t m per m of trim],
    tonnes_per_m_immersion [t/m] and lbp_m. Each tank gives capacity_m3,
    density_t_m3 and centroid x_m, y_m, z_m on the same axes, and optionally
    free_surface_inertia_m4 (transverse second moment of its free surface) and
    free_surface_inertia_long_m4 (longitudinal second moment, about the
    surface's own transverse axis, which reduces MCT for part-filled tanks).
    Instead of x_m, y_m and z_m a tank may give ``centroid_table``: at least two
    rows of fill_fraction (0 to 1, strictly increasing; ends within 1e-9 count
    as 0 and 1), x_m, y_m and z_m, all finite real numbers; the centroid at each
    step is interpolated linearly in fill fraction and reported per step in
    ``tank_centroids``. Instead of the two fixed inertias a tank may give
    ``free_surface_table``: at least two rows of fill_fraction (0 to 1, strictly
    increasing) and free_surface_inertia_m4, free_surface_inertia_long_m4 or
    both (the same columns in every row, m4, from the caller's tank tables);
    the inertias at each part-filled step are interpolated linearly in fill
    fraction and reported per step in ``free_surface_inertias``. Use the
    limiting inertias just above empty and just below full for the endpoint
    rows. Exactly empty or full tanks have zero applied correction. For a
    V-section with these limiting values the chord overstates i_T between
    rows. Substituting zero for a nonzero limit can understate the correction
    in the adjacent interval and overstate GM or effective MCT. Trim is
    positive by the stern; list is positive to starboard.

    ``hydrostatic_table`` (optional) is a list of rows with displacement_t
    and draft_m (both strictly increasing), km_t_m, lcf_m and mct_t_m_per_m, from the
    caller's hydrostatic curves. With it, KM_T, LCF and MCT come from the table
    at each step's final displacement and the sinkage is the table draft
    difference; displacements outside the table raise ValueError. MCT is taken
    as tabulated, on the table's own KG basis. Added buoyancy acts at the
    displacement-weighted mean LCF. Trim rotates about the final LCF. GM and
    effective MCT within roundoff of zero count as zero (list or trim not
    established); with a table the bound includes the interpolation error from
    displacement roundoff, so inserting an exact intermediate row cannot change it.

    Accepted inputs (each refused with ValueError otherwise, through
    digitalmodel.common.validate): kg_m, tcg_m and tank x_m, y_m, z_m finite real;
    lcf_m and table lcf_m non-negative and at most lbp_m; every other hydrostatic,
    table and tank number positive and finite; inertias non-negative; fill fractions
    in [0, 1]. Booleans, NaN, None, dates, times, complex, masked and text are refused.
    """
    if not isinstance(hydrostatics, dict):
        raise ValueError("hydrostatics must be a dict")
    missing = [k for k in HYDROSTATIC_KEYS if k not in hydrostatics]
    if missing:
        raise ValueError(f"hydrostatics missing {', '.join(missing)}")
    h = {k: _number(k, hydrostatics[k], allow_zero=k == "lcf_m",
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
        rows = tank.get("centroid_table")
        given = [k for k in ("x_m", "y_m", "z_m") if k in tank]
        if rows is not None and given:
            raise ValueError(f"tanks[{i}] gives centroid_table and {', '.join(given)}; give one")
        try:
            entry = {
                "name": name,
                "mass_full_t": _number(f"tanks[{i}].capacity_m3", tank["capacity_m3"])
                * _number(f"tanks[{i}].density_t_m3", tank["density_t_m3"]),
                "density": float(tank["density_t_m3"]),
                "centroids": None if rows is None else _centroid_table(
                    f"tanks[{i}].centroid_table", rows),
            }
            if rows is None:
                entry.update({k[0]: _number(f"tanks[{i}].{k}", tank[k], allow_negative=True)
                              for k in ("x_m", "y_m", "z_m")})
        except KeyError as exc:
            raise ValueError(f"tanks[{i}] missing {exc.args[0]}") from None
        fs_rows = tank.get("free_surface_table")
        fixed = [k for k in FREE_SURFACE_KEYS if k in tank]
        if fs_rows is not None and fixed:
            raise ValueError(f"tanks[{i}] gives free_surface_table and "
                             f"{', '.join(fixed)}; give one")
        entry["fs_table"] = None if fs_rows is None else _free_surface_table(
            f"tanks[{i}].free_surface_table", fs_rows)
        inertia = tank.get("free_surface_inertia_m4")
        entry["inertia"] = None if inertia is None else _number(
            f"tanks[{i}].free_surface_inertia_m4", inertia, allow_zero=True)
        inertia_long = tank.get("free_surface_inertia_long_m4")
        entry["inertia_long"] = None if inertia_long is None else _number(
            f"tanks[{i}].free_surface_inertia_long_m4", inertia_long, allow_zero=True)
        parsed.append(entry)
    if not isinstance(fill_fractions, list) or not fill_fractions:
        raise ValueError("fill_fractions must be a non-empty list")
    fractions = [_fill_fraction(f) for f in fill_fractions]

    disp0, length = h["displacement_t"], h["lbp_m"]
    table = None if hydrostatic_table is None else _hydrostatic_table(
        hydrostatic_table, length)
    ref = None if table is None else _table_at(table, disp0)
    steps = []
    for f in fractions:
        masses = [f * t["mass_full_t"] for t in parsed]
        cents = [_centroid_at(t, f) for t in parsed]
        w = sum(masses)
        disp1 = disp0 + w
        if table is None:
            km, lcf, mct0 = h["km_t_m"], h["lcf_m"], h["mct_t_m_per_m"]
            moment_lcf = lcf
            sinkage = w / h["tonnes_per_m_immersion"]
            basis = "reference draft (small-weight method)"
            km_slack = mct_slack = 0.0
        else:
            row = _table_at(table, disp1)
            km_slack = _table_slack(table, disp1, "km_t_m")
            mct_slack = _table_slack(table, disp1, "mct_t_m_per_m")
            km, lcf, mct0 = row["km_t_m"], row["lcf_m"], row["mct_t_m_per_m"]
            moment_lcf = _mean_lcf(table, ref, row)
            sinkage = row["draft_m"] - ref["draft_m"]
            basis = "table at the final displacement"
        kg1 = (disp0 * h["kg_m"] + sum(m * c["z_m"] for m, c in zip(masses, cents))) / disp1
        tcg1 = (disp0 * h["tcg_m"] + sum(m * c["y_m"] for m, c in zip(masses, cents))) / disp1
        part = 0 < f < 1
        i_t = [_inertia_at(t, f, "free_surface_inertia_m4", "inertia") for t in parsed]
        i_l = [_inertia_at(t, f, "free_surface_inertia_long_m4", "inertia_long")
               for t in parsed]
        fsc = sum(t["density"] * i for t, i in zip(parsed, i_t)
                  if part and i is not None) / disp1
        gm1 = km - kg1 - fsc
        if abs(gm1) <= 4 * math.ulp(max(km, abs(kg1), fsc)) + km_slack:
            gm1 = 0.0
        fs_moment_long = sum(t["density"] * i for t, i in zip(parsed, i_l)
                             if part and i is not None)
        reduction = fs_moment_long / length
        mct = mct0 - reduction
        if abs(mct) <= 4 * math.ulp(max(mct0, reduction)) + mct_slack:
            mct = 0.0
        step: dict[str, Any] = {
            "fill_fraction": f, "added_mass_t": w, "displacement_t": disp1,
            "kg_m": kg1, "tcg_m": tcg1, "km_t_m": km, "lcf_m": lcf,
            "hydrostatics_basis": basis,
            "free_surface_correction_m": fsc, "gm_t_m": gm1,
            "free_surface_correction_long_m": fs_moment_long / disp1,
            "mct_effective_t_m_per_m": mct, "sinkage_m": sinkage,
            "mass_ratio": w / disp0,
            "tank_centroids": [{"name": t["name"], **c} for t, c in zip(parsed, cents)],
        }
        if any(t["fs_table"] is not None for t in parsed):
            step["free_surface_inertias"] = [
                {"name": t["name"], "free_surface_inertia_m4": a if part else 0.0,
                 "free_surface_inertia_long_m4": b if part else 0.0}
                for t, a, b in zip(parsed, i_t, i_l)]
        if mct > 0:
            trim = -sum(m * (c["x_m"] - moment_lcf) for m, c in zip(masses, cents)) / mct
            step["trim_change_m"] = trim
            step["trim_status"] = "estimate"
            step["draft_change_aft_m"] = sinkage + trim * lcf / length
            step["draft_change_fwd_m"] = sinkage - trim * (length - lcf) / length
        else:
            step.update(trim_change_m=None, draft_change_aft_m=None, draft_change_fwd_m=None)
            step["trim_status"] = "not established"
            step["trim_gap"] = ("MCT <= 0 after the longitudinal free-surface reduction: "
                                "the small-angle trim relation does not apply")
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

    for tank in parsed:
        rows = tank["fs_table"]
        if rows is None:
            continue
        for end, row, lo, hi in (("empty", rows[0], 0, rows[1]["fill_fraction"]),
                                 ("full", rows[-1], rows[-2]["fill_fraction"], 1)):
            if any(row.get(k) == 0 for k in FREE_SURFACE_KEYS) and any(
                    lo < f < hi for f in fractions):
                warnings.append(
                    f"{tank['name']}: zero free-surface inertia at {end} fill may understate "
                    "the adjacent part-fill correction. Check the limiting inertia."
                )

    def missing_inertia(t: dict[str, Any], key: str, short: str) -> bool:
        return t[short] is None and (t["fs_table"] is None or key not in t["fs_table"][0])

    if any(missing_inertia(t, "free_surface_inertia_m4", "inertia") for t in parsed) \
            and any(0 < f < 1 for f in fractions):
        warnings.append("free-surface inertia not given for a part-filled tank: "
                        "its free-surface correction is not included")
    if any(s["mct_effective_t_m_per_m"] <= 0 for s in steps):
        warnings.append("MCT <= 0 at one or more fill steps after the longitudinal "
                        "free-surface reduction")
    if any(missing_inertia(t, "free_surface_inertia_long_m4", "inertia_long")
           for t in parsed) and any(0 < f < 1 for f in fractions):
        warnings.append("longitudinal free-surface inertia not given for a part-filled "
                        "tank: its reduction of MCT is not included")
    result = {
        "tool": "ballast_list_trim", "steps": steps,
        "tanks": [t["name"] for t in parsed],
        "assumptions": [
            "hydrostatics are for the condition with the tank set empty",
            "KM_T, LCF, MCT and TPM held at the reference draft (small-weight method)"
            if table is None else
            "KM_T, LCF, MCT and draft interpolated linearly in the hydrostatic_table at "
            "the final displacement; MCT on the table's own KG basis",
            "tank centroids fixed at the given points; no shift with fill level for "
            "tanks without a centroid_table"
            if any(t["centroids"] is None for t in parsed) else
            "tank centroids interpolated linearly in fill fraction in each centroid_table",
            "longitudinal free surface reduces MCT only for tanks given "
            "free_surface_inertia_long_m4 or that column of free_surface_table",
            "free-surface inertias fixed at the given values for tanks without a "
            "free_surface_table; linear in fill fraction in each free_surface_table",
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
              "elevation_change_m", "fittings_a", "fittings_b", "service", "velocity_limit_m_s"}


def _velocity_warnings(rows: list[dict[str, Any]], kind: str) -> list[str]:
    labels = ("a", "b") if kind == "path" else range(len(rows))
    return [f"{kind} {label}: velocity exceeds the selected upper bound"
            for label, row in zip(labels, rows) if row["velocity_check"]["status"] == "exceeds"]


def _ring_split(ring: dict[str, Any], flow_m3_h: float) -> dict[str, Any]:
    unknown = set(ring) - _RING_KEYS
    if unknown:
        raise ValueError(f"ring_main has unknown keys {sorted(unknown)}")
    common = {k: ring[k] for k in ("inner_diameter_m", "roughness_m", "density_kg_m3",
                                   "kinematic_viscosity_m2_s")}
    la = _number("path_a_length_m", ring.get("path_a_length_m"))
    lb = _number("path_b_length_m", ring.get("path_b_length_m"))
    path_a = _LineBasis.parse(ring, "ring_main", "_a")
    path_b = _LineBasis.parse(ring, "ring_main", "_b")

    def heads(qa: float) -> tuple[dict, dict]:
        a = line_pressure_drop(flow_m3_h=qa, length_m=la, minor_loss_k=path_a.k, **common)
        b = line_pressure_drop(flow_m3_h=flow_m3_h - qa, length_m=lb, minor_loss_k=path_b.k,
                               **common)
        return a, b

    # A narrow flow bracket can straddle the friction jump at Re = 2300.
    # Accept the actual trial split only when its heads agree.
    lo, hi = 0.0, flow_m3_h
    for _ in range(200):
        qa = 0.5 * (lo + hi)
        a, b = heads(qa)
        if math.isclose(a["head_loss_m"], b["head_loss_m"], rel_tol=1e-12):
            break
        if a["head_loss_m"] > b["head_loss_m"]:
            hi = qa
        else:
            lo = qa
        if 0.5 * (lo + hi) == qa:
            raise ValueError("ring_main path head balance unresolved")
    else:
        raise ValueError("ring_main path head balance did not converge")
    path_a.report(a)
    path_b.report(b)
    return {"path_a_velocity_check": a["velocity_check"],
            "path_b_velocity_check": b["velocity_check"],
            "minor_loss_k_a": path_a.k, "minor_loss_k_b": path_b.k,
            "minor_loss_basis_a": path_a.k_source, "minor_loss_basis_b": path_b.k_source,
            # From the final balanced paths only, not from the bisection trials.
            "warnings": _velocity_warnings([a, b], "path") + [
                f"path {label}: transitional flow, turbulent correlation used"
                for label, row in (("a", a), ("b", b)) if row["regime"] == "transitional"],
            "status": "computed", "path_a_flow_m3_h": qa, "path_b_flow_m3_h": flow_m3_h - qa,
            "path_a_velocity_m_s": a["velocity_m_s"], "path_b_velocity_m_s": b["velocity_m_s"],
            "head_loss_m": 0.5 * (a["head_loss_m"] + b["head_loss_m"]),
            "elevation_change_m": _number("elevation_change_m",
                                          ring.get("elevation_change_m", 0.0),
                                          allow_negative=True),
            "basis": "one supply node and one remote offtake; both paths open"}


def _node_index(name: str, key: object, n: int) -> int:
    if isinstance(key, bool):
        raise ValueError(f"{name} key {key!r} is not a node number")
    # NumPy signed or unsigned integers only: np.timedelta64 subclasses
    # np.integer but has dtype kind "m"; np.bool_ has kind "b".
    if isinstance(key, np.generic) and key.dtype.kind in "iu":
        key = int(key)
    if isinstance(key, str) and key.strip().isascii() and key.strip().isdigit():
        key = int(key)
    if not isinstance(key, int):
        raise ValueError(f"{name} key {key!r} is not a node number")
    if not 0 <= key < n:
        raise ValueError(f"{name} names node {key}; the ring has nodes 0 to {n - 1}")
    return key


def ring_main_network(
    *, segments: list[dict[str, Any]], offtakes_m3_h: dict[Any, float],
    inner_diameter_m: float, roughness_m: float, density_kg_m3: float,
    kinematic_viscosity_m2_s: float, node_elevations_m: dict[Any, float] | None = None,
) -> dict[str, Any]:
    """Steady flows and heads in a single-loop ring main with several offtakes.

    The ring has nodes ``0 .. n-1``; node 0 is the supply. Segment ``i``
    (length_m, optional closed, fittings or minor_loss_k, service or
    velocity_limit_m_s) joins node ``i`` to node
    ``i+1`` (the last one back to node 0); a positive segment flow runs that
    way (clockwise). ``offtakes_m3_h`` maps node number to its offtake flow.
    With every segment open, the circulating flow ``Q0`` in segment 0 is found
    by bisection so that the signed Darcy-Weisbach head losses around the loop
    sum to zero; segment ``i`` carries ``Q0 - S_i``, where ``S_i`` is the
    offtake at nodes ``1..i``. A closed sectioning valve fixes its segment's
    flow at zero, so the ring becomes two branches fed from node 0 and each
    flow follows from continuity. Nodes cut off between two closed valves are
    reported "isolated"; an offtake there is refused. ``head_below_supply_m``
    at a node is the friction and minor loss along its flow path plus the rise
    ``z_node - z_0``. The governing node is the offtake with the largest one.

    Accepted inputs: ``segments`` a list of at least two mappings, each
    ``length_m`` finite and positive and ``closed`` a Python bool. Pipe bore,
    density and viscosity are finite and positive, roughness finite and
    nonnegative. ``offtakes_m3_h`` is a non-empty mapping from node 1..n-1 to a
    finite nonnegative flow, with a positive total. ``node_elevations_m`` is
    omitted, None or a mapping from node 0..n-1 to a finite signed elevation;
    any other value (an empty list, false, 0, text) is refused. Node keys are
    Python or NumPy integers or ASCII decimal text. Scalars are checked by
    ``digitalmodel.common.validate``, which refuses booleans, NumPy booleans,
    masked values, NaN, infinity, None, timedelta, datetime, complex and text.

    The open-loop root is the trial with the smallest loop residual among the
    bisection trials and the points ``Q0 = S_i`` where a segment carries
    nothing; it must lie within ``RING_BALANCE_REL_TOL`` of the summed head
    losses. A trial that balances exactly at a friction-regime boundary is
    therefore kept, and a stagnant segment is reported as "no flow".
    """
    if not isinstance(segments, list) or len(segments) < 2:
        raise ValueError("segments must be a list of at least two ring segments")
    n = len(segments)
    pipe = {"inner_diameter_m": inner_diameter_m, "roughness_m": roughness_m,
            "density_kg_m3": density_kg_m3, "kinematic_viscosity_m2_s": kinematic_viscosity_m2_s}
    for key in ("inner_diameter_m", "density_kg_m3", "kinematic_viscosity_m2_s"):
        _number(key, pipe[key])
    _number("roughness_m", roughness_m, allow_zero=True)
    segs = []
    for i, seg in enumerate(segments):
        if not isinstance(seg, dict):
            raise ValueError(f"segments[{i}] must be a mapping")
        unknown = set(seg) - {"length_m", "closed"} - _SCREEN_KEYS
        if unknown:
            raise ValueError(f"segments[{i}] has unknown keys {sorted(unknown)}")
        closed = seg.get("closed", False)
        if not isinstance(closed, bool):
            raise ValueError(f"segments[{i}].closed must be true or false, got {closed!r}")
        segs.append({"length_m": _number(f"segments[{i}].length_m", seg.get("length_m")),
                     "basis": _LineBasis.parse(seg, f"segments[{i}]"),
                     "closed": closed})
    if not isinstance(offtakes_m3_h, dict) or not offtakes_m3_h:
        raise ValueError("offtakes_m3_h must be a non-empty mapping of node to flow")
    take = [0.0] * n
    for key, value in offtakes_m3_h.items():
        node = _node_index("offtakes_m3_h", key, n)
        if node == 0:
            raise ValueError("offtakes_m3_h names the supply node 0; offtakes are at nodes 1+")
        take[node] += _number(f"offtakes_m3_h[{node}]", value, allow_zero=True)
    total = sum(take)
    if total <= 0:
        raise ValueError("offtakes_m3_h must carry a positive total flow")
    z = [0.0] * n
    seen = set()
    if node_elevations_m is None:
        node_elevations_m = {}
    if not isinstance(node_elevations_m, dict):
        raise ValueError("node_elevations_m must be omitted, null or a mapping of node to "
                         f"elevation, got {node_elevations_m!r}")
    for key, value in node_elevations_m.items():
        node = _node_index("node_elevations_m", key, n)
        elevation = _number(f"node_elevations_m[{node}]", value, allow_negative=True)
        if node in seen and z[node] != elevation:
            raise ValueError(f"conflicting node_elevations_m for node {node}")
        seen.add(node)
        z[node] = elevation
    s = [sum(take[1:i + 1]) for i in range(n)]   # offtake before segment i, clockwise

    def head(i: int, q: float) -> dict[str, Any] | None:
        if q == 0.0:
            return None
        return line_pressure_drop(flow_m3_h=abs(q), length_m=segs[i]["length_m"],
                                  minor_loss_k=segs[i]["basis"].k, **pipe)

    def signed(i: int, q: float) -> float:
        h = head(i, q)
        return 0.0 if h is None else math.copysign(h["head_loss_m"], q)

    closed = [i for i, seg in enumerate(segs) if seg["closed"]]
    if closed:
        first, last = closed[0], closed[-1]
        isolated = set(range(first + 1, last + 1))
        cut = [k for k in sorted(isolated) if take[k] > 0]
        if cut:
            raise ValueError(f"offtake at node {cut[0]} is isolated by closed sectioning "
                             f"valves in segments {first} and {last}")
        q0 = s[first]
        basis = f"closed valves in segments {closed}: two branches fed from node 0"
    else:
        isolated = set()

        def loop_residual(q: float) -> float:
            return math.fsum(signed(i, q - s[i]) for i in range(n))

        # Zero-flow points first, so an exact tie keeps the stagnant segment at 0.
        trials = [(loop_residual(q), q) for q in sorted({0.0, *s[1:]})]
        lo, hi = 0.0, total
        for _ in range(200):
            mid = 0.5 * (lo + hi)
            residual = loop_residual(mid)
            trials.append((residual, mid))
            if residual == 0:
                break
            if residual > 0:
                hi = mid
            else:
                lo = mid
            if hi - lo <= 1e-14 * total:
                trials.append((loop_residual(0.5 * (lo + hi)), 0.5 * (lo + hi)))
                break
        # The residual jumps at the laminar friction step (Re = 2300), so the
        # bracket can close on the jump after passing a balanced trial; and
        # the last half-step can give a stagnant segment a spurious flow. Keep
        # the best balanced trial; the balance check below still refuses an
        # unbalanced loop.
        q0 = min(trials, key=lambda tr: abs(tr[0]))[1]
        basis = "single loop, all segments open: signed head losses sum to zero"
    # With valves closed, segments from the first to the last closed one carry nothing.
    flows = [0.0 if closed and first <= i <= last else q0 - s[i] for i in range(n)]
    seg_out, signed_h = [], []
    for i, q in enumerate(flows):
        h = head(i, q)
        signed_h.append(0.0 if h is None else math.copysign(h["head_loss_m"], q))
        seg_out.append({
            "segment": i, "from_node": i, "to_node": (i + 1) % n,
            "status": "closed" if segs[i]["closed"] else ("no flow" if h is None else "open"),
            "flow_m3_h": q, "velocity_m_s": 0.0 if h is None else h["velocity_m_s"],
            "regime": "none" if h is None else h["regime"],
            "head_loss_m": 0.0 if h is None else h["head_loss_m"],
        })
    residual = 0.0 if closed else math.fsum(signed_h)
    balance_tol_m = RING_BALANCE_REL_TOL * sum(map(abs, signed_h))
    if abs(residual) > balance_tol_m:
        raise ValueError(f"ring_main_network head balance unresolved, residual {residual:g} m")
    # A segment whose head loss is within the balance tolerance carries a flow
    # the bisection cannot tell from zero: no velocity verdict for it.
    for i, row in enumerate(seg_out):
        segs[i]["basis"].report(row, stagnant_head_m=None if closed else balance_tol_m)
    drops: list[float | None] = [0.0] + [None] * (n - 1)
    cw_end = closed[0] if closed else n - 1
    for node in range(1, cw_end + 1):
        drops[node] = drops[node - 1] + signed_h[node - 1]
    if closed:
        back = 0.0
        for node in range(n - 1, last, -1):
            back -= signed_h[node]
            drops[node] = back
    nodes = []
    for node in range(n):
        hb = None if drops[node] is None else drops[node] + z[node] - z[0]
        nodes.append({"node": node, "status": "isolated" if node in isolated else
                      ("supply" if node == 0 else "supplied"),
                      "offtake_m3_h": take[node], "elevation_m": z[node],
                      "head_below_supply_m": hb})
    offtake_nodes = [k for k in range(1, n) if take[k] > 0]
    governing = max(offtake_nodes, key=lambda k: nodes[k]["head_below_supply_m"])
    result = {
        "tool": "ring_main_network", "status": "computed", "basis": basis,
        "total_offtake_m3_h": total, "segments": seg_out, "nodes": nodes,
        "loop_head_residual_m": residual,
        "governing_node": governing,
        "head_loss_m": nodes[governing]["head_below_supply_m"] - (z[governing] - z[0]),
        "elevation_change_m": z[governing] - z[0],
        "warnings": [f"segment {o['segment']}: transitional flow, turbulent correlation used"
                     for o in seg_out if o["regime"] == "transitional"]
        + _velocity_warnings(seg_out, "segment"),
        "references": ["Single-loop balance: signed Darcy-Weisbach head losses sum to zero "
                       "(line_pressure_drop per segment)"],
    }
    json.dumps(result, allow_nan=False)
    return result


def _solve_linear(a: list[list[float]], b: list[float]) -> list[float]:
    """Solve a x = b by Gaussian elimination with partial pivoting (small systems)."""
    n = len(b)
    m = [list(row) + [rhs] for row, rhs in zip(a, b)]
    for c in range(n):
        piv = max(range(c, n), key=lambda r: abs(m[r][c]))
        if m[piv][c] == 0.0:
            raise RuntimeError("fixed-head supplies: singular Jacobian (a fixed-head node "
                               "whose flow does not change its head)")
        m[c], m[piv] = m[piv], m[c]
        for r in range(c + 1, n):
            f = m[r][c] / m[c][c]
            for k in range(c, n + 1):
                m[r][k] -= f * m[c][k]
    x = [0.0] * n
    for r in range(n - 1, -1, -1):
        x[r] = (m[r][n] - math.fsum(m[r][k] * x[k] for k in range(r + 1, n))) / m[r][r]
    return x


_MESH_PIPE_KEYS = {"from", "to", "length_m", "inner_diameter_m", "closed"} | _SCREEN_KEYS


def _node_name(name: str, key: object) -> str:
    """Accept a nonblank string or an integer node identifier."""
    if isinstance(key, str) and key.strip():
        return key
    if isinstance(key, Integral):
        _number(name, key, allow_negative=True)
        return str(int(key))
    raise ValueError(f"{name} names {key!r}, which is not a node name")


def _pump_curves(values: object, nodes: list[str]) -> dict[str, list[tuple[float, float]]]:
    """Parse ``supply_pump_curves`` into node -> [(flow m3/h, head m), ...]."""
    if values is None:
        return {}
    if not isinstance(values, dict):
        raise ValueError("supply_pump_curves must be a mapping of node to a list of points")
    out: dict[str, list[tuple[float, float]]] = {}
    for key, points in values.items():
        n = _node_name("supply_pump_curves", key)
        if n not in nodes:
            raise ValueError(f"supply_pump_curves names node {n!r}, which no pipe connects")
        if n in out:
            raise ValueError(f"supply_pump_curves names node {n!r} twice")
        if not isinstance(points, list) or len(points) < 2:
            raise ValueError(f"supply_pump_curves[{n!r}] must be a list of at least two "
                             f"{{flow_m3_h, head_m}} points")
        curve = []
        for i, pt in enumerate(points):
            if not isinstance(pt, dict) or set(pt) != {"flow_m3_h", "head_m"}:
                raise ValueError(f"supply_pump_curves[{n!r}][{i}] must be "
                                 f"{{flow_m3_h, head_m}}")
            curve.append((
                _number(f"supply_pump_curves[{n!r}][{i}].flow_m3_h", pt["flow_m3_h"],
                        allow_zero=True),
                _number(f"supply_pump_curves[{n!r}][{i}].head_m", pt["head_m"],
                        allow_zero=True, allow_negative=True)))
        for (q0, h0), (q1, h1) in zip(curve, curve[1:]):
            if q1 <= q0:
                raise ValueError(f"supply_pump_curves[{n!r}] flows must be strictly increasing")
            if h1 > h0:
                raise ValueError(f"supply_pump_curves[{n!r}] head rises from {h0:g} m to "
                                 f"{h1:g} m between {q0:g} and {q1:g} m3/h; a rising curve "
                                 f"is not established")
        out[n] = curve
    return out


def _curve_head(curve: list[tuple[float, float]], q: float) -> float:
    """Head (m) on a pump curve at flow ``q`` (m3/h): linear between the points and
    along the end segments beyond them (used only while iterating; the final point is
    checked against the supplied flows)."""
    i = 0
    while i < len(curve) - 2 and q > curve[i + 1][0]:
        i += 1
    (q0, h0), (q1, h1) = curve[i], curve[i + 1]
    return h0 + (h1 - h0) * (q - q0) / (q1 - q0)


def ring_main_mesh(
    *, pipes: list[dict[str, Any]], offtakes_m3_h: dict[Any, float], supply_node: Any,
    inner_diameter_m: float, roughness_m: float, density_kg_m3: float,
    kinematic_viscosity_m2_s: float, supply_flows_m3_h: dict[Any, float] | None = None,
    node_elevations_m: dict[Any, float] | None = None,
    supply_heads_m: dict[Any, float] | None = None,
    supply_pump_curves: dict[Any, list[dict[str, float]]] | None = None,
) -> dict[str, Any]:
    """Steady flows and heads in a ring main with cross-connections (several loops).

    ``pipes`` are ``{"from", "to", "length_m"}`` with optional
    ``inner_diameter_m`` (else the network value), fittings or minor_loss_k,
    service or velocity_limit_m_s and
    boolean ``closed``. A positive flow runs from -> to. Node names are nonblank
    strings or integers read as decimal strings. All hydraulic inputs are finite
    real scalars. Lengths, bores, density, viscosity and speed limits are positive.
    Roughness, K, offtakes and stated supply flows are nonnegative, with positive
    total demand. Elevations and supply heads may be signed. ``supply_node`` is the
    reference supply: it holds the head and supplies the balance of the
    demand. ``supply_flows_m3_h`` are further supply nodes, each feeding a
    stated flow (for example a second pump set at its rated duty); they may not
    exceed the total offtake. The loops are balanced by Hardy Cross on the
    fundamental loops through ``process_piping.hydraulics.solve_network``
    (Darcy-Weisbach, Colebrook-White). Closed pipes carry nothing; nodes left
    without a path to the reference supply are "isolated", and an offtake or
    supply there is refused. ``head_below_supply_m`` at a node is the
    piezometric head drop from the reference supply plus the rise
    ``z_node - z_supply``; the governing node is the offtake with the largest.
    ``supply_heads_m`` are further supply nodes held at a fixed piezometric
    head, in m relative to the reference supply's (for example a header tank
    or a second main at a known pressure). The flow each one supplies is
    unknown: it is found by Newton iteration on those flows, each step a
    Hardy Cross balance with the flows given, until every fixed-head node is
    within 1e-9 m (``SUPPLY_HEAD_TOL_M``) of its head (a finite-difference
    Jacobian). Each Newton step is halved until the inner balance converges and
    the largest head residual falls. A negative flow means
    the node takes water from the network; it is reported in ``warnings``.
    ``supply_pump_curves`` are further supply nodes on a pump curve the caller
    supplies: a list of at least two ``{"flow_m3_h", "head_m"}`` points, flows
    >= 0 and strictly increasing, heads (m, relative to the reference supply's
    piezometric head, as ``supply_heads_m``) not rising with flow. The head is
    interpolated linearly between the points; the flow is found by the same
    Newton iteration, with the target head taken from the curve at each trial
    flow. An operating point outside the supplied flows is refused (not
    established), and each one is given in ``pump_operating_points``.
    A pipe gets no velocity verdict (gap "no flow") for head loss at or below
    max(1, loop_count) x 1e-10 m, plus 2 x 1e-9 m if there are fixed-head or
    pump-curve supplies. The screen allows for accumulated loop imbalances
    and the head errors at both ends of a supply path.
    """
    if not isinstance(pipes, list) or not pipes:
        raise ValueError("pipes must be a non-empty list of pipes")
    diameter = _number("inner_diameter_m", inner_diameter_m)
    rho = _number("density_kg_m3", density_kg_m3)
    nu = _number("kinematic_viscosity_m2_s", kinematic_viscosity_m2_s)
    eps = _number("roughness_m", roughness_m, allow_zero=True)
    parsed = []
    bases = []
    for i, p in enumerate(pipes):
        if not isinstance(p, dict):
            raise ValueError(f"pipes[{i}] must be a mapping")
        unknown = set(p) - _MESH_PIPE_KEYS
        if unknown:
            raise ValueError(f"pipes[{i}] has unknown keys {sorted(unknown)}")
        closed = p.get("closed", False)
        if not isinstance(closed, bool):
            raise ValueError(f"pipes[{i}].closed must be true or false, got {closed!r}")
        a = _node_name(f"pipes[{i}].from", p.get("from"))
        b = _node_name(f"pipes[{i}].to", p.get("to"))
        if a == b:
            raise ValueError(f"pipes[{i}] starts and ends at node {a!r}")
        bases.append(_LineBasis.parse(p, f"pipes[{i}]"))
        pipe = Pipe(
            a, b, _number(f"pipes[{i}].length_m", p.get("length_m")),
            _number(f"pipes[{i}].inner_diameter_m", p.get("inner_diameter_m", diameter)),
            roughness_m=eps,
            minor_loss_k=bases[i].k,
            name=str(i))
        parsed.append((pipe, closed))
    nodes: list[str] = []
    for pipe, _ in parsed:
        for n in (pipe.start, pipe.end):
            if n not in nodes:
                nodes.append(n)
    root = _node_name("supply_node", supply_node)
    if root not in nodes:
        raise ValueError(f"supply_node {root!r} is not a node of the pipes")

    def node_map(name: str, values: object, *, allow_negative: bool = False) -> dict[str, float]:
        if values is None:
            return {}
        if not isinstance(values, dict):
            raise ValueError(f"{name} must be a mapping of node to value")
        out: dict[str, float] = {}
        for key, value in values.items():
            n = _node_name(name, key)
            if n not in nodes:
                raise ValueError(f"{name} names node {n!r}, which no pipe connects")
            out[n] = out.get(n, 0.0) + _number(f"{name}[{n!r}]", value, allow_zero=True,
                                               allow_negative=allow_negative)
        return out

    if not isinstance(offtakes_m3_h, dict) or not offtakes_m3_h:
        raise ValueError("offtakes_m3_h must be a non-empty mapping of node to flow")
    take = node_map("offtakes_m3_h", offtakes_m3_h)
    if take.get(root, 0.0) > 0:
        raise ValueError(f"offtakes_m3_h names the supply node {root!r}")
    feed = node_map("supply_flows_m3_h", supply_flows_m3_h)
    if root in feed:
        raise ValueError("supply_flows_m3_h names the reference supply node; its flow is "
                         "the balance")
    z = node_map("node_elevations_m", node_elevations_m, allow_negative=True)
    fixed = node_map("supply_heads_m", supply_heads_m, allow_negative=True)
    if root in fixed:
        raise ValueError("supply_heads_m names the reference supply node; its head is the "
                         "datum (0 m)")
    curves = _pump_curves(supply_pump_curves, nodes)
    if root in curves:
        raise ValueError("supply_pump_curves names the reference supply node; its head is "
                         "the datum (0 m)")
    both = sorted(set(fixed) & set(feed))
    if both:
        raise ValueError(f"node {both[0]!r} is in both supply_flows_m3_h and supply_heads_m")
    both = sorted(set(curves) & (set(fixed) | set(feed)))
    if both:
        raise ValueError(f"node {both[0]!r} is given more than one supply: supply_pump_curves "
                         f"and supply_flows_m3_h or supply_heads_m")
    total = sum(take.values())
    if total <= 0:
        raise ValueError("offtakes_m3_h must carry a positive total flow")
    given = sum(feed.values())
    if given > total * (1 + 1e-12):
        raise ValueError(f"supply_flows_m3_h total {given!r} m3/h exceed the offtakes "
                         f"{total!r} m3/h; the reference supply would take flow back")

    # Nodes reachable from the reference supply through open pipes.
    reach, frontier = {root}, [root]
    while frontier:
        n = frontier.pop()
        for pipe, closed in parsed:
            if closed:
                continue
            for a, b in ((pipe.start, pipe.end), (pipe.end, pipe.start)):
                if a == n and b not in reach:
                    reach.add(b)
                    frontier.append(b)
    isolated = [n for n in nodes if n not in reach]
    for name, values in (("offtake", take), ("supply", feed),
                         ("fixed-head supply", {n: 1.0 for n in fixed}),
                         ("pump-curve supply", {n: 1.0 for n in curves})):
        cut = [n for n in isolated if values.get(n, 0.0) > 0]
        if cut:
            raise ValueError(f"{name} at node {cut[0]!r} is isolated by closed pipes")

    live = [i for i, (pipe, closed) in enumerate(parsed)
            if not closed and pipe.start in reach]
    fluid = Fluid(density=rho, bulk_modulus=math.inf, kinematic_viscosity=nu)
    live_pipes = [parsed[i][0] for i in live]
    names = list(fixed) + list(curves)
    stated, stated_total = dict(feed), given

    def balance(extra: list[float]):
        supplied = dict(stated)
        supplied.update(zip(names, extra))
        demands = {n: (take.get(n, 0.0) - supplied.get(n, 0.0)) / 3600.0 for n in reach}
        demands[root] = -(total - stated_total - math.fsum(extra)) / 3600.0
        return solve_network(live_pipes, demands, reference_node=root, reference_head_m=0.0,
                             fluid=fluid, method="colebrook",
                             tolerance_m=MESH_HEAD_TOL_M)

    solved = None
    extra = [0.0] * len(names)
    head_residual = 0.0
    if names:
        # Newton on the fixed-head supply flows (m3/h); residual = head - target.
        step = max(total * 1e-6, 1e-9)

        def misfit(x: list[float]) -> list[float]:
            heads_now = balance(x).node_heads_m
            return [heads_now[n] - (fixed[n] if n in fixed else _curve_head(curves[n], q))
                    for n, q in zip(names, x)]

        for _ in range(60):
            r = misfit(extra)
            head_residual = max(abs(v) for v in r)
            if head_residual <= SUPPLY_HEAD_TOL_M:
                break
            columns = []
            for j in range(len(names)):
                bumped = list(extra)
                bumped[j] += step
                columns.append([(b - a) / step for a, b in zip(r, misfit(bumped))])
            jac = [[columns[j][i] for j in range(len(names))] for i in range(len(names))]
            delta = _solve_linear(jac, r)
            # Safeguarded step: halve the Newton update until the inner balance
            # converges and the largest head residual falls. From the laminar start
            # the full step can overshoot far enough that Hardy Cross fails.
            t = 1.0
            for _ in range(60):
                trial = [x - t * d for x, d in zip(extra, delta)]
                try:
                    r_trial = misfit(trial)
                except RuntimeError:
                    r_trial = None
                if r_trial is not None and max(abs(v) for v in r_trial) < head_residual:
                    extra = trial
                    break
                t *= 0.5
            else:
                raise RuntimeError(f"fixed-head supplies did not converge: no step along "
                                   f"the Newton direction reduces the head residual "
                                   f"{head_residual:.3e} m")
        else:
            raise RuntimeError(f"fixed-head supplies did not converge; largest head "
                               f"residual {head_residual:.3e} m")
        extra = [float(x) for x in extra]
        # A head tolerance implies no fixed flow tolerance. Test all crossed
        # endpoints together so every coupled head still meets the same limit.
        bounded = extra.copy()
        for i, n in enumerate(names):
            if n in curves:
                bounded[i] = min(max(extra[i], curves[n][0][0]), curves[n][-1][0])
        if bounded != extra:
            head_residual = max(map(abs, misfit(bounded)))
            if head_residual > SUPPLY_HEAD_TOL_M:
                n, q = next((n, q) for n, q, b in zip(names, extra, bounded) if q != b)
                raise ValueError(
                    f"node {n!r} runs at {q:.6g} m3/h, outside the supplied pump curve "
                    f"({curves[n][0][0]:g} to {curves[n][-1][0]:g} m3/h); the operating "
                    f"point is not established")
            extra = bounded
        feed = {**feed, **dict(zip(names, extra))}
        given = math.fsum(feed.values())
    if live:
        solved = balance(extra)
    # Each chord contributes one fundamental-loop residual. A simple cycle
    # or supply path can traverse each chord once. Keep the floor for trees.
    loop_count = len(solved.loops) if solved else 0
    stagnant_m = max(1, loop_count) * MESH_HEAD_TOL_M
    if names:
        stagnant_m += 2 * SUPPLY_HEAD_TOL_M
    pipe_out = []
    for i, (pipe, closed) in enumerate(parsed):
        k = live.index(i) if i in live else None
        q = 0.0 if k is None else solved.flows_m3_s[k] * 3600.0
        re = 0.0 if k is None else abs(solved.reynolds[k])
        regime = ("none" if q == 0.0 else "laminar" if re < LAMINAR_LIMIT_RE else
                  "transitional" if re < TURBULENT_LIMIT_RE else "turbulent")
        pipe_out.append({
            "pipe": i, "from_node": pipe.start, "to_node": pipe.end,
            "inner_diameter_m": pipe.diameter_m,
            "status": "closed" if closed else ("no flow" if q == 0.0 else "open"),
            "flow_m3_h": q,
            "velocity_m_s": 0.0 if k is None else abs(solved.velocities_m_s[k]),
            "reynolds": re, "regime": regime,
            "head_loss_m": 0.0 if k is None else abs(solved.head_losses_m[k]),
        })
        bases[i].report(pipe_out[-1], stagnant_head_m=stagnant_m)
    heads = solved.node_heads_m if solved else {root: 0.0}
    z0 = z.get(root, 0.0)
    node_out = []
    for n in nodes:
        hb = None if n in isolated else -heads[n] + z.get(n, 0.0) - z0
        node_out.append({"node": n, "status": "isolated" if n in isolated else
                         ("fixed head" if n in fixed else "pump curve" if n in curves else
                          "supply" if n == root or feed.get(n, 0.0) > 0 else "supplied"),
                         "offtake_m3_h": take.get(n, 0.0),
                         "supply_m3_h": (total - given) if n == root else feed.get(n, 0.0),
                         "elevation_m": z.get(n, 0.0), "head_below_supply_m": hb})
    by_node = {o["node"]: o for o in node_out}
    governing = max((n for n in nodes if take.get(n, 0.0) > 0),
                    key=lambda n: by_node[n]["head_below_supply_m"])
    result = {
        "tool": "ring_main_mesh", "status": "computed",
        "basis": "Hardy Cross on the fundamental loops of the open pipes "
                 "(process_piping.hydraulics.solve_network)",
        "supply_node": root, "total_offtake_m3_h": total,
        "reference_supply_m3_h": total - given,
        "loop_count": loop_count,
        "pipes": pipe_out, "nodes": node_out,
        "loop_head_residual_m": 0.0 if solved is None else solved.max_loop_residual_m,
        "continuity_error_m3_h": 0.0 if solved is None
        else solved.max_continuity_error_m3_s * 3600.0,
        "governing_node": governing,
        "head_loss_m": by_node[governing]["head_below_supply_m"]
        - (z.get(governing, 0.0) - z0),
        "elevation_change_m": z.get(governing, 0.0) - z0,
        "fixed_head_residual_m": head_residual,
        "pump_operating_points": [{"node": n, "flow_m3_h": feed[n],
                                   "head_m": _curve_head(curves[n], feed[n])}
                                  for n in curves],
        "warnings": [f"pipe {o['pipe']}: transitional flow, turbulent correlation used"
                     for o in pipe_out if o["regime"] == "transitional"]
        + _velocity_warnings(pipe_out, "pipe")
        + [f"fixed-head node {n!r} takes {-feed[n]:.6g} m3/h from the network"
           for n in fixed if feed[n] < 0]
        + ([f"reference supply node {root!r} takes {given - total:.6g} m3/h from the network"]
           if names and total - given < 0 else []),
        "not_established": ["pump operation outside the supplied curve"]
        + (["velocity limits by service"] if any(b.limit is None for b in bases) else []),
        "references": ["Hardy Cross loop balance with Darcy-Weisbach and Colebrook-White "
                       "(process_piping.hydraulics.solve_network; EPANET Net1 cross-check "
                       "in tests/process_piping/test_network_epanet_net1_7112.py)"],
    }
    json.dumps(result, allow_nan=False)
    return result


def fire_water_demand(
    *, deluge_zones: list[dict[str, Any]], rate_basis: dict[str, str],
    hydrant_count: int = 0, hydrant_flow_m3_h: float = 0.0,
    hydrant_basis: dict[str, str] | None = None, ring_main: dict[str, Any] | None = None,
    remote_pressure_required_kpa: float | None = None,
    pump_systems: list[dict[str, Any]] | None = None,
    redundancy: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Fire-water demand of one design fire area, ring-main head and pump check.

    ``deluge_zones`` are the simultaneously discharging zones, each
    ``{"name", "area_m2", "application_rate_lpm_m2"}``; ``rate_basis`` and
    (for any positive hydrant flow) ``hydrant_basis`` are ``{"standard", "edition", "clause"}``.
    ``ring_main`` gives the pipe (``inner_diameter_m``, ``roughness_m``,
    ``density_kg_m3``, ``kinematic_viscosity_m2_s``), the two path lengths
    ``path_a_length_m`` and ``path_b_length_m``, optional ``minor_loss_k_a``,
    ``minor_loss_k_b`` and the rise ``elevation_change_m`` to the remote node.
    Each path can use fittings_a or fittings_b in place of its K. Both paths
    share the optional service or velocity_limit_m_s.
    A ``ring_main`` with ``segments`` is instead the keyword set of
    ``ring_main_network`` (several offtakes, closed sectioning valves); its
    offtakes must total the demand, and the pump head is set by the governing
    offtake node. A ``ring_main`` with ``pipes`` is the keyword set of
    ``ring_main_mesh`` (cross-connections, further supplies at stated flows),
    with the same rule; the pump check is refused when it has further supplies
    (``supply_flows_m3_h`` or ``supply_heads_m``), since its head assumes they run.
    Each pump in ``pump_systems`` gives name, flow_m3_h, head_m, common_mode and
    its own duty-point basis (standard, edition, clause).
    A positive hydrant count requires positive flow per hydrant.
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
    per_hydrant = _number("hydrant_flow_m3_h", hydrant_flow_m3_h, allow_zero=hydrant_count == 0)
    hydrant = hydrant_count * per_hydrant
    references = [rate_cite.label()]
    if per_hydrant > 0:
        references.append(_basis("hydrant_basis", hydrant_basis).label())
    demand = deluge + hydrant
    result: dict[str, Any] = {
        "tool": "fire_water_demand", "zones": zones, "deluge_flow_m3_h": deluge,
        "hydrant_flow_m3_h": hydrant, "demand_m3_h": demand,
        "ring_main": {"status": "not established", "gap": "ring_main not supplied"},
    }
    if remote_pressure_required_kpa is not None:
        p_remote = _number("remote_pressure_required_kpa", remote_pressure_required_kpa)
    if ring_main is not None:
        if not isinstance(ring_main, dict):
            raise ValueError("ring_main must be a mapping")
        if "pipes" in ring_main or "segments" in ring_main:
            ring = (ring_main_mesh if "pipes" in ring_main else ring_main_network)(**ring_main)
            if not math.isclose(ring["total_offtake_m3_h"], demand, rel_tol=1e-9):
                raise ValueError(
                    f"ring_main offtakes total {ring['total_offtake_m3_h']!r} m3/h but the "
                    f"demand is {demand!r} m3/h; they must agree")
        else:
            ring = _ring_split(ring_main, demand)
        result["ring_main"] = ring
        result["warnings"] = ring["warnings"]
        if remote_pressure_required_kpa is not None:
            rho = float(ring_main["density_kg_m3"])
            p_pump = p_remote + rho * GRAVITY_M_S2 * (
                ring["head_loss_m"] + ring["elevation_change_m"]) / 1000.0
            result["pump_discharge_pressure_kpa"] = p_pump
            result["pump_head_m"] = p_pump * 1000.0 / (rho * GRAVITY_M_S2)
    if pump_systems is not None or redundancy is not None:
        if "pump_head_m" not in result:
            raise ValueError("pump check needs ring_main and remote_pressure_required_kpa "
                             "to set the pump head")
        if ring_main.get("supply_heads_m"):
            raise ValueError(
                "pump check with ring_main supply_heads_m is not established: the head is "
                "found with the fixed-head supplies feeding, not the duty each pump system "
                "must meet on its own")
        if ring_main.get("supply_pump_curves"):
            raise ValueError(
                "pump check with ring_main supply_pump_curves is not established: the head "
                "is found with the pump-curve supplies feeding, not the duty each pump "
                "system must meet on its own")
        if ring_main.get("supply_flows_m3_h"):
            raise ValueError(
                "pump check with ring_main supply_flows_m3_h is not established: the head is "
                "found with the further supplies running, not the duty each pump system "
                "must meet on its own")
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
            citation=_basis(f"pump_systems[{i}].basis", p.get("basis")))
            for i, p in enumerate(pump_systems or [])]
        references.extend(f"{p.name}: {p.citation.label()}" for p in systems)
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
