"""Chilled-water plant and loop sizing screen for a data-center hall (#8043).

A reviewer's hand check of a consultant's chilled-water numbers, part of #8042.
SI units: heat in kW, temperature in degC, flow in m3/s (also L/s and US gpm),
length and head in m, power in W.

* Load to flow: m = Q / (cp dT) and V = m / rho, by ``thermal.liquid_cooling.
  coolant_flow``. Water properties are the NIST Chemistry WebBook, SRD 69,
  "Thermophysical Properties of Fluid Systems", water (C7732185), isobar
  0.101325 MPa, 5 to 15 degC in 1 degC steps (IAPWS-95 density and cp, IAPWS
  2008 viscosity), retrieved 26 Dec 2026. Between rows the properties are
  linear in temperature; they are evaluated at the mean of supply and return,
  and the supply and return temperatures must both lie on the 5 to 15 degC
  rows. The input limits are inclusive without rounding.
  Glycol mixtures are not tabulated here: their properties are not established
  and a caller with a glycol loop should not use this screen.
* Plant count: n = ceil(load / unit capacity) units carry the design day.
  Decimal unit ratings are multiplied before conversion to float. A difference
  of one float step at the load counts as zero for sizing and spare capacity
  when that step is less than half a unit and smaller than the load.
  "N" installs n, "N+1" installs n + 1 and "2N" installs 2n. The spare capacity
  is installed capacity minus load, also with one unit out of service.
  Chillers are counted on heat load and pumps on flow. Which redundancy a site
  needs is a caller decision; no tier rule is applied.
* Loop hydraulics: the smallest caller bore whose mean velocity 4Q/(pi D^2) is
  at or below the caller velocity limit. Head loss is Darcy-Weisbach with minor
  losses by ``process_piping.hydraulics.pipe_head_loss`` (Colebrook-White from
  a roughness, or a stated fixed friction factor). The pump head is the main
  loss, the branch loss at its share of the flow and a caller fixed head
  (chiller evaporator, coils, valves). Pump power by
  ``thermal.liquid_cooling.pump_power``. Head loss and pump power match the
  printed values of an open textbook's Worked Examples #17, #18 and #24
  (``HYDRAULICS_CHECK``); plant counts have no published comparison.

Input gaps, all caller duties: the velocity limit, the candidate internal
bores, pipe roughness, fitting coefficients, the fixed equipment head, pump
efficiency and the acceptable dT range. No value from ASHRAE, a pipe schedule
or a vendor is built in; anything missing is reported as "not established".
Limits: one main and at most one index branch; steady, single-phase water at
0.101325 MPa (the static loop pressure changes density and cp by much less
than the screen resolution, but this is not quantified here).
"""

from __future__ import annotations

import math
from decimal import Decimal
from typing import Any, Sequence

from digitalmodel.common.validate import finite, in_range, non_negative, positive
from digitalmodel.process_piping.hydraulics import Pipe, pipe_head_loss
from digitalmodel.thermal.liquid_cooling import coolant_flow, pump_power
from digitalmodel.water_pipelines.rising_main import Fluid

US_GALLON_M3 = 3.785411784e-3  # exact by definition (231 cubic inches)

# (T degC, density kg/m3, cp J/(g K), dynamic viscosity Pa s): NIST WebBook,
# water, isobar 0.101325 MPa, six digits, rows 5 to 15 degC.
NIST_WATER_ISOBAR_0101325_MPA: tuple[tuple[float, float, float, float], ...] = (
    (5.0, 999.967, 4.20504, 0.00151817),
    (6.0, 999.943, 4.20275, 0.00147148),
    (7.0, 999.904, 4.20063, 0.00142704),
    (8.0, 999.851, 4.19867, 0.00138472),
    (9.0, 999.784, 4.19685, 0.00134438),
    (10.0, 999.702, 4.19516, 0.00130590),
    (11.0, 999.608, 4.19360, 0.00126915),
    (12.0, 999.500, 4.19216, 0.00123404),
    (13.0, 999.380, 4.19082, 0.00120047),
    (14.0, 999.247, 4.18959, 0.00116834),
    (15.0, 999.103, 4.18846, 0.00113757),
)
WATER_SOURCE = ("NIST Chemistry WebBook SRD 69, Thermophysical Properties of Fluid Systems, "
                "water, isobar 0.101325 MPa, 5 to 15 degC (retrieved 2026-12-26)")
FLOW_CHECK = (
    "Evaporator mass flow only: LBNL Buildings v12.0.0, EnergyPlus "
    "IndirectAbsorptionChiller.dat, columns 2-5 at 25800 and 26400 s "
    "(lines 446 and 456). Screening result. Verify with a qualified engineer before use."
)
HYDRAULICS_CHECK = (
    "Head loss and pump power helpers: J. G. Leishman, Introduction to Aerospace "
    "Flight Vehicles (Embry-Riddle open textbook), Worked Examples: Internal Flows, "
    "Worked Examples #17, #18 and #24 (Colebrook-White, fixed f with fittings, pump power)"
)
REDUNDANCY = ("N", "N+1", "2N")


def _table_temperature(name: str, value: Any) -> float:
    """A finite temperature within the tabulated range."""
    t = finite(name, value)
    lo, hi = NIST_WATER_ISOBAR_0101325_MPA[0][0], NIST_WATER_ISOBAR_0101325_MPA[-1][0]
    try:
        return in_range(name, t, lo, hi)
    except ValueError:
        raise ValueError(f"{name} must be within the tabulated 5 to 15 degC, got {value!r}") from None


def water_properties(temperature_c: float) -> dict[str, float]:
    """Water density, cp and viscosity at ``temperature_c`` (5 to 15 degC) from the NIST rows."""
    t = _table_temperature("temperature_c", temperature_c)
    rows = NIST_WATER_ISOBAR_0101325_MPA
    for lo, hi in zip(rows, rows[1:]):
        if lo[0] <= t <= hi[0]:
            break
    if t == lo[0]:
        rho, cp, mu = lo[1:]
    elif t == hi[0]:
        rho, cp, mu = hi[1:]
    else:
        w = (t - lo[0]) / (hi[0] - lo[0])
        rho, cp, mu = (a + w * (b - a) for a, b in zip(lo[1:], hi[1:]))
    return {"temperature_c": t, "density_kg_m3": rho, "cp_j_kgk": cp * 1000.0,
            "dynamic_viscosity_pa_s": mu, "kinematic_viscosity_m2_s": mu / rho}


def _redundancy(name: str, value: str) -> str:
    if not isinstance(value, str) or value not in REDUNDANCY:
        raise ValueError(f"{name} must be one of {REDUNDANCY}, got {value!r}")
    return value


def plant_count(load: float, unit_capacity: float, redundancy: str) -> dict[str, Any]:
    """Units that carry ``load`` and the installed count for N, N+1 or 2N (same units)."""
    q = positive("load", load)
    u = positive("unit_capacity", unit_capacity)
    _redundancy("redundancy", redundancy)
    ratio = finite("load / unit_capacity", q / u)
    if ratio >= 2**53:
        raise ValueError("load / unit_capacity exceeds single-unit resolution")

    # Multiply the stated rating before rounding. The load itself can be a
    # rounded sum or flow, so allow one step without hiding a whole unit.
    rating = Decimal(str(u))
    step = math.ulp(q)
    tolerance = step if step < min(q, u / 2) else 0.0

    def capacity_for(count: int) -> float:
        capacity = float(count * rating)
        if abs(capacity - q) <= tolerance:
            return q
        return capacity

    n = math.floor(ratio)
    if capacity_for(n) < q:
        n += 1
    installed = {"N": n, "N+1": n + 1, "2N": 2 * n}[redundancy]
    capacity = finite("installed_capacity", capacity_for(installed))
    return {"redundancy": redundancy, "required": n, "installed": installed,
            "installed_capacity": capacity, "spare_capacity": capacity - q,
            "spare_capacity_one_unit_out": capacity_for(installed - 1) - q}


def select_bore(flow_m3_s: float, candidate_bores_m: Sequence[float],
                velocity_limit_m_s: float) -> dict[str, Any]:
    """Smallest candidate internal bore whose mean velocity is at or below the limit."""
    q = positive("flow_m3_s", flow_m3_s)
    limit = positive("velocity_limit_m_s", velocity_limit_m_s)
    if not isinstance(candidate_bores_m, (list, tuple)) or not candidate_bores_m:
        raise ValueError("candidate_bores_m must be a non-empty list or tuple of bores in m")
    candidates = []
    for i, diameter in enumerate(candidate_bores_m):
        d = positive(f"candidate_bores_m[{i}]", diameter)
        area = positive(f"candidate_bores_m[{i}] area", math.pi * (d * d) / 4.0)
        candidates.append((d, positive("velocity_m_s", q / area)))
    for d, v in sorted(candidates):
        if v <= limit:
            return {"status": "sized", "bore_m": d, "velocity_m_s": v}
    return {"status": "not established", "bore_m": None, "velocity_m_s": None,
            "gap": (f"no candidate bore keeps {q:.6g} m3/s at or below {limit} m/s "
                    f"(largest {d} m gives {v} m/s)")}


def _not_none(name: str, spec: dict[str, Any], key: str) -> Any:
    if spec[key] is None:
        raise ValueError(f"{name}.{key} is null; give a number or leave the key out")
    return spec[key]


def _pipe_loss(name: str, spec: Any, flow: float, bores, limit, water) -> dict[str, Any]:
    if not isinstance(spec, dict):
        raise ValueError(f"{name} must be a mapping")
    if "length_m" not in spec or ("roughness_m" not in spec) == ("friction_factor" not in spec):
        raise ValueError(f"{name} needs length_m and one of roughness_m or friction_factor")
    length = positive(f"{name}.length_m", spec["length_m"])
    if "minor_loss_k" not in spec:
        raise ValueError(f"{name}.minor_loss_k is required (use zero for no minor losses)")
    k_minor = non_negative(f"{name}.minor_loss_k", spec["minor_loss_k"])
    # A stated None is refused: it would otherwise fall back to a smooth pipe.
    if "friction_factor" in spec:
        rough, f_fixed = 0.0, positive(f"{name}.friction_factor", _not_none(name, spec, "friction_factor"))
    else:
        rough, f_fixed = non_negative(f"{name}.roughness_m", _not_none(name, spec, "roughness_m")), None
    pick = select_bore(flow, bores, limit)
    if pick["status"] != "sized":
        return {**pick, "flow_m3_s": flow, "head_loss_m": None}
    pipe = Pipe("supply", "return", length, pick["bore_m"], rough, k_minor, f_fixed, name=name)
    # The bulk modulus is not used by the head loss and is not tabulated here.
    fluid = Fluid(water["density_kg_m3"], math.nan, water["kinematic_viscosity_m2_s"])
    loss = pipe_head_loss(pipe, flow, fluid=fluid)
    positive(f"{name}.head_loss_m", loss.head_loss_m)
    positive(f"{name}.reynolds", loss.reynolds)
    positive(f"{name}.friction_head_m", loss.friction_head_m)
    return {**pick, "flow_m3_s": flow, "reynolds": loss.reynolds,
            "friction_factor": loss.friction_factor, "friction_head_m": loss.friction_head_m,
            "minor_head_m": loss.minor_head_m, "head_loss_m": loss.head_loss_m}


def chilled_water_plant_screen(
    *, it_load_kw: float, supply_c: float, return_c: float, chiller_capacity_kw: float,
    redundancy: str, pump_capacity_m3_s: float, velocity_limit_m_s: float,
    candidate_bores_m: Sequence[float], main: dict[str, Any], fixed_head_m: float,
    pump_efficiency: float, non_it_load_kw: float = 0.0, branch: dict[str, Any] | None = None,
    delta_t_range_k: tuple[float, float] | None = None, pump_redundancy: str | None = None,
) -> dict[str, Any]:
    """Flow, chiller and pump counts, pipe bores, pump head and power for one loop.

    ``main`` and ``branch`` are ``{"length_m", "roughness_m" or
    "friction_factor", "minor_loss_k"}``; ``branch`` also takes
    ``flow_fraction`` (0 to 1] of the plant flow and is the index circuit.
    ``length_m`` is the supply plus return length; a friction key given as
    None is refused. Non-real inputs raise TypeError. ``pump_redundancy``
    defaults to ``redundancy``. The optional ``delta_t_range_k`` takes positive
    inclusive limits. Shaped for the Deckhand tool
    ``chilled_water_plant_screen``.
    """
    it = positive("it_load_kw", it_load_kw)
    load_kw = it + non_negative("non_it_load_kw", non_it_load_kw)
    ts, tr = _table_temperature("supply_c", supply_c), _table_temperature("return_c", return_c)
    if tr <= ts:
        raise ValueError(f"return_c must be above supply_c, got {ts!r} and {tr!r}")
    positive("chiller_capacity_kw", chiller_capacity_kw)
    positive("pump_capacity_m3_s", pump_capacity_m3_s)
    positive("velocity_limit_m_s", velocity_limit_m_s)
    head_fixed = non_negative("fixed_head_m", fixed_head_m)
    eta = in_range("pump_efficiency", pump_efficiency, 0.0, 1.0, low_inclusive=False)
    if not isinstance(candidate_bores_m, (list, tuple)):
        raise ValueError("candidate_bores_m must be a list or tuple of bores in m")
    water = water_properties((ts + tr) / 2.0)
    flow = coolant_flow(load_kw * 1000.0, ts, tr, water["cp_j_kgk"], water["density_kg_m3"])
    q = flow.volume_flow_m3_s
    warnings: list[str] = []
    if delta_t_range_k is not None:
        if not isinstance(delta_t_range_k, (list, tuple)) or len(delta_t_range_k) != 2:
            raise ValueError("delta_t_range_k must be (low, high) in K")
        lo, hi = (positive(f"delta_t_range_k[{i}]", x) for i, x in enumerate(delta_t_range_k))
        if lo > hi:
            raise ValueError(f"delta_t_range_k low must not exceed high, got {lo!r} and {hi!r}")
        # Compare the stated decimal temperatures at inclusive range limits.
        dt = float(Decimal(str(tr)) - Decimal(str(ts)))
        if not lo <= dt <= hi:
            # Extra digits distinguish a shortfall that rounds to the limit.
            fmt = "" if round(dt, 3) in (round(lo, 3), round(hi, 3)) else ".3f"
            warnings.append(f"delta T {dt:{fmt}} K is outside the stated range "
                            f"{lo:{fmt}} to {hi:{fmt}} K")
    chillers = plant_count(load_kw, chiller_capacity_kw, redundancy)
    pump_mode = redundancy if pump_redundancy is None else _redundancy("pump_redundancy", pump_redundancy)
    pumps = plant_count(q, pump_capacity_m3_s, pump_mode)
    main_r = _pipe_loss("main", main, q, candidate_bores_m, velocity_limit_m_s, water)
    branch_r = None
    if branch is not None:
        if not isinstance(branch, dict):
            raise ValueError("branch must be a mapping")
        frac = in_range("branch.flow_fraction", branch.get("flow_fraction"), 0.0, 1.0,
                        low_inclusive=False)
        spec = {k: v for k, v in branch.items() if k != "flow_fraction"}
        branch_r = _pipe_loss("branch", spec, q * frac, candidate_bores_m, velocity_limit_m_s, water)
    legs = [r for r in (main_r, branch_r) if r is not None]
    loss_references = []
    for name, spec, r in (("main", main, main_r), ("branch", branch, branch_r)):
        if r is None:
            continue
        if r["status"] != "sized":
            warnings.append(r["gap"])
            continue
        if "friction_factor" in spec:
            method = f"fixed f = {r['friction_factor']}"
        else:
            method = "64/Re" if r["reynolds"] < 2300.0 else "Colebrook-White"
        loss_references.append(f"{name} Darcy-Weisbach with {method} and minor losses "
                               "(process_piping.hydraulics.pipe_head_loss)")
        if 2300.0 <= r["reynolds"] < 4000.0:
            warnings.append(f"{name} Re {r['reynolds']:.0f} is transitional. Used {method}.")
    if all(r["status"] == "sized" for r in legs):
        head = sum(r["head_loss_m"] for r in legs) + head_fixed
        power = pump_power(q, head, water["density_kg_m3"], eta)
        pump_r: dict[str, Any] = {"status": "evaluated", "hydraulic_power_w": power.hydraulic_power_w,
                                  "shaft_power_w": power.shaft_power_w}
    else:
        head = None
        pump_r = {"status": "not established", "gap": "a pipe could not be sized"}
    return {
        "tool": "chilled_water_plant_screen",
        "load_kw": load_kw,
        "water": {**water, "source": WATER_SOURCE},
        "flow": {"delta_t_k": flow.delta_t_k, "mass_flow_kg_s": flow.mass_flow_kg_s,
                 "volume_flow_l_s": q * 1000.0, "volume_flow_gpm": q / US_GALLON_M3 * 60.0},
        "chillers": chillers,
        "pumps": pumps,
        "main": main_r,
        "branch": branch_r,
        "pump_head_m": head,
        "pump_power": pump_r,
        "warnings": warnings,
        "references": [
            WATER_SOURCE,
            FLOW_CHECK,
            HYDRAULICS_CHECK,
            "energy balance Q = m cp dT (thermal.liquid_cooling.coolant_flow)",
            *loss_references,
            "pump power rho g Q H / eta (thermal.liquid_cooling.pump_power)",
        ],
        "not_established": [
            "glycol mixture properties", "velocity limit basis (caller value)",
            "equipment pressure drops (caller fixed head)",
            "published comparison for plant counts",
        ],
    }
