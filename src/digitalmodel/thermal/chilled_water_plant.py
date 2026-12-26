"""Chilled-water plant and loop sizing screen for a data-center hall (#8043).

A reviewer's hand check of a consultant's chilled-water numbers, part of #8042.
SI units: heat in kW, temperature in degC, flow in m3/s (also L/s and US gpm),
length and head in m, power in W.

* Load to flow: m = Q / (cp dT) and V = m / rho, by ``thermal.liquid_cooling.
  coolant_flow``. Water properties are the NIST Chemistry WebBook, SRD 69,
  "Thermophysical Properties of Fluid Systems", water (C7732185), isobar
  0.101325 MPa, 5 to 15 degC in 1 degC steps (IAPWS-95 density and cp, IAPWS
  2008 viscosity), retrieved 26 Dec 2026. Between rows the properties are
  linear in temperature; they are evaluated at the mean of supply and return.
  Glycol mixtures are not tabulated here: their properties are not established
  and a caller with a glycol loop should not use this screen.
* Plant count: n = ceil(load / unit capacity) units carry the design day;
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
  ``thermal.liquid_cooling.pump_power``.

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
from numbers import Real
from typing import Any, Sequence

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
REDUNDANCY = ("N", "N+1", "2N")


def _real(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    try:
        x = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be finite, got an integer too large for a float") from None
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return x


def _positive(name: str, value: Any) -> float:
    x = _real(name, value)
    if x <= 0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return x


def water_properties(temperature_c: float) -> dict[str, float]:
    """Water density, cp and viscosity at ``temperature_c`` (5 to 15 degC) from the NIST rows."""
    t = _real("temperature_c", temperature_c)
    rows = NIST_WATER_ISOBAR_0101325_MPA
    if not rows[0][0] <= t <= rows[-1][0]:
        raise ValueError(f"temperature_c must be within the tabulated 5 to 15 degC, got {t!r}")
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


def plant_count(load: float, unit_capacity: float, redundancy: str) -> dict[str, Any]:
    """Units that carry ``load`` and the installed count for N, N+1 or 2N (same units)."""
    q = _positive("load", load)
    u = _positive("unit_capacity", unit_capacity)
    if redundancy not in REDUNDANCY:
        raise ValueError(f"redundancy must be one of {REDUNDANCY}, got {redundancy!r}")
    ratio = q / u
    n = max(1, round(ratio)) if math.isclose(ratio, round(ratio), rel_tol=1e-12) else math.ceil(ratio)
    installed = {"N": n, "N+1": n + 1, "2N": 2 * n}[redundancy]
    return {"redundancy": redundancy, "required": n, "installed": installed,
            "installed_capacity": installed * u, "spare_capacity": installed * u - q,
            "spare_capacity_one_unit_out": (installed - 1) * u - q}


def select_bore(flow_m3_s: float, candidate_bores_m: Sequence[float],
                velocity_limit_m_s: float) -> dict[str, Any]:
    """Smallest candidate internal bore whose mean velocity is at or below the limit."""
    q = _positive("flow_m3_s", flow_m3_s)
    limit = _positive("velocity_limit_m_s", velocity_limit_m_s)
    if not isinstance(candidate_bores_m, (list, tuple)) or not candidate_bores_m:
        raise ValueError("candidate_bores_m must be a non-empty list or tuple of bores in m")
    bores = sorted(_positive(f"candidate_bores_m[{i}]", d) for i, d in enumerate(candidate_bores_m))
    for d in bores:
        v = q / (math.pi * d * d / 4.0)
        if v <= limit:
            return {"status": "sized", "bore_m": d, "velocity_m_s": v}
    v = q / (math.pi * bores[-1] ** 2 / 4.0)
    return {"status": "not established", "bore_m": None, "velocity_m_s": None,
            "gap": (f"no candidate bore keeps {q:.6g} m3/s at or below {limit:.3f} m/s "
                    f"(largest {bores[-1]:.3f} m gives {v:.3f} m/s)")}


def _pipe_loss(name: str, spec: Any, flow: float, bores, limit, water) -> dict[str, Any]:
    if not isinstance(spec, dict):
        raise ValueError(f"{name} must be a mapping")
    if "length_m" not in spec or ("roughness_m" not in spec) == ("friction_factor" not in spec):
        raise ValueError(f"{name} needs length_m and one of roughness_m or friction_factor")
    pick = select_bore(flow, bores, limit)
    if pick["status"] != "sized":
        return {**pick, "flow_m3_s": flow, "head_loss_m": None}
    pipe = Pipe("supply", "return", spec["length_m"], pick["bore_m"],
                spec.get("roughness_m", 0.0), spec.get("minor_loss_k", 0.0),
                spec.get("friction_factor"), name=name)
    # The bulk modulus is not used by the head loss and is not tabulated here.
    fluid = Fluid(water["density_kg_m3"], math.nan, water["kinematic_viscosity_m2_s"])
    loss = pipe_head_loss(pipe, flow, fluid=fluid)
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
    ``length_m`` is the supply plus return length. ``pump_redundancy``
    defaults to ``redundancy``. Shaped for the Deckhand tool
    ``chilled_water_plant_screen``.
    """
    it = _positive("it_load_kw", it_load_kw)
    non_it = _real("non_it_load_kw", non_it_load_kw)
    if non_it < 0:
        raise ValueError(f"non_it_load_kw must be >= 0, got {non_it_load_kw!r}")
    load_kw = it + non_it
    ts, tr = _real("supply_c", supply_c), _real("return_c", return_c)
    if tr <= ts:
        raise ValueError(f"return_c must be above supply_c, got {ts!r} and {tr!r}")
    _positive("chiller_capacity_kw", chiller_capacity_kw)
    head_fixed = _real("fixed_head_m", fixed_head_m)
    if head_fixed < 0:
        raise ValueError(f"fixed_head_m must be >= 0, got {fixed_head_m!r}")
    eta = _positive("pump_efficiency", pump_efficiency)
    if eta > 1:
        raise ValueError(f"pump_efficiency must be at most 1, got {pump_efficiency!r}")
    if not isinstance(candidate_bores_m, (list, tuple)):
        raise ValueError("candidate_bores_m must be a list or tuple of bores in m")
    water = water_properties((ts + tr) / 2.0)
    flow = coolant_flow(load_kw * 1000.0, ts, tr, water["cp_j_kgk"], water["density_kg_m3"])
    q = flow.volume_flow_m3_s
    warnings: list[str] = []
    if delta_t_range_k is not None:
        if not isinstance(delta_t_range_k, (list, tuple)) or len(delta_t_range_k) != 2:
            raise ValueError("delta_t_range_k must be (low, high) in K")
        lo, hi = (_real("delta_t_range_k", x) for x in delta_t_range_k)
        if not lo <= flow.delta_t_k <= hi:
            warnings.append(f"delta T {flow.delta_t_k:.3f} K is outside the stated range "
                            f"{lo:.3f} to {hi:.3f} K")
    chillers = plant_count(load_kw, chiller_capacity_kw, redundancy)
    pumps = plant_count(q, pump_capacity_m3_s, pump_redundancy or redundancy)
    main_r = _pipe_loss("main", main, q, candidate_bores_m, velocity_limit_m_s, water)
    branch_r = None
    if branch is not None:
        if not isinstance(branch, dict):
            raise ValueError("branch must be a mapping")
        frac = _positive("branch.flow_fraction", branch.get("flow_fraction"))
        if frac > 1:
            raise ValueError(f"branch.flow_fraction must be at most 1, got {frac!r}")
        spec = {k: v for k, v in branch.items() if k != "flow_fraction"}
        branch_r = _pipe_loss("branch", spec, q * frac, candidate_bores_m, velocity_limit_m_s, water)
    legs = [r for r in (main_r, branch_r) if r is not None]
    for r in legs:
        if r["status"] != "sized":
            warnings.append(r["gap"])
        elif 2300.0 <= r["reynolds"] < 4000.0:
            warnings.append(f"Re {r['reynolds']:.0f} is transitional; the turbulent correlation was used")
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
            "energy balance Q = m cp dT (thermal.liquid_cooling.coolant_flow)",
            "Darcy-Weisbach with Colebrook-White and minor losses "
            "(process_piping.hydraulics.pipe_head_loss)",
            "pump power rho g Q H / eta (thermal.liquid_cooling.pump_power)",
        ],
        "not_established": [
            "glycol mixture properties", "velocity limit basis (caller value)",
            "equipment pressure drops (caller fixed head)", "comparison with a published "
            "hydronic worked example",
        ],
    }
