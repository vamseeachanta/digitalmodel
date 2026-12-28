# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Durable workflow: lifting lug / padeye strength screening.

``design.standard`` selects the check, and the result is labelled with it:

- ``AISC ASD`` (default): the three allowable-stress checks below.
- ``DNVGL-ST-N001`` and ``DNV 2.7-3``: the code's own load factors, limits and
  formulas, in :mod:`digitalmodel.lifting_lug.code_checks`.

The AISC check covers three failure modes of a circular padeye:

- Pin-hole bearing:        sigma_b = P / (d_pin * t) <= 0.90 * Fy
- Net-section tension:     sigma_t = P / A_eff       <= 0.45 * Fy (1989 D3)
- Shear tear-out to edge:  tau     = P / A           <= 0.40 * Fy

where t = main-plate thickness + 2 * cheek-plate thickness (total thickness at
the hole), A = 2 * (t_main * (R - r) + 2 * t_cheek * (R_cheek - r)) counts each
plate over its own radius (#6865), R = main-plate outer radius (hole centre to
loaded edge), R_cheek = cheek-plate radius (R if not given), r = hole radius,
and P = static sling load x dynamic amplification x skew factor x consequence
factor. AISC gives no lifting factors, so all of them are inputs.
The consequence factor is required: DNVGL-ST-N001 (2016) Table 16-5 gives 1.30
for lift points, and leaving it out can turn a fail into a pass (#5102).
"""

from __future__ import annotations

import json
import math
from dataclasses import asdict, dataclass
from pathlib import Path
from typing import Any

from digitalmodel.lifting_lug.code_checks import (
    DNV_273,
    G_M_S2,
    N001,
    NOT_CHECKED,
    LoadFactor,
    Padeye,
    dnv_273_checks,
    dnv_273_load_factors,
    n001_checks,
    n001_load_factors,
)
from digitalmodel.lifting_lug.mechanics import plate_demands_mpa
from digitalmodel.orcaflex.installation_analysis import _SKL_BY_LEG_COUNT, _SKL_REFERENCE
from digitalmodel.common.limits import within_limit
from digitalmodel.common.output_paths import output_paths
from digitalmodel.common import validate as _v

# AISC allowable-stress factors on yield.
BEARING_FACTOR = 0.90
TENSION_FACTOR = 0.45
SHEAR_FACTOR = 0.40
AISC = "AISC ASD"


@dataclass
class LugCheck:
    name: str
    demand_mpa: float
    allowable_mpa: float
    utilization: float
    passes: bool


def design_load_kn(
    static_load_kn: float,
    dynamic_amplification: float,
    skew_factor: float,
    consequence_factor: float,
) -> float:
    """Factored sling load P = static * DAF * skew * consequence."""
    static_load_kn = _v.positive("static_load_kN", static_load_kn)
    dynamic_amplification = _v.finite("dynamic_amplification_factor", dynamic_amplification)
    skew_factor = _v.finite("skew_load_factor", skew_factor)
    consequence_factor = _v.finite("consequence_factor", consequence_factor)
    if dynamic_amplification < 1.0:
        raise ValueError("dynamic_amplification_factor must be >= 1.0")
    if skew_factor < 1.0:
        raise ValueError("skew_load_factor must be >= 1.0")
    if consequence_factor < 1.0:
        raise ValueError("consequence_factor must be finite and >= 1.0")
    return static_load_kn * dynamic_amplification * skew_factor * consequence_factor


def lug_checks(
    design_load_kn: float,
    total_thickness_mm: float,
    pin_diameter_mm: float,
    hole_diameter_mm: float,
    outer_radius_mm: float,
    yield_strength_mpa: float,
    *,
    cheek_thickness_mm: float = 0.0,
    cheek_radius_mm: float | None = None,
) -> list[LugCheck]:
    """Bearing, net-tension and shear-tear-out checks for a circular padeye.

    ``total_thickness_mm`` is the main plate plus both cheek plates and
    ``cheek_thickness_mm`` one cheek plate. Net tension and tear-out count each
    plate over its own radius. AISC ASD (1989) D3 caps each net ligament at
    the smaller of four plate thicknesses and 0.8 hole diameters.
    ``cheek_radius_mm=None`` means the cheeks reach ``outer_radius_mm``.
    Accepted: real finite numbers (NumPy too), load >= 0 kN, every length and the
    yield > 0, cheek thickness >= 0 leaving a main plate, and r < cheek radius <=
    R. Booleans, NaN, inf, text, complex, time values and None are refused.
    """
    load = _v.non_negative("design_load_kn", design_load_kn)
    thickness = _v.positive("total_thickness_mm", total_thickness_mm)
    pin = _v.positive("pin_diameter_mm", pin_diameter_mm)
    hole = _v.positive("hole_diameter_mm", hole_diameter_mm)
    radius = _v.positive("outer_radius_mm", outer_radius_mm)
    fy = _v.positive("yield_strength_mpa", yield_strength_mpa)
    cheek_t = _v.non_negative("cheek_thickness_mm", cheek_thickness_mm)
    cheek_r = radius if cheek_radius_mm is None else _v.positive("cheek_radius_mm", cheek_radius_mm)
    if hole < pin:
        raise ValueError("hole_diameter_mm must be >= pin_diameter_mm")
    if radius - hole / 2.0 <= 0.0:
        raise ValueError("outer_radius_mm must exceed the hole radius (positive ligament)")
    if thickness - 2.0 * cheek_t <= 0.0:
        raise ValueError("cheek_thickness_mm must leave a main plate: 2 x cheek < total")
    if cheek_t > 0.0 and not hole / 2.0 < cheek_r <= radius:
        raise ValueError("cheek_radius_mm must exceed the hole radius and not exceed outer_radius_mm")
    # Circular outline: width is two radii and centre-to-edge distance is R.
    demands = plate_demands_mpa(load, thickness, pin, hole, 2.0 * radius, radius)
    main_t, r = thickness - 2.0 * cheek_t, hole / 2.0
    layers = ((main_t, radius), (cheek_t, cheek_r), (cheek_t, cheek_r))
    effective = 2 * sum(t * min(rad - r, 4 * t, 0.8 * hole) for t, rad in layers)
    net = 1000.0 * load / effective
    tearout = demands.shear_tearout
    if cheek_t > 0.0 and cheek_r != radius:
        tearout = 1000.0 * load / (2 * sum(t * (rad - r) for t, rad in layers))
    return [
        _check("pin_bearing", demands.pin_bearing, BEARING_FACTOR * fy),
        _check("net_tension", net, TENSION_FACTOR * fy),
        _check("shear_tearout", tearout, SHEAR_FACTOR * fy),
    ]


def _check(name: str, demand: float, allowable: float) -> LugCheck:
    utilization = demand / allowable
    return LugCheck(
        name=name,
        demand_mpa=demand,
        allowable_mpa=allowable,
        utilization=utilization,
        passes=within_limit(utilization, 1.0),
    )


def router(cfg: dict) -> dict:
    settings = cfg.get("lifting_lug") or {}
    standard = (settings.get("design") or {}).get("standard", AISC)
    runs = {AISC: _run_aisc, N001: _run_n001, DNV_273: _run_dnv_273}
    if standard not in runs:
        raise ValueError("design.standard must be one of " + ", ".join(runs))
    payload = {**settings, **runs[standard](settings["lug"], settings["load"])}
    governing = max(payload["checks"], key=lambda check: check["utilization"])
    payload["governing_check"] = governing["name"]
    payload["governing_utilization"] = governing["utilization"]
    payload["summary_json"] = str(
        _write_summary(cfg, settings.get("outputs", {}), payload)
    )
    cfg["lifting_lug"] = payload
    cfg["screening_status"] = payload["screening_status"]
    return cfg


def _run_aisc(lug: dict[str, Any], load: dict[str, Any]) -> dict[str, Any]:
    if "skew_load_factor" not in load:
        raise ValueError("skew_load_factor is required; no implicit skew allowance")
    entered_skl = _v.finite("skew_load_factor", load["skew_load_factor"])
    if entered_skl < 1.0:
        raise ValueError("skew_load_factor must be finite and >= 1.0")
    legs = load.get("num_slings")
    if legs is not None and (type(legs) is not int or legs not in (1, 2, 3, 4)):
        raise ValueError("num_slings must be an integer from 1 to 4")
    # DNVGL-ST-E273 (April 2016), §3.5.5: SKL >=1.1 for 2/3 legs,
    # >=1.33 for four matched legs. P = P_static * DAF * governing SKL.
    minimum = _SKL_BY_LEG_COUNT.get(legs, 1.0)
    below_minimum = entered_skl < minimum
    governing_skl = max(entered_skl, minimum)
    if load.get("consequence_factor") is None:
        raise ValueError(
            "consequence_factor is required; DNVGL-ST-N001 (2016) Table 16-5 gives "
            "1.30 for lift points. Enter 1.0 only if static_load_kN already includes it"
        )
    consequence = _v.finite("consequence_factor", load["consequence_factor"])
    warnings = []
    if "dynamic_amplification_factor" not in load:
        warnings.append("dynamic_amplification_factor not given: 1.0 used, no dynamic allowance")
    if consequence == 1.0:
        warnings.append("consequence_factor is 1.0: no allowance for failure of the lift point")
    dynamic = load.get("dynamic_amplification_factor", 1.0)
    p_design = design_load_kn(
        static_load_kn=load["static_load_kN"],
        dynamic_amplification=dynamic,
        skew_factor=governing_skl,
        consequence_factor=consequence,
    )
    cheek_t = _v.non_negative("cheek_plate_thickness_mm", lug.get("cheek_plate_thickness_mm", 0.0))
    total_thickness = _v.positive("plate_thickness_mm", lug["plate_thickness_mm"]) + 2.0 * cheek_t
    if cheek_t > 0.0 and lug.get("cheek_plate_radius_mm") is None:
        warnings.append("cheek_plate_radius_mm not given: cheek plates counted at outer_radius_mm")
    checks = lug_checks(
        design_load_kn=p_design,
        total_thickness_mm=total_thickness,
        pin_diameter_mm=lug["pin_diameter_mm"],
        hole_diameter_mm=lug["hole_diameter_mm"],
        outer_radius_mm=lug["outer_radius_mm"],
        yield_strength_mpa=lug["yield_strength_mpa"],
        cheek_thickness_mm=cheek_t,
        cheek_radius_mm=lug.get("cheek_plate_radius_mm"),
    )

    return {
        "standard": "AISC ASD (1989), D3 pin-connected net tension, load factors as entered",
        "load_factors": _factor_rows([
            LoadFactor("dynamic", dynamic, "input" if
                       load.get("dynamic_amplification_factor") is not None else "not given"),
            LoadFactor("skew", governing_skl, "input, or the leg-count minimum if higher"),
            LoadFactor("consequence", consequence, "input"),
        ]),
        "warnings": warnings,
        "not_checked": list(NOT_CHECKED),
        "design_load_kN": p_design,
        "skew_load_factor_input": entered_skl,
        "skew_load_factor": governing_skl,
        "skew_load_factor_minimum": minimum,
        "skew_load_factor_below_minimum": below_minimum,
        "skew_load_factor_minimum_source": (_SKL_REFERENCE if legs in _SKL_BY_LEG_COUNT
                                            else "No tabulated leg-count minimum; explicit factor required"),
        "total_thickness_mm": total_thickness,
        "checks": [asdict(c) for c in checks],
        "screening_status": "pass" if all(c.passes for c in checks) and not below_minimum else "fail",
    }


def _run_n001(lug: dict[str, Any], load: dict[str, Any]) -> dict[str, Any]:
    _refuse(load, N001, {
        "dynamic_amplification_factor": "the 1.3 load factor goes with the Table 16-1 "
        "factor; an analysed factor needs the ULS-a and ULS-b cases, which are not run",
        "consequence_factor": "1.30 is applied from Table 16-5",
    })
    factors = n001_load_factors(
        _need(load, "static_hook_load_t"), _need(load, "location", str),
        _need(load, "skew_load_factor"),
    )
    design_load = _need(load, "static_load_kN") * math.prod(f.value for f in factors)
    checks = n001_checks(_padeye(lug), design_load, _need(lug, "padeye_use", str))
    return _code_result("DNVGL-ST-N001 (2016-06), LRFD, 16.8 and Appendix P.2",
                        factors, design_load, checks)


def _run_dnv_273(lug: dict[str, Any], load: dict[str, Any]) -> dict[str, Any]:
    _refuse(load, DNV_273, {
        "static_load_kN": "the load is worked from gross_mass_t",
        "dynamic_amplification_factor": "it is inside the Table 3-4 design factor",
        "consequence_factor": "3.5.4 has its own lift point factor",
    })
    mass_t = _need(load, "gross_mass_t")
    factors = dnv_273_load_factors(
        mass_t, _need(load, "operational_class", str), load.get("num_slings", 1),
        load.get("skew_load_factor"), load.get("most_loaded_share"),
        load.get("sling_angle_deg"),
    )
    design_load = mass_t * G_M_S2 * math.prod(f.value for f in factors)
    return _code_result("DNV 2.7-3 (2011-05), 3.5 and Appendix A", factors, design_load,
                        dnv_273_checks(_padeye(lug), design_load))


def _code_result(standard: str, factors: list[LoadFactor], design_load: float,
                 checks: list[dict[str, Any]]) -> dict[str, Any]:
    return {
        "standard": standard,
        "load_factors": _factor_rows(factors),
        "warnings": [],
        "not_checked": list(NOT_CHECKED),
        "design_load_kN": design_load,
        "checks": checks,
        "screening_status": "pass" if all(check["passes"] for check in checks) else "fail",
    }


def _factor_rows(factors: list[LoadFactor]) -> list[dict[str, Any]]:
    return [asdict(factor) for factor in factors]


def _padeye(lug: dict[str, Any]) -> Padeye:
    cheek_radius = lug.get("cheek_plate_radius_mm")
    return Padeye(
        plate_thickness_mm=_need(lug, "plate_thickness_mm"),
        pin_diameter_mm=_need(lug, "pin_diameter_mm"),
        hole_diameter_mm=_need(lug, "hole_diameter_mm"),
        outer_radius_mm=_need(lug, "outer_radius_mm"),
        yield_strength_mpa=_need(lug, "yield_strength_mpa"),
        cheek_thickness_mm=float(lug.get("cheek_plate_thickness_mm", 0.0)),
        cheek_radius_mm=None if cheek_radius is None else float(cheek_radius),
    )


def _need(source: dict[str, Any], name: str, kind: type = float) -> Any:
    if source.get(name) is None or isinstance(source[name], bool):
        raise ValueError(f"{name} is required")
    return kind(source[name])


def _refuse(load: dict[str, Any], standard: str, reasons: dict[str, str]) -> None:
    for name, reason in reasons.items():
        if load.get(name) is not None:
            raise ValueError(f"{name} is not an input to {standard}: {reason}")


def _write_summary(cfg: dict, output_cfg: dict, payload: dict[str, Any]) -> Path:
    summary_path, _ = output_paths(cfg, output_cfg, "results/lifting_lug", "lifting_lug_summary.json")
    summary_path.parent.mkdir(parents=True, exist_ok=True)
    summary_path.write_text(json.dumps(payload, indent=2), encoding="utf-8")
    return summary_path
