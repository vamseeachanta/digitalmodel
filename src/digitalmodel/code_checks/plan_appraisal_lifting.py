"""DNVGL-ST-N001 lift-point (padeye) checks for the plan-appraisal runner (#5825).

:func:`digitalmodel.code_checks.plan_appraisal.run_appraisal` hands a packet
with ``"code": "DNVGL-ST-N001"`` to :func:`run_lifting_appraisal`. It recomputes
the in-air dynamic factor (Table 16-1), the design load and the padeye bearing
(P.2.7) and tear-out (P.2.8) checks of :mod:`digitalmodel.lifting_lug.code_checks`,
and compares them with the submitted ratios. The result has the keys of
``run_appraisal``, so ``appraisal_markdown`` renders it.

Packet (mm, MPa, kN, t); unknown keys are rejected::

    {"code": "DNVGL-ST-N001",
     "padeye": {"plate_thickness", "pin_diameter", "hole_diameter",
                "outer_radius", "yield_strength",
                "use": "single_lift" | "multiple_lifts" | "pin_rotates",
                optional "cheek_thickness" (one cheek, default 0),
                "cheek_radius" (required with cheeks)},
     "load_cases": [{"name", "static_load_kN" (static sling load on the padeye),
                     "static_hook_load_t" (for Table 16-1),
                     "location": "onshore" | "inshore" | "offshore",
                     "skew_load_factor" (>= 1),
                     optional "submitted": {check_name: ratio}}],
     optional "tolerance": relative discrepancy limit, default 0.01}

Design load = static load x DAF x skew x 1.30 (Table 16-5) x 1.30 (16.8.2.4).
Only the default DAF is taken; an analysed DAF needs the ULS-a and ULS-b
cases, which are not run, so a case-level ``dynamic_factor`` is refused.
Accepted domain: real, finite scalars (Python or NumPy). Lengths, yield, loads
and tolerance are positive, cheek thickness and ratios non-negative, skew at
least 1. Booleans, None, NaN, text, complex, dates, time values and masked
values are refused. The code also requires out-of-plane load, cheek-plate
weld and plate combined-stress checks, which are not run, so ``code_pass`` is
None unless a check fails (then False).
"""

from __future__ import annotations

from typing import Any

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.lifting_lug.code_checks import (
    N001_BETA,
    NOT_CHECKED,
    Padeye,
    n001_checks,
    n001_load_factors,
)

LIFTING_CODES = ("DNVGL-ST-N001",)
BASIS = "LRFD lift-point check (bearing and tear-out only)"
_LOCATIONS = ("onshore", "inshore", "offshore")
_PACKET_KEYS = {"code", "padeye", "load_cases", "tolerance"}
_PADEYE_KEYS = {"plate_thickness", "pin_diameter", "hole_diameter", "outer_radius",
                "yield_strength", "use", "cheek_thickness", "cheek_radius"}  # fmt: skip
_CASE_KEYS = {"name", "static_load_kN", "static_hook_load_t", "location",
              "skew_load_factor", "submitted"}  # fmt: skip
_CHECKS = {"pin_bearing", "shear_tearout"}


def _mapping(block: Any, allowed: set, where: str) -> dict:
    if not isinstance(block, dict):
        raise ValueError(f"{where} must be a mapping, got {block!r}")
    unknown = sorted(str(k) for k in block if k not in allowed)
    if unknown:
        raise ValueError(f"{where} has unknown keys {unknown}; allowed: {sorted(allowed)}")
    return block


def _required(block: dict, key: str, where: str, check=validate.positive) -> float:
    if key not in block:
        raise ValueError(f"{where} is missing required field {key!r}")
    return check(f"{where}.{key}", block[key])


def _choice(block: dict, key: str, where: str, options) -> str:
    value = block.get(key)
    if not isinstance(value, str) or value not in options:
        raise ValueError(f"{where}.{key} must be one of {tuple(options)}, got {value!r}")
    return value


def _padeye(block: Any) -> tuple[Padeye, str]:
    p = _mapping(block, _PADEYE_KEYS, "padeye")
    cheek_t = validate.non_negative("padeye.cheek_thickness", p.get("cheek_thickness", 0.0))
    radius = p.get("cheek_radius")
    if radius is not None or "cheek_radius" in p:
        radius = validate.positive("padeye.cheek_radius", radius)
    elif cheek_t > 0.0:
        raise ValueError("padeye.cheek_radius is required with cheek plates")
    dims = {k: _required(p, k, "padeye") for k in ("plate_thickness", "pin_diameter",
            "hole_diameter", "outer_radius", "yield_strength")}  # fmt: skip
    if cheek_t > 0 and radius <= dims["hole_diameter"] / 2:
        raise ValueError("padeye.cheek_radius must exceed the hole radius")
    if dims["pin_diameter"] > dims["hole_diameter"]:
        raise ValueError("padeye.pin_diameter must not exceed padeye.hole_diameter")
    use = _choice(p, "use", "padeye", N001_BETA)
    padeye = Padeye(**{f"{k}_mm": v for k, v in dims.items() if k != "yield_strength"},
                    yield_strength_mpa=dims["yield_strength"], cheek_thickness_mm=cheek_t,
                    cheek_radius_mm=radius)  # fmt: skip
    return padeye, use


def _case(case: Any, index: int) -> tuple[str, float, list, dict]:
    name = case.get("name", f"case_{index + 1}") if isinstance(case, dict) else None
    if not isinstance(name, str):
        raise ValueError(f"load_cases[{index}] must be a mapping with a text name")
    _mapping(case, _CASE_KEYS, name)
    static = _required(case, "static_load_kN", name)
    hook = _required(case, "static_hook_load_t", name)
    skew = _required(case, "skew_load_factor", name)
    if skew < 1.0:
        raise ValueError(f"{name}.skew_load_factor must be at least 1.0, got {skew!r}")
    factors = n001_load_factors(hook, _choice(case, "location", name, _LOCATIONS), skew)
    submitted = _mapping(case.get("submitted", {}), _CHECKS, f"{name}.submitted")
    return name, static, factors, {k: validate.non_negative(f"{name}.submitted.{k}", v)
                                   for k, v in submitted.items()}  # fmt: skip


def run_lifting_appraisal(packet: dict) -> dict[str, Any]:
    """Recompute DNVGL-ST-N001 padeye checks and compare them with submitted ratios."""
    _mapping(packet, _PACKET_KEYS, "packet")
    code = packet.get("code")
    code = code.strip().upper() if isinstance(code, str) else code
    if code not in LIFTING_CODES:
        raise ValueError(f"code must be one of {LIFTING_CODES}, got {packet.get('code')!r}")
    padeye, use = _padeye(packet.get("padeye"))
    tolerance = validate.positive("tolerance", packet.get("tolerance", 0.01))
    cases = packet.get("load_cases")
    if not isinstance(cases, list) or not cases:
        raise ValueError("load_cases must be a non-empty list")
    parsed = [_case(case, i) for i, case in enumerate(cases)]
    if len({name for name, *_ in parsed}) != len(parsed):
        raise ValueError("duplicate load case name after applying defaults")

    rows, load_factors, design_loads = [], {}, {}
    for name, static, factors, submitted in parsed:
        design = static
        for factor in factors:
            design *= factor.value
        load_factors[name] = {f.name: f.value for f in factors}
        design_loads[name] = design
        for check in n001_checks(padeye, design, use):
            uc, declared = check["utilization"], submitted.get(check["name"])
            delta = discrepancy = None
            if declared is not None:
                delta = declared - uc
                discrepancy = not within_limit(abs(delta), tolerance * max(uc, 1e-12))
            rows.append(dict(case=name, check=check["name"], demand=check["demand_mpa"],
                             capacity=check["allowable_mpa"], resistance_factor=1.0,
                             basis=BASIS, utilization=uc, passes=bool(check["passes"]),
                             submitted=declared, delta=delta, discrepancy=discrepancy,
                             reference=check["clause"] + " (clause not verified)"))  # fmt: skip

    governing = max(rows, key=lambda r: r["utilization"])
    passes = all(r["passes"] for r in rows)
    compared = [r for r in rows if r["submitted"] is not None]
    discrepancies = sum(1 for r in compared if r["discrepancy"])
    return {
        "code": code,
        "checks": rows,
        "governing": {k: governing[k] for k in ("case", "check", "utilization")},
        "passes": passes,
        "basis": BASIS,
        # The code's other lift-point checks are not run: a fail is a code fail,
        # a pass is not a code pass.
        "code_pass": None if passes else False,
        "submitted_checks": len(compared),
        "discrepancies": discrepancies,
        "submission_agrees": (discrepancies == 0) if compared else None,
        "tolerance": tolerance,
        "load_factors": load_factors,
        "design_load_kN": design_loads,
        "calculation_basis": {
            "code_requested": code,
            "equations": "lifting_lug.code_checks n001_load_factors and n001_checks",
            "edition_references": "DNVGL-ST-N001 (2016-06)",
            "clauses_verified": False,
            "not_checked": list(NOT_CHECKED),
            "assumptions": {"padeye_use": use,
                            "dynamic_factor": "Table 16-1 default, lift in air"},
        },
    }
