"""API RP 2A-WSD tubular member checks for the plan-appraisal runner (#5945).

:func:`digitalmodel.code_checks.plan_appraisal.run_appraisal` hands a packet
with ``"code": "API-RP-2A-WSD"`` to :func:`run_member_appraisal`. It recomputes
the unity checks of :func:`digitalmodel.structural.jacket_topside.member_checks.member_checks`
and compares them with the submitted ratios. The result has the same keys as
``run_appraisal``, so ``appraisal_markdown`` renders it.

Packet (US customary: in, ksi); unknown keys are rejected::

    {"code": "API-RP-2A-WSD",
     "member": {"diameter", "t", "Fy", optional "E" (default 29000),
                optional "effective_length" (kL, default 0)},
     "load_cases": [{"name", "fa", "fb" (applied stresses, >= 0),
                     optional "axial": "compression" (default) or "tension",
                     optional "Cm" (default 0.85), "hydrostatic_pressure",
                     "unstiffened_length", "sf_axial_compression",
                     "one_third_increase" (a bool),
                     optional "submitted": {check_name: ratio}}],
     optional "tolerance": relative discrepancy limit, default 0.01}

Accepted domain: real, finite scalars (Python or NumPy). Diameter, t, Fy, E,
unstiffened_length, sf_axial_compression and tolerance are positive; the
other numbers are non-negative. Booleans, None, NaN, text, complex, dates and
masked values are refused. Allowable stresses carry the code's safety factors,
so each row's factor is 1. A check without its input (no hydrostatic_pressure,
or no sf_axial_compression where Sec. 3.3.4 applies) has no utilisation, and
the result's ``passes`` and ``code_pass`` are then None unless a check fails.
``submission_agrees`` is None only when no ratio was submitted; a ratio
exactly at the tolerance agrees (judged with ``common.limits.within_limit``).
``one_third_increase`` changes only the hydrostatic checks.
"""

from __future__ import annotations

from typing import Any

import numpy as np

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.structural.jacket_topside.member_checks import (
    NOT_EVALUATED,
    MemberLoads,
    TubularSection,
    member_checks,
)

MEMBER_CODES = ("API-RP-2A-WSD",)
BASIS = "WSD allowable-stress check"
_EDITION = "API RP 2A-WSD, 21st edition"
_REFERENCES = {
    "axial_tension": "Sec. 3.2.1", "axial_compression": "Sec. 3.2.2",
    "bending": "Sec. 3.2.3", "combined": "Sec. 3.3.1 (3.3.2 in tension)",
    "hydrostatic_collapse": "Sec. 3.2.5", "axial_pressure": "Sec. 3.3.3 / 3.3.4",
}  # fmt: skip
_INTERACTIONS = ("combined", "axial_pressure")
_PACKET_KEYS = {"code", "member", "load_cases", "tolerance"}
_MEMBER_KEYS = {"diameter", "t", "Fy", "E", "effective_length"}
_CASE_KEYS = {"name", "fa", "fb", "axial", "Cm", "hydrostatic_pressure",
              "unstiffened_length", "sf_axial_compression", "one_third_increase",
              "submitted"}  # fmt: skip
_OPTIONAL = {"Cm": validate.non_negative, "hydrostatic_pressure": validate.non_negative,
             "unstiffened_length": validate.positive,
             "sf_axial_compression": validate.positive}  # fmt: skip


def _mapping(block: Any, allowed: set, where: str) -> dict:
    if not isinstance(block, dict):
        raise ValueError(f"{where} must be a mapping, got {block!r}")
    unknown = sorted(str(k) for k in block if k not in allowed)
    if unknown:
        raise ValueError(
            f"{where} has unknown keys {unknown}; allowed: {sorted(allowed)}"
        )
    return block


def _required(block: dict, key: str, where: str, check) -> float:
    if key not in block:
        raise ValueError(f"{where} is missing required field {key!r}")
    return check(f"{where}.{key}", block[key])


def _case(case: Any, index: int) -> tuple[str, MemberLoads, dict]:
    name = case.get("name", f"case_{index + 1}") if isinstance(case, dict) else None
    if not isinstance(name, str):
        raise ValueError(f"load_cases[{index}] must be a mapping with a text name")
    _mapping(case, _CASE_KEYS, name)
    axial = case.get("axial", "compression")
    if axial not in ("compression", "tension"):
        raise ValueError(
            f"{name}.axial must be 'compression' or 'tension', got {axial!r}"
        )
    third = case.get("one_third_increase", False)
    if not isinstance(third, (bool, np.bool_)):
        raise TypeError(f"{name}.one_third_increase must be a bool, got {third!r}")
    extra = {
        k: check(f"{name}.{k}", case[k]) for k, check in _OPTIONAL.items() if k in case
    }
    loads = MemberLoads(
        fa=_required(case, "fa", name, validate.non_negative),
        fb=_required(case, "fb", name, validate.non_negative),
        is_tension=axial == "tension", one_third_increase=bool(third), **extra,
    )  # fmt: skip
    other_axial = "axial_compression" if loads.is_tension else "axial_tension"
    checks = set(_REFERENCES) - {other_axial}
    submitted = _mapping(case.get("submitted", {}), checks, f"{name}.submitted")
    return name, loads, {k: validate.non_negative(f"{name}.submitted.{k}", v)
                         for k, v in submitted.items()}  # fmt: skip


def _row(name: str, check: str, result, declared: float | None, tol: float) -> dict:
    uc = None if result.status == NOT_EVALUATED else result.unity_check
    single = check not in _INTERACTIONS
    delta = discrepancy = None
    if declared is not None and uc is not None:
        # A ratio exactly at the tolerance agrees: both operands carry
        # decimal-input noise, so the wall is judged to 1e-9 relative.
        delta = declared - uc
        discrepancy = not within_limit(abs(delta), tol * max(uc, 1e-12))
    return dict(case=name, check=check,
                demand=result.applied_stress if single else None,
                capacity=result.allowable_stress if single else None,
                resistance_factor=1.0, basis=BASIS, utilization=uc,
                passes=None if uc is None else bool(result.passes),
                submitted=declared, delta=delta, discrepancy=discrepancy,
                reference=f"{_EDITION} {_REFERENCES[check]}")  # fmt: skip


def run_member_appraisal(packet: dict) -> dict[str, Any]:
    """Recompute API RP 2A-WSD member checks and compare them with submitted ratios."""
    _mapping(packet, _PACKET_KEYS, "packet")
    code = packet.get("code")
    code = code.strip().upper() if isinstance(code, str) else code
    if code not in MEMBER_CODES:
        raise ValueError(
            f"code must be one of {MEMBER_CODES}, got {packet.get('code')!r}"
        )
    member = _mapping(packet.get("member"), _MEMBER_KEYS, "member")
    section = TubularSection(
        outer_diameter=_required(member, "diameter", "member", validate.positive),
        wall_thickness=_required(member, "t", "member", validate.positive),
        yield_strength=_required(member, "Fy", "member", validate.positive),
        elastic_modulus=validate.positive("member.E", member.get("E", 29_000.0)),
        effective_length=validate.non_negative(
            "member.effective_length", member.get("effective_length", 0.0)),
    )  # fmt: skip
    tolerance = validate.positive("tolerance", packet.get("tolerance", 0.01))
    cases = packet.get("load_cases")
    if not isinstance(cases, list) or not cases:
        raise ValueError("load_cases must be a non-empty list")
    parsed = [_case(case, i) for i, case in enumerate(cases)]

    rows = []
    for name, loads, submitted in parsed:
        results = member_checks(section, loads)
        results.pop("governing")
        rows += [
            _row(name, k, r, submitted.get(k), tolerance) for k, r in results.items()
        ]

    evaluated = [r for r in rows if r["utilization"] is not None]
    governing = max(evaluated, key=lambda r: r["utilization"])
    if any(not r["passes"] for r in evaluated):
        passes = False
    else:
        passes = True if len(evaluated) == len(rows) else None
    submitted = [r for r in rows if r["submitted"] is not None]
    discrepancies = sum(1 for r in submitted if r["discrepancy"])
    # None only when nothing was submitted, as on the F101 path; the report
    # reads a submitted ratio on an unevaluated check as "not determined".
    agrees = (discrepancies == 0) if submitted else None
    return {
        "code": code,
        "checks": rows,
        "governing": {k: governing[k] for k in ("case", "check", "utilization")},
        "passes": passes,
        "basis": BASIS,
        "code_pass": passes,
        "submitted_checks": len(submitted),
        "discrepancies": discrepancies,
        "submission_agrees": agrees,
        "tolerance": tolerance,
        "calculation_basis": {
            "code_requested": code,
            "equations": "structural.jacket_topside.member_checks (API RP 2A-WSD)",
            "edition_references": _EDITION,
            "clauses_verified": False,
            "assumptions": {
                "E": section.elastic_modulus,
                "effective_length": section.effective_length,
            },
        },
    }
