"""AISC 360 combined force checks (Chapter H1) for the plan-appraisal runner (#5825).

:func:`digitalmodel.code_checks.plan_appraisal.run_appraisal` hands a packet
with ``"code": "AISC-360"`` to :func:`run_aisc_appraisal`. It recomputes the
Section H1 interaction of axial force and flexure for a doubly or singly
symmetric member from the submitted available strengths. A singly symmetric
member is assumed to bend about a geometric axis. The runner compares
the results with the submitted ratios. The result has the keys of
``run_appraisal``, so ``appraisal_markdown`` renders it.

Packet (any consistent force and moment units); unknown keys are rejected::

    {"code": "AISC-360",
     "load_cases": [{optional "name", "Pr", "Pc", "Mrx", "Mcx",
                     optional "Mry" and "Mcy" (both or neither),
                     optional "axial": "compression" (default, H1.1) or
                     "tension" (H1.2),
                     optional "submitted": {check_name: ratio}}],
     optional "tolerance": relative discrepancy limit, default 0.01}

Supply a nonempty list of cases with unique, nonblank text names.
Omitted names default to case_1, case_2 and so on in input order.
Pc, Mcx and Mcy are available strengths (phi x nominal for LRFD, nominal /
Omega for ASD); Chapters E, D and F that give them are not recomputed. Each
row's factor is therefore 1. Combined (Eq. H1-1a when Pr/Pc >= 0.2, else
Eq. H1-1b): Pr/Pc + 8/9 (Mrx/Mcx + Mry/Mcy), or Pr/(2 Pc) + (Mrx/Mcx + Mry/Mcy).
A ratio Pr/Pc within 1e-9 relative of 0.2 takes Eq. H1-1a.
The edition (AISC 360-22) and the section and equation numbers are assumed;
they were not checked against the publisher's text (``clauses_verified`` False).
Accepted domain: real, finite scalars (Python or NumPy). Pc, Mcx, Mcy and
tolerance are positive; Pr, Mrx, Mry and ratios are non-negative magnitudes.
Booleans, None, NaN, text, complex, dates, time values and masked values are
refused. Nonfinite interactions are rejected. A check passes when its
utilisation is at most 1 (to 1e-9 relative).
``code_pass`` is False when a check fails and None otherwise, because the
available strengths are not recomputed.
"""

from __future__ import annotations

from typing import Any

from digitalmodel.code_checks.plan_appraisal_members import _mapping, _required
from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.structural.aisc_360_w_shape import EDITION, combined_interaction

AISC_CODES = ("AISC-360",)
BASIS = "available-strength interaction (Chapter H1)"
_PACKET_KEYS = {"code", "load_cases", "tolerance"}
_CASE_KEYS = {"name", "Pr", "Pc", "Mrx", "Mcx", "Mry", "Mcy", "axial", "submitted"}
_CHECKS = ("axial", "flexure_x", "flexure_y", "combined")


def _case(case: Any, index: int) -> tuple[str, dict, dict, str]:
    """Parse a load-case mapping at a nonnegative integer position."""
    position = validate.non_negative("index", index)
    if not position.is_integer():
        raise ValueError("index must be an integer")
    default = f"case_{int(position) + 1}"
    name = case.get("name", default) if isinstance(case, dict) else None
    if not isinstance(name, str) or not name.strip():
        raise ValueError(f"load_cases[{index}] must be a mapping with a text name")
    _mapping(case, _CASE_KEYS, name)
    axial = case.get("axial", "compression")
    if not isinstance(axial, str) or axial not in ("compression", "tension"):
        raise ValueError(
            f"{name}.axial must be 'compression' or 'tension', got {axial!r}"
        )
    if ("Mry" in case) != ("Mcy" in case):
        raise ValueError(f"{name} must give both Mry and Mcy, or neither")
    v = {k: _required(case, k, name, validate.non_negative) for k in ("Pr", "Mrx")}
    v |= {k: _required(case, k, name, validate.positive) for k in ("Pc", "Mcx")}
    if "Mry" in case:
        v["Mry"] = _required(case, "Mry", name, validate.non_negative)
        v["Mcy"] = _required(case, "Mcy", name, validate.positive)
    checks = set(_CHECKS) if "Mry" in case else set(_CHECKS) - {"flexure_y"}
    submitted = _mapping(case.get("submitted", {}), checks, f"{name}.submitted")
    declared = {k: validate.non_negative(f"{name}.submitted.{k}", r)
                for k, r in submitted.items()}  # fmt: skip
    return name, v, declared, axial


def _row(name, check, demand, capacity, uc, declared, tol, reference) -> dict:
    delta = discrepancy = None
    if declared is not None:
        delta = declared - uc
        discrepancy = not within_limit(abs(delta), tol * max(uc, 1e-12))
    return dict(case=name, check=check, demand=demand, capacity=capacity,
                resistance_factor=1.0, basis=BASIS, utilization=uc,
                passes=within_limit(uc, 1.0), submitted=declared, delta=delta,
                discrepancy=discrepancy,
                reference=f"{EDITION} {reference}")  # fmt: skip


def run_aisc_appraisal(packet: dict) -> dict[str, Any]:
    """Recompute AISC 360 Section H1 checks and compare them with submitted ratios."""
    _mapping(packet, _PACKET_KEYS, "packet")
    code = packet.get("code")
    code = code.strip().upper() if isinstance(code, str) else code
    if not isinstance(code, str) or code not in AISC_CODES:
        raise ValueError(f"code must be one of {AISC_CODES}, got {packet.get('code')!r}")
    tolerance = validate.positive("tolerance", packet.get("tolerance", 0.01))
    cases = packet.get("load_cases")
    if not isinstance(cases, list) or not cases:
        raise ValueError("load_cases must be a non-empty list")
    parsed = [_case(case, i) for i, case in enumerate(cases)]
    if len({case[0] for case in parsed}) != len(parsed):
        raise ValueError("duplicate load case name after applying defaults")

    rows = []
    for name, v, declared, axial in parsed:
        h1 = combined_interaction(**v)
        section = "H1.1" if axial == "compression" else "H1.2"
        parts = [("axial", v["Pr"], v["Pc"], f"Sec. {section} (Pr/Pc)"),
                 ("flexure_x", v["Mrx"], v["Mcx"], f"Sec. {section} (Mrx/Mcx)")]
        if "Mry" in v:
            parts.append(("flexure_y", v["Mry"], v["Mcy"], f"Sec. {section} (Mry/Mcy)"))
        for check, demand, capacity, ref in parts:
            rows.append(_row(name, check, demand, capacity, demand / capacity,
                             declared.get(check), tolerance, ref))  # fmt: skip
        rows.append(_row(name, "combined", None, None, h1["unity_check"],
                         declared.get("combined"), tolerance,
                         f"Sec. {section}, Eq. {h1['equation']}"))  # fmt: skip

    governing = max(rows, key=lambda r: r["utilization"])
    passes = all(r["passes"] for r in rows)
    # Pc, Mcx and Mcy are taken as submitted, so a pass does not establish
    # code compliance; a failed interaction does refute it.
    code_pass = None if passes else False
    submitted = [r for r in rows if r["submitted"] is not None]
    discrepancies = sum(1 for r in submitted if r["discrepancy"])
    return {
        "code": code,
        "checks": rows,
        "governing": {k: governing[k] for k in ("case", "check", "utilization")},
        "passes": passes,
        "basis": BASIS,
        "code_pass": code_pass,
        "submitted_checks": len(submitted),
        "discrepancies": discrepancies,
        "submission_agrees": (discrepancies == 0) if submitted else None,
        "tolerance": tolerance,
        "calculation_basis": {
            "code_requested": code,
            "equations": "AISC 360 Eq. H1-1a and H1-1b from submitted available strengths",
            "edition_references": EDITION,
            "clauses_verified": False,
            "assumptions": {"available_strengths": "as submitted, not recomputed"},
        },
    }
