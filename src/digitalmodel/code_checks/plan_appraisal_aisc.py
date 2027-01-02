"""AISC 360-22 W-shape member checks for the plan-appraisal runner (#5945).

:func:`digitalmodel.code_checks.plan_appraisal.run_appraisal` hands a packet
with ``"code": "AISC-360-22"`` to :func:`run_aisc_appraisal`. It recomputes
the Chapter E, F and H checks of
:mod:`digitalmodel.structural.aisc_360_w_shape` and compares them with the
submitted ratios. The result has the keys of ``run_appraisal``, so
``appraisal_markdown`` renders it.

Packet (US customary: kip, in, ksi); unknown keys are rejected::

    {"code": "AISC-360-22",
     "member": {"shape": {d, bf, tf, tw, k_des, A, Ix, Iy, Sx, Zx, J, Cw,
                          optional Zy and Sy (both, for weak-axis flexure)},
                "Fy", optional "E" (default 29000),
                "Lcx", "Lcy", optional "Lcz" (default max(Lcx, Lcy)),
                "Lb", optional "Cb" (default 1.0),
                optional "method": "LRFD" (default) or "ASD"},
     "load_cases": [{"name", "Pr" (compression, kip), "Mrx" (kip-in),
                     optional "Mry" (kip-in, default 0),
                     optional "submitted": {check_name: ratio}}],
     optional "tolerance": relative discrepancy limit, default 0.01}

Use finite real scalars. Demands, submitted ratios and Lb are nonnegative.
Dimensions, properties, material constants, effective lengths, Cb and
tolerance are positive. Omit optional values to use the defaults.

Checks per case: ``compression`` (Pr/Pc, Secs. E3 and E4), ``flexure_x``
(Mrx/Mcx, Sec. F2 or F3), ``flexure_y`` (Mry/Mcy, Sec. F6, only when Mry > 0)
and ``combined`` (Eq. H1-1a or H1-1b). Demands are required strengths of the
chosen method, so each row's resistance factor is already inside the
capacity and is reported as 1. Axial tension (Chapter D and Sec. H1.2), shear
(Chapter G) and second-order amplification of the demands (Chapter C) are not
run, so ``code_pass`` is None unless a check fails (then False).
"""

from __future__ import annotations

from typing import Any

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.structural.aisc_360_w_shape import (
    EDITION,
    METHODS,
    WShape,
    combined_interaction,
    compression_strength,
    strong_axis_flexure,
    weak_axis_flexure,
)

AISC_CODES = ("AISC-360-22",)
NOT_CHECKED = (
    "axial tension (Chapter D, Sec. H1.2)",
    "shear (Chapter G)",
    "second-order amplification of the required strengths (Chapter C)",
)
_PACKET_KEYS = {"code", "member", "load_cases", "tolerance"}
_MEMBER_KEYS = {"shape", "Fy", "E", "Lcx", "Lcy", "Lcz", "Lb", "Cb", "method"}
_SHAPE_KEYS = {"d", "bf", "tf", "tw", "k_des", "A", "Ix", "Iy", "Sx", "Zx", "J",
               "Cw", "Zy", "Sy"}  # fmt: skip
_CASE_KEYS = {"name", "Pr", "Mrx", "Mry", "submitted"}
_CHECKS = ("compression", "flexure_x", "flexure_y", "combined")
BASIS = "AISC 360-22 W-shape member check (Chapters E, F and H)"
_BASIS = BASIS


def _mapping(block: Any, allowed: set, where: str) -> dict:
    if not isinstance(block, dict):
        raise ValueError(f"{where} must be a mapping, got {block!r}")
    unknown = sorted(str(k) for k in block if k not in allowed)
    if unknown:
        raise ValueError(
            f"{where} has unknown keys {unknown}; allowed: {sorted(allowed)}"
        )
    return block


def _required(block: dict, key: str, where: str, check=validate.positive) -> float:
    if key not in block:
        raise ValueError(f"{where} is missing required field {key!r}")
    return check(f"{where}.{key}", block[key])


def _case(case: Any, index: int) -> tuple[str, float, float, float, dict]:
    name = case.get("name", f"case_{index + 1}") if isinstance(case, dict) else None
    if not isinstance(name, str):
        raise ValueError(f"load_cases[{index}] must be a mapping with a text name")
    _mapping(case, _CASE_KEYS, name)
    pr = _required(case, "Pr", name, validate.non_negative)
    mrx = _required(case, "Mrx", name, validate.non_negative)
    mry = validate.non_negative(f"{name}.Mry", case.get("Mry", 0.0))
    submitted = _mapping(case.get("submitted", {}), set(_CHECKS), f"{name}.submitted")
    return (
        name,
        pr,
        mrx,
        mry,
        {
            k: validate.non_negative(f"{name}.submitted.{k}", v)
            for k, v in submitted.items()
        },
    )


def _row(name, check, demand, capacity, uc, declared, tol, reference) -> dict:
    delta = discrepancy = None
    if declared is not None:
        delta = declared - uc
        discrepancy = not within_limit(abs(delta), tol * max(uc, 1e-12))
    return dict(case=name, check=check, demand=demand, capacity=capacity,
                resistance_factor=1.0, basis=_BASIS, utilization=uc,
                passes=within_limit(uc, 1.0), submitted=declared, delta=delta,
                discrepancy=discrepancy,
                reference=f"{reference} (clause not verified)")  # fmt: skip


def run_aisc_appraisal(packet: dict) -> dict[str, Any]:
    """Recompute AISC 360-22 W-shape checks and compare them with submitted ratios."""
    _mapping(packet, _PACKET_KEYS, "packet")
    code = packet.get("code")
    code = code.strip().upper() if isinstance(code, str) else code
    if not isinstance(code, str) or code not in AISC_CODES:
        raise ValueError(
            f"code must be one of {AISC_CODES}, got {packet.get('code')!r}"
        )
    member = _mapping(packet.get("member"), _MEMBER_KEYS, "member")
    shape_block = _mapping(member.get("shape"), _SHAPE_KEYS, "member.shape")
    missing = sorted(_SHAPE_KEYS - {"Zy", "Sy"} - set(shape_block))
    if missing:
        raise ValueError(f"member.shape is missing required fields {missing}")
    shape = WShape(**{
        key: validate.positive(f"member.shape.{key}", value)
        for key, value in shape_block.items()
    })
    method = member.get("method", "LRFD")
    if not isinstance(method, str) or method not in METHODS:
        raise ValueError(f"member.method must be one of {METHODS}, got {method!r}")
    Fy = _required(member, "Fy", "member")
    E = validate.positive("member.E", member.get("E", 29_000.0))
    lcz = _required(member, "Lcz", "member") if "Lcz" in member else None
    Lb = _required(member, "Lb", "member", validate.non_negative)
    Cb = validate.positive("member.Cb", member.get("Cb", 1.0))
    tolerance = validate.positive("tolerance", packet.get("tolerance", 0.01))
    cases = packet.get("load_cases")
    if not isinstance(cases, list) or not cases:
        raise ValueError("load_cases must be a non-empty list")
    parsed = [_case(case, i) for i, case in enumerate(cases)]
    if len({p[0] for p in parsed}) != len(parsed):
        raise ValueError("duplicate load case name after applying defaults")

    comp = compression_strength(
        shape, Fy, _required(member, "Lcx", "member"), _required(member, "Lcy", "member"),
        lcz,
        E=E, method=method,
    )  # fmt: skip
    flex_x = strong_axis_flexure(shape, Fy, Lb, Cb, E=E, method=method)
    flex_y = None
    if any(p[3] > 0 for p in parsed):
        flex_y = weak_axis_flexure(shape, Fy, E=E, method=method)

    rows = []
    for name, pr, mrx, mry, submitted in parsed:
        pc, mcx = comp["available"], flex_x["available"]
        rows.append(_row(name, "compression", pr, pc, pr / pc,
                         submitted.get("compression"), tolerance, comp["reference"]))  # fmt: skip
        rows.append(_row(name, "flexure_x", mrx, mcx, mrx / mcx,
                         submitted.get("flexure_x"), tolerance, flex_x["reference"]))  # fmt: skip
        weak_axis = {}
        if mry > 0:
            mcy = flex_y["available"]
            weak_axis = {"Mry": mry, "Mcy": mcy}
            rows.append(_row(name, "flexure_y", mry, mcy, mry / mcy,
                             submitted.get("flexure_y"), tolerance, flex_y["reference"]))  # fmt: skip
        elif "flexure_y" in submitted:
            raise ValueError(f"{name}.submitted.flexure_y given but Mry is 0")
        h1 = combined_interaction(pr, pc, mrx, mcx, **weak_axis)
        rows.append(_row(name, "combined", None, None, h1["unity_check"],
                         submitted.get("combined"), tolerance,
                         f"{h1['reference']} Eq. {h1['equation']}"))  # fmt: skip

    governing = max(rows, key=lambda r: r["utilization"])
    passes = all(r["passes"] for r in rows)
    compared = [r for r in rows if r["submitted"] is not None]
    discrepancies = sum(1 for r in compared if r["discrepancy"])
    warnings = comp["warnings"] + flex_x["warnings"]
    return {
        "code": code,
        "checks": rows,
        "governing": {k: governing[k] for k in ("case", "check", "utilization")},
        "passes": passes,
        "basis": _BASIS,
        # Tension, shear and second-order effects are not run: a fail is a
        # code fail, a pass is not a code pass.
        "code_pass": None if passes else False,
        "submitted_checks": len(compared),
        "discrepancies": discrepancies,
        "submission_agrees": (discrepancies == 0) if compared else None,
        "tolerance": tolerance,
        "calculation_basis": {
            "code_requested": code,
            "equations": "structural.aisc_360_w_shape (Secs. E3, E4, F2, F3, F6, H1.1)",
            "edition_references": EDITION,
            "clauses_verified": False,
            "not_checked": list(NOT_CHECKED),
            "assumptions": {
                "method": method,
                "E": E,
                "Cb": Cb,
                "Lcz": comp["Lcz"],
                "compression_mode": comp["governing_mode"],
                "flexure_limit_state": flex_x["governing_limit_state"],
            },  # fmt: skip
            "warnings": warnings,
        },
    }
