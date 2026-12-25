"""Packet-driven independent plan-appraisal runner (issue #5825, slice 1).

Recomputes unity checks from a structured appraisal packet, compares them with
the utilisation ratios a submitter declared, and reports the governing failure
mode. Slice 1 covers rigid-pipeline pressure containment and external-pressure
collapse through :mod:`digitalmodel.code_checks.dnv_os_f101`. A packet with
code ``API-RP-2A-WSD`` goes to :mod:`.plan_appraisal_members` (tubular member
checks). Other codes are rejected (fail closed) until their slices land.

Packet (consistent units, e.g. mm / MPa); unknown keys are rejected::

    {"code": "DNV-ST-F101",
     "pipe": {"diameter", "t", "SMYS", "Fu", "E",
              optional "ovality", "poisson_ratio", "alpha_fab"},
     "load_cases": [{"name", "internal_pressure", "external_pressure",
                     optional "min_internal_pressure" (p_min for collapse,
                     default 0, must not exceed internal_pressure),
                     optional "resistance_factors": {check_name: gamma_m *
                     gamma_SC for that check, >= 1},
                     optional "submitted": {check_name: ratio >= 0}}],
     optional "tolerance": relative discrepancy limit, default 0.01}

Check names are ``pressure_containment`` and ``collapse``. Each check takes its
own resistance factor because the code's factors differ between the two
(e.g. gamma_m * gamma_SC, medium class: containment 1.15 x 1.138, collapse
1.15 x 1.14). A case is a factored code check only when both its factors are
tabulated values (CODE_FACTORS) of one safety class, in one of their exact
numeric forms (literal, binary64 product, binary32); the tabulated value is
then used. Any other case is an unfactored screen, never a code pass; its
utilisation uses the supplied factor or 1.0. Utilisation is computed exactly;
pressure differences, the unity check and the governing case use exact
values and only the reported demand and ratio are rounded. Pressures and
submitted ratios are kept exact from input (integers, NumPy integers and
fractions too); a value float cannot hold exactly is rejected. Resistance
factors and the tolerance are kept exact the same way: a factor matches a class
only when its exact value equals a supported form, and an unmatched factor
enters the ratio exactly. The submission comparison uses the exact ratio and
the exact tolerance. Capacities are the
characteristic resistances of ``dnv_os_f101``; the clause references follow that module and
are not verified against the licensed text, which the output states.
"""

from __future__ import annotations

import math
import struct
from fractions import Fraction
from numbers import Integral, Rational, Real
from typing import Any

from digitalmodel.code_checks.dnv_os_f101 import (
    MINIMUM_OVALITY,
    collapse_pressure,
    pressure_containment_resistance,
)

SUPPORTED_CODES = ("DNV-ST-F101", "DNV-OS-F101")
CHECKS = ("pressure_containment", "collapse")
_REFERENCES = {
    "pressure_containment": "DNV-OS-F101 (2013) Sec.5 D, pressure containment "
    "(clause not verified)",
    "collapse": "DNV-OS-F101 (2013) Sec.5 D401, external-pressure collapse "
    "(clause not verified)",
}
_PACKET_KEYS = {"code", "pipe", "load_cases", "tolerance"}
_PIPE_KEYS = {"diameter", "t", "SMYS", "Fu", "E", "ovality", "poisson_ratio",
              "alpha_fab"}  # fmt: skip
_CASE_KEYS = {"name", "internal_pressure", "external_pressure",
              "min_internal_pressure", "resistance_factors", "submitted"}  # fmt: skip
FACTORED, SCREEN = "factored code check", "unfactored screen"
# ULS gamma_m * gamma_SC per check and safety class, gamma_m = 1.15, from the
# ST resistance-factor table (Karamanos 2023, sec. 8.3.1, Table 8.2):
# containment low 1.15 x 1.046 = 1.2029, medium 1.15 x 1.138 = 1.3087,
# high 1.15 x 1.308 = 1.5042; collapse low 1.15 x 1.04 = 1.196, medium
# 1.15 x 1.14 = 1.311, high 1.15 x 1.26 = 1.449. A case is a code check only
# when both its factors are tabulated values of one class; any other factor
# (copied from the other check, rounded, between classes, or conservative) is
# a screen: its own utilisation and passes are kept, and code_pass is None.
GAMMA_M = 1.15
_GAMMA_SC = {
    "pressure_containment": {"low": 1.046, "medium": 1.138, "high": 1.308},
    "collapse": {"low": 1.04, "medium": 1.14, "high": 1.26},
}
CODE_FACTORS = {
    "pressure_containment": {"low": 1.2029, "medium": 1.3087, "high": 1.5042},
    "collapse": {"low": 1.196, "medium": 1.311, "high": 1.449},
}
CODE_MINIMUM_FACTORS = {k: min(v.values()) for k, v in CODE_FACTORS.items()}


def _f32(x: float) -> float:
    """Round ``x`` to the nearest IEEE binary32 value."""
    return struct.unpack("f", struct.pack("f", x))[0]


def _representations(literal: float, gamma_sc: float) -> frozenset[float]:
    """Exact numeric forms one tabulated factor can arrive in: the literal, the
    binary64 product, and their binary32 forms. Nothing nearby is accepted."""
    return frozenset({
        literal, _f32(literal), GAMMA_M * gamma_sc, gamma_sc * GAMMA_M,
        _f32(GAMMA_M * gamma_sc), _f32(_f32(GAMMA_M) * _f32(gamma_sc)),
    })  # fmt: skip


FACTOR_REPRESENTATIONS = {
    check: {cls: _representations(value, _GAMMA_SC[check][cls])
            for cls, value in values.items()}
    for check, values in CODE_FACTORS.items()
}  # fmt: skip


def _safety_class(check: str, factor: Fraction | None) -> str | None:
    """Return the class whose tabulated factor ``factor`` exactly represents.

    ``factor`` is the exact input; Fraction == float compares exactly, so a
    value that only rounds to a supported form does not match."""
    if factor is None:
        return None
    for cls, forms in FACTOR_REPRESENTATIONS[check].items():
        if factor in forms:
            return cls
    return None


def _utilization(gamma: float | Fraction, demand: Fraction, capacity: float,
                 where: str) -> tuple[float, Fraction]:  # fmt: skip
    """Return (gamma * demand / capacity correctly rounded, exact ratio).

    ``demand`` is the exact pressure difference, so neither the subtraction
    nor the product loses an exceedance; the ratio has no intermediate
    overflow (2 x 1e308) or underflow (1e-322 / Pb). The unity check and the
    governing case use the exact ratio; only the reported ratio is rounded."""
    exact = Fraction(gamma) * demand / Fraction(capacity)
    try:
        return float(exact), exact
    except OverflowError:
        raise ValueError(
            f"{where} utilisation is not representable "
            f"({float(gamma)} x {float(demand)} / {capacity})"
        ) from None


def _number(value: Any, name: str, *, positive: bool = False,
            minimum: float | None = None) -> float:  # fmt: skip
    return float(_exact(value, name, positive=positive, minimum=minimum))


def _exact(value: Any, name: str, *, positive: bool = False,
           minimum: float | None = None) -> Fraction:  # fmt: skip
    """Validate ``value`` and return it exactly. Integers (Python or NumPy) and
    fractions are kept exact, so 2**53 + 29 is not rounded to 2**53 + 28;
    a value float cannot hold exactly is rejected, not rounded."""
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    try:
        number = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be finite, got {value!r}") from None
    if not math.isfinite(number):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if isinstance(value, Integral):
        exact = Fraction(int(value))
    elif isinstance(value, Rational):
        exact = Fraction(int(value.numerator), int(value.denominator))
    elif number == value:  # float, NumPy float of any width that fits exactly
        exact = Fraction(number)
    else:
        raise ValueError(f"{name} cannot be represented exactly, got {value!r}")
    if positive and exact <= 0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    if minimum is not None and exact < Fraction(minimum):
        raise ValueError(f"{name} must be at least {minimum}, got {value!r}")
    return exact


def _field(block: dict, key: str, where: str, *, exact: bool = False,
           **kwargs: Any) -> Any:  # fmt: skip
    if key not in block:
        raise ValueError(f"{where} is missing required field {key!r}")
    convert = _exact if exact else _number
    return convert(block[key], f"{where}.{key}", **kwargs)


def _known(block: dict, allowed: set, where: str) -> None:
    unknown = sorted(str(k) for k in block if k not in allowed)
    if unknown:
        raise ValueError(
            f"{where} has unknown keys {unknown}; allowed: {sorted(allowed)}"
        )


def _per_check(case: dict, key: str, name: str,
               **kwargs: Any) -> dict[str, Fraction]:  # fmt: skip
    """Validate an optional {check_name: number} mapping exactly; omitted
    means absent."""
    block = case.get(key)
    if block is None:
        if key in case:
            raise ValueError(f"{name}.{key} must be a mapping, got None")
        return {}
    if not isinstance(block, dict):
        raise ValueError(f"{name}.{key} must be a mapping, got {block!r}")
    _known(block, set(CHECKS), f"{name}.{key}")
    return {k: _exact(v, f"{name}.{key}.{k}", **kwargs) for k, v in block.items()}


def _row(case, check, demand, capacity, factor, safety_class, declared,
         tol) -> tuple[dict[str, Any], Fraction]:  # fmt: skip
    # A matched factor is replaced by its tabulated value, so a computed
    # product (1.15 * 1.046) gives the same result as the literal (1.2029).
    if safety_class is not None:
        gamma = CODE_FACTORS[check][safety_class]
    else:
        gamma = Fraction(1) if factor is None else factor  # exact input
    utilization, exact = _utilization(gamma, demand, capacity, f"{case}.{check}")
    passes = exact <= 1
    delta = discrepancy = None
    if declared is not None:
        # Compare against the exact ratio; only the reported delta is rounded.
        difference = declared - exact
        delta = float(difference)
        discrepancy = abs(difference) > tol * max(exact, Fraction(1e-12))
        declared = float(declared)
    row = dict(case=case, check=check, demand=float(demand), capacity=capacity,
               resistance_factor=float(gamma),
               resistance_factor_input=None if factor is None else float(factor),
               safety_class=safety_class,
               code_minimum_factor=CODE_MINIMUM_FACTORS[check],
               basis=FACTORED if safety_class is not None else SCREEN,
               utilization=utilization, passes=passes,
               submitted=declared, delta=delta, discrepancy=discrepancy,
               reference=_REFERENCES[check])  # fmt: skip
    return row, exact


def run_appraisal(packet: dict) -> dict[str, Any]:
    """Recompute every check in ``packet`` and compare it with submitted ratios."""
    if not isinstance(packet, dict):
        raise ValueError("packet must be a mapping")
    code = str(packet.get("code", "")).strip().upper()
    if code == "API-RP-2A-WSD":  # tubular members, plan_appraisal_members (#5945)
        from digitalmodel.code_checks.plan_appraisal_members import run_member_appraisal

        return run_member_appraisal(packet)
    if code not in SUPPORTED_CODES:
        raise ValueError(
            f"unsupported code {packet.get('code')!r}; supported: {SUPPORTED_CODES}"
        )
    _known(packet, _PACKET_KEYS, "packet")
    pipe = packet.get("pipe")
    if not isinstance(pipe, dict):
        raise ValueError("packet is missing the 'pipe' block")
    _known(pipe, _PIPE_KEYS, "pipe")
    d = _field(pipe, "diameter", "pipe", positive=True)
    t = _field(pipe, "t", "pipe", positive=True)
    f_y = _field(pipe, "SMYS", "pipe", positive=True)
    f_u = _field(pipe, "Fu", "pipe", positive=True)
    e = _field(pipe, "E", "pipe", positive=True)
    ovality_input = _number(pipe.get("ovality", MINIMUM_OVALITY), "pipe.ovality",
                            minimum=0.0)  # fmt: skip
    # The solver floors ovality at the code minimum; report the value it used.
    ovality = max(ovality_input, MINIMUM_OVALITY)
    nu = _number(pipe.get("poisson_ratio", 0.3), "pipe.poisson_ratio")
    alpha_fab = _number(pipe.get("alpha_fab", 1.0), "pipe.alpha_fab", positive=True)
    # Kept exact for the comparison; rounded for output only.
    tolerance = _exact(packet.get("tolerance", 0.01), "tolerance", positive=True)

    cases = packet.get("load_cases")
    if not isinstance(cases, list) or not cases:
        raise ValueError("load_cases must be a non-empty list")

    # Validate every case before any capacity is computed.
    parsed = []
    for index, case in enumerate(cases):
        if not isinstance(case, dict):
            raise ValueError(f"load_cases[{index}] must be a mapping")
        name = str(case.get("name", f"case_{index + 1}"))
        _known(case, _CASE_KEYS, name)
        # Pressures stay exact through validation and subtraction.
        p_i = _field(case, "internal_pressure", name, exact=True, minimum=0.0)
        p_e = _field(case, "external_pressure", name, exact=True, minimum=0.0)
        p_min = _exact(case.get("min_internal_pressure", 0),
                       f"{name}.min_internal_pressure", minimum=0.0)  # fmt: skip
        if p_min > p_i:
            raise ValueError(
                f"{name}.min_internal_pressure ({float(p_min)}) exceeds "
                f"internal_pressure ({float(p_i)}); the case itself reaches a "
                "lower internal pressure"
            )
        # Factors stay exact so class matching sees the supplied value.
        factors = _per_check(case, "resistance_factors", name, minimum=1.0)
        submitted = _per_check(case, "submitted", name, minimum=0.0)
        parsed.append((name, p_i, p_e, p_min, factors, submitted))

    p_b = pressure_containment_resistance(d, t, f_y, f_u)
    p_c = collapse_pressure(
        d, t, f_y, e, ovality=ovality, poisson_ratio=nu, alpha_fab=alpha_fab
    )
    for label, capacity in (("pressure containment", p_b), ("collapse", p_c)):
        if not (math.isfinite(capacity) and capacity > 0.0):
            raise ValueError(f"{label} capacity must be finite and positive, "
                             f"got {capacity!r}")  # fmt: skip
    rows, exact_ratios = [], []
    for name, p_i, p_e, p_min, factors, submitted in parsed:
        # One load case is one location and condition, so one safety class.
        classes = {_safety_class(c, factors.get(c)) for c in CHECKS}
        safety_class = classes.pop() if len(classes) == 1 else None
        # Subtract exactly: a rounded difference can hide an exceedance.
        for check, demand, capacity in (
            ("pressure_containment", max(p_i - p_e, Fraction(0)), p_b),
            ("collapse", max(p_e - p_min, Fraction(0)), p_c),
        ):
            row, exact = _row(name, check, demand, capacity, factors.get(check),
                              safety_class, submitted.get(check), tolerance)  # fmt: skip
            rows.append(row)
            exact_ratios.append(exact)

    # Rank by the exact ratios: rounded ratios can tie (1.0 and 1.0) while
    # only one exceeds unity. The first exact maximum governs.
    governing = rows[max(range(len(rows)), key=exact_ratios.__getitem__)]
    passes = all(r["passes"] for r in rows)
    factored = all(r["basis"] == FACTORED for r in rows)
    compared = [r for r in rows if r["submitted"] is not None]
    discrepancies = sum(1 for r in compared if r["discrepancy"])
    return {
        "code": code,
        "checks": rows,
        "governing": {k: governing[k] for k in ("case", "check", "utilization")},
        # Physical result: recomputed utilisations against the unity limit.
        "passes": passes,
        "basis": FACTORED if factored else SCREEN,
        # A code pass needs tabulated factors of one class on every check;
        # otherwise None (screen only).
        "code_pass": passes if factored else None,
        # Comparison result, kept apart from the physical result.
        "submitted_checks": len(compared),
        "discrepancies": discrepancies,
        "submission_agrees": (discrepancies == 0) if compared else None,
        "tolerance": float(tolerance),
        "calculation_basis": {
            "code_requested": code,
            "equations": "dnv_os_f101 characteristic resistances: Pb with "
            "fcb = min(fy, fu/1.15); Pc from the collapse cubic",
            "edition_references": "DNV-OS-F101 (2013), also for DNV-ST-F101 input",
            "factor_source": "ULS gamma_m x gamma_SC from the DNV-ST-F101 "
            "resistance-factor table (Karamanos 2023, sec. 8.3.1, Table 8.2), "
            "not from the OS (2013) text",
            "clauses_verified": False,
            "assumptions": {
                "fy": "SMYS used unadjusted (no derating, no alpha_U)",
                "ovality": ovality,
                "ovality_input": ovality_input,
                "alpha_fab": alpha_fab,
                "poisson_ratio": nu,
            },
        },
    }
