"""Packet-driven independent plan-appraisal runner (issue #5825, slice 1).

Recomputes unity checks from a structured appraisal packet, compares them with
the utilisation ratios a submitter declared, and reports the governing failure
mode. Slice 1 covers rigid-pipeline pressure containment and external-pressure
collapse through :mod:`digitalmodel.code_checks.dnv_os_f101`. A packet with
code ``API-RP-2A-WSD`` goes to :mod:`.plan_appraisal_members` (tubular member
checks) and ``DNVGL-ST-N001`` to :mod:`.plan_appraisal_lifting` (padeye
lift points). Other codes are rejected (fail closed) until their slices land.

Packet (consistent units, e.g. mm / MPa); unknown keys are rejected::

    {"code": "DNV-ST-F101",
     "pipe": {"diameter", "t", "SMYS", "Fu", "E",
              optional "ovality", "poisson_ratio", "alpha_fab"},
     "load_cases": [{"name", "internal_pressure" (p_li, the local incidental
                     pressure of Eq. 5.6, not the design pressure),
                     "external_pressure",
                     optional "min_internal_pressure" (p_min for collapse,
                     default 0, must not exceed internal_pressure),
                     optional "resistance_factors": {check_name: gamma_m *
                     gamma_SC for that check, >= 1},
                     optional "submitted": {check_name: ratio}}],
     optional "tolerance": relative discrepancy limit, default 0.01}

Check names are ``pressure_containment`` and ``collapse``. Each check takes its
own resistance factor because the code's factors differ between the two
(e.g. gamma_m * gamma_SC, medium class: containment 1.15 x 1.138, collapse
1.15 x 1.14). A case is a factored code check only when both of its factors
are the tabulated gamma_m * gamma_SC of one safety class (``CODE_FACTORS``,
DNV-OS-F101 Oct 2013 Table 5-2 p.68 and Table 5-3 p.69); the tabulated value
is then used. Any other factor (1.0, a rounded value, one copied from the
other check, or two classes in one case) is applied as given and the case is
an unfactored screen, never a code pass. One safety class per case is an
assumption of this tool, not a rule of the code: Table 5-3 footnote 4 lets
parts of a pipeline in location class 1 take resistance safety class medium
for pressure containment while the other checks stay high (containment
1.15 x 1.138 = 1.3087 with collapse 1.15 x 1.26 = 1.449). The tool does not
assess that pair; it reports it as a screen (``code_pass`` None). A check without a factor is computed
with 1.0 and is also a screen. The reported ovality is the value the collapse
solver used, max(input, 0.005) (Eq. 5.14); the input is reported beside it.
NumPy time values (timedelta64, datetime64, NaT) are refused as numbers.
Capacities are the characteristic
resistances of ``dnv_os_f101``; the clause references follow that module and
are not verified against the licensed text, which the output states.
"""

from __future__ import annotations

import math
from numbers import Real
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
# DNV-OS-F101 (Oct 2013): gamma_m = 1.15 for SLS/ULS/ALS (Table 5-2, p.68);
# gamma_SC low/medium/high (Table 5-3, p.69): pressure containment
# 1.046/1.138/1.308, other checks 1.04/1.14/1.26.
GAMMA_M = 1.15
GAMMA_SC = {
    "pressure_containment": {"low": 1.046, "medium": 1.138, "high": 1.308},
    "collapse": {"low": 1.04, "medium": 1.14, "high": 1.26},
}
# gamma_m * gamma_SC, written out: 1.2029/1.3087/1.5042 and 1.196/1.311/1.449.
CODE_FACTORS = {
    "pressure_containment": {"low": 1.2029, "medium": 1.3087, "high": 1.5042},
    "collapse": {"low": 1.196, "medium": 1.311, "high": 1.449},
}
# A supplied factor matches a tabulated one within this relative tolerance, so
# 1.15 * 1.046 and np.float32(1.3087) match. The nearest two tabulated values
# of one check differ by 8.8 % (containment 1.2029/1.3087) and 9.6 % (collapse
# 1.196/1.311), far above it.
_FACTOR_MATCH = 1e-6


def _safety_class(check: str, factor: float | None) -> str | None:
    if factor is None:
        return None
    for cls, value in CODE_FACTORS[check].items():
        if abs(factor - value) <= _FACTOR_MATCH * value:
            return cls
    return None


def _number(value: Any, name: str, *, positive: bool = False,
            minimum: float | None = None) -> float:  # fmt: skip
    # np.timedelta64 subclasses np.signedinteger, so it passes the Real test
    # and float() returns its raw count: refuse time values (kinds m and M).
    if getattr(getattr(value, "dtype", None), "kind", None) in ("m", "M"):
        raise ValueError(f"{name} must be a number, not a time value: {value!r}")
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    try:
        number = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be finite, got {value!r}") from None
    if not math.isfinite(number):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if positive and number <= 0.0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    if minimum is not None and number < minimum:
        raise ValueError(f"{name} must be at least {minimum}, got {value!r}")
    return number


def _field(block: dict, key: str, where: str, **kwargs: Any) -> float:
    if key not in block:
        raise ValueError(f"{where} is missing required field {key!r}")
    return _number(block[key], f"{where}.{key}", **kwargs)


def _known(block: dict, allowed: set, where: str) -> None:
    unknown = sorted(str(k) for k in block if k not in allowed)
    if unknown:
        raise ValueError(
            f"{where} has unknown keys {unknown}; allowed: {sorted(allowed)}"
        )


def _per_check(case: dict, key: str, name: str, **kwargs: Any) -> dict[str, float]:
    """Validate an optional {check_name: number} mapping; omitted means absent."""
    block = case.get(key)
    if block is None:
        if key in case:
            raise ValueError(f"{name}.{key} must be a mapping, got None")
        return {}
    if not isinstance(block, dict):
        raise ValueError(f"{name}.{key} must be a mapping, got {block!r}")
    _known(block, set(CHECKS), f"{name}.{key}")
    return {k: _number(v, f"{name}.{key}.{k}", **kwargs) for k, v in block.items()}


def _row(case, check, demand, capacity, factor, safety_class, declared,
         tol) -> dict[str, Any]:  # fmt: skip
    if safety_class is not None:
        gamma = CODE_FACTORS[check][safety_class]
    else:
        gamma = 1.0 if factor is None else factor
    utilization = gamma * demand / capacity
    if not math.isfinite(utilization):
        # gamma * demand can overflow when the ratio itself is finite.
        utilization = gamma * (demand / capacity)
    if not math.isfinite(utilization):
        raise ValueError(
            f"{case}.{check} utilisation is not representable "
            f"({gamma} x {demand} / {capacity})"
        )
    delta = discrepancy = None
    if declared is not None:
        delta = declared - utilization
        discrepancy = abs(delta) > tol * max(abs(utilization), 1e-12)
    return dict(case=case, check=check, demand=demand, capacity=capacity,
                resistance_factor=gamma, resistance_factor_input=factor,
                safety_class=safety_class,
                basis=SCREEN if safety_class is None else FACTORED,
                utilization=utilization, passes=utilization <= 1.0,
                submitted=declared, delta=delta, discrepancy=discrepancy,
                reference=_REFERENCES[check])  # fmt: skip


def run_appraisal(packet: dict) -> dict[str, Any]:
    """Recompute every check in ``packet`` and compare it with submitted ratios."""
    if not isinstance(packet, dict):
        raise ValueError("packet must be a mapping")
    code = str(packet.get("code", "")).strip().upper()
    if code == "API-RP-2A-WSD":  # tubular members, plan_appraisal_members (#5945)
        from digitalmodel.code_checks.plan_appraisal_members import run_member_appraisal

        return run_member_appraisal(packet)
    if code == "DNVGL-ST-N001":  # padeye lift points, plan_appraisal_lifting (#5825)
        from digitalmodel.code_checks.plan_appraisal_lifting import run_lifting_appraisal

        return run_lifting_appraisal(packet)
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
    # collapse_pressure floors f0 at 0.005 (Eq. 5.14): report the value used.
    ovality = max(ovality_input, MINIMUM_OVALITY)
    nu = _number(pipe.get("poisson_ratio", 0.3), "pipe.poisson_ratio")
    alpha_fab = _number(pipe.get("alpha_fab", 1.0), "pipe.alpha_fab", positive=True)
    tolerance = _number(packet.get("tolerance", 0.01), "tolerance", positive=True)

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
        p_i = _field(case, "internal_pressure", name, minimum=0.0)
        p_e = _field(case, "external_pressure", name, minimum=0.0)
        p_min = _number(case.get("min_internal_pressure", 0.0),
                        f"{name}.min_internal_pressure", minimum=0.0)  # fmt: skip
        if p_min > p_i:
            raise ValueError(
                f"{name}.min_internal_pressure ({p_min}) exceeds internal_pressure "
                f"({p_i}); the case itself reaches a lower internal pressure"
            )
        factors = _per_check(case, "resistance_factors", name, minimum=1.0)
        submitted = _per_check(case, "submitted", name)
        parsed.append((name, p_i, p_e, p_min, factors, submitted))

    p_b = pressure_containment_resistance(d, t, f_y, f_u)
    p_c = collapse_pressure(
        d, t, f_y, e, ovality=ovality, poisson_ratio=nu, alpha_fab=alpha_fab
    )
    rows = []
    for name, p_i, p_e, p_min, factors, submitted in parsed:
        # Tool assumption, not a code rule: one safety class per load case.
        # Table 5-3 footnote 4 (high containment taken as medium in location
        # class 1) is not assessed and falls to a screen.
        classes = {_safety_class(c, factors.get(c)) for c in CHECKS}
        safety_class = classes.pop() if len(classes) == 1 else None
        for check, demand, capacity in (
            ("pressure_containment", max(p_i - p_e, 0.0), p_b),
            ("collapse", max(p_e - p_min, 0.0), p_c),
        ):
            rows.append(
                _row(name, check, demand, capacity, factors.get(check),
                     safety_class, submitted.get(check), tolerance)
            )  # fmt: skip

    governing = max(rows, key=lambda r: r["utilization"])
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
        # A code pass needs the tabulated factors of one safety class on every
        # check; otherwise None (screen only).
        "code_pass": passes if factored else None,
        # Comparison result, kept apart from the physical result.
        "submitted_checks": len(compared),
        "discrepancies": discrepancies,
        "submission_agrees": (discrepancies == 0) if compared else None,
        "tolerance": tolerance,
        "calculation_basis": {
            "code_requested": code,
            "equations": "dnv_os_f101 characteristic resistances: Pb with "
            "fcb = min(fy, fu/1.15); Pc from the collapse cubic",
            "edition_references": "DNV-OS-F101 (2013), also for DNV-ST-F101 input",
            "factor_source": "gamma_m x gamma_SC, DNV-OS-F101 (Oct 2013) "
            "Table 5-2 (p.68) and Table 5-3 (p.69)",
            "clauses_verified": False,
            "assumptions": {
                "fy": "SMYS used unadjusted (no derating, no alpha_U)",
                "safety_class": "tool assumption: one safety class per load "
                "case; the Table 5-3 footnote 4 pair (containment 1.3087 with "
                "collapse 1.449, location class 1) is not assessed and is "
                "reported as a screen",
                "internal_pressure": "p_li, local incidental pressure (Eq. 5.6); "
                "a design pressure under-reads containment by gamma_inc",
                "ovality": ovality,
                "ovality_input": ovality_input,
                "alpha_fab": alpha_fab,
                "poisson_ratio": nu,
            },
        },
    }
