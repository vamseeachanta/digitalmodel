"""Code choice as an input: run one case through every code a module already holds.

``code_sensitivity(module, inputs, code)`` calls the existing code functions of one
module with the same inputs and returns, per code, the value and verdict, the
ratio to the chosen code, the lowest and highest comparable values, the steps
that differ from the chosen code, and whether any verdict changes.

It adds no code rule. Every number comes from a function that the registry
names. A code whose result answers a different question (another scope, safety
philosophy or limit state) is reported as not comparable, with the reason, and
is left out of the lowest, highest and verdict comparison; it is never averaged.
The result depends only on the inputs: the same inputs give the same result.
"""
from __future__ import annotations

import math
import warnings
from dataclasses import dataclass, field
from typing import Any, Callable, Mapping

# Kinds of step that can explain a difference between two codes.
LOAD_FACTOR = "load or safety factor"
RESISTANCE = "resistance formula"
MATERIAL_FACTOR = "material factor"
DEFAULT_VALUE = "default value"
RESULT = "intermediate result"
STEP_KINDS = (LOAD_FACTOR, RESISTANCE, MATERIAL_FACTOR, DEFAULT_VALUE, RESULT)

# Two step values closer than this (relative) are taken as equal.
_EQUAL = 1e-9


class NotAvailable(Exception):
    """The code exists in the module but cannot run this case; the message says why."""


@dataclass(frozen=True)
class Step:
    """One named intermediate value of a code calculation."""

    value: float
    kind: str
    unit: str = ""

    def __post_init__(self) -> None:
        if self.kind not in STEP_KINDS:
            raise ValueError(f"unknown step kind {self.kind!r}; use one of {STEP_KINDS}")


@dataclass(frozen=True)
class CodeRun:
    """What one code function returned for the case."""

    value: float
    verdict: bool | None  # True passes, False fails, None: the code gives no verdict here
    steps: Mapping[str, Step]
    basis: str  # standard, edition and clause as the called function states them
    notes: tuple[str, ...] = ()


@dataclass(frozen=True)
class CodeEntry:
    """One code or edition of a module, and the existing function that runs it."""

    code: str
    function: str  # dotted path of the digitalmodel function called
    run: Callable[[Mapping[str, Any]], CodeRun]
    safety_format: str  # for example "partial factors (LRFD)" or "one design factor (WSD)"
    # Returns a reason when this code does not answer the same question for these inputs.
    not_comparable: Callable[[Mapping[str, Any]], str | None] = lambda inputs: None


@dataclass(frozen=True)
class OtherCode:
    """A code of the study that this module cannot run, or runs for another question."""

    code: str
    reason: str


@dataclass(frozen=True)
class ModuleEntry:
    module: str
    title: str
    quantity: str
    unit: str
    higher_is_more_onerous: bool  # True for a utilisation, False for a capacity or a life
    source_modules: tuple[str, ...]  # digitalmodel modules whose functions are called
    shared_inputs: Mapping[str, Any]  # name -> default (``REQUIRED`` when the caller must give it)
    input_units: Mapping[str, str]
    codes: tuple[CodeEntry, ...] = ()
    other_codes: tuple[OtherCode, ...] = ()
    note: str = ""
    check_inputs: Callable[[Mapping[str, Any]], None] = field(default=lambda inputs: None)


class _Required:
    def __repr__(self) -> str:
        return "REQUIRED"


REQUIRED = _Required()


def _number(name: str, value: Any) -> float:
    try:
        valid = isinstance(value, (int, float)) and not isinstance(value, bool) and math.isfinite(value)
    except OverflowError as exc:
        raise ValueError(f"{name} must fit in a finite float") from exc
    if not valid:
        raise ValueError(f"{name} must be a finite number, not {value!r}")
    return float(value)


def resolve_inputs(entry: ModuleEntry, inputs: Mapping[str, Any]) -> dict[str, Any]:
    """Fill defaults and refuse unknown or missing inputs (a dropped input would change no code)."""
    if not isinstance(inputs, Mapping):
        raise TypeError("inputs must be a mapping of input name to value")
    unknown = sorted(set(inputs) - set(entry.shared_inputs))
    if unknown:
        raise ValueError(f"{entry.module}: unknown inputs {unknown}; the codes share {sorted(entry.shared_inputs)}")
    resolved = {name: inputs.get(name, default) for name, default in entry.shared_inputs.items()}
    missing = sorted(name for name, value in resolved.items() if value is REQUIRED)
    if missing:
        raise ValueError(f"{entry.module}: missing inputs {missing}")
    entry.check_inputs(resolved)
    return resolved


def _row(entry: CodeEntry, inputs: Mapping[str, Any]) -> dict[str, Any]:
    row: dict[str, Any] = {"code": entry.code, "function": entry.function, "safety_format": entry.safety_format}
    reason = entry.not_comparable(inputs)
    try:
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            run = entry.run(inputs)
    except NotAvailable as exc:
        return {**row, "available": False, "comparable": False, "reason": str(exc), "value": None,
                "verdict": None, "steps": {}, "basis": None, "notes": []}
    value = _number(f"{entry.code} value", run.value)
    # Warnings of the code functions (edition labels, unevaluated loads) belong to the row;
    # deprecation notices of libraries do not.
    notes = list(run.notes) + sorted({str(w.message) for w in caught
                                      if not issubclass(w.category, (DeprecationWarning, PendingDeprecationWarning))})
    return {
        **row,
        "available": True,
        "comparable": reason is None,
        "reason": reason,
        "value": value,
        "verdict": run.verdict,
        "steps": {name: {"value": _number(f"{entry.code} {name}", s.value), "kind": s.kind, "unit": s.unit}
                  for name, s in run.steps.items()},
        "basis": run.basis,
        "notes": notes,
    }


def _same_value(a: float, b: float) -> bool:
    """Use the same tolerance for steps and unexplained result differences."""
    return a == b or (a != 0 and abs(b / a - 1) <= _EQUAL)


def _differences(chosen: dict[str, Any], other: dict[str, Any]) -> list[dict[str, Any]]:
    """Steps whose value differs from the chosen code, largest effect first."""
    out = []
    for name in sorted(set(chosen["steps"]) & set(other["steps"])):
        a, b = chosen["steps"][name]["value"], other["steps"][name]["value"]
        if _same_value(a, b):
            continue
        ratio = b / a if a != 0 else None
        out.append({"step": name, "kind": chosen["steps"][name]["kind"], "unit": chosen["steps"][name]["unit"],
                    "chosen": a, "this_code": b, "ratio": ratio})
    # Largest effect first; a step with no ratio (zero in the chosen code) goes last.
    out.sort(key=lambda d: (d["ratio"] is None, -abs(math.log(d["ratio"])) if d["ratio"] and d["ratio"] > 0 else 0.0,
                            d["step"]))
    return out


def run_module(entry: ModuleEntry, inputs: Mapping[str, Any], code: str) -> dict[str, Any]:
    names = [c.code for c in entry.codes]
    comparable_codes = len(names)
    if comparable_codes < 2:
        listed = "; ".join(f"{o.code}: {o.reason}" for o in entry.other_codes) or "none listed"
        raise ValueError(f"{entry.module}: the module runs {comparable_codes} code(s) ({', '.join(names) or 'none'}), "
                         f"so there is no spread to show. Other codes of the study: {listed}")
    if code not in names:
        raise ValueError(f"{entry.module}: unknown code {code!r}; choose one of {names}")
    resolved = resolve_inputs(entry, inputs)
    rows = [_row(c, resolved) for c in entry.codes]
    chosen = next(r for r in rows if r["code"] == code)
    if not chosen["available"]:
        raise ValueError(f"{entry.module}: the chosen code {code} cannot run this case: {chosen['reason']}")
    if not chosen["comparable"]:
        raise ValueError(f"{entry.module}: the chosen code {code} does not answer this case: {chosen['reason']}")
    for r in rows:
        same = r["comparable"] and r["available"]
        r["ratio_to_chosen"] = (r["value"] / chosen["value"]) if same and chosen["value"] != 0 else None
        r["differences"] = _differences(chosen, r) if same and r is not chosen else []
        causes = [d for d in r["differences"] if d["kind"] != RESULT]
        r["main_cause"] = causes[0]["step"] if causes else None
        r["main_cause_kind"] = causes[0]["kind"] if causes else None
        # The value differs, yet no factor, formula constant or default that both functions report differs:
        # the called functions do not expose the step that causes it.
        r["cause_not_separable"] = bool(same and r is not chosen and not causes
                                        and not _same_value(chosen["value"], r["value"]))
        r["verdict_differs"] = bool(same and r["verdict"] is not None and chosen["verdict"] is not None
                                    and r["verdict"] != chosen["verdict"])
    pool = [r for r in rows if r["comparable"] and r["available"]]
    lowest = min(pool, key=lambda r: (r["value"], names.index(r["code"])))
    highest = max(pool, key=lambda r: (r["value"], -names.index(r["code"])))
    onerous = highest if entry.higher_is_more_onerous else lowest
    return {
        "module": entry.module,
        "title": entry.title,
        "quantity": entry.quantity,
        "unit": entry.unit,
        "higher_is_more_onerous": entry.higher_is_more_onerous,
        "chosen_code": code,
        "inputs": resolved,
        "codes": rows,
        "lowest": {"code": lowest["code"], "value": lowest["value"]},
        "highest": {"code": highest["code"], "value": highest["value"]},
        "spread_ratio": (highest["value"] / lowest["value"]) if lowest["value"] > 0 else None,
        "most_onerous_code": onerous["code"],
        # Aggregate disagreement is independent of which code was chosen.
        "verdict_changes": len({r["verdict"] for r in pool if r["verdict"] is not None}) > 1,
        "codes_with_another_verdict": [r["code"] for r in rows if r["verdict_differs"]],
        "not_comparable": [{"code": r["code"], "reason": r["reason"]} for r in rows if not r["comparable"]]
        + [{"code": o.code, "reason": o.reason} for o in entry.other_codes],
        "note": entry.note,
        "statement": "This compares codes on one case; it does not say which code to use.",
    }
