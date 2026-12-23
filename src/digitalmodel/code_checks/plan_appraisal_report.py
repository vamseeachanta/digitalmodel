"""Markdown verification report and packet loader for the plan-appraisal runner.

Issue #5945 (follow-up to #5825). ``load_packet`` reads a JSON or YAML packet
file into the mapping that :func:`run_appraisal` takes. ``appraisal_markdown``
renders a ``run_appraisal`` result as a Markdown verification report. The
renderer reports values only; it never decides a pass itself. A missing or
non-finite utilisation is printed as "not computed", never as a pass.
"""

from __future__ import annotations

import json
import math
from numbers import Real
from pathlib import Path
from typing import Any

import yaml

_SUFFIXES = {".json": "json", ".yaml": "yaml", ".yml": "yaml"}
_ROW_KEYS = ("case", "check", "demand", "capacity", "resistance_factor", "basis",
             "utilization", "passes", "submitted", "delta", "discrepancy",
             "reference")  # fmt: skip
_RESULT_KEYS = ("code", "checks", "governing", "passes", "basis", "code_pass",
                "submitted_checks", "discrepancies", "submission_agrees",
                "tolerance")  # fmt: skip
DASH = "—"
NOT_COMPUTED = "not computed"


def load_packet(path: str | Path) -> dict[str, Any]:
    """Read a JSON (``.json``) or YAML (``.yaml``/``.yml``) appraisal packet."""
    path = Path(path)
    kind = _SUFFIXES.get(path.suffix.lower())
    if kind is None:
        raise ValueError(
            f"packet file suffix {path.suffix!r} not supported; use {sorted(_SUFFIXES)}"
        )
    text = path.read_text(encoding="utf-8")
    data = json.loads(text) if kind == "json" else yaml.safe_load(text)
    if not isinstance(data, dict):
        raise ValueError(f"packet file {path.name} must hold a mapping at top level")
    return data


def _is_number(value: Any) -> bool:
    return isinstance(value, Real) and not isinstance(value, bool)


def _num(value: Any, places: int = 4) -> str:
    if value is None:
        return DASH
    if not _is_number(value) or not math.isfinite(float(value)):
        return NOT_COMPUTED
    return f"{float(value):.{places}f}"


def _flag(value: Any, yes: str, no: str) -> str:
    """Render a bool-like flag; anything other than a real bool is a dash."""
    if isinstance(value, bool) or type(value).__name__ == "bool_":
        return yes if bool(value) else no
    return DASH


def _cell(value: Any) -> str:
    return str(value).replace("|", "\\|").replace("\n", " ")


def _require(block: Any, keys: tuple, where: str) -> None:
    if not isinstance(block, dict):
        raise ValueError(f"{where} must be a mapping")
    missing = [k for k in keys if k not in block]
    if missing:
        raise ValueError(f"{where} is missing {missing}")


def _status(row: dict) -> str:
    u = row["utilization"]
    if not _is_number(u) or not math.isfinite(float(u)):
        return NOT_COMPUTED
    return _flag(row["passes"], "pass", "FAIL")


def appraisal_markdown(result: dict[str, Any], *, title: str | None = None) -> str:
    """Render a :func:`run_appraisal` result as a Markdown verification report."""
    _require(result, _RESULT_KEYS, "result")
    rows = result["checks"]
    if not isinstance(rows, list) or not rows:
        raise ValueError("result checks must be a non-empty list")
    for i, row in enumerate(rows):
        _require(row, _ROW_KEYS, f"checks[{i}]")
    gov = result["governing"]
    _require(gov, ("case", "check", "utilization"), "governing")

    if result["code_pass"] is None:
        code_pass = f"not assessed ({result['basis']})"
    else:
        code_pass = _flag(result["code_pass"], "yes", "no")
    if result["submission_agrees"] is None:
        agrees = "no submitted ratios to compare"
    else:
        agrees = (
            f"{_flag(result['submission_agrees'], 'yes', 'no')} "
            f"({int(result['discrepancies'])} of {int(result['submitted_checks'])} "
            f"submitted ratios differ by more than {_num(result['tolerance'], 4)} "
            "relative)"
        )

    lines = [
        f"# {title or 'Plan-appraisal verification report'}",
        "",
        f"- Code: {_cell(result['code'])}",
        f"- Governing: {_cell(gov['case'])} / {_cell(gov['check'])}, "
        f"utilisation {_num(gov['utilization'])}",
        f"- Recomputed checks within unity: {_flag(result['passes'], 'yes', 'no')}",
        f"- Code pass: {code_pass}",
        f"- Submission agrees: {agrees}",
        "",
        "| Case | Check | Demand | Capacity | Factor | Utilisation | Status "
        "| Submitted | Delta | Comparison | Basis |",
        "|---|---|---|---|---|---|---|---|---|---|---|",
    ]
    for row in rows:
        compare = (
            DASH if row["discrepancy"] is None
            else _flag(row["discrepancy"], "DISCREPANCY", "agrees")
        )  # fmt: skip
        lines.append(
            "| " + " | ".join([
                _cell(row["case"]), _cell(row["check"]), _num(row["demand"], 3),
                _num(row["capacity"], 3), _num(row["resistance_factor"]),
                _num(row["utilization"]), _status(row), _num(row["submitted"]),
                _num(row["delta"]), compare, _cell(row["basis"]),
            ]) + " |"
        )  # fmt: skip
    lines += [
        "",
        "Table 1: Recomputed checks against submitted ratios. Utilisation is "
        "factor x demand / capacity; demand and capacity in the packet's units.",
        "",
        "## References",
        "",
    ]
    for ref in dict.fromkeys(_cell(r["reference"]) for r in rows):
        lines.append(f"- {ref}")
    lines += [
        "",
        "Clause references are not verified against the licensed text. "
        "Screening result. Verify with a qualified engineer before use.",
        "",
    ]
    return "\n".join(lines)
