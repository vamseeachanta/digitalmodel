"""Markdown verification report and packet loader for the plan-appraisal runner.

Issue #5945 (follow-up to #5825). ``load_packet`` reads a JSON or YAML packet
file into the mapping that :func:`run_appraisal` takes. ``appraisal_markdown``
renders a ``run_appraisal`` result as a Markdown verification report. The
renderer reports values only; it never decides a pass itself. A missing or
non-finite utilisation is printed as "not computed", never as a pass, and it
withholds every affirmative summary verdict and the governing value. Packet
files with a repeated key at any mapping level are rejected, because both
parsers would otherwise keep only the last value without warning.
"""

from __future__ import annotations

import json
import math
from numbers import Real
from pathlib import Path
from typing import Any

import numpy as np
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
    try:
        if kind == "json":
            data = json.loads(text, object_pairs_hook=_unique_json_object)
        else:
            data = yaml.load(text, Loader=_UniqueKeySafeLoader)  # noqa: S506
    except _DuplicateKeyError as exc:
        raise ValueError(f"packet file {path.name}: {exc}") from None
    if not isinstance(data, dict):
        raise ValueError(f"packet file {path.name} must hold a mapping at top level")
    return data


class _DuplicateKeyError(ValueError):
    pass


def _unique_json_object(pairs: list) -> dict:
    seen: dict = {}
    for key, value in pairs:
        if key in seen:
            raise _DuplicateKeyError(f"duplicate key {key!r} in a JSON object")
        seen[key] = value
    return seen


class _UniqueKeySafeLoader(yaml.SafeLoader):
    """SafeLoader that rejects a repeated mapping key (YAML 1.2.2 section 3.2.1)."""

    def construct_mapping(self, node, deep=False):
        if isinstance(node, yaml.MappingNode):
            seen = set()
            for key_node, _ in node.value:
                if key_node.tag == "tag:yaml.org,2002:merge":
                    continue  # "<<" merge keys may legitimately repeat
                key = self.construct_object(key_node, deep=True)
                try:
                    repeated = key in seen
                    seen.add(key)
                except TypeError:
                    continue  # unhashable key; the base class reports it
                if repeated:
                    mark = key_node.start_mark
                    raise _DuplicateKeyError(
                        f"duplicate key {key!r} at line {mark.line + 1}"
                    )
        return super().construct_mapping(node, deep=deep)


def _is_number(value: Any) -> bool:
    return isinstance(value, Real) and not isinstance(value, bool)


def _num(value: Any, places: int = 4) -> str:
    if value is None:
        return DASH
    if not _is_number(value) or not math.isfinite(float(value)):
        return NOT_COMPUTED
    return f"{float(value):.{places}f}"


def _available(value: Any) -> bool:
    return _is_number(value) and math.isfinite(float(value))


def _ratio(value: Any) -> str:
    """A utilisation; near unity, enough digits to show which side of 1 it is."""
    if not _available(value):
        return NOT_COMPUTED
    u = float(value)
    for places in range(4, 16):
        text = f"{u:.{places}f}"
        if (float(text) > 1.0) == (u > 1.0):
            return text
    return repr(u)


def _flag(value: Any, yes: str, no: str) -> str:
    """Render a bool-like flag; anything other than a real bool is a dash."""
    if isinstance(value, (bool, np.bool_)):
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
    if not _available(row["utilization"]):
        return NOT_COMPUTED
    return _flag(row["passes"], "pass", "FAIL")


def _verdict(flag: Any, rows: list, missing: list) -> str:
    """Summary yes/no. With any utilisation unavailable, never "yes"."""
    if not missing:
        return _flag(flag, "yes", "no")
    if any(_status(r) == "FAIL" for r in rows):
        return "no"
    return f"not determined (utilisation not computed for {_where(missing)})"


def _listed(row: dict, rows: list) -> bool:
    return any(row is r for r in rows)


def _where(rows: list) -> str:
    return ", ".join(f"{_cell(r['case'])} / {_cell(r['check'])}" for r in rows)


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

    missing = [r for r in rows if not _available(r["utilization"])]
    # code_pass None beside a decided passes: the basis is not a code check
    # (F101 screen). Both None: the code pass waits on the missing checks.
    if result["code_pass"] is None and result["passes"] is not None:
        code_pass = f"not assessed ({result['basis']})"
    else:
        code_pass = _verdict(result["code_pass"], rows, missing)
    within_unity = _verdict(result["passes"], rows, missing)
    if missing or not _available(gov["utilization"]):
        governing = (
            "not determined (utilisation not computed for "
            + (_where(missing) or f"{_cell(gov['case'])} / {_cell(gov['check'])}")
            + ")"
        )
    else:
        governing = (
            f"{_cell(gov['case'])} / {_cell(gov['check'])}, "
            f"utilisation {_ratio(gov['utilization'])}"
        )
    compared = [r for r in rows if r["submitted"] is not None]
    if result["submission_agrees"] is None:
        agrees = "no submitted ratios to compare"
    elif any(_listed(r, missing) for r in compared):
        agrees = (
            "not determined (utilisation not computed for "
            + _where([r for r in compared if _listed(r, missing)])
            + ")"
        )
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
        f"- Governing: {governing}",
        f"- Recomputed checks within unity: {within_unity}",
        f"- Code pass: {code_pass}",
        f"- Submission agrees: {agrees}",
        "",
        "| Case | Check | Demand | Capacity | Factor | Utilisation | Status "
        "| Submitted | Delta | Comparison | Basis |",
        "|---|---|---|---|---|---|---|---|---|---|---|",
    ]
    for row in rows:
        stale = _listed(row, missing) and row["submitted"] is not None
        compare = (
            NOT_COMPUTED if stale
            else DASH if row["discrepancy"] is None
            else _flag(row["discrepancy"], "DISCREPANCY", "agrees")
        )  # fmt: skip
        lines.append(
            "| " + " | ".join([
                _cell(row["case"]), _cell(row["check"]), _num(row["demand"], 3),
                _num(row["capacity"], 3), _num(row["resistance_factor"]),
                _ratio(row["utilization"]), _status(row), _num(row["submitted"]),
                NOT_COMPUTED if stale else _num(row["delta"]), compare, _cell(row["basis"]),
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
