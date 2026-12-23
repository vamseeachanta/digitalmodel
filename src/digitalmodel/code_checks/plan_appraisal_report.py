"""Markdown verification report and packet loader for the plan-appraisal runner.

Issue #5945 (follow-up to #5825). ``load_packet`` reads a JSON or YAML packet
file into the mapping that :func:`run_appraisal` takes. ``appraisal_markdown``
renders a ``run_appraisal`` result as a Markdown verification report. The
renderer reports values only; it never decides a pass itself. A missing or
non-finite utilisation is printed as "not computed", never as a pass, and it
withholds every affirmative summary verdict and the governing value. Packet
files with a repeated key at any mapping level (YAML merge sources included)
are rejected, because both parsers would otherwise keep only the last value
without warning. YAML numbers that read differently under YAML 1.1 and 1.2,
such as ``040``, are rejected too.
"""

from __future__ import annotations

import json
import math
import re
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
    try:
        if kind == "json":
            data = json.loads(text, object_pairs_hook=_unique_json_object)
        else:
            data = yaml.load(text, Loader=_UniqueKeySafeLoader)  # noqa: S506
    except _PacketFormatError as exc:
        raise ValueError(f"packet file {path.name}: {exc}") from None
    if not isinstance(data, dict):
        raise ValueError(f"packet file {path.name} must hold a mapping at top level")
    return data


class _PacketFormatError(ValueError):
    pass


def _unique_json_object(pairs: list) -> dict:
    seen: dict = {}
    for key, value in pairs:
        if key in seen:
            raise _PacketFormatError(f"duplicate key {key!r} in a JSON object")
        seen[key] = value
    return seen


_MERGE_TAG = "tag:yaml.org,2002:merge"
# Plain YAML numbers read the same under YAML 1.1 (PyYAML) and the YAML 1.2
# core schema: decimal integers without a leading zero, 0x hex, and floats
# without "_" or ":". Anything else that PyYAML resolves to a number
# ("040", "0b101", "1_000", "1:30") differs between the two versions.
_PORTABLE_INT = re.compile(r"[-+]?(?:0|[1-9][0-9]*)|0x[0-9a-fA-F]+")


class _UniqueKeySafeLoader(yaml.SafeLoader):
    """SafeLoader for packets that cannot be read two ways.

    Rejects a repeated mapping key (YAML 1.2.2 section 3.2.1) in every source
    mapping, including inline merge sources, and more than one ``<<`` key in a
    mapping (the YAML 1.1 merge type takes several sources as one sequence).
    A single merge with an explicit override still loads. Rejects numbers whose
    value depends on the YAML version, such as ``040`` (32 in YAML 1.1, 40 in
    YAML 1.2), whatever the ``%YAML`` directive says.
    """

    def __init__(self, stream):
        super().__init__(stream)
        self._checked: set[int] = set()

    def flatten_mapping(self, node):
        # PyYAML calls this on each mapping it constructs and, recursively, on
        # each merge source before copying that source's pairs into the
        # target, so every original mapping is checked here exactly once,
        # before flattening adds the merged (and overridden) pairs to it.
        if id(node) not in self._checked:
            self._checked.add(id(node))
            self._reject_repeated_keys(node)
        super().flatten_mapping(node)

    def _reject_repeated_keys(self, node):
        seen = set()
        merges = 0
        for key_node, _ in node.value:
            mark = key_node.start_mark
            if key_node.tag == _MERGE_TAG:
                merges += 1
                if merges > 1:
                    raise _PacketFormatError(
                        f"duplicate key '<<' at line {mark.line + 1}; list "
                        "several merge sources in one sequence"
                    )
                continue
            key = self.construct_object(key_node, deep=True)
            try:
                repeated = key in seen
                seen.add(key)
            except TypeError:
                continue  # unhashable key; the base class reports it
            if repeated:
                raise _PacketFormatError(
                    f"duplicate key {key!r} at line {mark.line + 1}"
                )

    def construct_yaml_int(self, node):
        if not _PORTABLE_INT.fullmatch(node.value):
            raise _AmbiguousNumberError(node)
        return super().construct_yaml_int(node)

    def construct_yaml_float(self, node):
        if "_" in node.value or ":" in node.value:
            raise _AmbiguousNumberError(node)
        return super().construct_yaml_float(node)


class _AmbiguousNumberError(_PacketFormatError):
    def __init__(self, node):
        super().__init__(
            f"number {node.value!r} at line {node.start_mark.line + 1} reads "
            "differently under YAML 1.1 and YAML 1.2; write it as a plain "
            "decimal (for example 40, not 040)"
        )


_UniqueKeySafeLoader.add_constructor(
    "tag:yaml.org,2002:int", _UniqueKeySafeLoader.construct_yaml_int
)
_UniqueKeySafeLoader.add_constructor(
    "tag:yaml.org,2002:float", _UniqueKeySafeLoader.construct_yaml_float
)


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
    if result["code_pass"] is None:
        code_pass = f"not assessed ({result['basis']})"
    else:
        code_pass = _verdict(result["code_pass"], rows, missing)
    within_unity = _verdict(result["passes"], rows, missing)
    if missing:
        governing = f"not determined (utilisation not computed for {_where(missing)})"
    elif not _available(gov["utilization"]):
        # Every check row has its ratio; only the result summary lacks one.
        governing = (
            "not stated (the result summary has no governing utilisation; "
            "every check row was computed)"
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
