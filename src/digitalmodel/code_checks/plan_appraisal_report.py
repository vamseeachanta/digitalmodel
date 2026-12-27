"""Markdown verification report and packet loader for the plan-appraisal runner.

Issue #5945 (follow-up to #5825). ``load_packet`` reads a JSON or YAML packet
file into the mapping that :func:`run_appraisal` takes. ``appraisal_markdown``
renders a ``run_appraisal`` result as a Markdown verification report. The
renderer reports values only; it never decides a pass itself. A missing, negative or
non-finite check utilisation is printed as "not computed", never as a pass, and it
withholds every affirmative summary verdict and the governing value. Packet
files with a repeated key at any mapping level (YAML merge sources included)
are rejected, because both parsers would otherwise keep only the last value
without warning. YAML scalars whose number value differs between PyYAML
(which reads plain scalars by the YAML 1.1 types) and the YAML 1.2 core schema
are rejected too: untagged ``040`` (32 or 40) and ``0o50`` (a string or 40),
and explicitly typed ``!!int 040`` or ``!!int '040'`` (32 or 40). ``00`` and
``01`` read the same and load. A number-like scalar with the non-specific tag
``!`` is rejected: YAML 1.2 makes it a string, PyYAML a number (``! 040``).
"""

from __future__ import annotations

import json
import math
import re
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
_INT_TAG = "tag:yaml.org,2002:int"
_FLOAT_TAG = "tag:yaml.org,2002:float"
# The YAML 1.2 core schema (YAML 1.2.2 section 10.3.2) for numbers. PyYAML
# resolves plain scalars by the YAML 1.1 types instead, whatever the %YAML
# directive says, so each untagged plain scalar is read both ways below.
_CORE_INT = (
    (re.compile(r"[-+]?[0-9]+"), lambda s: int(s, 10)),
    (re.compile(r"0o[0-7]+"), lambda s: int(s[2:], 8)),
    (re.compile(r"0x[0-9a-fA-F]+"), lambda s: int(s[2:], 16)),
)
_CORE_FLOAT = re.compile(r"[-+]?(?:\.[0-9]+|[0-9]+(?:\.[0-9]*)?)(?:[eE][-+]?[0-9]+)?")
_CORE_INF = re.compile(r"([-+]?)\.(?:inf|Inf|INF)")
_CORE_NAN = re.compile(r"\.(?:nan|NaN|NAN)")


def _core_number(text: str) -> int | float | None:
    """The YAML 1.2 core value of a plain scalar if it is a number, else None."""
    for pattern, convert in _CORE_INT:
        if pattern.fullmatch(text):
            return convert(text)
    if _CORE_FLOAT.fullmatch(text):
        return float(text)
    inf = _CORE_INF.fullmatch(text)
    if inf:
        return -math.inf if inf.group(1) == "-" else math.inf
    if _CORE_NAN.fullmatch(text):
        return math.nan
    return None


def _same_number(a: Any, b: Any) -> bool:
    if type(a) is not type(b):
        return False
    if isinstance(a, float) and math.isnan(a):
        return math.isnan(b)
    return a == b


class _UniqueKeySafeLoader(yaml.SafeLoader):
    """SafeLoader for packets that cannot be read two ways.

    Rejects a repeated mapping key (YAML 1.2.2 section 3.2.1) in every source
    mapping, including inline merge sources, and more than one ``<<`` key in a
    mapping (the YAML 1.1 merge type takes several sources as one sequence).
    A single merge with an explicit override still loads. Reads every untagged
    plain scalar under both the YAML 1.1 types (as PyYAML does) and the YAML
    1.2 core schema, and rejects it when either reading is a number and the
    two values differ: ``040`` (32 or 40), ``0o50`` (a string or 40), ``4e1``
    (a string or 40). Equal readings such as ``00`` and ``01`` load. A scalar
    tagged ``!!int`` or ``!!float``, quoted or not, is read both ways too and
    rejected when PyYAML's value differs from the core value or the payload
    is not a core number of that type: ``!!int 040`` (32 or 40), ``!!int
    1_000``. A scalar with the non-specific tag ``!`` is a string (YAML
    1.2.2 section 10.3.2), but PyYAML resolves it like a plain scalar
    (``! 040`` as 32), so a ``!`` scalar that looks like a number is
    rejected. Quoted untagged scalars and ``!!str`` stay strings, whatever
    the ``%YAML`` directive.
    """

    def __init__(self, stream):
        super().__init__(stream)
        self._checked: set[int] = set()

    def construct_scalar(self, node):
        # SafeLoader also accepts a mapping's first '=' value as a scalar.
        # That bypasses both scalar resolution and duplicate-key checks.
        if not isinstance(node, yaml.ScalarNode):
            raise _PacketFormatError(
                f"{_short_tag(node.tag)} requires a scalar at line {node.start_mark.line + 1}"
            )
        return super().construct_scalar(node)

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

    def compose_scalar_node(self, anchor):
        event = self.peek_event()
        node = super().compose_scalar_node(anchor)
        if event.tag == "!":
            self._reject_non_specific_number(node)
        elif event.tag is None:
            if event.implicit[0]:
                self._reject_version_dependent_number(node)
        elif node.tag in (_INT_TAG, _FLOAT_TAG):
            self._reject_ambiguous_typed_number(node)
        return node

    def _reject_version_dependent_number(self, node):
        core = _core_number(node.value)
        if node.tag in (_INT_TAG, _FLOAT_TAG):
            pyyaml = self._pyyaml_number(node)
        elif core is None:
            return  # neither reading is a number here
        else:
            pyyaml = node.value  # a string (or other type) under PyYAML
        if core is None or not _same_number(pyyaml, core):
            self._reject(node, pyyaml, core, typed=False)

    def _reject_non_specific_number(self, node):
        # YAML 1.2 core makes a "!" scalar a string; PyYAML resolves it like a
        # plain scalar ("! 040" is 32) and ruamel.yaml as a 1.2 plain scalar
        # (40). Three readings, so a "!" scalar that looks like a number is
        # refused. Other "!" scalars keep PyYAML's reading.
        if node.tag in (_INT_TAG, _FLOAT_TAG) or _core_number(node.value) is not None:
            raise _PacketFormatError(
                f"number ! {node.value!r} at line "
                f"{node.start_mark.line + 1} has the non-specific tag '!'. "
                "YAML 1.2 treats it as a string, but readers may resolve it "
                "as a number. Write a plain decimal or tag it !!str"
            )

    def _reject_ambiguous_typed_number(self, node):
        core = _core_typed(node.value, node.tag)
        pyyaml = self._pyyaml_number(node)
        if core is None or not _same_number(pyyaml, core):
            self._reject(node, pyyaml, core, typed=True)

    def _pyyaml_number(self, node):
        construct = (yaml.SafeLoader.construct_yaml_int if node.tag == _INT_TAG
                     else yaml.SafeLoader.construct_yaml_float)  # fmt: skip
        try:
            return construct(self, node)
        except (ValueError, IndexError, OverflowError):
            return None  # PyYAML cannot read it as that type

    @staticmethod
    def _reject(node, pyyaml, core, *, typed):
        if pyyaml is None and core is None:
            raise _PacketFormatError(
                f"invalid {_short_tag(node.tag)} at line {node.start_mark.line + 1}"
            )
        shown = f"{_short_tag(node.tag)} {node.value!r}" if typed else repr(node.value)
        raise _PacketFormatError(
            f"number {shown} at line {node.start_mark.line + 1} reads "
            f"differently under PyYAML ({_reading(pyyaml, node, typed)}) and "
            f"YAML 1.2 ({_reading(core, node, typed)}); write it as a plain "
            "decimal (for example 40, not 040)"
        )


def _core_typed(text: str, tag: str) -> int | float | None:
    """The YAML 1.2 core value of an ``!!int`` or ``!!float`` payload, else None."""
    if tag == _INT_TAG:
        for pattern, convert in _CORE_INT:
            if pattern.fullmatch(text):
                return convert(text)
        return None
    if _CORE_FLOAT.fullmatch(text):
        return float(text)
    if _CORE_INF.fullmatch(text) or _CORE_NAN.fullmatch(text):
        return _core_number(text)
    return None


def _short_tag(tag: str) -> str:
    return "!!" + tag.rsplit(":", 1)[-1]


def _reading(value: Any, node: Any, typed: bool) -> str:
    if typed and value is None:
        return f"not a valid {_short_tag(node.tag)}"
    if value is None or isinstance(value, str):
        return f"the string {node.value!r}"
    return repr(value)


def _is_number(value: Any) -> bool:
    if not isinstance(value, Real) or isinstance(value, (bool, np.timedelta64)):
        return False
    try:
        return math.isfinite(float(value))
    except OverflowError:
        return False


def _num(value: Any, places: int = 4) -> str:
    if value is None:
        return DASH
    if not _is_number(value):
        return NOT_COMPUTED
    return f"{float(value):.{places}f}"


def _available(value: Any) -> bool:
    return _is_number(value) and value >= 0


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
        "Table 1: Recomputed checks against submitted ratios. "
        "Pin bearing uses (demand / capacity)² and tear-out uses demand / capacity. "
        "Demand and capacity are stresses in MPa."
        if result["code"] == "DNVGL-ST-N001" else
        "Table 1: Recomputed checks against submitted ratios. Utilisation is "
        "factor x demand / capacity; demand and capacity in the packet's units."
        + (
            " local_buckling is the combined utilisation of Eq. 5.20 or 5.28 "
            "(no single demand or capacity)."
            if any(r["check"] == "local_buckling" for r in rows)
            else ""
        ),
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
