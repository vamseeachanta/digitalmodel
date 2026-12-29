# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""CFD benchmark registry and the "validated" check (issue #4834).

The registry (``docs/domains/cfd/benchmark-registry.yaml``) holds one entry per
known-answer case: case class, benchmark, source and licence of the data,
quantities, reference values, pass criterion, status and last run. A status is
``passed`` only when a committed run record proves it; each such entry lists
``evidence`` checks that re-read the record.

:func:`check_report` refuses the word "validated" in a report when no case class
the report covers has a passed entry (and, if a solver version is given, a
passed entry on that version).

Command line::

    python -m digitalmodel.solvers.openfoam.benchmark_registry status
    python -m digitalmodel.solvers.openfoam.benchmark_registry verify
    python -m digitalmodel.solvers.openfoam.benchmark_registry check-report REPORT.md \
        [--case-class natural_convection] [--openfoam-version v2606]
"""

from __future__ import annotations

import argparse
from dataclasses import dataclass
from decimal import Decimal
import json
import math
from pathlib import Path
import re
import sys
from typing import Any

import yaml

from digitalmodel.infrastructure.analysis_criteria import Criterion, Quantity

REPO_ROOT = Path(__file__).resolve().parents[4]
DEFAULT_REGISTRY = REPO_ROOT / "docs/domains/cfd/benchmark-registry.yaml"
STATUSES = ("passed", "failed", "not run")
LAST_RUN_FIELDS = (
    "solver",
    "version",
    "mesh_cells",
    "machine_class",
    "recorded",
    "result",
    "record",
)
ENTRY_FIELDS = (
    "id",
    "case_class",
    "benchmark",
    "source",
    "data_licence",
    "quantities",
    "reference",
    "pass_criterion",
    "status",
    "last_run",
)
COMPARATORS = ("max_abs", "min", "max", "equals")
# A max_abs check names the unit of the stored value and whether the record
# stores a signed error or its magnitude (#9148); the bound is the same.
MAX_ABS_UNITS = ("%", "1")
MAX_ABS_STORED = ("signed", "magnitude")
MAX_ABS_SOURCE = "docs/domains/cfd/benchmark-registry.yaml, evidence max_abs bound"

_CLAIM = re.compile(r"\bvalidated\b", re.IGNORECASE)
_NEGATION = re.compile(
    r"\b(?:not|no|none|never|nor|without|cannot|n't|yet to be)\b[^.;:]*$", re.IGNORECASE
)
_SEGMENT = re.compile(r"^(?P<name>[^\[\]]*)\[(?P<filters>[^\]]+)\]$")
_DOT = re.compile(r"\.(?![^\[]*\])")


class RegistryError(ValueError):
    """The registry or a selector is malformed."""


@dataclass(frozen=True)
class EvidenceResult:
    entry_id: str
    record: str
    select: str
    value: Any
    ok: bool
    message: str
    criterion: dict[str, Any] | None = None


@dataclass(frozen=True)
class ReportFinding:
    line_no: int
    line: str
    reason: str


def load_registry(path: Path | str = DEFAULT_REGISTRY) -> dict[str, Any]:
    data = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    if not isinstance(data, dict) or not isinstance(data.get("entries"), list):
        raise RegistryError(f"{path}: no 'entries' list")
    return data


def validate_registry(
    registry: dict[str, Any], programme_cases: list[dict[str, Any]] | None = None
) -> list[str]:
    """Return a list of problems; empty when the registry is consistent."""
    problems: list[str] = []
    seen: set[str] = set()
    for entry in registry["entries"]:
        eid = entry.get("id", "<no id>")
        for name in ENTRY_FIELDS:
            if name not in entry:
                problems.append(f"{eid}: missing field '{name}'")
        if eid in seen:
            problems.append(f"{eid}: duplicate id")
        seen.add(eid)
        status = entry.get("status")
        if status not in STATUSES:
            problems.append(f"{eid}: status {status!r} is not one of {STATUSES}")
        last_run = entry.get("last_run")
        if status in ("passed", "failed"):
            if not isinstance(last_run, dict):
                problems.append(f"{eid}: status '{status}' needs a last_run record")
            else:
                problems += [
                    f"{eid}: last_run lacks '{f}'"
                    for f in LAST_RUN_FIELDS
                    if f not in last_run
                ]
            if not entry.get("evidence"):
                problems.append(
                    f"{eid}: status '{status}' needs evidence checks on the run record"
                )
        elif last_run is not None:
            problems.append(f"{eid}: status 'not run' must have last_run null")
        for check in entry.get("evidence") or []:
            if (
                sum(k in check for k in COMPARATORS) != 1
                or "record" not in check
                or "select" not in check
            ):
                problems.append(
                    f"{eid}: evidence check needs record, select and one of {COMPARATORS}"
                )
            if "max_abs" in check and (
                check.get("unit") not in MAX_ABS_UNITS
                or check.get("stored") not in MAX_ABS_STORED
            ):
                problems.append(
                    f"{eid}: max_abs check needs unit in {MAX_ABS_UNITS} "
                    f"and stored in {MAX_ABS_STORED}"
                )
    if programme_cases is not None:
        by_id = {e.get("id"): e for e in registry["entries"]}
        for case in programme_cases:
            entry = by_id.get(case["id"])
            if entry is None:
                problems.append(f"{case['id']}: programme case has no registry entry")
            elif entry.get("case_class") != case["case_class"]:
                problems.append(
                    f"{case['id']}: class {entry.get('case_class')!r} differs from the case matrix {case['case_class']!r}"
                )
        missing = {c["case_class"] for c in programme_cases} - {
            e.get("case_class") for e in registry["entries"]
        }
        problems += [f"case class '{c}' has no registry entry" for c in sorted(missing)]
    return problems


def _segments(selector: str | list[Any]) -> list[str]:
    if isinstance(selector, list):
        return [str(s) for s in selector]
    return _DOT.split(str(selector))


def select(obj: Any, selector: str | list[Any]) -> Any:
    """Read one value from nested dicts and lists.

    ``name[key=value]`` picks the one list item whose ``key`` equals ``value``;
    ``name[k1=v1,k2=v2]`` requires every pair to match.
    """
    current = obj
    for segment in _segments(selector):
        match = _SEGMENT.match(segment)
        name = match["name"] if match else segment
        filters = (
            [f.split("=", 1) for f in match["filters"].split(",")] if match else None
        )
        if name:
            if not isinstance(current, dict) or name not in current:
                raise RegistryError(f"selector {selector!r}: no key {name!r}")
            current = current[name]
        if filters is not None:
            if not isinstance(current, list) or any(len(f) != 2 for f in filters):
                raise RegistryError(
                    f"selector {selector!r}: {name!r} is not a list or a filter lacks '='"
                )
            hits = [
                item
                for item in current
                if isinstance(item, dict)
                and all(str(item.get(k)) == v for k, v in filters)
            ]
            if len(hits) != 1:
                raise RegistryError(
                    f"selector {selector!r}: {len(hits)} items match [{match['filters']}]"
                )
            current = hits[0]
    return current


def _exact(value: float | int) -> Decimal:
    """An int exactly; a float as its shortest decimal text, as written (0.05, not 0.0500...03)."""
    if isinstance(value, int):
        return Decimal(value)
    return Decimal(repr(float(value)))


def _compare(
    value: Any, check: dict[str, Any]
) -> tuple[bool, str] | tuple[bool, str, dict[str, Any]]:
    if "equals" in check:
        return value == check["equals"], f"{value!r} == {check['equals']!r}"
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        return False, f"{value!r} is not a number"
    if "max_abs" in check:
        unit = check.get("unit")
        if isinstance(value, float) and not math.isfinite(value):
            return False, f"{value!r} is not finite"
        if unit not in MAX_ABS_UNITS:
            return False, f"max_abs check needs a unit in {MAX_ABS_UNITS}, got {unit!r}"
        bound = check["max_abs"]
        if isinstance(bound, bool) or not isinstance(bound, (int, float)):
            return False, f"max_abs must be a number, got {bound!r}"
        limit = _exact(bound)
        if not limit.is_finite() or limit < 0:
            return False, f"max_abs must be finite and nonnegative, got {bound!r}"
        # Shared absolute_residual of the stored value about zero: its magnitude,
        # whether the record stores a signed error or already its magnitude.
        criterion = Criterion(
            "absolute_residual",
            "<=",
            unit,
            Quantity(limit, unit),
            MAX_ABS_SOURCE,
        )
        result = criterion.evaluate(Quantity(_exact(value), unit), Quantity("0", unit))
        return (
            result.status == "PASS",
            f"|{value:.6g}| <= {check['max_abs']} {unit}",
            result.to_record(),
        )
    if "min" in check:
        return value >= check["min"], f"{value:.6g} >= {check['min']}"
    return value <= check["max"], f"{value:.6g} <= {check['max']}"


def check_evidence(
    entry: dict[str, Any], root: Path = REPO_ROOT
) -> list[EvidenceResult]:
    """Re-read each evidence record of an entry and apply its comparison."""
    results = []
    cache: dict[str, Any] = {}
    for check in entry.get("evidence") or []:
        record = check["record"]
        sel = check["select"]
        label = sel if isinstance(sel, str) else ".".join(map(str, sel))
        try:
            if record not in cache:
                cache[record] = json.loads((root / record).read_text(encoding="utf-8"))
            value = select(cache[record], sel)
        except (OSError, json.JSONDecodeError, RegistryError) as exc:
            results.append(
                EvidenceResult(entry["id"], record, label, None, False, str(exc))
            )
            continue
        ok, message, *criterion = _compare(value, check)
        results.append(
            EvidenceResult(
                entry["id"], record, label, value, ok, message,
                criterion[0] if criterion else None,
            )
        )
    return results


def class_status(registry: dict[str, Any]) -> dict[str, str]:
    """Per case class: 'passed' if any entry passed, else 'failed' if any failed, else 'not run'."""
    out: dict[str, str] = {}
    rank = {"not run": 0, "failed": 1, "passed": 2}
    for entry in registry["entries"]:
        cls = entry["case_class"]
        if cls not in out or rank[entry["status"]] > rank[out[cls]]:
            out[cls] = entry["status"]
    return out


def passed_versions(registry: dict[str, Any], case_class: str) -> set[str]:
    return {
        str(e["last_run"]["version"])
        for e in registry["entries"]
        if e["case_class"] == case_class and e["status"] == "passed"
    }


def classes_named(text: str, registry: dict[str, Any]) -> set[str]:
    """Case classes whose registry ids (e.g. HT-01) or class names appear in the text."""
    found = set()
    for entry in registry["entries"]:
        if re.search(rf"\b{re.escape(entry['id'])}\b", text) or re.search(
            rf"\b{re.escape(entry['case_class'])}\b", text
        ):
            found.add(entry["case_class"])
    return found


def _is_claim(line: str) -> bool:
    for match in _CLAIM.finditer(line):
        if not _NEGATION.search(line[: match.start()]):
            return True
    return False


def check_report(
    text: str,
    registry: dict[str, Any],
    case_classes: set[str] | None = None,
    openfoam_version: str | None = None,
) -> list[ReportFinding]:
    """Refuse every unnegated "validated" unless a covered class has a passed entry."""
    classes = set(case_classes) if case_classes else classes_named(text, registry)
    known = class_status(registry)
    reason = None
    unknown = sorted(c for c in classes if c not in known)
    if unknown:
        reason = f"case class not in the registry: {', '.join(unknown)}"
    elif not classes:
        reason = "the report names no case class or registry case id"
    else:
        unpassed = sorted(c for c in classes if known[c] != "passed")
        if unpassed:
            reason = "no passed benchmark for " + ", ".join(
                f"{c} ({known[c]})" for c in unpassed
            )
        elif openfoam_version:
            wrong = sorted(
                c
                for c in classes
                if openfoam_version not in passed_versions(registry, c)
            )
            if wrong:
                reason = f"no passed benchmark on {openfoam_version} for " + ", ".join(
                    f"{c} (passed on {', '.join(sorted(passed_versions(registry, c)))})"
                    for c in wrong
                )
    if reason is None:
        return []
    in_code = False
    findings = []
    for no, line in enumerate(text.splitlines(), start=1):
        if line.lstrip().startswith("```"):
            in_code = not in_code
            continue
        if not in_code and _is_claim(line):
            findings.append(ReportFinding(no, line.strip(), reason))
    return findings


def _cmd_status(registry: dict[str, Any]) -> int:
    print(f"{'id':<7}{'class':<26}{'status':<9}{'version':<9}result")
    for e in registry["entries"]:
        run = e.get("last_run") or {}
        print(
            f"{e['id']:<7}{e['case_class']:<26}{e['status']:<9}{str(run.get('version', '-')):<9}{run.get('result', '-')}"
        )
    print()
    for cls, status in sorted(class_status(registry).items()):
        print(f"{cls:<26}{status}")
    return 0


def _cmd_verify(registry: dict[str, Any], path: Path) -> int:
    matrix_name = registry.get("case_matrix")
    cases = None
    if matrix_name:
        cases = yaml.safe_load((path.parent / matrix_name).read_text(encoding="utf-8"))[
            "cases"
        ]
    problems = validate_registry(registry, cases)
    for entry in registry["entries"]:
        for r in check_evidence(entry):
            if not r.ok:
                problems.append(
                    f"{r.entry_id}: evidence {r.record} {r.select}: {r.message}"
                )
    for p in problems:
        print(p)
    print("registry consistent" if not problems else f"{len(problems)} problem(s)")
    return 1 if problems else 0


def _cmd_check(registry: dict[str, Any], args: argparse.Namespace) -> int:
    total = 0
    for report in args.reports:
        findings = check_report(
            Path(report).read_text(encoding="utf-8"),
            registry,
            set(args.case_class) if args.case_class else None,
            args.openfoam_version,
        )
        for f in findings:
            print(f"{report}:{f.line_no}: 'validated' refused: {f.reason}: {f.line}")
        total += len(findings)
    return 1 if total else 0


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("--registry", type=Path, default=DEFAULT_REGISTRY)
    sub = parser.add_subparsers(dest="command", required=True)
    sub.add_parser("status", help="print entries and the status of each case class")
    sub.add_parser(
        "verify", help="check fields, programme coverage and evidence records"
    )
    chk = sub.add_parser(
        "check-report", help="refuse 'validated' without a passed benchmark"
    )
    chk.add_argument("reports", nargs="+")
    chk.add_argument(
        "--case-class",
        action="append",
        help="class the report covers; default: inferred from ids",
    )
    chk.add_argument(
        "--openfoam-version", help="require a passed entry on this version, e.g. v2606"
    )
    args = parser.parse_args(argv)
    registry = load_registry(args.registry)
    if args.command == "status":
        return _cmd_status(registry)
    if args.command == "verify":
        return _cmd_verify(registry, args.registry)
    return _cmd_check(registry, args)


if __name__ == "__main__":
    sys.exit(main())
