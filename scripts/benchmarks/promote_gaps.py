"""Promote recorded benchmark gaps that now pass.

Usage (from the repository root)::

    python scripts/benchmarks/promote_gaps.py fatigue-cp
    python scripts/benchmarks/promote_gaps.py fatigue-cp --dry-run

The script runs one benchmark (``benchmarks/<name>/run.py`` over its
``cases.yaml``). For each case that carries ``known_gap`` and now passes, it
removes the ``known_gap`` entry from ``cases.yaml`` as a text edit, so comments
and layout stay as they are. It then updates the recorded score, the
``**P of T cases pass.**`` line of ``benchmarks/<name>/README.md``: the
failure-count clause after it is rebuilt from the failures that remain, and the
rows of the gap table directly under it that name a promoted case are dropped
(the clause and the table go when no failure remains). A README without that
score line is left as it is, with a warning. Nothing else changes: the edited
cases.yaml is written to a temporary file next to it, parsed again with the
runner's loader, and must equal the original with only those ``known_gap``
keys removed before it replaces cases.yaml. Line endings are kept.

No file is edited while a scored case without ``known_gap`` fails: the score
would then record a broken module or a missing dependency.

Exit status: 0 when the run completes (whether or not a gap was promoted),
2 when the benchmark or an edit cannot be made safely.
"""
from __future__ import annotations

import argparse
import importlib.util
import inspect
import os
import re
import tempfile
import sys
from pathlib import Path
from typing import Any

REPO_ROOT = Path(__file__).resolve().parents[2]
SCORE_RE = re.compile(r"\*\*(\d+) of (\d+) cases pass\.\*\*")


class PromoteError(RuntimeError):
    """The benchmark or an edit could not be handled safely."""


def load_runner(bench_dir: Path) -> Any:
    run_py = bench_dir / "run.py"
    if not run_py.is_file():
        raise PromoteError(f"no runner {run_py}")
    name = f"_promote_gaps_{bench_dir.name.replace('-', '_')}"
    spec = importlib.util.spec_from_file_location(name, run_py)
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    try:
        spec.loader.exec_module(module)
    except Exception as exc:
        sys.modules.pop(name, None)
        raise PromoteError(f"runner {run_py} does not import: {exc!r}") from exc
    for attr in ("load_cases", "run_case"):
        if not callable(getattr(module, attr, None)):
            raise PromoteError(f"runner {run_py} has no {attr}()")
    return module


def load_cases(runner: Any, cases_file: Path) -> tuple[list[dict], dict]:
    """Load cases with the runner's own loader; pipeline also returns defaults."""
    try:
        loaded = runner.load_cases(cases_file)
    except Exception as exc:
        raise PromoteError(f"{cases_file} does not load: {exc!r}") from exc
    cases, defaults = (loaded[0], loaded[1]) if isinstance(loaded, tuple) else (loaded, {})
    if not isinstance(cases, list):
        raise PromoteError(f"{cases_file}: cases is {type(cases).__name__}, not a list")
    for i, case in enumerate(cases):
        if not isinstance(case, dict) or case.get("id") is None:
            raise PromoteError(f"{cases_file}: case {i + 1} has no id")
    return cases, defaults if isinstance(defaults, dict) else {}


def _is_true(value: Any) -> bool:
    """True only for a boolean True (Python or NumPy); NaN, numbers, None are not."""
    if isinstance(value, bool):
        return value
    kind = type(value)  # numpy.bool_ (named numpy.bool from NumPy 2)
    return kind.__module__ == "numpy" and kind.__name__ in ("bool_", "bool") and bool(value)


def _takes_defaults(func: Any) -> bool:
    """A runner takes ``defaults`` when its second positional parameter is required."""
    try:
        params = list(inspect.signature(func).parameters.values())
    except (TypeError, ValueError):
        return False
    positional = [p for p in params
                  if p.kind in (p.POSITIONAL_ONLY, p.POSITIONAL_OR_KEYWORD)]
    return len(positional) > 1 and positional[1].default is inspect.Parameter.empty


def case_passes(runner: Any, case: dict, defaults: dict) -> bool:
    """Run one case with the runner; a crash counts as not passing."""
    try:
        if _takes_defaults(runner.run_case):
            result = runner.run_case(case, defaults)
        else:
            result = runner.run_case(case)
    except Exception:  # a crash is a failing case
        return False
    if isinstance(result, dict):
        return _is_true(result.get("passes"))
    if hasattr(result, "status"):
        return result.status == "PASS"
    return _is_true(getattr(result, "passed", False))


def remove_known_gap(text: str, case_id: str) -> str:
    """Remove the known_gap entry (one line, or a block) of one case."""
    lines = text.splitlines(keepends=True)
    id_re = re.compile(r"^(\s*)- id:\s*['\"]?" + re.escape(case_id) + r"['\"]?\s*(#.*)?$")
    starts = [i for i, line in enumerate(lines) if id_re.match(line.rstrip("\n"))]
    if len(starts) != 1:
        raise PromoteError(f"case {case_id!r}: found {len(starts)} '- id:' lines")
    start = starts[0]
    item_indent = len(id_re.match(lines[start].rstrip("\n")).group(1))
    end = start + 1
    while end < len(lines):
        line = lines[end]
        stripped = line.lstrip(" ")
        indent = len(line) - len(stripped)
        if stripped.strip() and not stripped.startswith("#") and indent <= item_indent:
            break
        end += 1
    gap_re = re.compile(r"^(\s*)known_gap\s*:")
    hits = [i for i in range(start + 1, end) if gap_re.match(lines[i])]
    if len(hits) != 1:
        raise PromoteError(f"case {case_id!r}: found {len(hits)} known_gap lines")
    first = hits[0]
    key_indent = len(gap_re.match(lines[first]).group(1))
    # A value on the key's own line ends the entry there; with none, a block
    # sequence may follow at the key's own indent ("known_gap:\n- a\n- b").
    rest = lines[first][gap_re.match(lines[first]).end():].strip()
    seq_at_key = not rest or rest.startswith("#")
    last = first + 1
    while last < end:  # block form: more-indented lines belong to known_gap
        line = lines[last]
        stripped = line.lstrip(" ")
        indent = len(line) - len(stripped)
        if line.strip() and indent <= key_indent:
            item = stripped.startswith("- ") or stripped.rstrip("\r\n") == "-"
            if not (seq_at_key and indent == key_indent and item):
                break
        last += 1
    while last > first + 1 and not lines[last - 1].strip():
        last -= 1  # keep the blank line that separates cases
    return "".join(lines[:first] + lines[last:])


def _failure_clause(failures: int, table_follows: bool) -> str:
    end = ":" if table_follows else "."
    if failures == 1:
        return (" The 1 failure is a confirmed discrepancy with an open issue"
                f" (label `benchmark-gap`){end}")
    return (f" The {failures} failures are confirmed discrepancies with open issues"
            f" (label `benchmark-gap`){end}")


def _eol(line: str) -> str:
    return line[len(line.rstrip("\r\n")):]


def update_score(readme: str, passed: int, total: int, promoted: list[str]) -> str:
    """Set the recorded score, rebuild its failure clause, prune its gap table.

    Only the first score line and the table directly under it (after blank
    lines) are touched. A README without a score line is returned unchanged.
    """
    lines = readme.splitlines(keepends=True)
    at = next((i for i, line in enumerate(lines) if SCORE_RE.search(line)), None)
    if at is None:
        return readme
    # The gap table: the run of "|" lines after the score line and blank lines.
    t0 = at + 1
    while t0 < len(lines) and not lines[t0].strip():
        t0 += 1
    t1 = t0
    while t1 < len(lines) and lines[t1].lstrip().startswith("|"):
        t1 += 1
    table = lines[t0:t1]
    rows = [line for line in table[2:]
            if not any(f"`{cid}`" in line for cid in promoted)]
    line = lines[at]
    match = SCORE_RE.search(line)
    if (int(match.group(1)), int(match.group(2))) == (passed, total) \
            and len(rows) == len(table[2:]):
        return readme  # nothing to change
    failures = total - passed
    keep_table = bool(rows) and failures > 0

    tail = line[match.end():].rstrip("\r\n")
    score = f"**{passed} of {total} cases pass.**"
    if failures <= 0:
        clause = ""
    elif tail.strip():
        clause = _failure_clause(failures, keep_table)
    else:
        clause = tail  # no clause to keep in step
    head = [line[:match.start()] + score + clause + _eol(line)]
    rest = lines[t1:]
    if keep_table:
        body = lines[at + 1:t0] + table[:2] + rows
    elif table:  # drop the whole table; one blank line before what follows
        while rest and not rest[0].strip():
            rest = rest[1:]
        body = [_eol(line) or "\n"] if rest else []
    else:
        body = lines[at + 1:t0]
    return "".join(lines[:at] + head + body + rest)


def promote(name: str, root: Path = REPO_ROOT, dry_run: bool = False) -> dict[str, Any]:
    bench_dir = root / "benchmarks" / name
    cases_file = bench_dir / "cases.yaml"
    if not cases_file.is_file():
        raise PromoteError(f"no cases file {cases_file}")
    runner = load_runner(bench_dir)
    cases, defaults = load_cases(runner, cases_file)
    results = {c["id"]: case_passes(runner, c, defaults) for c in cases}
    promoted = [c["id"] for c in cases if c.get("known_gap") and results[c["id"]]]
    scored = [c for c in cases if not c.get("assumed")]
    passed = sum(results[c["id"]] for c in scored)
    unexpected = [c["id"] for c in scored if not c.get("known_gap") and not results[c["id"]]]
    summary = {"benchmark": name, "promoted": promoted, "passed": passed,
               "total": len(scored), "score_updated": False, "unexpected": unexpected,
               "warnings": []}
    if not promoted or dry_run:
        return summary
    if unexpected:  # a broken module or environment would record a wrong score
        raise PromoteError(f"{len(unexpected)} case(s) without known_gap fail, "
                           f"so nothing is promoted: {', '.join(unexpected[:10])}")

    original = cases_file.read_bytes().decode("utf-8")
    text = original
    for case_id in promoted:
        text = remove_known_gap(text, case_id)
    expected = [{k: v for k, v in c.items() if not (k == "known_gap" and c["id"] in promoted)}
                for c in cases]
    fd, tmp_name = tempfile.mkstemp(prefix=".cases-promote-", suffix=".yaml", dir=bench_dir)
    tmp = Path(tmp_name)
    try:
        with os.fdopen(fd, "wb") as fh:
            fh.write(text.encode("utf-8"))
        try:
            after, _ = load_cases(runner, tmp)
        except PromoteError as exc:
            raise PromoteError(f"edited cases.yaml does not load; not written: {exc}") from exc
        if after != expected:
            raise PromoteError("edited cases.yaml differs beyond the known_gap entries; "
                               "not written")
        os.replace(tmp, cases_file)
    finally:
        tmp.unlink(missing_ok=True)

    readme = bench_dir / "README.md"
    if readme.is_file():
        old = readme.read_bytes().decode("utf-8")
        if not SCORE_RE.search(old):
            summary["warnings"].append(
                f"{readme} has no '**P of T cases pass.**' line; README not changed")
        else:
            new = update_score(old, passed, len(scored), promoted)
            if new != old:
                readme.write_bytes(new.encode("utf-8"))
                summary["score_updated"] = True
    return summary


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("benchmark", help="folder name under benchmarks/, e.g. fatigue-cp")
    parser.add_argument("--root", type=Path, default=REPO_ROOT, help="repository root")
    parser.add_argument("--dry-run", action="store_true", help="report only; change no file")
    args = parser.parse_args(argv)
    try:
        s = promote(args.benchmark, args.root, args.dry_run)
    except PromoteError as exc:
        print(f"promote_gaps: {exc}", file=sys.stderr)
        return 2
    for warning in s["warnings"]:
        print(f"promote_gaps: warning: {warning}", file=sys.stderr)
    verb = "would promote" if args.dry_run else "promoted"
    print(f"{s['benchmark']}: {s['passed']} of {s['total']} cases pass; "
          f"{verb} {len(s['promoted'])}: {', '.join(s['promoted']) or 'none'}"
          + ("; README score updated" if s["score_updated"] else "")
          + (f"; {len(s['unexpected'])} unexpected failures" if s["unexpected"] else ""))
    return 0


if __name__ == "__main__":
    sys.exit(main())
