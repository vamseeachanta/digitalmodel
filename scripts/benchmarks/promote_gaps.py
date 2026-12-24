"""Promote recorded benchmark gaps that now pass.

Usage (from the repository root)::

    python scripts/benchmarks/promote_gaps.py fatigue-cp
    python scripts/benchmarks/promote_gaps.py fatigue-cp --dry-run

The script runs one benchmark (``benchmarks/<name>/run.py`` over its
``cases.yaml``). For each case that carries ``known_gap`` and now passes, it
removes the ``known_gap`` entry from ``cases.yaml`` as a text edit, so comments
and layout stay as they are. It then updates the recorded score, the
``**P of T cases pass.**`` line of ``benchmarks/<name>/README.md``, and drops
the gap-table row that names a promoted case. Nothing else changes: the edited
cases.yaml is parsed again and must equal the original with only those
``known_gap`` keys removed.

No file is edited while a scored case without ``known_gap`` fails: the score
would then record a broken module or a missing dependency.

Exit status: 0 when the run completes (whether or not a gap was promoted),
2 when the benchmark or an edit cannot be made safely.
"""
from __future__ import annotations

import argparse
import importlib.util
import inspect
import re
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
    spec.loader.exec_module(module)
    return module


def load_cases(runner: Any, cases_file: Path) -> tuple[list[dict], dict]:
    """Load cases with the runner's own loader; pipeline also returns defaults."""
    loaded = runner.load_cases(cases_file)
    if isinstance(loaded, tuple):
        return loaded[0], loaded[1]
    return loaded, {}


def case_passes(runner: Any, case: dict, defaults: dict) -> bool:
    """Run one case with the runner; a crash counts as not passing."""
    try:
        params = inspect.signature(runner.run_case).parameters
        result = runner.run_case(case, defaults) if len(params) > 1 else runner.run_case(case)
    except Exception:  # a crash is a failing case
        return False
    if isinstance(result, dict):
        return bool(result.get("passes"))
    if hasattr(result, "status"):
        return result.status == "PASS"
    return bool(getattr(result, "passed", False))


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
    last = first + 1
    while last < end:  # block form: more-indented lines belong to known_gap
        line = lines[last]
        if line.strip() and len(line) - len(line.lstrip(" ")) <= key_indent:
            break
        last += 1
    while last > first + 1 and not lines[last - 1].strip():
        last -= 1  # keep the blank line that separates cases
    return "".join(lines[:first] + lines[last:])


def update_score(readme: str, passed: int, total: int, promoted: list[str]) -> str:
    """Set the recorded score and drop gap-table rows of promoted cases."""
    readme = SCORE_RE.sub(f"**{passed} of {total} cases pass.**", readme, count=1)
    kept = [line for line in readme.splitlines(keepends=True)
            if not (line.startswith("|") and any(f"`{cid}`" in line for cid in promoted))]
    return "".join(kept)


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
               "total": len(scored), "score_updated": False, "unexpected": unexpected}
    if not promoted or dry_run:
        return summary
    if unexpected:  # a broken module or environment would record a wrong score
        raise PromoteError(f"{len(unexpected)} case(s) without known_gap fail, "
                           f"so nothing is promoted: {', '.join(unexpected[:10])}")

    original = cases_file.read_text(encoding="utf-8")
    text = original
    for case_id in promoted:
        text = remove_known_gap(text, case_id)
    cases_file.write_text(text, encoding="utf-8")
    after, _ = load_cases(runner, cases_file)
    expected = [{k: v for k, v in c.items() if not (k == "known_gap" and c["id"] in promoted)}
                for c in cases]
    if after != expected:
        cases_file.write_text(original, encoding="utf-8")
        raise PromoteError("edited cases.yaml differs beyond the known_gap entries; restored")

    readme = bench_dir / "README.md"
    if readme.is_file():
        old = readme.read_text(encoding="utf-8")
        new = update_score(old, passed, len(scored), promoted)
        if new != old:
            readme.write_text(new, encoding="utf-8")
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
    verb = "would promote" if args.dry_run else "promoted"
    print(f"{s['benchmark']}: {s['passed']} of {s['total']} cases pass; "
          f"{verb} {len(s['promoted'])}: {', '.join(s['promoted']) or 'none'}"
          + ("; README score updated" if s["score_updated"] else "")
          + (f"; {len(s['unexpected'])} unexpected failures" if s["unexpected"] else ""))
    return 0


if __name__ == "__main__":
    sys.exit(main())
