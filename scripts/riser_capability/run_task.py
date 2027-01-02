#!/usr/bin/env python3
"""Run the next open riser dynamics task from ``tasks.yml``, check acceptance, and update status.

Usage (from the repository root):
    PYTHONPATH=src uv run python scripts/riser_capability/run_task.py
    PYTHONPATH=src uv run python scripts/riser_capability/run_task.py --status
    PYTHONPATH=src uv run python scripts/riser_capability/run_task.py --all

Each invocation picks the first task with ``status: open`` in
``scripts/riser_capability/tasks.yml``, runs
:func:`digitalmodel.riser_frame.dynamics_fd.run_dynamic_case`, writes the
resulting ``riser_frame`` rows into the CSV result table, checks every
acceptance criterion in the task entry, and marks the task ``done`` or
``failed`` with the reason. See ``scripts/riser_capability/RUNBOOK.md``.
"""
from __future__ import annotations

import argparse
import csv
import math
import sys
from pathlib import Path
from typing import Any

import yaml

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "src"
if str(SRC) not in sys.path:
    sys.path.insert(0, str(SRC))

from digitalmodel.common import validate  # noqa: E402
from digitalmodel.riser_frame import dynamics_fd as fd  # noqa: E402
from digitalmodel.riser_frame.load_cases import sea_state  # noqa: E402
from digitalmodel.riser_frame.result_table import FIELDS, NOT_COMPUTED  # noqa: E402

DEFAULT_TASKS = Path(__file__).resolve().parent / "tasks.yml"
VALID_STATUSES = ("open", "done", "failed")
REQUIRED_TASK_FIELDS = ("id", "riser_type", "load_case", "site", "status", "acceptance")


def _load_task_file(path: Path) -> dict[str, Any]:
    if not path.is_file():
        raise FileNotFoundError(f"task file not found: {path}")
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    if not isinstance(data, dict) or data.get("schema_version") != 1:
        raise ValueError(f"{path}: expected mapping with schema_version == 1")
    tasks = data.get("tasks")
    if not isinstance(tasks, list) or not tasks:
        raise ValueError(f"{path}: 'tasks' must be a non-empty list")
    seen: set[str] = set()
    for idx, task in enumerate(tasks):
        if not isinstance(task, dict):
            raise ValueError(f"{path}: task[{idx}] must be a mapping")
        missing = [k for k in REQUIRED_TASK_FIELDS if k not in task]
        if missing:
            raise KeyError(f"{path}: task[{idx}] missing required field(s): {', '.join(missing)}")
        tid = str(task["id"]).strip()
        if not tid or tid in seen:
            raise ValueError(f"{path}: invalid or duplicate task id {task['id']!r}")
        seen.add(tid)
        if task["status"] not in VALID_STATUSES:
            raise ValueError(f"{path}: task {tid!r} has unknown status {task['status']!r}")
        if not isinstance(task["acceptance"], dict):
            raise ValueError(f"{path}: task {tid!r} acceptance must be a mapping")
    return data


def _save_task_file(path: Path, data: dict[str, Any]) -> None:
    tmp = path.with_suffix(path.suffix + ".tmp")
    text = yaml.safe_dump(data, sort_keys=False, allow_unicode=True, width=100)
    tmp.write_text(text, encoding="utf-8", newline="\n")
    tmp.replace(path)


def _check_band(name: str, value: float, band: Any) -> str | None:
    if not isinstance(band, (list, tuple)) or len(band) != 2:
        return f"{name}: invalid acceptance band {band!r}"
    lo = validate.finite(f"{name} low", band[0])
    hi = validate.finite(f"{name} high", band[1])
    if lo > hi:
        return f"{name}: band low {lo:g} exceeds high {hi:g}"
    if not math.isfinite(value) or not (lo <= value <= hi):
        return f"{name}={value:.4g} outside [{lo:g}, {hi:g}]"
    return None


def evaluate_acceptance(task: dict[str, Any], res: fd.DynamicCaseOutput) -> tuple[bool, str, dict[str, Any]]:
    """Evaluate a ``DynamicCaseOutput`` against the task's acceptance block."""
    acc = task["acceptance"]
    if "expect_computed" not in acc or not isinstance(acc["expect_computed"], bool):
        raise ValueError(f"task {task['id']!r}: acceptance.expect_computed must be a boolean")
    expect_computed = acc["expect_computed"]
    failures: list[str] = []

    if "max_wall_time_s" in acc:
        lim_t = validate.positive("max_wall_time_s", acc["max_wall_time_s"])
        if res.wall_time_s > lim_t:
            failures.append(f"wall_time_s={res.wall_time_s:.3f}s exceeds limit {lim_t:g}s")

    if res.computed != expect_computed:
        failures.append(
            f"computed={res.computed} does not match expected {expect_computed}"
            + (f" ({res.reason})" if res.reason else "")
        )

    metrics: dict[str, Any] = {
        "computed": res.computed,
        "wall_s": round(res.wall_time_s, 4),
    }

    if not res.rows:
        failures.append("result contains no riser_frame rows")
    for row in res.rows:
        if not any("Linearisation limits:" in n for n in row.notes):
            failures.append(f"row {row.station!r} is missing linearisation limits in notes")
        if not set(row.values).isdisjoint(row.reasons) or (set(row.values) | set(row.reasons)) != set(FIELDS):
            failures.append(f"row {row.station!r} violates riser_frame value/reason partition")

    if expect_computed and res.computed:
        assert res.modal is not None and res.fd_extreme is not None and res.fatigue is not None
        t1_s = float(res.modal.periods_s[0])
        max_vm_mpa = max(r.values["von_mises_pa"] for r in res.rows) / 1.0e6
        max_wave_d = max(r.values["wave_fatigue_damage"] for r in res.rows)
        e_err = max(
            float(res.fd_extreme.energy_balance_max_rel_error),
            float(res.modal.rayleigh_energy_rel_errors.max()),
        )
        metrics.update(
            t1_s=round(t1_s, 4),
            max_vm_mpa=round(max_vm_mpa, 3),
            max_wave_fatigue_per_year=float(f"{max_wave_d:.4e}"),
            energy_rel_error=float(f"{e_err:.2e}"),
        )
        if not res.fd_extreme.drag_converged:
            failures.append("Morison drag linearisation did not converge")
        if "max_energy_rel_error" in acc:
            lim_e = validate.positive("max_energy_rel_error", acc["max_energy_rel_error"])
            if e_err > lim_e:
                failures.append(f"energy_rel_error={e_err:.2e} exceeds limit {lim_e:.2e}")
        if "t1_s" in acc:
            msg = _check_band("t1_s", t1_s, acc["t1_s"])
            if msg:
                failures.append(msg)
        if "max_von_mises_mpa" in acc:
            msg = _check_band("max_von_mises_mpa", max_vm_mpa, acc["max_von_mises_mpa"])
            if msg:
                failures.append(msg)
        if "max_wave_fatigue_per_year" in acc:
            msg = _check_band("max_wave_fatigue_per_year", max_wave_d, acc["max_wave_fatigue_per_year"])
            if msg:
                failures.append(msg)
    elif not expect_computed and not res.computed:
        metrics["not_computed_reason"] = res.reason
        for row in res.rows:
            if row.values or row.static_status != NOT_COMPUTED or row.status != NOT_COMPUTED:
                failures.append(
                    f"not-computed row {row.station!r} has values={row.values} or status={row.status!r}"
                )
        needle = acc.get("expect_reason_contains")
        if needle is not None:
            if str(needle).lower() not in res.reason.lower():
                failures.append(f"reason {res.reason!r} does not contain expected text {needle!r}")

    if failures:
        return False, "; ".join(failures), metrics
    return True, "all acceptance checks passed", metrics


def _write_result_rows(csv_path: Path, task_id: str, res: fd.DynamicCaseOutput) -> int:
    """Replace one nonblank task ID in a Path with uniquely named CSV columns.

    Require a DynamicCaseOutput with finite nonnegative runtime and a task_id
    column in any existing nonempty table. Parse quoting strictly before
    replacing rows. Retain other tasks and their fields.
    """
    if not isinstance(task_id, str) or not task_id.strip():
        raise ValueError("task_id must be nonblank text")
    wall_time = validate.non_negative("wall_time_s", res.wall_time_s)
    new_rows: list[dict[str, Any]] = []
    for row in res.rows:
        flat = row.flat()
        new_rows.append({"task_id": task_id, "wall_time_s": f"{wall_time:.4f}", **flat})
    if not new_rows:
        return 0
    fieldnames = list(dict.fromkeys(key for row in new_rows for key in row))
    kept: list[dict[str, Any]] = []
    if csv_path.is_file():
        with csv_path.open("r", encoding="utf-8", newline="") as handle:
            reader = csv.DictReader(handle, strict=True)
            headers = reader.fieldnames
            if headers is not None:
                if "task_id" not in headers or len(headers) != len(set(headers)) or not all(h.strip() for h in headers):
                    raise ValueError("results CSV needs unique nonblank headers including task_id")
                fieldnames = headers + [key for key in fieldnames if key not in headers]
            for existing in reader:
                if None in existing or None in existing.values() or not existing["task_id"].strip():
                    raise ValueError(f"invalid results CSV row at line {reader.line_num}")
                if existing.get("task_id") != task_id:
                    kept.append(existing)
    csv_path.parent.mkdir(parents=True, exist_ok=True)
    tmp = csv_path.with_suffix(csv_path.suffix + ".tmp")
    with tmp.open("w", encoding="utf-8", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=fieldnames, lineterminator="\n")
        writer.writeheader()
        writer.writerows(kept)
        writer.writerows(new_rows)
    tmp.replace(csv_path)
    return len(new_rows)


def _counts(tasks: list[dict[str, Any]]) -> tuple[int, int, int]:
    return (
        sum(1 for t in tasks if t["status"] == "open"),
        sum(1 for t in tasks if t["status"] == "done"),
        sum(1 for t in tasks if t["status"] == "failed"),
    )


def _format_metrics(metrics: dict[str, Any]) -> str:
    parts = []
    for key, val in metrics.items():
        if key == "not_computed_reason":
            parts.append(f"not_computed_reason={val!r}")
        elif isinstance(val, bool):
            parts.append(f"{key}={str(val).lower()}")
        else:
            parts.append(f"{key}={val}")
    return " ".join(parts)


def run_next_task(tasks_path: Path, results_path: Path | None = None) -> int:
    """Execute the next open task in ``tasks_path`` and return process exit code (0/1/2)."""
    data = _load_task_file(tasks_path)
    tasks: list[dict[str, Any]] = data["tasks"]
    target_csv = results_path if results_path is not None else (ROOT / data.get("default_results_csv", "results/riser-capability/j1_dynamics_rows.csv"))

    open_task = next((t for t in tasks if t["status"] == "open"), None)
    if open_task is None:
        n_open, n_done, n_fail = _counts(tasks)
        print(f"TASK: none (open={n_open} done={n_done} failed={n_fail})")
        if n_fail > 0:
            print("VERDICT: FAILED_ITEMS_PRESENT")
            print("NEXT_ACTION: STOP and ask an engineer to review failed tasks in tasks.yml")
            return 1
        print("VERDICT: ALL_DONE")
        print("NEXT_ACTION: stop; every task in tasks.yml is done")
        return 0

    tid = str(open_task["id"])
    kind = str(open_task["riser_type"])
    case_id = str(open_task["load_case"])
    site_id = str(open_task["site"])

    try:
        # Warm static adapter and RAO table caches once so wall_time_s reflects lookup-table per-case time.
        ctx = sea_state(case_id, site_id)
        fd.load_rao_from_database()
        fd.build_model_from_adapter(kind, ctx)
        res = fd.run_dynamic_case(kind, case_id, site_id=site_id)
        n_written = _write_result_rows(target_csv, tid, res)
        passed, reason, metrics = evaluate_acceptance(open_task, res)
    except Exception as exc:
        open_task["status"] = "failed"
        open_task["reason"] = f"runtime error: {type(exc).__name__}: {exc}"
        _save_task_file(tasks_path, data)
        n_open, n_done, n_fail = _counts(tasks)
        print(f"TASK: {tid} ({kind} / {case_id} / {site_id})")
        print("VERDICT: FAILED")
        print(f"REASON: {open_task['reason']}")
        print(f"REMAINING: open={n_open} done={n_done} failed={n_fail}")
        print("NEXT_ACTION: STOP and ask an engineer; do not edit acceptance bands")
        return 1

    open_task["status"] = "done" if passed else "failed"
    open_task["reason"] = reason
    open_task["last_metrics"] = metrics
    _save_task_file(tasks_path, data)
    n_open, n_done, n_fail = _counts(tasks)

    print(f"TASK: {tid} ({kind} / {case_id} / {site_id})")
    print(f"VERDICT: {'DONE' if passed else 'FAILED'}")
    print(f"REASON: {reason}")
    print(f"METRICS: {_format_metrics(metrics)}")
    print(f"ROWS_WRITTEN: {n_written} -> {target_csv}")
    print(f"REMAINING: open={n_open} done={n_done} failed={n_fail}")
    if not passed:
        print("NEXT_ACTION: STOP and ask an engineer; do not edit acceptance bands")
        return 1
    if n_open > 0:
        print("NEXT_ACTION: run the same command again for the next open task")
    else:
        print("NEXT_ACTION: stop; every task in tasks.yml is done")
    return 0


def print_status(tasks_path: Path) -> int:
    data = _load_task_file(tasks_path)
    tasks = data["tasks"]
    n_open, n_done, n_fail = _counts(tasks)
    print(f"TASKS: total={len(tasks)} open={n_open} done={n_done} failed={n_fail}")
    for task in tasks:
        reason = f" ({task['reason']})" if task.get("reason") else ""
        print(f"  [{task['status']:6s}] {task['id']:24s} {task['riser_type']:18s} {task['load_case']:10s}{reason}")
    return 1 if n_fail > 0 else 0


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--tasks", type=Path, default=DEFAULT_TASKS, help="Path to tasks.yml")
    parser.add_argument("--results", type=Path, default=None, help="Path to output CSV result table")
    parser.add_argument("--status", action="store_true", help="Print task statuses without running a case")
    parser.add_argument("--all", action="store_true", help="Run all open tasks in order, stopping on first failure")
    args = parser.parse_args(argv)

    try:
        if args.status:
            return print_status(args.tasks)
        if args.all:
            while True:
                data = _load_task_file(args.tasks)
                if not any(t["status"] == "open" for t in data["tasks"]):
                    return run_next_task(args.tasks, args.results)
                code = run_next_task(args.tasks, args.results)
                if code != 0:
                    return code
        return run_next_task(args.tasks, args.results)
    except (FileNotFoundError, KeyError, ValueError) as exc:
        print(f"ERROR: {exc}", file=sys.stderr)
        print("NEXT_ACTION: STOP and ask an engineer to fix the task file", file=sys.stderr)
        return 2


if __name__ == "__main__":
    raise SystemExit(main())
