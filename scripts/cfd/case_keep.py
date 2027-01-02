#!/usr/bin/env python3
"""Preview or copy a compact OpenFOAM case record, or compare two trees.

python scripts/cfd/case_keep.py keep cases/example --dry-run
python scripts/cfd/case_keep.py compare cases/first cases/second
"""

from __future__ import annotations

import argparse
import gzip
import hashlib
import json
import math
import os
import re
import shutil
import stat
import zlib
from collections import Counter, deque
from contextlib import nullcontext
from pathlib import Path
from statistics import fmean

from digitalmodel.common import validate

WINDOW = 100
LIMIT_PCT = 1.0
NOTICE = "Screening result. Verify with a qualified engineer before use."
NUMBER = r"[-+]?(?:\d+\.?\d*|\.\d+)(?:[eE][-+]?\d+)?"
FORCE = re.compile(rf"(forces?)(?:_({NUMBER}))?\.dat(?:\.gz)?$", re.I)
MOMENT = re.compile(rf"(moments?)(?:_({NUMBER}))?\.dat(?:\.gz)?$", re.I)
TIME = re.compile(rf"^\s*Time\s*=\s*({NUMBER})\s*s?\s*$", re.M)
RESIDUAL = re.compile(
    r"Solving for (\S+),\s*Initial residual\s*=\s*([^,]+),\s*Final residual\s*=\s*([^,\s]+)"
)
QUALITY = {
    "points": r"^\s*points:\s*(\d+)",
    "faces": r"^\s*faces:\s*(\d+)",
    "cells": r"^\s*cells:\s*(\d+)",
    "regions": r"Number of regions:\s*(\d+)",
    "max_aspect_ratio": rf"Max aspect ratio\s*=\s*({NUMBER})",
    "max_non_orthogonality": rf"non-orthogonality Max:\s*({NUMBER})",
    "mean_non_orthogonality": rf"non-orthogonality Max:.*?average:\s*({NUMBER})",
    "max_skewness": rf"Max skewness\s*=\s*({NUMBER})",
    "min_volume": rf"Min volume\s*=\s*({NUMBER})",
    "max_volume": rf"Max volume\s*=\s*({NUMBER})",
    "failed_checks": r"Failed (\d+) mesh checks?",
}


def is_junction(path: Path):
    if hasattr(path, "is_junction"):
        return path.is_junction()
    # Python 3.11 lacks Path.is_junction().
    return (
        os.name == "nt"
        and path.lstat().st_reparse_tag == stat.IO_REPARSE_TAG_MOUNT_POINT
    )


def entries(root: Path):
    """Walk regular files and links without entering linked directories."""

    def visit(folder):
        with os.scandir(folder) as items:
            for item in sorted(items, key=lambda x: x.name):
                path = Path(item.path)
                if item.is_dir(follow_symlinks=False) and not is_junction(path):
                    yield from visit(path)
                    continue
                info = item.stat(follow_symlinks=False)
                # Only junctions reach this point as directories.
                if not (
                    stat.S_ISREG(info.st_mode)
                    or stat.S_ISLNK(info.st_mode)
                    or stat.S_ISDIR(info.st_mode)
                ):
                    raise ValueError(f"Unsupported file type: {path}")
                yield path.relative_to(root), info

    yield from visit(root)


def digest(path: Path, info: os.stat_result) -> str:
    if not stat.S_ISREG(info.st_mode):
        return hashlib.sha256(os.fsencode(os.readlink(path))).hexdigest()
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def compare(left: Path, right: Path) -> dict:
    """Hash pairs only when both type and size agree. No timestamp shortcuts."""
    a, b = dict(entries(left)), dict(entries(right))
    records = {}
    counts = dict.fromkeys(("same", "different", "only_left", "only_right"), 0)
    for path in sorted(a.keys() | b.keys()):
        x, y = a.get(path), b.get(path)
        row = {"left_bytes": x and x.st_size, "right_bytes": y and y.st_size}
        if x is None or y is None:
            side = "left" if y is None else "right"
            row.update(status="only-in-one", side=side)
            counts[f"only_{side}"] += 1
        else:
            same = False
            if x.st_size == y.st_size and stat.S_IFMT(x.st_mode) == stat.S_IFMT(
                y.st_mode
            ):
                row["left_sha256"] = digest(left / path, x)
                row["right_sha256"] = digest(right / path, y)
                same = row["left_sha256"] == row["right_sha256"]
            row["status"] = "same" if same else "different"
            counts[row["status"]] += 1
        records[path.as_posix()] = row
    status = "same" if counts["same"] == len(records) else "different"
    return {"status": status, "counts": counts, "files": records}


def open_data(path):
    return gzip.open(path, "rb") if path.suffix == ".gz" else path.open("rb")


def finite(token):
    number = float(token)
    if not math.isfinite(number):
        raise ValueError("non-finite value")
    return number


def force_screen(source: Path, path: Path, window, limit_pct):
    """Read a force file at source, reporting its case-relative path.

    Compare adjacent means over a positive whole sample count against a
    finite nonnegative drift limit in percent. Invalid data gives no verdict.
    """
    if not isinstance(source, Path) or not isinstance(path, Path):
        raise TypeError("source and path must be Path objects")
    count = validate.positive("window", window)
    if not count.is_integer():
        raise ValueError(f"window must be a whole number of samples, got {window!r}")
    window = int(count)
    limit_pct = validate.non_negative("limit_pct", limit_pct)
    result = {"source": path.as_posix(), "converged": None, "samples": 0}
    tail = deque(maxlen=2 * window)
    last = -math.inf
    width = None
    combined = path.name.lower().startswith("forces")
    try:
        with open_data(source) as stream:
            for line in stream:
                if not line.strip():
                    continue
                if line.lstrip().startswith(b"#"):
                    header = line.lstrip()[1:].split()
                    if not combined and header[:1] == [b"Time"]:
                        if header[1:4] != [b"total_x", b"total_y", b"total_z"]:
                            raise ValueError("unexpected total-force columns")
                        width = len(header)
                    continue
                values = [
                    finite(x)
                    for x in line.replace(b"(", b" ").replace(b")", b" ").split()
                ]
                if width is not None and len(values) != width:
                    raise ValueError("inconsistent force columns")
                width = len(values)
                if combined and len(values) in (13, 19):
                    # Foundation v12 forcesBase::writeForces writes component
                    # vectors for force first, then the same number for moment.
                    parts = values[1 : 1 + len(values) // 2]
                    vector = tuple(math.fsum(parts[i::3]) for i in range(3))
                elif not combined and len(values) in (4, 10, 13):
                    vector = values[1:4]
                else:
                    raise ValueError("unsupported force columns")
                if values[0] <= last:
                    raise ValueError("non-increasing time")
                last = values[0]
                tail.append(vector)
                result["samples"] += 1
        if len(tail) < 2 * window:
            return dict(result, reason="insufficient samples")
        older, newer = [], []
        for column in zip(*tail):
            older.append(fmean(column[:window]))
            newer.append(fmean(column[window:]))
        result.update(previous_mean_N=older, last_mean_N=newer, last_time=last)
        base = math.hypot(*older)
        if not base:
            return dict(result, reason="zero previous mean")
        drift = finite(100 * math.dist(older, newer) / finite(base))
        return dict(result, drift_pct=drift, converged=drift <= limit_pct)
    except (ValueError, OverflowError, gzip.BadGzipFile, EOFError, zlib.error) as exc:
        return dict(result, reason=f"invalid history: {exc}")


def convergence(case, paths, window, limit_pct, links=()):
    """Select the newest numeric start per function object, without stitching restarts."""
    latest, moments = {}, {}
    skipped = {Path(name) for name in links if name.startswith("postProcessing/")}
    for path in [*paths, *sorted(skipped)]:
        match = FORCE.fullmatch(path.name)
        moment = MOMENT.fullmatch(path.name)
        if not (match or moment):
            continue
        folder = path.parent
        timed = re.fullmatch(NUMBER, folder.name)
        key = folder.parent if timed else folder
        suffix = (match or moment)[2]
        order = (float(folder.name) if timed else -math.inf, float(suffix or "-inf"))
        if moment:
            # OpenFOAM writes force and moment files separately; a moment file
            # newer than every force file marks a restart without its forces.
            if key not in moments or order > moments[key][0]:
                moments[key] = (order, path)
        elif key not in latest or order > latest[key][0]:
            latest[key] = (order, [path])
        elif order == latest[key][0]:
            latest[key][1].append(path)
    checks = []
    for path in sorted(skipped):
        # A skipped link or junction where a function-object folder stands,
        # postProcessing/<object> or postProcessing/<region>/<object>, may hold
        # a history the walk never reads, so it must not let others pass.
        full = case / path
        folder_like = is_junction(full) or full.is_dir() or not full.exists()
        nested = (
            len(path.parts) == 3
            and path.parent not in latest
            and path.parent not in moments
            and not re.fullmatch(NUMBER, path.name)
        )
        if folder_like and (len(path.parts) == 2 or nested):
            checks.append(
                {
                    "source": path.as_posix(),
                    "reason": "linked function-object folder unavailable",
                    "converged": None,
                }
            )
    for key, (order, sources) in latest.items():
        start = order[0]
        # Only inspect siblings of known force histories. A newer start can
        # contain just moments, be empty, or itself be a skipped link.
        unavailable = next((p for p in sources if p in skipped), None)
        if key in moments and moments[key][0] > order:
            unavailable = moments[key][1]
        for folder in (case / key).iterdir():
            if not re.fullmatch(NUMBER, folder.name) or float(folder.name) <= start:
                continue
            if folder.is_symlink() or is_junction(folder) or folder.is_dir():
                start = float(folder.name)
                unavailable = folder.relative_to(case)
        if unavailable is not None:
            checks.append(
                {
                    "source": unavailable.as_posix(),
                    "reason": "latest force history unavailable",
                    "converged": None,
                }
            )
        elif len(sources) == 1:
            path = sources[0]
            checks.append(force_screen(case / path, path, window, limit_pct))
        else:
            checks.append(
                {
                    "sources": [p.as_posix() for p in sources],
                    "reason": "ambiguous latest history",
                    "converged": None,
                }
            )
    verdicts = [check["converged"] for check in checks]
    verdict = None
    if False in verdicts:
        verdict = False
    elif verdicts and all(verdicts):
        verdict = True
    return {
        "criterion": "All latest force histories: 100 * norm(new - old) / norm(old) <= limit_pct, two adjacent final vector means",
        "window_samples": window,
        "limit_pct": limit_pct,
        "histories": checks,
        "converged": verdict,
        "notice": NOTICE,
    }


def mesh_stats(source):
    text = source.read().decode(errors="replace")
    text = TIME.split(text)[-1]
    stats = {}
    for key, pattern in QUALITY.items():
        if matches := re.findall(pattern, text, re.M):
            value = matches[-1]
            stats[key] = int(value) if value.isdigit() else finite(value)
    if "Mesh OK" in text:
        stats.setdefault("failed_checks", 0)
    return stats


def solver_stats(source):
    stats = {"time_steps": 0, "last_time": None, "residuals": {}}
    for raw in source:
        if not (
            raw.lstrip().startswith((b"Time", b"Exec", b"Build"))
            or b"Solving for" in raw
            or b"Version:" in raw
        ):
            continue
        line = raw.decode(errors="replace")
        if match := TIME.match(line):
            stats["last_time"] = finite(match[1])
            stats["time_steps"] += 1
            stats["residuals"] = {}
        elif "Solving for" in line and stats["time_steps"]:
            if match := RESIDUAL.search(line):
                try:
                    pair = {"initial": finite(match[2]), "final": finite(match[3])}
                except ValueError:
                    pair = None
                stats["residuals"][match[1]] = pair
        elif match := re.search(r"(?:Version:\s*|OPENFOAM=)([\w.+-]+)", line):
            stats["version"] = match[1]
        elif match := re.match(r"^Exec\s*:\s*(\S+)", line):
            stats["solver"] = Path(match[1]).name
    return stats


def run_facts(case, files, logs):
    control = Path("system/controlDict")
    solver = None
    if control in files:
        text = (case / control).read_text(errors="replace")
        text = re.sub(r"/\*.*?\*/|//[^\n]*", "", text, flags=re.S)
        if match := re.search(r"\bapplication\s+([\w.-]+)\s*;", text):
            solver = match[1]
    run = {
        "solver": solver,
        "version": None,
        "time_steps": None,
        "last_time": None,
        "residuals": {},
    }
    mesh = {}
    best = None
    for path in logs:
        name = path.name.removesuffix(".gz")
        with open_data(case / path) as stream:
            if "checkmesh" in name.lower():
                if not mesh or name.lower() in {"log.checkmesh", "checkmesh.log"}:
                    mesh = dict(mesh_stats(stream), source=path.as_posix())
                continue
            info = solver_stats(stream)
        if "solver" not in info and (m := re.search(r"\b(\w+Foam)\b", name)):
            info["solver"] = m[1]
        exe = info.get("solver", "")
        if not (
            info["residuals"]
            or exe == solver
            or exe.endswith("Foam")
            or name
            in {"log", "log.solver", "solver.log", f"log.{solver}", f"{solver}.log"}
        ):
            continue
        score = (
            info["time_steps"] > 0,
            name in {f"log.{solver}", f"{solver}.log"},
            exe == solver,
            info["last_time"] if info["time_steps"] else -math.inf,
        )
        if best is None or score > best:
            best = score
            run = dict(solver=solver, version=None)
            run.update(info, log=path.as_posix())
    cells = mesh.get("cells")
    for owner in (Path("constant/polyMesh/owner"), Path("constant/polyMesh/owner.gz")):
        if not cells and owner in files:
            with open_data(case / owner) as stream:
                if match := re.search(rb"nCells:\s*(\d+)", stream.read(4096)):
                    cells = int(match[1])
    return dict(run, checkMesh=mesh, cells=cells)


class ByteCounter:
    """A write sink for measuring the exact dry-run gzip payload."""

    def __init__(self):
        self.size = 0

    def write(self, data):
        self.size += len(data)
        return len(data)


def write_payload(case, dest, path, compress, size):
    if dest is None and not compress:
        return size
    if dest is None:
        output = nullcontext(ByteCounter())
    else:
        target = dest / (str(path) + ".gz" if compress else path)
        target.parent.mkdir(parents=True, exist_ok=True)
        output = target.open("xb")
    with (case / path).open("rb") as src, output as out:
        if compress:
            with gzip.GzipFile(
                filename="", fileobj=out, mode="wb", compresslevel=1, mtime=0
            ) as stream:
                shutil.copyfileobj(src, stream, length=1024 * 1024)
        else:
            shutil.copyfileobj(src, out)
    return out.size if dest is None else target.stat().st_size


def candidate(path):
    """Group regenerable outputs only. Omitted inputs are never candidates."""
    first = path.parts[0]
    if len(path.parts) > 1:
        if re.fullmatch(r"processors?\d+(?:_\d+-\d+)?|dynamicCode", first):
            return first
        if re.fullmatch(NUMBER, first) and float(first) > 0:
            return first
        if first == "constant" and "polyMesh" in path.parts:
            return "/".join(path.parts[: path.parts.index("polyMesh") + 1])
    return None


def keep(
    case: Path, destination: Path | None = None, *, window=WINDOW, limit_pct=LIMIT_PCT
):
    """With no destination, measure a preview without creating any files."""
    # Domain: window a whole number >= 1, limit_pct finite and >= 0 (percent).
    # validate refuses bool, NumPy bool, None, NaN, complex, text and timedelta64.
    count = validate.positive("window", window)
    if not count.is_integer():
        raise ValueError(f"window must be a whole number of samples, got {window!r}")
    window = int(count)
    limit_pct = validate.non_negative("limit_pct", limit_pct)
    case = case.resolve(strict=True)
    if destination is not None:
        if destination.is_symlink():
            raise FileExistsError(destination)
        destination = destination.resolve()
        if destination.is_relative_to(case):
            raise ValueError("keep destination must be outside the case")
    files = {}
    links = []
    for path, info in entries(case):
        if not stat.S_ISREG(info.st_mode):
            links.append(path.as_posix())
        else:
            files[path] = info.st_size
    if Path("system/controlDict") not in files and not {
        "system",
        "system/controlDict",
    }.intersection(links):
        raise ValueError("missing system/controlDict")
    logs, dictionaries, histories = [], [], []
    candidates = Counter()
    for path, size in files.items():
        first = path.parts[0]
        if (
            first in {"system", "constant"}
            and not {"polyMesh", "triSurface", "extendedFeatureEdgeMesh"}.intersection(
                path.parts
            )
            and not re.search(r"\.(?:stl|obj|eMesh)(?:\.gz)?$", path.name, re.I)
        ):
            dictionaries.append(path)
        elif first == "postProcessing" and re.match(
            r"(?:force|moment|coefficient).*\.dat(?:\.gz)?$", path.name, re.I
        ):
            histories.append(path)
        elif first == "logs" or (
            len(path.parts) == 1 and re.search(r"^log(?:[._-]|$)|\.log(?:\.|$)", first)
        ):
            logs.append(path)
        elif group := candidate(path):
            candidates[group] += size

    compressed = {path for path in logs if path.suffix != ".gz"}
    for path in compressed:
        if Path(str(path) + ".gz") in files:
            raise ValueError(f"gzip output name collision: {path}")
    summary = {
        "before_bytes": sum(files.values()),
        "could_go_bytes": dict(candidates),
        "skipped_links": links,
        **run_facts(case, files, logs),
        **convergence(case, histories, window, limit_pct, links),
    }
    if destination is not None:
        destination.mkdir(mode=0o700, parents=True, exist_ok=False)
    payload = sum(
        write_payload(case, destination, path, path in compressed, files[path])
        for path in dictionaries + histories + logs
    )
    # Include the summary itself, accounting for the digits of its size.
    summary["after_bytes"] = payload
    while True:
        encoded = (json.dumps(summary, indent=2, allow_nan=False) + "\n").encode()
        if summary["after_bytes"] == payload + len(encoded):
            break
        summary["after_bytes"] = payload + len(encoded)
    if destination is not None:
        with (destination / "summary.json").open("xb") as out:
            out.write(encoded)
    return summary


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    copy = commands.add_parser("keep", help="measure or copy a case")
    copy.add_argument("case", type=Path)
    output = copy.add_mutually_exclusive_group(required=True)
    output.add_argument(
        "--dry-run", action="store_true", help="measure without writing"
    )
    output.add_argument("--output", type=Path, help="new directory outside the case")
    copy.add_argument("--window", type=int, default=WINDOW, help="samples per window")
    copy.add_argument("--limit-pct", type=float, default=LIMIT_PCT)
    diff = commands.add_parser("compare", help="compare files and link text")
    diff.add_argument("left", type=Path)
    diff.add_argument("right", type=Path)
    args = parser.parse_args()
    try:
        if args.command == "keep":
            report = keep(
                args.case, args.output, window=args.window, limit_pct=args.limit_pct
            )
        else:
            report = compare(args.left, args.right)
        print(json.dumps(report, indent=2, allow_nan=False))
    except (OSError, ValueError, EOFError) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
