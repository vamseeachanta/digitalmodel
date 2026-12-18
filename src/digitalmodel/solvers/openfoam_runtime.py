"""Resolve one OpenCFD installation per run. Also used directly by cfd_chain.sh.

Keep this module standard-library only. Deployed shell scripts need to run
before the digitalmodel package or the CFD Python environment is available.
"""
from __future__ import annotations

import json
import os
import platform
import re
import sys
import time
from dataclasses import dataclass
from pathlib import Path
from subprocess import PIPE, run


@dataclass(frozen=True)
class OpenFOAM:
    root: Path

    @property
    def version(self) -> str:
        return "v" + self.root.name.removeprefix("openfoam")

    @property
    def metadata(self) -> dict[str, str]:
        return {"openfoam_version": self.version, "openfoam_path": str(self.root)}

    def environment(self) -> dict[str, str]:
        """Source the selected bashrc in isolation, preserving spaces in values."""
        proc = run(
            ["bash", "-c", 'source "$0" >/dev/null && env -0',
             str(self.root / "etc/bashrc")],
            stdout=PIPE, check=False, timeout=30,
        )
        env = dict(os.fsdecode(item).split("=", 1) for item in proc.stdout.split(b"\0") if item)
        if (proc.returncode or env.get("WM_PROJECT_DIR") != str(self.root)
                or env.get("WM_PROJECT_VERSION", "").lstrip("v") != self.version[1:]):
            raise RuntimeError(f"OpenFOAM environment mismatch loading {self.root}/etc/bashrc")
        return env


def resolve_openfoam(root: Path | None = None) -> OpenFOAM:
    """Honor an explicit release, otherwise pick the highest complete OpenCFD tree."""
    if root is None:
        root = Path(os.environ.get("OPENFOAM_ROOT", "/usr/lib/openfoam"))
    root = root.absolute()
    requested = os.environ.get("OPENFOAM_VERSION", "")
    if requested:
        match = re.fullmatch(r"(?:v|openfoam)?([0-9]{4})", requested)
        if not match:
            raise ValueError("OPENFOAM_VERSION must be NNNN, vNNNN or openfoamNNNN")
        candidates = [root / ("openfoam" + match[1])]
    else:
        # All release numbers have four digits, so lexical and numeric order agree.
        candidates = sorted(root.glob("openfoam" + "[0-9]" * 4), reverse=True)
    for path in candidates:
        bashrc = path / "etc/bashrc"
        if bashrc.is_file() and os.access(bashrc, os.R_OK):
            return OpenFOAM(path)
    raise FileNotFoundError(
        f"No readable OpenCFD {requested or 'openfoamNNNN'} installation under {root} "
        "(expected etc/bashrc)"
    )


def run_metadata(foam: OpenFOAM) -> dict:
    """Public hardware details only, without host or user identifiers."""
    return {**foam.metadata, "architecture": platform.machine(), "logical_cpus": os.cpu_count()}


def recorded_run(row: dict) -> dict:
    """Carry the solve host's metadata through offline reduction, including legacy rows."""
    fields = ("openfoam_version", "openfoam_path", "architecture", "logical_cpus",
              "ranks", "runtime_s", "mesh_cells")
    return {key: row[key] for key in fields if key in row}


def mesh_cells(case: Path) -> int | None:
    """Read the polyMesh header without loading large ASCII or binary fields."""
    for name in ("constant/polyMesh/owner", "log.checkMesh", "log.blockMesh"):
        try:
            with (case / name).open("rb") as handle:
                match = re.search(rb"\b(?:nCells|cells):\s*(\d+)", handle.read(65536))
        except FileNotFoundError:
            continue
        if match:
            return int(match[1])
    return None


def write_shell_manifest(output: str, solver: str, ranks: str, start: str, rc: str) -> None:
    """Record the environment inherited from cfd_load_openfoam, even after an upgrade."""
    path = Path(output)
    foam = OpenFOAM(Path(os.environ["WM_PROJECT_DIR"]))
    record = {
        **run_metadata(foam), "solver": solver, "ranks": int(ranks),
        "mesh_cells": mesh_cells(path.parent), "exit_code": int(rc),
        "started_epoch": float(start), "runtime_s": round(time.time() - float(start), 3),
    }
    path.write_text(json.dumps(record, indent=2) + "\n", encoding="utf-8")


if __name__ == "__main__":
    try:
        if sys.argv[1:2] == ["--record"]:
            write_shell_manifest(*sys.argv[2:])
        else:
            print(resolve_openfoam().root)
    except (OSError, ValueError) as error:
        sys.exit(str(error))
