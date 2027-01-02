"""Pipeline config loader and staged orchestrator.

Config (YAML)::

    name: <text>
    stages:            # exactly geometry, mesh, solve, post, in that order
      - name: geometry
        inputs: {...}            # mapping passed to the stage callable
        outputs: [rel/path, ...] # declared artifacts, relative to work_dir
        checks: {min_bytes: 1}   # output check; min_bytes >= 1

Unknown keys, missing stages, stages out of order, empty output lists,
absolute or escaping output paths and ``min_bytes`` below 1 are refused at
load; on Windows-style text, a drive (``C:x``) or a ``..`` part split on
``\\`` counts as escaping too. ``run_pipeline`` calls each stage as
``stage(spec, work_dir, upstream)``, where ``upstream`` is the list of
artifacts so far. After each stage it checks every declared output exists,
was written or replaced during this call (its stat signature differs from
the one taken just before the call, so a file left by an earlier run in the
same ``work_dir`` does not pass), resolves inside ``work_dir`` and has at
least ``min_bytes`` bytes. It stops at the first failure (exception or failed
check) and never calls a later stage.

Accepted input domain:

- ``name``: non-blank text.
- ``checks.min_bytes``: a Python or NumPy integer >= 1, checked with
  ``digitalmodel.common.validate.positive``; booleans, NumPy booleans, floats
  (even whole ones), NaN, infinity, None, masked entries, 0-d arrays,
  timedelta, datetime, complex and text are refused.
- ``stages`` (``run_pipeline``): a mapping from stage name to callable.
- ``work_dir``: non-blank text or an ``os.PathLike``.
"""

from __future__ import annotations

import os
from dataclasses import dataclass, field
from pathlib import Path, PurePosixPath, PureWindowsPath
from typing import Any, Callable, Mapping

import numpy as np
import yaml

from digitalmodel.common.validate import positive

STAGE_ORDER = ("geometry", "mesh", "solve", "post")
_TOP_KEYS = {"name", "stages"}
_STAGE_KEYS = {"name", "inputs", "outputs", "checks"}
_CHECK_KEYS = {"min_bytes"}

StageFn = Callable[[dict, Path, list["Artifact"]], Any]


@dataclass(frozen=True)
class Artifact:
    stage: str
    path: Path


@dataclass
class PipelineResult:
    status: str  # "completed" or "failed"
    artifacts: list[Artifact] = field(default_factory=list)
    failed_stage: str | None = None
    reason: str | None = None

    def to_record(self) -> dict:
        """Diagnostic record: status, failed stage, reason, artifacts so far."""
        return {
            "status": self.status,
            "failed_stage": self.failed_stage,
            "reason": self.reason,
            "artifacts": [{"stage": a.stage, "path": str(a.path)} for a in self.artifacts],
        }


def _check_keys(where: str, data: Any, allowed: set[str]) -> None:
    if not isinstance(data, dict):
        raise ValueError(f"{where} must be a mapping")
    unknown = sorted(set(data) - allowed)
    missing = sorted(allowed - set(data))
    if unknown or missing:
        raise ValueError(f"{where}: unknown keys {unknown}, missing keys {missing}")


def _output_path(stage: str, rel: Any) -> str:
    if not isinstance(rel, str) or not rel.strip():
        raise ValueError(f"{stage}: output paths must be non-empty text")
    p = PurePosixPath(rel)
    w = PureWindowsPath(rel)
    if (
        p.is_absolute() or ".." in p.parts or Path(rel).is_absolute()
        or w.drive or w.root or ".." in w.parts
    ):
        raise ValueError(f"{stage}: output path {rel!r} must stay inside work_dir")
    return rel


def _min_bytes(stage: str, value: Any) -> int:
    where = f"{stage}: checks.min_bytes"
    try:
        number = positive(where, value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{where} must be an integer >= 1 ({exc})") from exc
    # positive() has refused bool, np.bool_, timedelta64, datetime64, complex,
    # masked, None and text; only whole-number types remain to be told apart.
    integral = isinstance(value, int) or (
        isinstance(value, np.generic) and value.dtype.kind in "iu"
    )
    if not integral or number < 1:
        raise ValueError(f"{where} must be an integer >= 1, got {value!r}")
    return int(value)


def validate_config(data: Any) -> dict:
    """Validate a config mapping; return a normalised copy."""
    _check_keys("config", data, _TOP_KEYS)
    if not isinstance(data["name"], str) or not data["name"].strip():
        raise ValueError(f"config name must be non-blank text, got {data['name']!r}")
    stages = data["stages"]
    if not isinstance(stages, list):
        raise ValueError("stages must be a list")
    names = [s.get("name") if isinstance(s, dict) else None for s in stages]
    if tuple(names) != STAGE_ORDER:
        raise ValueError(f"stages must be exactly {list(STAGE_ORDER)} in order, got {names}")
    out = []
    for spec in stages:
        name = spec["name"]
        _check_keys(f"stage {name}", spec, _STAGE_KEYS)
        if not isinstance(spec["inputs"], dict):
            raise ValueError(f"{name}: inputs must be a mapping")
        outputs = spec["outputs"]
        if not isinstance(outputs, list) or not outputs:
            raise ValueError(f"{name}: at least one declared output is required")
        _check_keys(f"{name}.checks", spec["checks"], _CHECK_KEYS)
        min_bytes = _min_bytes(name, spec["checks"]["min_bytes"])
        out.append({
            "name": name,
            "inputs": dict(spec["inputs"]),
            "outputs": [_output_path(name, r) for r in outputs],
            "checks": {"min_bytes": min_bytes},
        })
    return {"name": data["name"], "stages": out}


def load_config(path: str | Path) -> dict:
    """Read and validate a pipeline YAML file."""
    return validate_config(yaml.safe_load(Path(path).read_text(encoding="utf-8")))


def run_pipeline(
    config: dict, stages: Mapping[str, StageFn], *, work_dir: str | Path
) -> PipelineResult:
    """Run the injected stage callables in order with output checks between them."""
    config = validate_config(config)
    if not isinstance(stages, Mapping):
        raise ValueError(f"stages must be a mapping of stage name to callable, got {stages!r}")
    missing = [n for n in STAGE_ORDER if not callable(stages.get(n))]
    if missing:
        raise ValueError(f"no callable for stages {missing}")
    if isinstance(work_dir, str):
        if not work_dir.strip():
            raise ValueError("work_dir must be non-blank text or a path")
    elif not isinstance(work_dir, os.PathLike):
        raise ValueError(f"work_dir must be text or a path, got {work_dir!r}")
    work_dir = Path(work_dir)
    work_dir.mkdir(parents=True, exist_ok=True)
    root = work_dir.resolve()
    result = PipelineResult(status="completed")
    for spec in config["stages"]:
        name = spec["name"]
        before = {rel: _signature(work_dir / rel) for rel in spec["outputs"]}
        try:
            stages[name](spec, work_dir, list(result.artifacts))
        except Exception as exc:  # noqa: BLE001 - recorded, run stops
            return _fail(result, name, f"stage raised {type(exc).__name__}: {exc}")
        produced = []
        for rel in spec["outputs"]:
            path = work_dir / rel
            if not path.is_file():
                return _fail(result, name, f"declared output {rel} was not written")
            if not path.resolve().is_relative_to(root):
                return _fail(result, name, f"declared output {rel} resolves outside work_dir")
            if before[rel] is not None and _signature(path) == before[rel]:
                return _fail(
                    result, name,
                    f"declared output {rel} was not written in this run "
                    "(unchanged since before the stage)",
                )
            size = path.stat().st_size
            if size < spec["checks"]["min_bytes"]:
                return _fail(
                    result, name,
                    f"declared output {rel} has {size} bytes, "
                    f"below min_bytes {spec['checks']['min_bytes']}",
                )
            produced.append(Artifact(stage=name, path=path))
        result.artifacts.extend(produced)
    return result


def _signature(path: Path) -> tuple[int, int, int, int, int] | None:
    """Stat signature of an existing file, or None when there is none.

    ``st_ctime_ns`` changes on every write and ``st_ino`` on a rename-replace,
    so a stage that rewrites a file with the same bytes still changes it.
    """
    try:
        st = path.stat()
    except OSError:
        return None
    return (st.st_dev, st.st_ino, st.st_size, st.st_mtime_ns, st.st_ctime_ns)


def _fail(result: PipelineResult, stage: str, reason: str) -> PipelineResult:
    result.status = "failed"
    result.failed_stage = stage
    result.reason = reason
    return result
