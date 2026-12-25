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
load. ``run_pipeline`` calls each stage as ``stage(spec, work_dir,
upstream)``, where ``upstream`` is the list of artifacts so far. After each
stage it checks every declared output exists and has at least ``min_bytes``
bytes. It stops at the first failure (exception or failed check) and never
calls a later stage.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from pathlib import Path, PurePosixPath
from typing import Any, Callable, Mapping

import yaml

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
    if p.is_absolute() or ".." in p.parts or Path(rel).is_absolute():
        raise ValueError(f"{stage}: output path {rel!r} must stay inside work_dir")
    return rel


def validate_config(data: Any) -> dict:
    """Validate a config mapping; return a normalised copy."""
    _check_keys("config", data, _TOP_KEYS)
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
        min_bytes = spec["checks"]["min_bytes"]
        if isinstance(min_bytes, bool) or not isinstance(min_bytes, int) or min_bytes < 1:
            raise ValueError(f"{name}: checks.min_bytes must be an integer >= 1")
        out.append({
            "name": name,
            "inputs": dict(spec["inputs"]),
            "outputs": [_output_path(name, r) for r in outputs],
            "checks": {"min_bytes": min_bytes},
        })
    return {"name": str(data["name"]), "stages": out}


def load_config(path: str | Path) -> dict:
    """Read and validate a pipeline YAML file."""
    return validate_config(yaml.safe_load(Path(path).read_text(encoding="utf-8")))


def run_pipeline(
    config: dict, stages: Mapping[str, StageFn], *, work_dir: str | Path
) -> PipelineResult:
    """Run the injected stage callables in order with output checks between them."""
    config = validate_config(config)
    missing = [n for n in STAGE_ORDER if not callable(stages.get(n))]
    if missing:
        raise ValueError(f"no callable for stages {missing}")
    work_dir = Path(work_dir)
    work_dir.mkdir(parents=True, exist_ok=True)
    result = PipelineResult(status="completed")
    for spec in config["stages"]:
        name = spec["name"]
        try:
            stages[name](spec, work_dir, list(result.artifacts))
        except Exception as exc:  # noqa: BLE001 - recorded, run stops
            return _fail(result, name, f"stage raised {type(exc).__name__}: {exc}")
        produced = []
        for rel in spec["outputs"]:
            path = work_dir / rel
            if not path.is_file():
                return _fail(result, name, f"declared output {rel} was not written")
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


def _fail(result: PipelineResult, stage: str, reason: str) -> PipelineResult:
    result.status = "failed"
    result.failed_stage = stage
    result.reason = reason
    return result
