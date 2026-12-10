"""The result envelope every tool returns."""

from __future__ import annotations

import hashlib
import json
import tomllib
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

import digitalmodel

NOTICE = "Screening result. Verify with a qualified engineer before use."
CHANGELOG_URL = (
    "https://github.com/vamseeachanta/digitalmodel/blob/{commit}/CHANGELOG.md"
)


@dataclass(frozen=True)
class Outcome:
    """What a tool computes, before the envelope is put around it."""

    result: dict[str, Any]
    method: str
    references: list[str]
    assumptions: list[str]
    validity_range: list[str]
    warnings: list[str] = field(default_factory=list)


def input_hash(tool: str, arguments: dict[str, Any]) -> str:
    """sha256 of the tool name and the arguments in canonical JSON."""
    canonical = json.dumps([tool, arguments], sort_keys=True, separators=(",", ":"))
    return hashlib.sha256(canonical.encode("utf-8", "surrogatepass")).hexdigest()


def package_version() -> str:
    """Version of the code that runs.

    In a source checkout the installed metadata can belong to an older
    install, so the ``pyproject.toml`` beside ``src`` is read first.
    """
    pyproject = Path(__file__).resolve().parents[3] / "pyproject.toml"
    if pyproject.is_file():
        project = tomllib.loads(pyproject.read_text(encoding="utf-8")).get(
            "project", {}
        )
        if project.get("name") == "digitalmodel":
            return project["version"]
    return digitalmodel.__version__


def build_envelope(
    *,
    tool: str,
    arguments: dict[str, Any],
    arguments_hash: str,
    outcome: Outcome,
    functions: tuple[str, ...],
    links: dict[str, str | None],
    version: str,
    commit: str,
) -> dict[str, Any]:
    """Put inputs, provenance, basis and the notice around a result."""
    return {
        "notice": NOTICE,
        "tool": tool,
        "result": outcome.result,
        "warnings": outcome.warnings,
        "method": {"description": outcome.method, "references": outcome.references},
        "assumptions": outcome.assumptions,
        "validity_range": outcome.validity_range,
        "inputs": arguments,
        "input_hash": f"sha256:{arguments_hash}",
        "code": {
            "package": "digitalmodel",
            "version": version,
            "commit": commit,
            "functions": list(functions),
        },
        "links": {**links, "changelog": CHANGELOG_URL.format(commit=commit)},
    }
