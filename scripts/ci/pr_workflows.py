"""Filter the docs and atlas workflow calls using the PR merge diff."""

import re

import yaml

from fast_gate import (
    ROOT, WORKFLOW_SOURCES, atlas_basis, changed_files, recorded_runs, write_outputs,
)

SHARED = {
    ".github/workflows/pr-docs-atlas.yml", "scripts/ci/pr_workflows.py",
    "scripts/ci/fast_gate.py", WORKFLOW_SOURCES,
    "pyproject.toml", "uv.lock", "uv.toml", "pytest.ini", "conftest.py", "tests/conftest.py",
    "src/digitalmodel/__init__.py",
}

# Inputs of MkDocs, the brand guard, routing contract and structure link check.
ROUTING = "docs/registry/module-routing.yaml"
DOCS = {
    ".github/workflows/docs.yml", ".github/workflows/pages.yml", "mkdocs.yml",
    "scripts/brand_guard.py", "tests/docs/test_digitalmodel_routing_contract.py",
    "README.md", "ROADMAP.md", "AGENTS.md", "docs/README.md", "docs/domains/README.md",
    "docs/maps/digitalmodel-operator-map.md", ROUTING,
    "src/digitalmodel/engine.py", "src/digitalmodel/aqg/diffraction.py",
    "config/markdown-link-check.json", "config/repo_structure.yml",
    "docs/plans/2026-05-07-issue-596-repo-structure-normalization.md",
}
DOCS_DIRS = (
    "docs/api/", "docs/standards/", "tests/repo_structure/", "src/digitalmodel/reporting/assets/",
    "tests/asset_integrity/test_data/synthetic_riser_inspection/", "tests/drilling_riser/fixtures/",
    "atlases/drilling_riser_operability/",
)
ATLAS = {
    ".github/workflows/parametric-atlas-drift.yml", "src/digitalmodel/legacy_evidence.py",
    "docs/plans/parametric-refresh/historical-provenance.md",
}
ATLAS_DIRS = ("atlases/", "src/digitalmodel/parametric/", "tests/parametric/")


def routing_inputs() -> set[str]:
    """Files checked by name in the routing contract."""
    modules = yaml.safe_load((ROOT / ROUTING).read_text(encoding="utf-8"))["modules"]
    rows = {row["module"]: row for row in modules}
    study = rows["asset_integrity"]["screening_study"]
    return {
        *rows["asset_integrity"]["report_navigation"], study["spec"], study["diagnostic"],
        rows["aqg"]["owner_wiki"], *rows["aqg"]["key_tests"],
    }


def select(paths: list[str]) -> dict[str, bool]:
    """Use the same generator dependencies and atlas fingerprints as the fast gate."""
    changed = set(paths)
    if changed & SHARED:
        return {"docs": True, "atlas": True}
    runs = recorded_runs(paths)
    docs = bool(runs["pages"] or changed & DOCS or changed & routing_inputs()) or any(
        path.startswith(DOCS_DIRS) or re.fullmatch(r"src/digitalmodel/[^/]+/__init__\.py", path)
        for path in changed
    )
    atlas = bool(runs["atlases"] or changed & ATLAS or changed & atlas_basis()) or any(
        path.startswith(ATLAS_DIRS) or re.fullmatch(r"examples/workflows/[^/]+-atlas-query/input\.yml", path)
        for path in changed
    )
    return {"docs": docs, "atlas": atlas}


if __name__ == "__main__":
    # HEAD is the PR merge. --no-renames includes both sides of a move.
    selected = select(changed_files("HEAD^1", "HEAD"))
    print(selected)
    write_outputs({key: str(value).lower() for key, value in selected.items()})
