"""Build a workflow's parametric atlas from its registry declaration.

Importable core shared by the ``scripts/parametric/build_atlas.py`` CLI and the
``refresh --apply`` path, so a stale atlas can be regenerated programmatically.
"""

from __future__ import annotations

import subprocess
from pathlib import Path

from digitalmodel.parametric import refresh
from digitalmodel.parametric.atlas import Atlas, Axis
from digitalmodel.parametric.generate import generate_atlas_adaptive

REPO_ROOT = Path(__file__).resolve().parents[3]


def _git_sha(repo_root: Path) -> str:
    try:
        return subprocess.check_output(
            ["git", "-C", str(repo_root), "rev-parse", "--short", "HEAD"], text=True
        ).strip()
    except Exception:  # pragma: no cover - provenance best-effort
        return "unknown"


def build_atlas_from_registry(
    workflow_id: str,
    repo_root: Path = REPO_ROOT,
    atlas_root: Path | None = None,
) -> Atlas:
    row = refresh._row(workflow_id)
    block = row.get("parametric")
    if not block:
        raise ValueError(f"{workflow_id} has no parametric: block")
    basename = row["basename"]
    atlas = generate_atlas_adaptive(
        basename=basename,
        physics=block["physics"],
        response=block["response"],
        axes=[Axis.from_dict(a) for a in block["axes"]],
        response_kwargs=block.get("response_kwargs", {}),
        tolerance=float(block.get("tolerance", {}).get("threshold", 0.10)),
        code_version=_git_sha(repo_root),
        standards=refresh.STANDARDS.get(basename, []),
        input_template=repo_root / row["input"],
        workflow_id=workflow_id,
        content_fingerprint=refresh.content_fingerprint(workflow_id, repo_root),
    )
    atlas.provenance["content_fingerprint_scheme"] = refresh.FINGERPRINT_SCHEME
    _save_gated(atlas, Path(atlas_root or (repo_root / "atlases")))
    return atlas


FAILED_BUILDS = ".failed-builds"


def _save_gated(atlas: Atlas, root: Path) -> Path:
    """Save the build; only a build that passes validation touches the live atlas.

    A failed build is written under ``<root>/.failed-builds/`` as evidence and
    never touches ``<root>/<basename>/`` or its ``default.txt``. The atlas id
    hashes the generator inputs and the content fingerprint, not the generator
    code, so a failed rebuild can share the id of the live atlas; saving it
    there first would overwrite the live files (review r4, #2122). Returns the
    directory written.
    """
    if atlas.validation.get("passes") is True:
        return atlas.save(root)
    return atlas.save(Path(root) / FAILED_BUILDS)
