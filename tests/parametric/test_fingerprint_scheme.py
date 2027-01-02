"""Atlas staleness counts code changes only (fingerprint scheme ast-v2).

A docstring, comment or formatting edit to a response module used to change the
raw-byte fingerprint, fail the Parametric atlas drift check and force a rebuild
into a new atlas folder (pull requests #5717, #5738, #5740, #5745). These tests
pin both directions on a committed atlas: such an edit leaves it current, and a
code edit still makes it stale. No atlas value is computed or compared here.
"""

from __future__ import annotations

import ast
import json
import subprocess
from pathlib import Path

import pytest

from digitalmodel.parametric import fingerprint as schemes
from digitalmodel.parametric import historical_provenance as history
from digitalmodel.parametric import refresh

WORKFLOW = "riser-fatigue"
SOURCE = refresh.REPO_ROOT / "src/digitalmodel/riser_fatigue/touchdown.py"
ORIGINAL = SOURCE.read_bytes()


def _edit_docstrings_comments_and_layout(data: bytes) -> bytes:
    edited = data.replace(b'"""', b'"""Edited module summary.\n', 1)
    edited = edited.replace(b"\ndef ", b"\n# a new comment\n\n\ndef ", 1)
    tree, before = ast.parse(edited), ast.parse(data)
    assert ast.get_docstring(tree) != ast.get_docstring(before)
    return edited + b"\n# trailing comment\n"


def _edit_code(data: bytes) -> bytes:
    return data + b"\n_EDITED_CONSTANT = 1\n"


@pytest.fixture
def edited_source(monkeypatch):
    """Serve modified bytes for the touchdown module without touching the file."""
    original_read = Path.read_bytes

    def apply(edit):
        def read_bytes(path):
            raw = original_read(path)
            return edit(raw) if Path(path) == SOURCE else raw
        monkeypatch.setattr(Path, "read_bytes", read_bytes)

    return apply


def test_the_module_is_part_of_the_basis():
    assert SOURCE.relative_to(refresh.REPO_ROOT).as_posix() in refresh.SOURCE_FILES["riser_fatigue"]


def test_docstring_comment_and_layout_edits_keep_the_committed_atlas_current(edited_source):
    before = refresh.content_fingerprint(WORKFLOW)
    legacy_before = refresh.content_fingerprint(WORKFLOW, scheme=schemes.LEGACY)
    edited_source(_edit_docstrings_comments_and_layout)
    assert refresh.content_fingerprint(WORKFLOW) == before
    # The raw-byte scheme moved: this is the rebuild the change removes.
    assert refresh.content_fingerprint(WORKFLOW, scheme=schemes.LEGACY) != legacy_before
    status = refresh.refresh_status(WORKFLOW)
    assert status["stale"] is False, status


def test_a_code_edit_still_makes_the_committed_atlas_stale(edited_source):
    before = refresh.content_fingerprint(WORKFLOW)
    edited_source(_edit_code)
    assert refresh.content_fingerprint(WORKFLOW) != before
    status = refresh.refresh_status(WORKFLOW)
    assert status["stale"] is True
    assert status["reason"] == "basis changed since build"
    assert refresh.main([]) == 1


def test_an_ast_v2_record_follows_the_same_rule(edited_source):
    provenance = {"content_fingerprint": refresh.content_fingerprint(WORKFLOW),
                  "content_fingerprint_scheme": schemes.AST}
    edited_source(_edit_docstrings_comments_and_layout)
    assert refresh.basis_status(WORKFLOW, provenance) == (False, "current")
    edited_source(_edit_code)
    assert refresh.basis_status(WORKFLOW, provenance)[0] is True


def test_a_legacy_record_outside_the_equivalence_table_is_stale():
    provenance = {"content_fingerprint": "0" * 64}
    assert refresh.basis_status(WORKFLOW, provenance)[0] is True


@pytest.mark.parametrize("code", [
    "def f(x):\n    '''Doc.'''\n    return x + 1\n",
    "class C:\n    'Doc.'\n    def m(self):\n        \"\"\"Doc.\"\"\"\n        return 2\n",
    "async def g():\n    'Doc.'\n    return 3\n",
])
def test_docstrings_at_every_level_are_ignored(code):
    stripped = code.replace("'''Doc.'''", "").replace("'Doc.'", "").replace('"""Doc."""', "")
    assert schemes.code_text(code.encode()) == schemes.code_text(stripped.encode())


@pytest.mark.parametrize("before,after", [
    ("x = 1\n", "x = 1.0\n"),
    ("x = 1\n", "x = True\n"),
    ("x = 'a'\n", "x = 'b'\n"),
    ("def f():\n    y = 1\n    'not a docstring'\n", "def f():\n    y = 1\n"),
    ("def f(x):\n    return x * 2\n", "def f(x):\n    return x ** 2\n"),
])
def test_code_and_constants_still_count(before, after):
    assert schemes.code_text(before.encode()) != schemes.code_text(after.encode())


def test_a_module_that_does_not_parse_is_hashed_by_its_bytes():
    assert schemes.code_text(b"def (") != schemes.code_text(b"def  (")


def test_legacy_scheme_reproduces_the_stored_fingerprints():
    """The committed records were written by the raw-byte scheme; it is unchanged."""
    from digitalmodel.parametric.atlas import Atlas

    for workflow_id in refresh.parametric_workflow_ids():
        atlas = Atlas.load(refresh.DEFAULT_ATLAS_ROOT, refresh._row(workflow_id)["basename"])
        if "content_fingerprint_scheme" in atlas.provenance:
            continue
        stored = atlas.provenance["content_fingerprint"]
        if stored == refresh.content_fingerprint(workflow_id, scheme=schemes.LEGACY):
            pair = refresh.legacy_equivalence()[stored]
            assert pair["workflow_id"] == workflow_id
            assert pair[schemes.AST] == refresh.content_fingerprint(workflow_id)


def test_equivalence_table_names_committed_legacy_manifests():
    import yaml

    records = refresh.legacy_equivalence()
    assert records
    for legacy, pair in records.items():
        manifest = refresh.REPO_ROOT / pair["manifest"]
        provenance = yaml.safe_load(manifest.read_text(encoding="utf-8"))["provenance"]
        assert provenance["content_fingerprint"] == legacy
        assert provenance["workflow_id"] == pair["workflow_id"]
        assert "content_fingerprint_scheme" not in provenance


# -- only the final build of a branch is kept -------------------------------

def _git(root: Path, *args: str) -> str:
    return subprocess.run(["git", "-C", str(root), *args], check=True,
                          capture_output=True, text=True).stdout


@pytest.fixture
def disposable_repo(tmp_path, monkeypatch):
    """A repository whose main holds atlas ``on-main``; the branch adds ``branch-1``."""
    root = tmp_path / "repo"
    atlases = root / "atlases"
    for folder in ("on-main",):
        (atlases / "demo" / folder).mkdir(parents=True)
        (atlases / "demo" / folder / "manifest.yaml").write_text("provenance: {}\n")
    index = {"atlases": [{"manifest": "atlases/demo/on-main/manifest.yaml"}]}
    (root / history.INDEX).write_text(json.dumps(index))
    _git(root, "init", "-q", "-b", "main")
    _git(root, "-c", "user.name=t", "-c", "user.email=t@example.invalid", "add", ".")
    _git(root, "-c", "user.name=t", "-c", "user.email=t@example.invalid", "commit", "-qm", "base")
    _git(root, "update-ref", "refs/remotes/origin/main", "HEAD")
    (atlases / "demo" / "branch-1").mkdir()
    (atlases / "demo" / "branch-1" / "manifest.yaml").write_text("provenance: {}\n")
    index["atlases"].append({"manifest": "atlases/demo/branch-1/manifest.yaml"})
    (root / history.INDEX).write_text(json.dumps(index))
    monkeypatch.setattr(refresh, "REPO_ROOT", root)
    monkeypatch.setattr(refresh, "DEFAULT_ATLAS_ROOT", atlases)
    return root


def _manifests(root: Path) -> list[str]:
    return [row["manifest"] for row in history.load_index(root)["atlases"]]


def test_a_superseded_branch_build_is_removed_with_its_entry(disposable_repo):
    removed = refresh.prune_intermediate("demo", "branch-1", "branch-2")
    assert removed == "atlases/demo/branch-1"
    assert not (disposable_repo / removed).exists()
    assert _manifests(disposable_repo) == ["atlases/demo/on-main/manifest.yaml"]


def test_a_folder_on_main_is_never_removed(disposable_repo):
    assert refresh.prune_intermediate("demo", "on-main", "branch-2") is None
    assert (disposable_repo / "atlases/demo/on-main/manifest.yaml").is_file()
    assert len(_manifests(disposable_repo)) == 2


def test_nothing_is_removed_when_the_base_is_unknown(disposable_repo):
    _git(disposable_repo, "update-ref", "-d", "refs/remotes/origin/main")
    assert refresh.prune_intermediate("demo", "branch-1", "branch-2") is None
    assert (disposable_repo / "atlases/demo/branch-1").is_dir()


def test_the_live_atlas_is_never_removed(disposable_repo):
    assert refresh.prune_intermediate("demo", "branch-1", "branch-1") is None
    assert (disposable_repo / "atlases/demo/branch-1").is_dir()


def test_a_branch_entry_is_rerecorded_after_a_code_neutral_edit(disposable_repo, monkeypatch):
    (disposable_repo / "atlases/demo/default.txt").write_text("branch-1\n")
    monkeypatch.setattr(refresh, "_row", lambda wid: {"basename": "demo"})
    calls = []

    def stale_digests(row, root):
        raise history.EvidenceError("Source digest mismatch: touchdown.py")

    def regenerate(workflow_id, manifest, root):
        calls.append(manifest)
        return {"manifest": manifest, "source_publication": history.REGENERATION, "new": True}

    monkeypatch.setattr(history, "verify_checkout", stale_digests)
    monkeypatch.setattr(history, "regeneration_record", regenerate)
    index = json.loads((disposable_repo / history.INDEX).read_text())
    index["atlases"][1]["source_publication"] = history.REGENERATION
    (disposable_repo / history.INDEX).write_text(json.dumps(index))
    assert refresh.rerecord_unpublished("demo-workflow") == "atlases/demo/branch-1/manifest.yaml"
    assert calls == ["atlases/demo/branch-1/manifest.yaml"]
    rows = {row["manifest"]: row for row in history.load_index(disposable_repo)["atlases"]}
    assert rows["atlases/demo/branch-1/manifest.yaml"]["new"] is True
    # An entry that main holds is never rewritten.
    (disposable_repo / "atlases/demo/default.txt").write_text("on-main\n")
    assert refresh.rerecord_unpublished("demo-workflow") is None
