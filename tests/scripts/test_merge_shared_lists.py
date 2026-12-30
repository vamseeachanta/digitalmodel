"""Exercise real unmerged Git index entries without touching the working checkout."""

import json
import subprocess
import sys
from pathlib import Path

import pytest

from scripts.reporting import capability_report_inventory as builder
from scripts.reusable import merge_shared_lists as merge

SCRIPT = Path(merge.__file__)
ATLAS = "atlases/historical-provenance.json"
README = "docs/README.md"


def git(repo, *args, data=None):
    return subprocess.check_output(["git", *args], cwd=repo, input=data)


@pytest.fixture
def repo(tmp_path):
    git(tmp_path, "init", "-q")
    return tmp_path


def conflict(repo, path, *versions):
    for stage, blob in enumerate(versions, 1):
        oid = git(repo, "hash-object", "-w", "--stdin", data=blob).decode().strip()
        git(repo, "update-index", "--index-info", data=f"100644 {oid} {stage}\t{path}\n".encode())
    git(repo, "checkout", "--conflict=merge", "--", path)
    assert b"<<<<<<<" in (repo / path).read_bytes()


def run(repo, *args, code=0):
    result = subprocess.run(
        [sys.executable, SCRIPT, "--repo", repo, *args], capture_output=True, text=True, timeout=30
    )
    assert result.returncode == code, (result.stdout, result.stderr)
    return result.stdout + result.stderr


def table(*names):
    lines = [f"| [{name}](reports/modules/{name}/index.html) | Body |" for name in names]
    return ("Intro\n" + merge.REPORT_TABLE + "\n".join(lines) + "\n\nFooter\n").encode()


def atlas(*names):
    rows = [{"manifest": name, "sources": [name]} for name in names]
    return json.dumps({"schema": "historical-atlas-provenance-v1", "atlases": rows}).encode()


def test_dry_stage_and_repeat(repo):
    conflict(repo, README, table("a"), table("a", "c"), table("a", "b"))
    conflict(repo, ATLAS, atlas("a"), atlas("a", "b"), atlas("a", "c"))
    before = {p: (repo / p).read_bytes() for p in (README, ATLAS)}
    index = git(repo, "ls-files", "-u")
    dry = run(repo, "--dry")
    assert dry.count("verified ours=2 theirs=2 result=3") == 2
    assert index == git(repo, "ls-files", "-u")
    assert all((repo / p).read_bytes() == data for p, data in before.items())

    assert run(repo).count("staged ") == 2
    assert not git(repo, "ls-files", "-u")
    assert git(repo, "show", ":" + README) == table("a", "b", "c")
    assert json.loads(git(repo, "show", ":" + ATLAS)) == json.loads(atlas("a", "b", "c"))
    tree = git(repo, "write-tree")
    assert "No unmerged" in run(repo)
    assert git(repo, "write-tree") == tree
    assert not git(repo, "diff")


@pytest.mark.parametrize(
    "other,reason",
    [
        (atlas("a", "b").replace(b'["b"]', b'["c"]'), "competing values"),
        (atlas("c"), "base row deleted"),
        (atlas("a", "c", "c"), "duplicate key"),
        (b"{\n", "property name"),
    ],
)
def test_no_partial_resolution_of_unsafe_file(repo, other, reason):
    conflict(repo, ATLAS, atlas("a"), atlas("a", "b"), other)
    original = (repo / ATLAS).read_bytes()
    assert reason in run(repo, code=1)
    assert (repo / ATLAS).read_bytes() == original
    assert git(repo, "ls-files", "-u")


def test_names_manual_unknown_and_edited_conflicts(repo):
    for path in (".gitignore", "unknown file", README):
        conflict(repo, path, table("a"), table("a", "b"), table("a", "c"))
    (repo / README).write_bytes(b"partial manual resolution\n")
    index = git(repo, "ls-files", "-u")
    output = run(repo, code=1)
    assert all(name in output for name in (".gitignore", "unknown file", README))
    assert "edited" in output
    assert (repo / README).read_bytes() == b"partial manual resolution\n"
    assert index == git(repo, "ls-files", "-u")


def test_resolve_independent_file_beside_manual_conflict(repo):
    conflict(repo, README, table("a"), table("a", "b"), table("a", "c"))
    conflict(repo, ".gitignore", b"dir/\n", b"one/\n", b"two/\n")
    original = (repo / ".gitignore").read_bytes()
    output = run(repo, code=1)
    assert "staged docs/README.md" in output and "untouched '.gitignore'" in output
    assert git(repo, "show", ":" + README) == table("a", "b", "c")
    assert git(repo, "diff", "--name-only", "--diff-filter=U") == b".gitignore\n"
    assert (repo / ".gitignore").read_bytes() == original


def test_missing_checkout(repo):
    assert "missing repository" in run(repo / "missing", code=2)


@pytest.fixture
def observations(repo):
    (repo / "reports").mkdir()
    (repo / "reports/extra.html").write_bytes(b"<p>Unreviewed</p>")
    git(repo, "add", "reports/extra.html")
    observations = {
        "source_revision": "a" * 40,
        "observed_at": "2026-01-01T00:00:00Z",
        "revision_history": [{"revision": "1", "date": "2026-01-01", "change": "Initial"}],
        "scope_roots": ["reports"],
        "reports": [
            {
                "id": "example",
                "capability": "Synthetic",
                "criterion": "Documented",
                "observation": "Unavailable",
                "evidence_status": "MISSING",
                "qualification": "UNKNOWN",
                "limitations": ["No report"],
                "report_path": None,
                "generator_path": None,
                "test_paths": [],
                "proposed_card_link": None,
                "evidence_refs": [],
                "source_digests": {},
            }
        ],
    }
    return observations


def test_regenerate_from_reviewed_observations(repo, observations):
    expected = builder.build_inventory(repo, observations)
    assert any(gap["kind"] == "coverage" for gap in expected["gaps"])
    versions = []
    pages = []
    for count in range(3):
        expected["generated"]["discovered_report_count"] = count
        versions.append(json.dumps(expected, indent=2).encode())
        pages.append(builder.render_html(expected).encode())
    conflict(repo, merge.INVENTORY + ".json", *versions)
    conflict(repo, merge.INVENTORY + ".html", *pages)
    assert run(repo, "--dry").count("would stage") == 2
    assert run(repo).count("regenerate capability_report_inventory.py") == 2
    saved = builder.committed_view(expected)
    assert json.loads(git(repo, "show", ":" + merge.INVENTORY + ".json")) == saved
    assert git(repo, "show", ":" + merge.INVENTORY + ".html") == builder.render_html(saved).encode()


def test_proof_checks_content_even_at_equal_counts():
    with pytest.raises(ValueError, match="theirs rows missing"):
        merge.prove([["a"], ["b"]], ["a", "c"])


def test_missing_stage_and_symlink_do_not_write(repo):
    conflict(repo, ATLAS, atlas("a"), atlas("a", "b"), atlas("a", "c"))
    target = repo / "untouched"
    target.write_bytes((repo / ATLAS).read_bytes())
    (repo / ATLAS).unlink()
    (repo / ATLAS).symlink_to(target)
    assert "unsafe path" in run(repo, code=1)
    assert b"<<<<<<<" in target.read_bytes()
    assert git(repo, "ls-files", "-u")
    with pytest.raises(ValueError, match="need base"):
        merge.read_conflict(repo, ATLAS, {})


def test_builder_cannot_drop_register_rows(repo, monkeypatch):
    from scripts.riser_capability import build_database_register as register

    def data(*rows):
        return json.dumps({"not_yet_counted": [], "rows": list(rows)}).encode()

    name = merge.REGISTER + ".json"
    conflict(repo, name, data("a"), data("a", "b"), data("a", "c"))
    monkeypatch.setattr(register, "build_register", lambda root: {})
    monkeypatch.setattr(register, "render", lambda result: {name: data("a", "b")})
    original = (repo / name).read_bytes()
    assert merge.resolve(repo, dry=False) == 1
    assert (repo / name).read_bytes() == original
    assert git(repo, "ls-files", "-u")


def test_multiline_action_conflict(repo, observations):
    pages = []
    for action in ("original", "wave loads", "fatigue"):
        observations["reports"][0]["next_action"] = f"Check evidence:\nCheck {action}"
        view = builder.committed_view(builder.build_inventory(repo, observations))
        pages.append(builder.render_html(view).encode())
        if action == "wave loads":
            ours = json.dumps(view).encode()
    conflict(repo, merge.INVENTORY + ".html", *pages)
    (repo / (merge.INVENTORY + ".json")).write_bytes(ours)
    assert "theirs rows missing" in run(repo, code=1)
    assert git(repo, "ls-files", "-u")


@pytest.mark.parametrize("during", ["hash-object", "update-index"])
def test_stage_preserves_concurrent_resolution(repo, monkeypatch, during):
    conflict(repo, README, table("a"), table("a", "c"), table("a", "b"))
    path = repo / README
    original = path.read_bytes()
    real_git = merge.git

    def save(root, command, *args, **kwargs):
        if command == during:
            path.write_bytes(b"manual resolution")
            if command == "update-index":
                raise ValueError("index locked")
        return real_git(root, command, *args, **kwargs)

    monkeypatch.setattr(merge, "git", save)
    assert merge.resolve(repo, dry=False) == 1
    assert path.read_bytes() == b"manual resolution"
    assert git(repo, "ls-files", "-u")
    if during == "update-index":
        assert any(p.read_bytes() == original for p in path.parent.rglob("*") if p.is_file())


def test_real_git_merge_conflict_resolves_and_commits(repo):
    """A conflict made by `git merge` itself, not by hand-built index stages."""
    ident = ["-c", "user.name=test", "-c", "user.email=test@example.invalid"]
    (repo / "docs").mkdir()
    (repo / README).write_bytes(table("a"))
    git(repo, "add", README)
    git(repo, *ident, "commit", "-qm", "base")
    git(repo, "checkout", "-qb", "theirs")
    (repo / README).write_bytes(table("a", "c"))
    git(repo, *ident, "commit", "-qam", "theirs adds c")
    git(repo, "checkout", "-q", "-")
    (repo / README).write_bytes(table("a", "b"))
    git(repo, *ident, "commit", "-qam", "ours adds b")
    merged = subprocess.run(["git", *ident, "merge", "-q", "theirs"], cwd=repo, capture_output=True)
    assert merged.returncode == 1
    assert git(repo, "ls-files", "-u").count(README.encode()) == 3

    assert "staged " in run(repo)
    assert not git(repo, "ls-files", "-u")
    git(repo, *ident, "commit", "-q", "--no-edit")
    assert git(repo, "show", "HEAD:" + README) == table("a", "b", "c")
    assert len(git(repo, "rev-list", "--parents", "-n1", "HEAD").split()) == 3
    # Only the kept pre-resolution copy (gitignored in this repository) is left over.
    (kept,) = (repo / "docs").glob(".recovery-*/README.md")
    assert b"<<<<<<<" in kept.read_bytes()
    assert git(repo, "status", "--porcelain") == f"?? docs/{kept.parent.name}/\n".encode()
