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


def test_regenerate_from_reviewed_observations(repo):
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


def split_header():
    from scripts.maintenance import split_atlas_provenance as split

    return (json.dumps(split.header(), indent=2) + "\n").encode()


def atlas_rows(rows, links=None):
    doc = {"schema": "historical-atlas-provenance-v1", "atlases": rows}
    if links is not None:
        doc["citation_corrections"] = links
    return json.dumps(doc).encode()


def folder_record(repo, manifest, row, link=None):
    path = repo / merge.record_file(manifest)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(merge.record_text(row, link))
    git(repo, "add", "--", merge.record_file(manifest))


A = "atlases/w/a/manifest.yaml"
B = "atlases/w/b/manifest.yaml"
C = "atlases/w/c/manifest.yaml"


def test_branch_rows_move_into_atlas_folders_against_the_split_index(repo):
    """A branch that still edits the single file: only its own row changes move."""
    base = [{"manifest": A, "v": 1}, {"manifest": B, "v": 1}]
    branch = [{"manifest": A, "v": 2}, {"manifest": C, "v": 1}]  # changed A, removed B, added C
    folder_record(repo, A, base[0])
    folder_record(repo, B, base[1])
    conflict(repo, ATLAS, atlas_rows(base), atlas_rows(branch, {C: "atlases/w/c/citation-correction.json"}),
             split_header())
    out = run(repo)
    assert "moved 2 row(s), removed 1" in out
    assert not git(repo, "ls-files", "-u")
    assert git(repo, "show", ":" + ATLAS) == split_header()
    assert json.loads(git(repo, "show", ":" + merge.record_file(A)))["record"] == {"manifest": A, "v": 2}
    record_c = json.loads(git(repo, "show", ":" + merge.record_file(C)))
    assert record_c["citation_correction"] == "atlases/w/c/citation-correction.json"
    assert not (repo / merge.record_file(B)).exists()


def test_a_folder_record_changed_on_both_sides_stays_open(repo):
    base = [{"manifest": A, "v": 1}]
    folder_record(repo, A, {"manifest": A, "v": 3})  # main changed the folder record too
    conflict(repo, ATLAS, atlas_rows(base), atlas_rows([{"manifest": A, "v": 2}]), split_header())
    before = (repo / merge.record_file(A)).read_bytes()
    assert "competing values" in run(repo, code=1)
    assert git(repo, "ls-files", "-u")
    assert (repo / merge.record_file(A)).read_bytes() == before


def test_record_text_matches_the_package_writer():
    from digitalmodel.parametric import historical_provenance as history

    row = {"manifest": A, "sources": {"x": "0" * 64}}
    assert merge.record_text(row).decode() == history.record_text(row)
    assert merge.record_text(row, "c.json").decode() == history.record_text(row, "c.json")
    assert merge.record_file(A) == history.record_path(A)


def family_repo(repo, *paths):
    root = Path(__file__).resolve().parents[2]
    rules = repo / "config/ci/module-family-rules.json"
    rules.parent.mkdir(parents=True)
    rules.write_bytes((root / "config/ci/module-family-rules.json").read_bytes())
    for path in paths:
        (repo / path).parent.mkdir(parents=True, exist_ok=True)
        (repo / path).write_text("")
    git(repo, "add", ".")


def families(tests=None, version=1):
    return json.dumps({"schema_version": version, "module_to_family": {},
                       "test_file_to_family": tests or {}}).encode()


def test_family_map_conflict_keeps_the_empty_derived_record(repo, monkeypatch):
    from scripts.ci import generate_module_families as generator

    paths = ["src/digitalmodel/fatigue/new.py", "src/digitalmodel/reporting/new.py", "tests/fatigue/test_new.py"]
    family_repo(repo, *paths)
    # A conflicted source file is listed once per stage during a merge.
    monkeypatch.setattr(generator, "tracked_paths", lambda root: [*paths, paths[0], paths[0]])
    rows = {"tests/fatigue/test_old.py": "structural"}
    conflict(repo, merge.FAMILIES, families(rows), families({**rows, "tests/fatigue/test_new.py": "structural"}),
             families(version=2))
    data, proof = merge.families(repo, [git(repo, "show", f":{i}:{merge.FAMILIES}") for i in (1, 2, 3)])
    assert json.loads(data) == generator.EMPTY_RECORD
    # A wrong family a branch added is refused, not silently dropped.
    wrong = families({**rows, "tests/fatigue/test_new.py": "subsea"})
    with pytest.raises(ValueError, match="the rules give 'structural'"):
        merge.families(repo, [families(rows), wrong, families(version=2)])
