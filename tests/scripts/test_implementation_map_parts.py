"""Exercise the registry through its CLI and a real modify/delete index."""

from pathlib import Path
import re
import subprocess
import sys

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reusable/implementation_map.py"
OLD = "docs/registry/implementation-map.yaml"
PARTS = "docs/registry/implementation-map"
BEFORE = "7509dabf15cd5fe25b6350e6a985eca3d391990f"

SAMPLE = """schema_version: 1
agent_packs:
  deck:
    agent_pack: deck.md
families:
- id: &id scour
  implementations:
  - path: src/digitalmodel/deck/load.py
    symbol: load
    module: deck/load.py
    line: 5
    what: &note 'Load'
  - path: src/digitalmodel/pile/force.py
    symbol: force
    module: pile/force.py
    what: *note
  - path: src/digitalmodel/deck/load.py
    symbol: other
    module: deck/load.py
  coverage: partial
rejected_candidates:
- path: src/digitalmodel/deck/load.py
  symbol: helper
  families: [*id]
notes: []
"""


def run(root, *args, code=0):
    result = subprocess.run(
        [sys.executable, SCRIPT, "--root", root, *args], capture_output=True, timeout=60
    )
    assert result.returncode == code, result.stderr.decode()
    return result.stdout


def git(root, *args, data=None):
    return subprocess.check_output(["git", *args], cwd=root, input=data)


def split(root, text):
    source = root / "old.yaml"
    source.write_bytes(text)
    run(root, "split", source)


def inventory_at_commit(commit):
    return git(ROOT, "show", f"{commit}:{OLD}")


def test_original_map_round_trips_byte_for_byte(tmp_path):
    original = inventory_at_commit(BEFORE)
    split(tmp_path, original)
    assert run(tmp_path, "join") == original
    page = (ROOT / "docs/registry/implementation-map.md").read_text()
    counts = re.search(
        r"snapshot contains ([\d,]+) families and ([\d,]+) entries", page
    )
    assert counts, "missing snapshot totals"
    # The page describes the live map, which main may edit after the split.
    families = yaml.load(
        run(ROOT, "join"), Loader=getattr(yaml, "CSafeLoader", yaml.SafeLoader)
    )["families"]
    assert int(counts[1]) == len(families)
    assert int(counts[2].replace(",", "")) == sum(
        len(f["implementations"]) for f in families
    )
    assert not (tmp_path / OLD).exists()


def test_modules_join_in_order_without_a_shared_edit(tmp_path):
    split(tmp_path, SAMPLE.encode())
    folder = tmp_path / PARTS
    before = {path: path.read_bytes() for path in folder.rglob("*") if path.is_file()}
    for module in ("west", "east"):
        (folder / f"{module}.yaml").write_text(
            f"scour: |\n  - path: src/digitalmodel/{module}/run.py\n    module: {module}\n"
            f"agent_packs: |\n  {module}:\n    agent_pack: {module}.md\n"
        )
    result = yaml.safe_load(run(tmp_path, "join"))
    rows = result["families"][0]["implementations"]
    assert [row["module"] for row in rows] == [
        "deck/load.py",
        "pile/force.py",
        "deck/load.py",
        "east",
        "west",
    ]
    assert rows[1]["what"] == "Load"
    assert list(result["agent_packs"]) == ["deck", "east", "west"]
    assert result["rejected_candidates"][0]["families"] == ["scour"]
    assert all(path.read_bytes() == original for path, original in before.items())


@pytest.mark.parametrize(
    "bad",
    [
        "unknown: |\n  - path: lost.py\n",
        "scour: |\n  - path: a.py\nscour: |\n  - path: lost.py\n",
        "agent_packs: |\n  deck:\n    agent_pack: shadow.md\n",
        "scour: |\n  - path: *missing\n",
        "scour.0: |\n  - path: other.py\n",
    ],
    ids=["unknown", "duplicate", "shadow", "alias", "duplicate-order"],
)
def test_bad_parts_fail_without_partial_output(tmp_path, bad):
    split(tmp_path, SAMPLE.encode())
    (tmp_path / PARTS / "broken.yaml").write_text(bad)
    assert run(tmp_path, "join", code=1) == b""


def merge_index(root, main, branch, base=SAMPLE):
    git(root, "init", "-q")
    split(root, main.encode())
    git(root, "add", PARTS)
    for stage, text in enumerate((base, branch), 1):
        oid = (
            git(root, "hash-object", "-w", "--stdin", data=text.encode())
            .decode()
            .strip()
        )
        git(
            root,
            "update-index",
            "--index-info",
            data=f"100644 {oid} {stage}\t{OLD}\n".encode(),
        )
    (root / OLD).write_text(branch)


def test_migrate_only_branch_delta_and_stage_resolution(tmp_path):
    main = SAMPLE.replace("symbol: force", "symbol: thrust")
    branch = SAMPLE.replace("line: 5", "line: 6").replace(
        "symbol: helper", "symbol: private"
    )
    branch = branch.replace("  deck:", "  crane:\n    agent_pack: crane.md\n  deck:")
    branch = branch.replace(
        "  coverage:",
        "  - path: src/digitalmodel/crane/lift.py\n"
        "    module: crane/lift.py\n  coverage:",
    )
    merge_index(tmp_path, main, branch)
    index = git(tmp_path, "ls-files", "-s")
    run(tmp_path, "migrate", "--dry")
    assert git(tmp_path, "ls-files", "-s") == index
    assert run(tmp_path, "join") == main.encode()
    run(tmp_path, "migrate")
    assert not git(tmp_path, "ls-files", "-u")
    assert not (tmp_path / OLD).exists()
    assert not git(tmp_path, "diff")
    assert not git(tmp_path, "ls-files", "--others", "--", PARTS)
    expected = yaml.safe_load(branch.replace("symbol: force", "symbol: thrust"))
    assert yaml.safe_load(run(tmp_path, "join")) == expected


@pytest.mark.parametrize(
    "branch",
    [
        SAMPLE.replace("line: 5", "line: 7"),
        SAMPLE.replace("coverage: partial", "coverage: complete"),
        SAMPLE.replace("symbol: load", "symbol: *unknown"),
    ],
    ids=["same-row", "shared-metadata", "invalid-yaml"],
)
def test_migrate_refuses_competing_or_unsafe_edits(tmp_path, branch):
    main = SAMPLE.replace("line: 5", "line: 6")
    merge_index(tmp_path, main, branch)
    index = git(tmp_path, "ls-files", "-s")
    run(tmp_path, "migrate", code=1)
    assert git(tmp_path, "ls-files", "-s") == index
    assert (tmp_path / OLD).read_text() == branch
    assert run(tmp_path, "join") == main.encode()


FORCE_ROW = """  - path: src/digitalmodel/pile/force.py
    symbol: force
    module: pile/force.py
    what: *note
"""


@pytest.mark.parametrize("dry", [True, False])
@pytest.mark.parametrize(
    ("main", "branch", "error"),
    [
        (
            SAMPLE.replace("what: *note", "what: Main"),
            SAMPLE.replace("&note 'Load'", "&note 'Branch'"),
            "competing.*pile/force",
        ),
        (
            SAMPLE.replace("&note 'Load'", "&note 'Main'"),
            SAMPLE.replace("what: *note", "what: Branch"),
            "competing.*pile/force",
        ),
        (
            SAMPLE.replace("what: *note", "what: Load"),
            SAMPLE.replace("&note 'Load'", "&note 'Branch'"),
            "resolved.*pile/force",
        ),
        (
            SAMPLE,
            SAMPLE.replace(FORCE_ROW, "").replace(
                "  coverage:", FORCE_ROW + "  coverage:"
            ),
            "order.*scour",
        ),
    ],
    ids=["branch-anchor", "main-anchor", "detached-alias", "reordered"],
)
def test_migrate_refuses_lost_edits(tmp_path, dry, main, branch, error):
    from scripts.reusable import implementation_map as registry

    merge_index(tmp_path, main, branch)
    index = git(tmp_path, "ls-files", "-s")
    before = registry.read_parts(tmp_path)
    with pytest.raises(ValueError, match=error):
        registry.migrate(tmp_path, dry)
    assert git(tmp_path, "ls-files", "-s") == index
    assert (tmp_path / OLD).read_text() == branch
    assert registry.read_parts(tmp_path) == before


@pytest.mark.parametrize("dry", [True, False])
def test_migrate_refuses_removals_that_together_empty_a_family(tmp_path, dry):
    from scripts.reusable import implementation_map as registry

    doc = yaml.safe_load(SAMPLE.replace("what: *note", "what: Load"))
    family = doc["families"][0]
    load, force, other = family["implementations"]
    base = yaml.safe_dump(doc, sort_keys=False)
    family["implementations"] = [force]
    main = yaml.safe_dump(doc, sort_keys=False)
    family["implementations"] = [load, other]
    branch = yaml.safe_dump(doc, sort_keys=False)
    merge_index(tmp_path, main, branch, base)
    index = git(tmp_path, "ls-files", "-s")
    before = registry.read_parts(tmp_path)

    with pytest.raises(ValueError, match="scour.*implementations"):
        registry.migrate(tmp_path, dry)

    assert git(tmp_path, "ls-files", "-s") == index
    assert (tmp_path / OLD).read_text() == branch
    assert registry.read_parts(tmp_path) == before


@pytest.mark.parametrize(
    "body",
    [None, "", "[]", "null", ".nan", "{}", "# comment", "- null", "- path: a.py"],
)
def test_join_rejects_missing_or_invalid_implementation_lists(body):
    from scripts.reusable import implementation_map as registry

    template = "families:\n- id: scour\n  implementations:\n# include scour\n"
    if body is None:
        template = template.replace("  implementations:\n", "")
    parts = {registry.TEMPLATE: template}
    if body:
        parts["pile.yaml"] = f"scour: |2\n    {body}\n"
    with pytest.raises(ValueError, match="scour.*implementations"):
        registry.join_parts(parts)


def test_inventory_excludes_all_registry_parts(tmp_path):
    from scripts.generate_implementation_map import inventory

    split(tmp_path, SAMPLE.encode())
    paths = [
        p.relative_to(tmp_path).as_posix()
        for p in (tmp_path / PARTS).rglob("*")
        if p.is_file()
    ]
    texts, _, exclusions = inventory(tmp_path, paths)
    assert texts == {}
    assert exclusions == {"registry_outputs": len(paths)}


def test_gate_reads_pins_from_parts_and_sees_edits(tmp_path):
    from scripts.ci.fast_gate import FAMILY_TEST, FAMILY_NODE, pinned_nodes

    split(tmp_path, SAMPLE.encode())
    (tmp_path / FAMILY_TEST).parent.mkdir(parents=True)
    (tmp_path / FAMILY_TEST).write_text("MEMBERS = {'scour': ()}\n")
    path = "src/digitalmodel/deck/load.py"
    assert pinned_nodes([path], tmp_path)["nodes"] == [FAMILY_NODE.format("scour")]
    part = tmp_path / PARTS / "deck/load.py.yaml"
    part.write_text(part.read_text().replace(path, "src/digitalmodel/deck/revised.py"))
    assert pinned_nodes([path], tmp_path)["nodes"] == []


def test_write_refreshes_parts_and_check_reads_them(tmp_path):
    from scripts.generate_implementation_map import FAMILY_IDS

    git(tmp_path, "init", "-q")
    (tmp_path / "sample.py").write_text("def load(): pass\n")
    git(tmp_path, "add", "sample.py")
    git(
        tmp_path,
        "-c",
        "user.name=Test",
        "-c",
        "user.email=test@example.org",
        "commit",
        "-qm",
        "test: source fixture",
    )
    families = [
        {
            "id": name,
            "search_signals": [],
            "implementations": [
                {
                    "path": "sample.py",
                    "module": "sample.py",
                    "symbol": "load",
                    "line": 99,
                },
            ],
        }
        for name in FAMILY_IDS
    ]
    doc = dict(
        schema_version=1,
        repository="example",
        revision="old",
        searched={},
        families=families,
        byte_identical_groups=[],
        identical_body_groups=[],
        known_defects=[{"number": issue} for issue in (2050, 2107, 2543)],
        other_defects=[],
        seed_verification=[],
        rejected_candidates=[],
        notes=[],
    )
    split(tmp_path, yaml.safe_dump(doc, sort_keys=False).encode())
    command = [
        sys.executable,
        ROOT / "scripts/generate_implementation_map.py",
        "--root",
        tmp_path,
    ]
    result = subprocess.run([*command, "--write"], capture_output=True, text=True)
    assert result.returncode == 0, result.stderr
    assert not (tmp_path / OLD).exists()
    refreshed = yaml.safe_load(run(tmp_path, "join"))
    assert refreshed["families"][0]["implementations"][0]["line"] == 1
    assert "0 staleness diagnostics" in subprocess.check_output(command, text=True)


def test_inserting_between_rows_does_not_rewrite_their_module(tmp_path):
    adjacent = SAMPLE.replace("pile/force.py", "deck/load.py")
    insertion = "  - path: src/digitalmodel/crane/lift.py\n    module: crane/lift.py\n"
    branch = adjacent.replace(
        "  - path: src/digitalmodel/deck/load.py\n    symbol: force",
        insertion + "  - path: src/digitalmodel/deck/load.py\n    symbol: force",
    )
    main = adjacent.replace("line: 5", "line: 20")
    merge_index(tmp_path, main, branch, base=adjacent)
    path = tmp_path / PARTS / "deck/load.py.yaml"
    before = path.read_bytes()
    run(tmp_path, "migrate")
    assert path.read_bytes() == before
    assert run(tmp_path, "join").decode() == main.replace(
        "  coverage:", insertion + "  coverage:"
    )


@pytest.mark.parametrize("dry", [True, False])
def test_migrate_refuses_case_only_rename(tmp_path, dry):
    from scripts.reusable import implementation_map as registry

    branch = SAMPLE.replace("module: pile/", "module: Pile/")
    merge_index(tmp_path, SAMPLE, branch)
    index = git(tmp_path, "ls-files", "-s")
    with pytest.raises(ValueError, match="case"):
        registry.migrate(tmp_path, dry)
    assert git(tmp_path, "ls-files", "-s") == index
    assert (tmp_path / OLD).read_text() == branch
    assert run(tmp_path, "join") == SAMPLE.encode()


def test_write_rejects_case_collision_before_first_write(tmp_path):
    from scripts.reusable import implementation_map as registry

    split(tmp_path, SAMPLE.encode())
    with pytest.raises(ValueError, match="case"):
        registry.write_parts(
            tmp_path, {"new.yaml": "{}\n", "Pile/force.py.yaml": "{}\n"}
        )
    assert not (tmp_path / PARTS / "new.yaml").exists()
    assert run(tmp_path, "join") == SAMPLE.encode()


def test_migrate_verifies_disk_before_staging(tmp_path, monkeypatch):
    from scripts.reusable import implementation_map as registry

    branch = SAMPLE.replace("symbol: force", "symbol: thrust")
    merge_index(tmp_path, SAMPLE, branch)
    index = git(tmp_path, "ls-files", "-s")
    monkeypatch.setattr(registry, "write_parts", lambda *args, **kwargs: None)
    with pytest.raises(ValueError, match="on disk"):
        registry.migrate(tmp_path, False)
    assert git(tmp_path, "ls-files", "-s") == index
    assert (tmp_path / OLD).read_text() == branch


def test_migrate_accepts_crlf_but_refuses_local_changes(tmp_path):
    from scripts.reusable import implementation_map as registry

    branch = SAMPLE.replace("symbol: force", "symbol: thrust")
    merge_index(tmp_path, SAMPLE, branch)
    git(tmp_path, "config", "core.autocrlf", "true")
    checkout = branch.replace("\n", "\r\n").encode()
    (tmp_path / OLD).write_bytes(checkout + b"# local edit\r\n")
    with pytest.raises(ValueError, match="working copy"):
        registry.migrate(tmp_path, False)
    (tmp_path / OLD).write_bytes(checkout)
    registry.migrate(tmp_path, False)
    assert run(tmp_path, "join") == branch.encode()


@pytest.mark.parametrize("module", ["pile/force.py", "crane/lift.py"])
def test_migrate_appends_discontinuous_runs(tmp_path, module):
    first = f"  - path: src/digitalmodel/{module}\n    module: {module}\n    symbol: first\n"
    last = first.replace("first", "last")
    branch = SAMPLE.replace("  coverage:", last + "  coverage:")
    if module == "crane/lift.py":
        branch = branch.replace("  implementations:\n", "  implementations:\n" + first)
    merge_index(tmp_path, SAMPLE, branch)
    run(tmp_path, "migrate")
    expected = (first if module == "crane/lift.py" else "") + last
    assert run(tmp_path, "join").decode() == SAMPLE.replace(
        "  coverage:", expected + "  coverage:"
    )


def test_join_refuses_unrecognised_part(tmp_path):
    split(tmp_path, SAMPLE.encode())
    (tmp_path / PARTS / "lost.py.yml").write_text("scour: |\n  - path: lost.py\n")
    assert run(tmp_path, "join", code=1) == b""


def test_split_requires_a_family_and_module_column():
    from scripts.reusable import implementation_map as registry

    for invalid in (
        "",
        "null",
        "{}",
        "families: []",
        SAMPLE.replace("    module: deck/load.py\n", ""),
    ):
        with pytest.raises(ValueError):
            registry.split_map(invalid)


def test_registry_inputs_require_text_and_migration_requires_a_path(tmp_path):
    import numpy as np

    from scripts.reusable import implementation_map as registry

    parts = registry.split_map(SAMPLE)
    with pytest.raises(TypeError):
        registry.join_parts(parts | {np.int32(1): "{}\n"})
    for invalid in (
        True,
        np.bool_(True),
        np.ma.masked,
        np.nan,
        None,
        np.int32(1),
        np.timedelta64(1, "D"),
        np.datetime64("2026-01-01"),
        1j,
    ):
        with pytest.raises(TypeError):
            registry.split_map(invalid)
        with pytest.raises(TypeError):
            registry.load(invalid)
        with pytest.raises(TypeError):
            registry.join_parts(invalid)
        with pytest.raises(TypeError):
            registry.join_parts(parts | {"extra.yaml": invalid})
        with pytest.raises(TypeError):
            registry.join_parts(parts | {registry.TEMPLATE: invalid})
        with pytest.raises(TypeError):
            registry.migrate(invalid, dry=True)
        if not isinstance(invalid, bool):
            with pytest.raises(TypeError):
                registry.migrate(tmp_path, dry=invalid)
