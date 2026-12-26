"""Independent counts for the licence-free corpus inventory.

Synthetic examples test syntax, not engineering coefficients. Hand counts are
written beside assertions. The real example counts are a direct enumeration of
the named records in the cited repository YAML, independent of the inventory.
"""

import hashlib
import json
import os
import runpy
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[3]
# Exercise the standalone tool without importing unrelated solver integrations.
TOOL = runpy.run_path(
    str(ROOT / "src/digitalmodel/solvers/orcaflex/corpus_inventory.py")
)
build_inventory = TOOL["build_inventory"]
inspect_file = TOOL["inspect_file"]
main = TOOL["main"]
write_inventory = TOOL["write_inventory"]


def inspect_text(tmp_path, text, suffix=".yml"):
    path = tmp_path / ("sample" + suffix)
    path.write_text(text, encoding="utf-8")
    return inspect_file(path, tmp_path)


def test_named_objects_and_unclassified_sections(tmp_path):
    """Two Lines plus one new object type; no hardcoded type whitelist."""
    row = inspect_text(
        tmp_path,
        """# Program: OrcaFlex 11.6b
General: {UnitsSystem: SI}
Lines: [{Name: first}, {Name: second}]
FutureObjects: [{Name: third}]
Groups: {Structure: {first: Model}}
""",
    )
    assert row["object_counts"] == {"Lines": 2, "FutureObjects": 1}
    assert row["unclassified_sections"] == ["Groups"]
    assert row["version"] == "11.6b"
    assert row["status"] == "local_census"
    assert row["round_trip"] == "NOT_EVALUATED"


@pytest.mark.parametrize("suffix", [".yml", ".yaml", ".dat"])
def test_text_format_uses_content_not_extension(tmp_path, suffix):
    row = inspect_text(tmp_path, "\ufeff%YAML 1.1\n---\nLines: [{Name: a}]\n", suffix)
    assert row["format"] == "yaml"
    assert row["object_counts"] == {"Lines": 1}  # One named record.
    assert row["version"] is None


@pytest.mark.parametrize("suffix", [".dat", ".sim"])
def test_prefixed_binary_signature(tmp_path, suffix):
    """Issue #2078: signature is behind a length prefix in the header."""
    path = tmp_path / ("binary" + suffix)
    data = b"\x09OrcaFlex\x00\xff"
    path.write_bytes(data)
    row = inspect_file(path, tmp_path)
    assert row["status"] == "signature_candidate"
    assert row["format"] == "binary"
    assert row["object_counts"] is None
    assert row["version"] is None
    assert row["sha256"] == hashlib.sha256(data).hexdigest()
    assert row["issues"] == ["binary_requires_conversion"]


def test_marker_outside_header_does_not_confirm_binary(tmp_path):
    """Issue #2078 specifies a 64-byte header window, not a full-file search."""
    path = tmp_path / "other.dat"
    path.write_bytes(b"\xff" * 64 + b"OrcaFlex")
    assert inspect_file(path, tmp_path)["status"] == "not_recognised"


@pytest.mark.parametrize(
    "text,issue",
    [
        ("Lines: [", "invalid_yaml"),
        ("Lines: []\nLines: [{Name: hidden}]", "duplicate_key"),
        ("Lines: [{Name: a, Name: b}]", "duplicate_key"),
        ("---\nLines: [{Name: a}]\n---\nLines: [{Name: b}]", "multiple_documents"),
        ("Lines: [*missing]", "invalid_yaml"),
        ("Lines: &loop [*loop]", "recursive_alias"),
        ("!!python/object:example {}", "unsupported_tag"),
    ],
)
def test_ambiguous_yaml_is_not_silently_reduced(tmp_path, text, issue):
    row = inspect_text(tmp_path, text)
    assert row["status"] == "NOT_EVALUATED"
    assert issue in row["issues"]
    assert row["object_counts"] is None


@pytest.mark.parametrize(
    "dependency",
    [
        "BaseFile: absent.yml\n",
        "IncludeFile: absent.yml\n",
        "VesselTypes: [{Name: type, IncludeFile: absent.yml}]\n",
    ],
)
def test_dependencies_are_reported_without_opening_them(tmp_path, dependency):
    row = inspect_text(tmp_path, "Lines: [{Name: a}]\n" + dependency)
    assert row["status"] == "NOT_EVALUATED"
    assert row["object_counts"] == {
        "Lines": 1,
        **({"VesselTypes": 1} if dependency.startswith("VesselTypes") else {}),
    }
    assert row["issues"] == ["unresolved_dependency"]


def test_mixed_collection_is_not_partially_counted(tmp_path):
    row = inspect_text(tmp_path, "General: {}\nLines: [{Name: a}, broken]\n")
    assert row["object_counts"] == {}
    assert row["unclassified_sections"] == ["Lines"]


@pytest.mark.parametrize("text", ["", "[]", "spec: {name: input}", "name: input"])
def test_nonmodel_yaml_is_explicit(tmp_path, text):
    row = inspect_text(tmp_path, text)
    assert row["status"] == "not_recognised"


def test_symlink_does_not_read_external_content(tmp_path):
    external = tmp_path / "outside.yml"
    external.write_text("General: {}")
    root = tmp_path / "root"
    root.mkdir()
    (root / "link.yml").symlink_to(external)
    row = build_inventory(root)[0]
    assert row["sha256"] is None
    assert row["issues"] == ["symlink_not_followed"]


def test_deterministic_table_and_manifest(tmp_path):
    """Digest is SHA-256 of exact table bytes, independently calculated here."""
    root = tmp_path / "inputs"
    root.mkdir()
    (root / "z.yml").write_text("General: {}\n")
    (root / "a.yaml").write_text("Lines: [{Name: a}]\n")
    (root / "ignored.txt").write_text("not a model")
    rows = build_inventory(root)
    assert [row["path"] for row in rows] == ["a.yaml", "z.yml"]
    out = tmp_path / "out"
    write_inventory(rows, out)
    table = (out / "inventory.jsonl").read_bytes()
    manifest = json.loads((out / "manifest.json").read_text())
    assert manifest["table_sha256"] == hashlib.sha256(table).hexdigest()
    assert manifest["files"] == 2  # a.yaml and z.yml only.
    write_inventory(build_inventory(root), out)
    assert (out / "inventory.jsonl").read_bytes() == table
    (root / "a.yaml").write_text("Lines: [{Name: changed}]\n")
    assert build_inventory(root)[0]["sha256"] != rows[0]["sha256"]


def test_cli_selection(tmp_path):
    (tmp_path / "a.yml").write_text("General: {}\n")
    (tmp_path / "b.yml").write_text("General: {}\n")
    out = tmp_path / "output"
    assert main([str(tmp_path), "--select", "a.yml", "--output", str(out)]) == 0
    rows = [
        json.loads(line) for line in (out / "inventory.jsonl").read_text().splitlines()
    ]
    assert [row["path"] for row in rows] == ["a.yml"]


def test_public_corpus_example():
    """Hand census of A01 Pliant wave riser monolithic YAML in model_library.

    The top-level named lists have: four LineTypes (product, two buoyed
    variants, tether), four Lines (simple, detailed up/down, tether), and one
    each of VesselTypes, ClumpTypes, Vessels, 6DBuoys and Links. VariableData
    and Groups are mappings and remain explicitly unclassified.
    """
    root = Path(__file__).resolve().parents[3]
    path = root / (
        "docs/domains/orcaflex/library/model_library/"
        "a01_pliant_wave_riser/monolithic/A01 Pliant wave riser.yml"
    )
    row = inspect_file(path, root)
    assert row["object_counts"] == {
        "LineTypes": 4,
        "Lines": 4,
        "VesselTypes": 1,
        "ClumpTypes": 1,
        "Vessels": 1,
        "6DBuoys": 1,
        "Links": 1,
    }
    assert row["unclassified_sections"] == ["Groups", "VariableData"]


def test_public_mooring_example():
    """Hand census of C06 CALM buoy monolithic YAML in model_library.

    Six moorings, one load hose and one hawser give eight Lines. Chain, hose
    and hawser give three LineTypes. Base and top give two 6DBuoys. There is
    one each of VesselTypes, Vessels and Constraints. These counts enumerate
    top-level records in the source, without using the tool's output.
    """
    path = ROOT / (
        "docs/domains/orcaflex/library/model_library/"
        "c06_calm_buoy/monolithic/C06 CALM buoy.yml"
    )
    assert inspect_file(path, ROOT)["object_counts"] == {
        "Lines": 8,
        "LineTypes": 3,
        "6DBuoys": 2,
        "VesselTypes": 1,
        "Vessels": 1,
        "Constraints": 1,
    }


def test_committed_inventory_is_regenerable(tmp_path):
    """Check exact artifacts and independently digest each selected source."""
    committed = ROOT / "docs/domains/orcaflex/corpus_inventory"
    rows = [
        json.loads(line)
        for line in (committed / "inventory.jsonl").read_text().splitlines()
    ]
    patterns = [row["path"] for row in rows]
    generated = build_inventory(ROOT, patterns)
    assert len(generated) == len(rows)
    for row in generated:
        assert (
            row["sha256"]
            == hashlib.sha256((ROOT / row["path"]).read_bytes()).hexdigest()
        )
    write_inventory(generated, tmp_path)
    for name in ("inventory.jsonl", "manifest.json"):
        assert (tmp_path / name).read_bytes() == (committed / name).read_bytes()


def test_binary_extension_with_text_header(tmp_path):
    row = inspect_text(tmp_path, "# Program: OrcaFlex 11.6b\nGeneral: {}\n", ".dat")
    assert row["format"] == "yaml"
    assert row["version"] == "11.6b"


@pytest.mark.parametrize("pattern", ["../*.yml", "/absolute/*.yml"])
def test_selection_cannot_escape_root(tmp_path, pattern):
    with pytest.raises(ValueError, match="relative"):
        build_inventory(tmp_path, [pattern])


def test_directory_symlink_selection_is_not_followed(tmp_path):
    external = tmp_path / "outside"
    external.mkdir()
    (external / "sample.yml").write_text("General: {}")
    root = tmp_path / "root"
    root.mkdir()
    (root / "linked").symlink_to(external, target_is_directory=True)
    assert build_inventory(root, ["linked/*.yml"]) == []


def test_deep_yaml_does_not_abort_inventory(tmp_path):
    """Depth is an adversarial input, not an engineering acceptance limit."""
    (tmp_path / "deep.yml").write_text("Lines: " + "[" * 2000 + "]" * 2000)
    (tmp_path / "simple.yml").write_text("General: {}")
    rows = build_inventory(tmp_path)
    assert rows[0]["status"] == "NOT_EVALUATED"
    assert rows[0]["object_counts"] is None
    assert rows[1]["status"] == "local_census"


def test_merge_keys_are_explicit(tmp_path):
    row = inspect_text(tmp_path, "General: {<<: {UnitsSystem: SI}}")
    assert row["status"] == "NOT_EVALUATED"
    assert row["issues"] == ["unsupported_merge"]


def test_conflicting_versions_are_explicit(tmp_path):
    row = inspect_text(
        tmp_path, ("# Program: OrcaFlex 11.6b\n# Program: OrcaFlex 9.3a\nGeneral: {}")
    )
    assert row["version"] is None
    assert row["status"] == "NOT_EVALUATED"
    assert row["issues"] == ["conflicting_versions"]


def test_read_failure_is_a_row(tmp_path):
    row = inspect_file(tmp_path / "missing.yml", tmp_path)
    assert row["status"] == "NOT_EVALUATED"
    assert row["issues"] == ["read_error"]


def test_standalone_does_not_probe_solver(monkeypatch):
    import builtins

    original = builtins.__import__

    def guard(name, *args, **kwargs):
        if "orcfxapi" in name.casefold():
            pytest.fail("Solver import attempted")
        return original(name, *args, **kwargs)

    monkeypatch.setattr(builtins, "__import__", guard)
    runpy.run_path(str(ROOT / "src/digitalmodel/solvers/orcaflex/corpus_inventory.py"))


@pytest.mark.parametrize("pattern", [None, "blocked/*", "blocked/model.yml"])
def test_unreadable_directory_aborts_before_manifest(tmp_path, monkeypatch, pattern):
    """An unreadable subtree cannot produce an apparently complete census."""
    root = tmp_path / "inputs"
    root.mkdir()
    (root / "readable.yml").write_bytes(b"General: {}\n")
    blocked = root / "blocked"
    blocked.mkdir()
    (blocked / "model.yml").write_bytes(b"General: {}\n")
    original = os.scandir

    def denied(path):
        if Path(path) == blocked:
            raise PermissionError("Directory cannot be enumerated")
        return original(path)

    monkeypatch.setattr(os, "scandir", denied)
    out = tmp_path / "output"
    args = [str(root), "--output", str(out)]
    if pattern is not None:
        args.extend(["--select", pattern])
    with pytest.raises(OSError):
        main(args)
    assert not out.exists()


def test_directory_permissions_are_not_silently_ignored(tmp_path):
    """Exercise actual directory permissions as well as injected failures."""
    blocked = tmp_path / "blocked"
    blocked.mkdir()
    (blocked / "model.yml").write_bytes(b"General: {}\n")
    blocked.chmod(0)
    try:
        try:
            with os.scandir(blocked) as entries:
                list(entries)
        except PermissionError:
            with pytest.raises(PermissionError):
                build_inventory(tmp_path)
        else:
            # Privileged users and some platforms can still enumerate chmod(0).
            assert len(build_inventory(tmp_path)) == 1
    finally:
        blocked.chmod(0o700)


def test_manifest_bytes_ignore_platform_text_newlines(tmp_path, monkeypatch):
    """Emulate Windows text output; both artifacts must still contain LF."""
    original = Path.write_text

    def windows_text(path, data, *args, **kwargs):
        return original(path, data.replace("\n", "\r\n"), *args, **kwargs)

    monkeypatch.setattr(Path, "write_text", windows_text)
    write_inventory([], tmp_path)
    manifest = (tmp_path / "manifest.json").read_bytes()
    assert b"\r" not in manifest
    assert manifest.endswith(b"\n")


def test_checkout_conversion_preserves_counts_but_changes_evidence(tmp_path):
    """Source hashes describe exact evidence bytes, including line endings."""
    source = tmp_path / "model.yml"
    lf = b"# Program: OrcaFlex 11.6b\nLines: [{Name: sample}]\n"
    source.write_bytes(lf)
    before = inspect_file(source, tmp_path)
    crlf = lf.replace(b"\n", b"\r\n")
    source.write_bytes(crlf)
    after = inspect_file(source, tmp_path)
    assert before["object_counts"] == after["object_counts"] == {"Lines": 1}
    assert before["sha256"] == hashlib.sha256(lf).hexdigest()
    assert after["sha256"] == hashlib.sha256(crlf).hexdigest()
    assert before["sha256"] != after["sha256"]


def test_selection_expansion_preserves_globs_and_deduplicates(tmp_path):
    nested = tmp_path / "nested"
    nested.mkdir()
    for name in ("first.yml", "second.yaml", ".hidden.yml", "ignored.txt"):
        (nested / name).write_bytes(b"General: {}\n")
    patterns = ["**/*.y*", "nested/[fs]*.y*", "absent/*.yml"]
    rows = build_inventory(tmp_path, patterns)
    assert [row["path"] for row in rows] == [
        "nested/.hidden.yml",
        "nested/first.yml",
        "nested/second.yaml",
    ]


def test_unselected_unreadable_directory_does_not_block_selection(
    tmp_path, monkeypatch
):
    (tmp_path / "selected.yml").write_bytes(b"General: {}\n")
    blocked = tmp_path / "blocked"
    blocked.mkdir()
    original = os.scandir

    def denied(path):
        if Path(path) == blocked:
            pytest.fail("Unselected directory was traversed")
        return original(path)

    monkeypatch.setattr(os, "scandir", denied)
    assert len(build_inventory(tmp_path, ["selected.yml"])) == 1


def test_failed_traversal_leaves_previous_artifacts_unchanged(tmp_path, monkeypatch):
    root = tmp_path / "inputs"
    root.mkdir()
    out = tmp_path / "output"
    write_inventory([], out)
    before = {path.name: path.read_bytes() for path in out.iterdir()}

    def denied(path):
        raise PermissionError("Directory cannot be enumerated")

    with monkeypatch.context() as patch:
        patch.setattr(os, "scandir", denied)
        with pytest.raises(PermissionError):
            main([str(root), "--output", str(out)])
    assert {path.name: path.read_bytes() for path in out.iterdir()} == before


# Explicit core tags whose text the tag's constructor cannot build. PyYAML
# raises IndexError, KeyError or AttributeError for these, not ValueError.
UNBUILDABLE_TAGGED_KEYS = [
    "!!int '': x\n",  # IndexError: empty digits
    "!!int '-': x\n",  # IndexError: a sign with no digits
    "!!int '+': x\n",  # IndexError
    "!!int '_': x\n",  # IndexError: underscores are stripped, nothing is left
    "!!float '': x\n",  # IndexError
    "!!bool '': x\n",  # KeyError: not in the bool table
    "!!bool maybe: x\n",  # KeyError
    "!!timestamp 10:30: x\n",  # AttributeError: the timestamp regex does not match
    "!!timestamp '': x\n",  # AttributeError
    "!!timestamp '2026-12-24 25:00': x\n",  # AttributeError: no seconds field
]


@pytest.mark.parametrize(
    "keys",
    [
        ("1", "0x1"),  # both resolve to int 1 under the YAML 1.1 safe resolver
        ("1", "1.0"),  # int 1 and float 1.0 are one Python mapping key
        ("true", "yes"),  # both resolve to bool True
        ("0x8", "010"),  # YAML 1.1 hex and octal; both resolve to int 8
        (".nan", ".NaN"),  # PyYAML returns one shared NaN; safe_load keeps one
        ("'1'", "1"),  # raw text matches; still refused as before
    ],
)
def test_equal_resolved_keys_are_duplicates(tmp_path, keys):
    """Issue 2090: a loader keeps one of two keys with equal resolved values."""
    first, second = keys
    row = inspect_text(tmp_path, f"Lines: [{{Name: a}}]\n{first}: x\n{second}: y\n")
    assert row["status"] == "NOT_EVALUATED"
    assert "duplicate_key" in row["issues"]
    assert row["object_counts"] is None


@pytest.mark.parametrize(
    "text",
    [
        "0o10: x\n8: y\n",  # 0o10 is a string under YAML 1.1; 8 is an int
        "2026-12-24: x\n2026-12-25: y\n",
        "~: x\n'': y\n",  # None and the empty string
        "2026-02-30: x\n2026-02-31: y\n",  # unbuildable dates: raw text only
    ]
    + UNBUILDABLE_TAGGED_KEYS,
)
def test_distinct_resolved_keys_are_not_duplicates(tmp_path, text):
    """Keys a safe loader keeps apart stay apart."""
    row = inspect_text(tmp_path, "Lines: [{Name: a}]\n" + text)
    assert "duplicate_key" not in row["issues"]
    assert row["object_counts"] == {"Lines": 1}


@pytest.mark.parametrize("text", UNBUILDABLE_TAGGED_KEYS)
def test_unbuildable_tagged_key_with_equal_raw_text_is_duplicate(tmp_path, text):
    """The raw-text fallback still catches a repeat of the same key text."""
    row = inspect_text(tmp_path, "Lines: [{Name: a}]\n" + text + text)
    assert "duplicate_key" in row["issues"]
    assert row["object_counts"] is None


def test_unbuildable_tagged_key_does_not_stop_the_run(tmp_path):
    """One bad key in a tree still yields both artifacts and every row."""
    root = tmp_path / "corp"
    root.mkdir()
    (root / "good.yml").write_text("Lines: [{Name: a}]\n", encoding="utf-8")
    (root / "bad.yml").write_text("Lines: [{Name: a}]\n!!int '': x\n", encoding="utf-8")
    out = tmp_path / "out"
    assert main([str(root), "--output", str(out)]) == 0
    rows = [json.loads(line) for line in (out / "inventory.jsonl").read_text().splitlines()]
    assert [row["path"] for row in rows] == ["bad.yml", "good.yml"]
    assert [row["object_counts"] for row in rows] == [{"Lines": 1}, {"Lines": 1}]
    assert json.loads((out / "manifest.json").read_text())["files"] == 2
