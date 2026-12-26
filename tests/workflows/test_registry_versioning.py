"""Versioned-routing schema for docs/registry/workflows.yaml (schema_version 2).

Each workflow row MAY carry an optional algorithm-version triple
(``version`` / ``status`` / ``latest``); absence means v1 / stable / latest.
These invariants guard the multi-version case so a caller can resolve a pinned
``<repo>:<id>@N`` or the latest-stable default unambiguously.
"""

from pathlib import Path

import pytest

from digitalmodel.workflow_registry import load_registry, registry_path

REGISTRY_PATH = registry_path()
_VERSION_STATUSES = {"stable", "deprecated", "experimental", "retired"}


def test_registry_is_schema_version_2() -> None:
    assert load_registry()["schema_version"] == 2


def test_workflow_registry_version_invariants() -> None:
    workflows = load_registry()["workflows"]
    groups: dict[str, list[dict]] = {}
    for row in workflows:
        groups.setdefault(str(row["id"]), []).append(row)

    for wid, rows in groups.items():
        # Any version field present must be a positive int with a valid status.
        for row in rows:
            if "version" in row:
                assert isinstance(row["version"], int) and row["version"] >= 1, wid
            assert row.get("status", "stable") in _VERSION_STATUSES, wid
        if len(rows) == 1:
            continue
        # A workflow id with multiple rows is a genuine multi-version workflow:
        # every row must pin a distinct version and exactly one latest-stable.
        versions = [row.get("version") for row in rows]
        assert all(isinstance(v, int) for v in versions), f"{wid}: versions required"
        assert len(set(versions)) == len(versions), f"{wid}: duplicate versions"
        latest = [row for row in rows if row.get("latest")]
        assert len(latest) == 1, f"{wid}: need exactly one latest:true row"
        assert latest[0].get("status", "stable") == "stable", f"{wid}: latest not stable"


def test_registry_row_inputs_and_tests_exist() -> None:
    repo_root = REGISTRY_PATH.parents[2]
    for row in load_registry()["workflows"]:
        wid = row["id"]
        assert row.get("input") and (repo_root / row["input"]).is_file(), f"{wid}: input"
        test_file = str(row.get("test", "")).split("::", 1)[0]
        assert test_file and (repo_root / test_file).is_file(), f"{wid}: test file"


@pytest.fixture
def registry(tmp_path: Path) -> Path:
    header = registry_path(tmp_path)
    header.with_suffix("").mkdir(parents=True)
    header.write_text("schema_version: 2\n", encoding="utf-8")
    (tmp_path / "case.yml").touch()
    (tmp_path / "test_case.py").touch()
    return header


def _add(header: Path, name: str, fields: str = "") -> Path:
    path = header.with_suffix("") / f"{name}.yaml"
    path.write_text(
        f"id: {name}\ninput: case.yml\ntest: test_case.py::test_case\n{fields}",
        encoding="utf-8",
    )
    return path


def test_independent_additions_follow_ordered_rows_by_filename(registry):
    _add(registry, "b")
    _add(registry, "z", "order: 1\n")
    _add(registry, "a")
    _add(registry, "c", "order: 2\n")
    rows = load_registry(registry)["workflows"]
    assert [row["id"] for row in rows] == ["z", "c", "a", "b"]
    assert all("order" not in row for row in rows)


def test_duplicate_workflow_id_is_refused(registry):
    first = _add(registry, "a")
    first.with_name("second.yaml").write_bytes(first.read_bytes())
    with pytest.raises(ValueError, match="duplicate workflow id a"):
        load_registry(registry)


def test_unversioned_id_cannot_be_reused_by_a_versioned_row(registry):
    first = _add(registry, "a")
    first.with_name("a@2.yaml").write_bytes(first.read_bytes() + b"version: 2\n")  # identifier-gate: example
    with pytest.raises(ValueError, match="duplicate workflow id a"):
        load_registry(registry)


def test_repeated_key_loader_refuses_a_doubled_row_field(registry):
    _add(registry, "a", "input: other.yml\n")
    with pytest.raises(ValueError, match="repeated key 'input' at line 4"):
        load_registry(registry)


@pytest.mark.parametrize("field, name", [("input", "case.yml"), ("test", "test_case.py")])
def test_missing_registry_file_is_refused(registry, field, name):
    _add(registry, "a")
    (registry.parents[2] / name).unlink()
    with pytest.raises(ValueError, match=f"a: missing {field} file"):
        load_registry(registry)
