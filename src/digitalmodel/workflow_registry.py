"""Read the workflow registry without importing the engine or its dependencies."""

from collections.abc import Callable, Iterable
from copy import deepcopy
from functools import lru_cache
from pathlib import Path

import yaml

REGISTRY = "docs/registry/workflows.yaml"


def registry_path(root: Path = Path(__file__).resolve().parents[2]) -> Path:
    return root / REGISTRY


class _UniqueLoader(getattr(yaml, "CSafeLoader", yaml.SafeLoader)):
    """PyYAML otherwise silently replaces a repeated key with its last value."""

    def construct_mapping(self, node, deep=False):
        seen = set()
        for key_node, _ in node.value:
            key = self.construct_object(key_node, deep=True)
            if key in seen:
                raise ValueError(f"repeated key {key!r} at line {key_node.start_mark.line + 1}")
            seen.add(key)
        return super().construct_mapping(node, deep=deep)


def _mapping(data: bytes, name: str) -> dict:
    # Atlas sweeps reread each row. Key by content and isolate caller edits.
    return deepcopy(_parse_mapping(data, name))


@lru_cache(maxsize=256)
def _parse_mapping(data: bytes, name: str) -> dict:
    try:
        value = yaml.load(data, Loader=_UniqueLoader)
    except (yaml.YAMLError, ValueError) as error:
        raise ValueError(f"{name}: {error}") from error
    if not isinstance(value, dict):
        raise ValueError(f"{name}: expected one mapping")
    return value


def row_path(workflow_id: str, version: int = 1) -> str:
    if not workflow_id or any(c in workflow_id for c in "/\\@"):
        raise ValueError(f"Invalid workflow id {workflow_id!r}")
    suffix = "" if version == 1 else f"@{version}"
    return f"docs/registry/workflows/{workflow_id}{suffix}.yaml"


def _check_files(row: dict, root: Path) -> None:
    for field in ("input", "test"):
        name = row.get(field)
        if field == "test" and isinstance(name, str):
            name = name.partition("::")[0]
        if not isinstance(name, str) or not name or not (root / name).is_file():
            raise ValueError(f"{row['id']}: missing {field} file {name!r}")


def load_registry(path: Path | None = None, *, check_files: bool = True) -> dict:
    """Combine the header and sibling row files in publication order.

    A documentation build can read a partial checkout with only its own evidence.
    The normal checkout also checks every referenced input and pytest file.
    """
    path = (path or registry_path()).resolve()
    header = _mapping(path.read_bytes(), path.name)
    if "workflows" in header:
        raise ValueError("Add workflow rows in workflows/<id>.yaml")
    files = sorted(path.with_suffix("").glob("*.yaml"))
    if not files:
        raise ValueError(f"No workflow rows beside {path.name}")
    rows = _load_rows((file.name, file.read_bytes()) for file in files)
    if check_files:
        for row in rows:
            _check_files(row, path.parents[2])
    return {**header, "workflows": rows}


def _load_rows(files: Iterable[tuple[str, bytes]]) -> list[dict]:
    """Parse both current and pinned rows, excluding the file-only sort key."""
    rows = []
    versions: dict[str, set[int | None]] = {}
    for name, data in files:
        row = _mapping(data, name)
        wid, version = row.get("id"), row.get("version")
        if not isinstance(wid, str) or not wid:
            raise ValueError(f"{name}: missing workflow id")
        if "version" in row and (type(version) is not int or version < 1):
            raise ValueError(f"{name}: invalid workflow version")
        # Schema 2 permits distinct, explicitly pinned revisions of one workflow.
        seen = versions.setdefault(wid, set())
        if seen and (version is None or None in seen or version in seen):
            raise ValueError(f"{name}: duplicate workflow id {wid}")
        seen.add(version)
        order = row.pop("order", None)
        if order is not None and type(order) is not int:
            raise ValueError(f"{name}: order must be an integer")
        rows.append((order, name, row))

    rows.sort(key=lambda item: (item[0] is None, item[0], item[1]))
    for _, name, row in rows:
        expected = row_path(row["id"], row.get("version", 1))
        if name != Path(expected).name:
            raise ValueError(f"{name}: expected {expected}")
    return [row for _, _, row in rows]


def snapshot_row(workflow_id: str, read: Callable[[str], bytes]) -> tuple[dict, list[str]]:
    """Read an atlas row and report the exact files to pin in its source snapshot.

    Historical snapshots can only read named blobs. Older publications pinned a
    single list, while new ones pin the header and the owning row.
    """
    header = _mapping(read(REGISTRY), REGISTRY)
    if "workflows" in header:
        row = next(r for r in header["workflows"] if r["id"] == workflow_id)
        return row, [REGISTRY]
    name = row_path(workflow_id)
    (row,) = _load_rows([(Path(name).name, read(name))])
    return row, [REGISTRY, name]
