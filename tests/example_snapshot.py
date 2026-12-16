import logging
from contextlib import contextmanager
from pathlib import Path
from stat import S_IFMT


def example_snapshot(folder: Path) -> dict[Path, tuple[int, int, int]]:
    """Map relative entries to (file type, size, mtime_ns) without following links."""
    snapshot = {}
    for path in folder.rglob("*"):
        metadata = path.lstat()
        snapshot[path.relative_to(folder)] = (
            S_IFMT(metadata.st_mode),
            metadata.st_size,
            metadata.st_mtime_ns,
        )
    return snapshot


def case_output_path(reported: str | Path, writer_root: Path, case_dir: Path) -> Path:
    """Resolve a writer's displayed path and reject output outside its case."""
    path = (writer_root / reported).resolve()
    assert path.is_relative_to(case_dir.resolve()), (
        f"{path} outside the case directory {case_dir}"
    )
    return path


def assert_snapshot_unchanged(before: dict, after: dict) -> None:
    """Identify entries responsible for a metadata snapshot mismatch."""
    added = sorted(str(path) for path in after.keys() - before.keys())
    removed = sorted(str(path) for path in before.keys() - after.keys())
    changed = sorted(str(path) for path in before.keys() & after.keys()
                     if before[path] != after[path])
    assert before == after, (
        f"Examples changed: added: {', '.join(added)}; "
        f"removed: {', '.join(removed)}; changed: {', '.join(changed)}"
    )


@contextmanager
def preserved_root_handlers():
    """Restore existing root handlers and close handlers installed by a test."""
    original = list(logging.root.handlers)
    try:
        yield
    finally:
        for handler in list(logging.root.handlers):
            if handler not in original:
                logging.root.removeHandler(handler)
                handler.close()
        logging.root.handlers[:] = original
