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
