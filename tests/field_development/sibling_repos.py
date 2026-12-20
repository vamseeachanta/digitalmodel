# ABOUTME: Imports from a neighbouring repository checkout without leaving it on sys.path.
# ABOUTME: PRO-163 (#5484): a collection-time import made later tests depend on the order.
"""Borrow a neighbouring checkout (``../worldenergydata``) for one block of code.

``digitalmodel`` does not depend on ``worldenergydata``. A few integration tests
use the neighbouring checkout when it exists. On leaving :func:`sibling_on_path`
``sys.path`` is restored and every module loaded during the block from the
neighbour or under the named packages is removed again, so a later test sees
the same import state whether or not these tests ran first.
"""

from __future__ import annotations

import sys
from contextlib import contextmanager
from pathlib import Path
from typing import Iterator

WORKSPACE = Path(__file__).resolve().parents[3]
WORLDENERGYDATA_ROOT = WORKSPACE / "worldenergydata"
WORLDENERGYDATA_SRC = WORLDENERGYDATA_ROOT / "src"


def _loaded_from(module, root: Path) -> bool:
    file = getattr(module, "__file__", None)
    if not file:
        return False
    try:
        Path(file).resolve().relative_to(root.resolve())
    except ValueError:
        return False
    return True


@contextmanager
def sibling_on_path(path: Path, packages: tuple[str, ...] = ()) -> Iterator[bool]:
    """Put ``path`` first on ``sys.path`` for the block; yield whether it exists."""
    path_before = list(sys.path)
    modules_before = set(sys.modules)
    exists = path.exists()
    if exists and str(path) not in sys.path:
        sys.path.insert(0, str(path))
    try:
        yield exists
    finally:
        sys.path[:] = path_before
        for name in [n for n in sys.modules if n not in modules_before]:
            module = sys.modules[name]
            if (any(name == p or name.startswith(p + ".") for p in packages)
                    or _loaded_from(module, path)):
                del sys.modules[name]


def importable(module_name: str, path: Path, packages: tuple[str, ...] = ()) -> bool:
    """Whether ``module_name`` imports with ``path`` on ``sys.path``; leaves no trace."""
    with sibling_on_path(path, packages):
        try:
            __import__(module_name)
        except ImportError:
            return False
    return True
