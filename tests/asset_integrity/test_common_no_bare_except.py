"""No bare ``except:`` in ``asset_integrity/common`` (#620).

A bare ``except:`` also catches ``KeyboardInterrupt`` and ``SystemExit``, so an
interrupted run carried on with a fallback value. The handlers now catch
``Exception``; this guard keeps new bare handlers out of the package.
"""

from __future__ import annotations

import ast
from pathlib import Path

import digitalmodel.asset_integrity.common as common_pkg

COMMON = Path(common_pkg.__file__).resolve().parent


def _bare_handlers(source: str) -> list[int]:
    return [
        node.lineno
        for node in ast.walk(ast.parse(source))
        if isinstance(node, ast.ExceptHandler) and node.type is None
    ]


def test_detector_finds_a_bare_handler():
    assert _bare_handlers("try:\n    pass\nexcept:\n    pass\n") == [3]
    assert _bare_handlers("try:\n    pass\nexcept Exception:\n    pass\n") == []


def test_asset_integrity_common_has_no_bare_except():
    files = sorted(COMMON.rglob("*.py"))
    assert len(files) > 10  # the package was found
    offenders = {
        str(path.relative_to(COMMON)): lines
        for path in files
        if (lines := _bare_handlers(path.read_text(encoding="utf-8")))
    }
    assert offenders == {}
