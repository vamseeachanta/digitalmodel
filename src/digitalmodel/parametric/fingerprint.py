# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Atlas basis fingerprints, one function per recorded scheme.

``legacy-raw-v1`` hashes the raw bytes of every response source. A docstring,
comment or formatting edit changed it, so the atlas drift check failed and an
atlas had to be rebuilt although no code had changed.

``ast-v2`` hashes each Python response source as its syntax tree with
docstrings removed. Comments and layout are not part of a syntax tree, so only
a code change moves the fingerprint. The tree is written field by field with
empty fields left out, so Python 3.11, 3.12 and 3.13 give the same text for the
same code (``ast.dump`` differs between them). The input template is still
hashed as raw bytes, and every other part of the basis is unchanged.

Neither function imports the hashed code; both work from bytes, so historical
evidence can be checked without executing archived modules.
"""

from __future__ import annotations

import ast
import hashlib
import json
from collections.abc import Iterable
from typing import Any

LEGACY = "legacy-raw-v1"
AST = "ast-v2"
SCHEMES = (LEGACY, AST)

_DOCSTRING_OWNERS = (ast.Module, ast.ClassDef, ast.FunctionDef, ast.AsyncFunctionDef)


def _sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _strip_docstrings(tree: ast.AST) -> ast.AST:
    """Drop the leading string statement of a module, class or function body."""
    for node in ast.walk(tree):
        if isinstance(node, _DOCSTRING_OWNERS) and node.body:
            first = node.body[0]
            if (isinstance(first, ast.Expr) and isinstance(first.value, ast.Constant)
                    and isinstance(first.value.value, str)):
                node.body = node.body[1:]
    return tree


def _plain(value: Any) -> Any:
    """JSON form of a syntax tree: node type and non-empty fields, no positions."""
    if isinstance(value, ast.AST):
        fields = {name: _plain(item) for name, item in ast.iter_fields(value)
                  if item is not None and item != []}
        return [type(value).__name__, fields]
    if isinstance(value, list):
        return [_plain(item) for item in value]
    # Constants: keep the type so 1, 1.0 and True stay distinct.
    return [type(value).__name__, repr(value)]


def code_text(data: bytes) -> str:
    """Canonical code of a Python module: its syntax tree without docstrings.

    A module that does not parse is hashed by its raw bytes, so a broken edit
    still reads as a change.
    """
    try:
        tree = ast.parse(data)
    except (SyntaxError, ValueError):
        return "raw:" + _sha256(data)
    return json.dumps(_plain(_strip_docstrings(tree)), separators=(",", ":"))


def source_digest(name: str, data: bytes) -> str:
    """Digest of one response source under ``ast-v2``."""
    if name.endswith(".py"):
        return _sha256(code_text(data).encode("utf-8"))
    return _sha256(data)


def legacy_fingerprint(spec, response_kwargs, standards, input_bytes: bytes,
                       sources: Iterable[tuple[str, bytes]]) -> str:
    """``legacy-raw-v1``: raw bytes, ordered source paths, sorted-key JSON."""
    source_hash = hashlib.sha256()
    for name, data in sources:
        source_hash.update(name.encode())
        source_hash.update(data)
    basis = {
        "spec": spec,
        "response_kwargs": response_kwargs,
        "standards": standards,
        "input_sha256": _sha256(input_bytes),
        "source_sha256": source_hash.hexdigest(),
    }
    return _sha256(json.dumps(basis, sort_keys=True).encode())


def ast_fingerprint(spec, response_kwargs, standards, input_bytes: bytes,
                    sources: Iterable[tuple[str, bytes]]) -> str:
    """``ast-v2``: as the legacy basis, with each source hashed as code only."""
    basis = {
        "scheme": AST,
        "spec": spec,
        "response_kwargs": response_kwargs,
        "standards": standards,
        "input_sha256": _sha256(input_bytes),
        "source_code": [[name, source_digest(name, data)] for name, data in sources],
    }
    return _sha256(json.dumps(basis, sort_keys=True).encode())


def fingerprint(scheme: str, spec, response_kwargs, standards, input_bytes: bytes,
                sources: Iterable[tuple[str, bytes]]) -> str:
    if scheme == LEGACY:
        return legacy_fingerprint(spec, response_kwargs, standards, input_bytes, sources)
    if scheme == AST:
        return ast_fingerprint(spec, response_kwargs, standards, input_bytes, sources)
    raise ValueError(f"unknown fingerprint scheme: {scheme!r}")
