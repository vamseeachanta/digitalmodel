"""Shared helpers for tool modules."""

from __future__ import annotations

import json
from pathlib import Path

SPECS = Path(__file__).resolve().parent.parent / "specs"


class RefusedInput(Exception):
    """Well-formed input outside what the method covers. The message must not repeat input values."""


def load_spec(name: str) -> dict:
    """Tool metadata (schema, wording, references). Exported once from the Node port, now owned here."""
    return json.loads((SPECS / f"{name}.json").read_text(encoding="utf-8"))
