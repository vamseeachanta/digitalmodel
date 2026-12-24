"""Register of code values for wave loads, each with document and clause.

Values live in ``data/wave_basis_register.yml`` and are parsed with the
current-phase parser (:func:`digitalmodel.current_loads.sources.parse_register`),
so the two registers share one form: ``clause_status`` is ``confirmed`` or
``to verify``, and a ``null`` value raises :class:`MissingCodeValue` on use.
"""

from __future__ import annotations

from functools import lru_cache
from pathlib import Path

import yaml

from digitalmodel.current_loads.sources import CodeValue, MissingCodeValue, parse_register

__all__ = ["REGISTER_PATH", "CodeValue", "MissingCodeValue", "load_register", "parse_register"]

REGISTER_PATH = Path(__file__).with_name("data") / "wave_basis_register.yml"


@lru_cache(maxsize=1)
def load_register(path: str | None = None) -> dict[str, CodeValue]:
    with open(path or REGISTER_PATH, encoding="utf-8") as fh:
        return parse_register(yaml.safe_load(fh))
