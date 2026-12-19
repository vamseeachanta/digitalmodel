"""Register of corrosion code values, each with document and clause.

Values live in ``data/corrosion_basis_register.yml``. The parser and the
``CodeValue`` record are shared with :mod:`digitalmodel.current_loads.sources`,
so both registers follow one form: each entry carries ``clause_status``
(``confirmed`` or ``to verify``), and a null value raises
:class:`MissingCodeValue` when a calculation needs it.
"""

from __future__ import annotations

from functools import lru_cache
from pathlib import Path

import yaml

from digitalmodel.current_loads.sources import CodeValue, MissingCodeValue, parse_register

REGISTER_PATH = Path(__file__).with_name("data") / "corrosion_basis_register.yml"

__all__ = ["REGISTER_PATH", "CodeValue", "MissingCodeValue", "load_register"]


@lru_cache(maxsize=4)
def load_register(path: str | None = None) -> dict[str, CodeValue]:
    with open(path or REGISTER_PATH, encoding="utf-8") as fh:
        return parse_register(yaml.safe_load(fh))
