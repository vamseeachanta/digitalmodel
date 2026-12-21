"""Refuse an unknown top-level or ``default`` key before the engine merges it (#5415).

The engine merges the caller's input with the module base configuration
(``base_configs/modules/<basename>/<basename>.yml``) before any workflow router
reads it. A misspelled top-level key, or one in ``default``, then disappears into
the merged configuration and the result looks as if the input was applied. The
engine therefore checks these keys once, before the merge.

Known top-level keys of a basename are the keys of its base configuration, the
keys that its checked-in inputs use beyond it and every key that the code reads
from a configuration by name (``base_configs/workflow_keys.yml``, written by
``scripts/audits/workflow_keys.py``), the engine keys and the free fields: names, notes and paths that no calculation reads. Known ``default`` keys
are the framework settings of the base configurations. A basename without a
base configuration is not checked.
"""

from __future__ import annotations

import difflib
import pkgutil
from collections.abc import Mapping
from functools import lru_cache

import yaml

#: Keys the engine and the configuration framework read or add.
ENGINE_KEYS = frozenset({
    "basename", "meta", "default", "Analysis", "file_management",
    "_config_file_path", "_config_dir_path", "quiet", "verbose",
})

#: Free fields: names, notes and paths that no calculation reads.
FREE_FIELDS = frozenset({
    "name", "title", "description", "notes", "note", "comment", "comments",
    "label", "project", "author", "version", "date", "tags", "reference",
    "references", "source", "purpose",
})

#: Framework settings that a ``default`` block may hold (log level, overwrite
#: and output configuration, constants and units of the legacy modules).
DEFAULT_KEYS = frozenset({
    "log_level", "config", "Constants", "units", "Units", "Analysis", "settings",
    "analysis", "data_source", "db", "model_state_information", "cfg_sensitivities",
    "plot_damage_distribution", "plot_fatigue_life",
})


def _yaml(resource: str):
    try:
        data = pkgutil.get_data("digitalmodel", resource)
    except (FileNotFoundError, OSError):
        return None
    if data is None:
        return None
    try:
        return yaml.safe_load(data)
    except yaml.YAMLError:
        return None


#: Table entry with every key that the code reads from a configuration by name.
READ_BY_CODE = "_read_by_code"


@lru_cache(maxsize=None)
def _extra_keys() -> Mapping[str, frozenset[str]]:
    table = _yaml("base_configs/workflow_keys.yml") or {}
    return {str(name): frozenset(keys or ()) for name, keys in table.items()}


@lru_cache(maxsize=None)
def known_top_level_keys(basename: str) -> frozenset[str] | None:
    """Known top-level keys of ``basename``, or None when it has no base configuration."""
    base = _yaml(f"base_configs/modules/{basename}/{basename}.yml")
    if not isinstance(base, Mapping):
        return None
    extra = _extra_keys()
    return (frozenset(str(k) for k in base) | ENGINE_KEYS | FREE_FIELDS
            | extra.get(basename, frozenset()) | extra.get(READ_BY_CODE, frozenset()))


def _unknown(where: str, block: Mapping, known: frozenset[str]) -> list[str]:
    messages = []
    for key in sorted((str(k) for k in block if str(k) not in known)):
        nearest = difflib.get_close_matches(key, sorted(known), n=1, cutoff=0.6)
        hint = f"nearest known key: {nearest[0]!r}" if nearest else "no known key is close"
        messages.append(f"{where}{key!r} ({hint})")
    return messages


def check_input_keys(cfg: Mapping, basename: str) -> None:
    """Raise ``ValueError`` naming each unknown top-level or ``default`` key of ``cfg``.

    The message names the nearest known key and lists the known keys, so that a
    misspelling can be corrected.
    """
    if not isinstance(cfg, Mapping):
        return
    known = known_top_level_keys(basename)
    if known is None:
        return
    messages = _unknown("", cfg, known)
    default = cfg.get("default")
    if isinstance(default, Mapping):
        messages += _unknown("default.", default, DEFAULT_KEYS)
    if messages:
        specific = sorted(known - _extra_keys().get(READ_BY_CODE, frozenset()))
        raise ValueError(
            f"{basename}: unknown input key(s): {'; '.join(messages)}. "
            f"Known top-level keys of {basename}: {specific} (and the keys that the code reads by name, "
            f"listed under {READ_BY_CODE} in base_configs/workflow_keys.yml); "
            f"known default keys: {sorted(DEFAULT_KEYS)}."
        )
