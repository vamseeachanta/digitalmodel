"""The merge rules for OrcaFlex model dictionaries (#4962).

* ``merge_native``: in a native mapping each sequence replaces the previous
  sequence, including object lists, tables, vectors and empty lists.
* ``merge_include``: separate fragments in a list-style master can contribute
  additional named objects to a top-level section.
* ``merge_variation``: what a base model becomes under a variation. Lists of
  objects with a ``Name`` are matched by name, and a matching object is
  replaced whole. Other lists are replaced. An empty list in the variation
  leaves the base list as it is.

All merge dictionaries key by key and leave their arguments unchanged.
"""

from __future__ import annotations

from copy import deepcopy
from itertools import chain
from typing import Any, Callable, Dict, List

ListRule = Callable[[List[Any], List[Any]], List[Any]]


def _merge(
    base: Dict[str, Any], override: Dict[str, Any], variation_lists: ListRule | None
) -> Dict[str, Any]:
    """Merge text-keyed mappings, with a named-object rule only for variations."""
    if variation_lists is None and not base.keys().isdisjoint(override):
        # A repeated property can belong to different objects even when the
        # selectors differ (e.g. SelectedWave and SelectedWaveIndex).
        for key in chain(base, override):
            if isinstance(key, str) and (key == "New" or key.startswith("Selected")):
                raise ValueError(f"Cannot preserve {key} order across overlapping assignments")

    result = dict(base)
    for key, value in override.items():
        held = result.get(key)
        if isinstance(held, dict) and isinstance(value, dict):
            result[key] = _merge(held, value, variation_lists)
        elif variation_lists is not None and isinstance(held, list) and isinstance(value, list):
            result[key] = variation_lists(held, value)
        else:
            if variation_lists is None:
                # A replacement belongs at the position of its last assignment.
                result.pop(key, None)
            result[key] = value
    return result


def merge_native(base: Dict[str, Any], update: Dict[str, Any]) -> Dict[str, Any]:
    """Combine text-keyed native mappings without coercing their cells.

    Refuse overlapping keys in a mapping with creation or selection commands.
    """
    return _merge(base, update, None)


def merge_include(base: Dict[str, Any], include: Dict[str, Any]) -> Dict[str, Any]:
    """Combine two section-wrapped fragment mappings of a list-style master."""
    result = merge_native(base, include)
    for key, new in include.items():
        held = base.get(key)
        if isinstance(held, list) and isinstance(new, list) and new and all(
            isinstance(item, dict) and "Name" in item for item in chain(held, new)
        ):
            result[key] = held + new
    return result


def merge_variation(base: Dict[str, Any], variation: Dict[str, Any]) -> Dict[str, Any]:
    """``base`` with a variation applied, as an independent copy."""
    return deepcopy(_merge(base, variation, merge_named_objects))


def merge_named_objects(base: List[Any], override: List[Any]) -> List[Any]:
    """Replace objects of the same ``Name`` and add the others at the end.

    Objects are copied; blank entries are dropped. Raises ValueError when the override names one object twice, because only
    one of the two could be kept.
    """
    def named(items: List[Any]) -> bool:
        return all(isinstance(item, dict) and "Name" in item for item in items if item)

    if not override:
        return deepcopy(base)
    if not (named(base) and named(override)):
        return deepcopy(override)
    new: Dict[Any, Any] = {}
    for item in filter(None, override):
        if item["Name"] in new:
            raise ValueError(f"object {item['Name']!r} is given twice in the variation")
        new[item["Name"]] = item
    held = {item["Name"] for item in base if item}
    merged = [new.get(item["Name"], item) for item in base if item]
    return deepcopy(merged + [item for name, item in new.items() if name not in held])
