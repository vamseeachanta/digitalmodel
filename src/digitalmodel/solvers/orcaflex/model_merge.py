"""The merge rules for OrcaFlex model dictionaries (#4962).

There are two, because they answer two questions:

* ``merge_include``: named object declarations accumulate. A later table
  or vector assignment replaces the whole property, including an empty list.
* ``merge_variation``: what a base model becomes under a variation. Lists of
  objects with a ``Name`` are matched by name, and a matching object is
  replaced whole. Other lists are replaced. An empty list in the variation
  leaves the base list as it is.

In both, dictionaries merge key by key and any other value is replaced.
Neither changes its arguments.
"""

from __future__ import annotations

from copy import deepcopy
from itertools import chain
from typing import Any, Callable, Dict, List

ListRule = Callable[[List[Any], List[Any]], List[Any]]


def _merge(base: Dict[str, Any], override: Dict[str, Any], lists: ListRule) -> Dict[str, Any]:
    result = dict(base)
    for key, value in override.items():
        held = result.get(key)
        if isinstance(held, dict) and isinstance(value, dict):
            result[key] = _merge(held, value, lists)
        elif isinstance(held, list) and isinstance(value, list):
            result[key] = lists(held, value)
        else:
            result[key] = value
    return result


def _include_lists(held: List[Any], new: List[Any]) -> List[Any]:
    """Only sequences of named object mappings introduce more objects."""
    if new and all(isinstance(item, dict) and "Name" in item for item in chain(held, new)):
        return held + new
    return new


def merge_include(base: Dict[str, Any], include: Dict[str, Any]) -> Dict[str, Any]:
    """Merge two native YAML mappings in input order without coercing cells."""
    return _merge(base, include, _include_lists)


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
