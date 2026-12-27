"""The merge rules for OrcaFlex model dictionaries (#4962).

There are two, because they answer two questions:

* ``merge_include``: what a model holds after an include file is read. Lists
  are joined, because each include declares further objects.
* ``merge_variation``: what a base model becomes under a variation. Lists of
  objects with a ``Name`` are matched by name, and a matching object is
  replaced whole. A mapping keyed by object name updates individual fields.
  Other lists are replaced. An empty list in the variation
  leaves the base list as it is.

In both, dictionaries merge key by key and any other value is replaced.
Neither changes its arguments.
"""

from __future__ import annotations

from copy import deepcopy
from typing import Any, Callable, Dict, List

ListRule = Callable[[List[Any], List[Any]], List[Any]]


def _merge(base: Dict[str, Any], override: Dict[str, Any], lists: ListRule) -> Dict[str, Any]:
    result = dict(base)
    for key, value in override.items():
        held = result.get(key)
        if isinstance(held, dict) and isinstance(value, dict):
            result[key] = _merge(held, value, lists)
        elif (lists is merge_named_objects and isinstance(held, list) and held
              and isinstance(value, dict) and _named(held)):
            objects = _index(held)
            seen = set()
            for name, fields in value.items():
                key_name = name.casefold()
                if key_name in seen:
                    raise ValueError(f"object {name!r} is given twice in the variation")
                seen.add(key_name)
                if key_name not in objects or not isinstance(fields, dict):
                    raise ValueError(f"expected a field mapping for an existing object {name!r}")
                objects[key_name] = _merge(objects[key_name], fields, lists)
            result[key] = list(objects.values())
        elif isinstance(held, list) and isinstance(value, list):
            result[key] = lists(held, value)
        else:
            result[key] = value
    return result


def merge_include(base: Dict[str, Any], include: Dict[str, Any]) -> Dict[str, Any]:
    """``base`` with the content of an include file added."""
    return _merge(base, include, lambda held, new: held + new)


def merge_variation(base: Dict[str, Any], variation: Dict[str, Any]) -> Dict[str, Any]:
    """``base`` with a variation applied, as an independent copy."""
    return deepcopy(_merge(base, variation, merge_named_objects))


def _named(items):
    return all(item is None or (isinstance(item, dict) and (not item or "Name" in item))
               for item in items)


def _index(items):
    objects = {}
    for item in items:
        if not item:
            continue
        name = item["Name"]
        key = name.casefold()
        if key in objects:
            raise ValueError(f"object {name!r} is given twice")
        objects[key] = item
    return objects


def merge_named_objects(base: List[Any], override: List[Any]) -> List[Any]:
    """Replace objects of the same ``Name`` and add the others at the end.

    Objects are copied; blank entries are dropped. Raises ValueError when the override names one object twice, because only
    one of the two could be kept.
    """
    if not (_named(base) and _named(override)):
        return deepcopy(override or base)
    objects = _index(base)
    objects.update(_index(override))
    return deepcopy(list(objects.values()))
