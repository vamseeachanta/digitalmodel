"""The merge rules for OrcaFlex model dictionaries (#4962).

There are two, because they answer two questions:

* ``merge_include``: what a model holds after an include file is read. Lists
  are joined, because each include declares further objects.
* ``merge_variation``: what a base model becomes under a variation. Lists of
  objects with a ``Name`` are matched by name, and a matching object is
  replaced whole. Other lists are replaced. An empty list in the variation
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
        elif isinstance(held, list) and isinstance(value, list):
            result[key] = lists(held, value)
        else:
            result[key] = value
    return result


def merge_include(base: Dict[str, Any], include: Dict[str, Any]) -> Dict[str, Any]:
    """Add an include, refusing edits that cannot survive flattening."""
    _check_include(base, include)
    return _merge(base, include, lambda held, new: held + new)


def _check_include(base: dict, update: dict) -> None:
    """Check assignments before merging loses their order or original units."""
    if "UnitsSystem" in base and "UnitsSystem" in update:
        if base["UnitsSystem"] != update["UnitsSystem"]:
            raise ValueError("Cannot convert a change of UnitsSystem across includes")

    for key, value in update.items():
        held = base.get(key)
        if isinstance(value, dict):
            if isinstance(held, list) and any(isinstance(row, dict) and "Name" in row for row in held):
                raise ValueError(f"Cannot apply named edits to the {key} declarations")
            _check_include(held if isinstance(held, dict) else {}, value)

    combined = {**base, **update}
    if "WaterDepth" in combined and "SeabedOriginDepth" in combined:
        if combined["WaterDepth"] != combined["SeabedOriginDepth"]:
            raise ValueError("Conflicting WaterDepth and SeabedOriginDepth assignments")

    # A table can be keyed by a comma-separated list of its columns.
    for edits, tables in ((base, update), (update, base)):
        indexed = {key.split("[", 1)[0].strip(): key for key in edits
                   if isinstance(key, str) and "[" in key}
        if indexed:
            for table, rows in tables.items():
                if isinstance(rows, list) and isinstance(table, str):
                    for name in table.split(","):
                        if name.strip() in indexed:
                            edit = indexed[name.strip()]
                            raise ValueError(f"Cannot preserve {edit} alongside table {table}")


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
