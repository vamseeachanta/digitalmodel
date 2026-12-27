"""One reading of the iterate settings (#4951).

A configuration can state them in three places::

    orcaflex.analysis.iterate          flag, to_target_value
    orcaflex.iterate                   flag, rerun, overwrite_data, UseCalculatedPositions
    default.Analysis.Analyze.iterate   column

Each consumer used to read its own place, so a run could iterate according to
one block and not according to another. :func:`iterate_settings` merges the
three and raises when two of them state different values for the same key.
"""

from typing import Any, Dict

PLACES = (
    ("orcaflex", "analysis", "iterate"),
    ("orcaflex", "iterate"),
    ("default", "Analysis", "Analyze", "iterate"),
)


def _block(cfg, place) -> Dict[str, Any]:
    node = cfg
    for key in place:
        node = node.get(key) if isinstance(node, dict) else None
        if node is None:
            return {}
    if not isinstance(node, dict):
        raise ValueError(f"{'.'.join(place)} must be a mapping; got {node!r}")
    return node


def iterate_settings(cfg) -> Dict[str, Any]:
    """Return the merged settings; ``flag`` and ``to_target_value`` default to False.

    A key left out, or set to None, in one place takes the value stated in
    another. Two different values for one key raise ``ValueError``.
    """
    merged: Dict[str, Any] = {}
    stated_in: Dict[str, str] = {}
    for place in PLACES:
        name = ".".join(place)
        for key, value in _block(cfg, place).items():
            if value is None:
                continue
            if key in {"flag", "rerun", "overwrite_data", "to_target_value"}:
                if not isinstance(value, bool):
                    raise ValueError(f"{name}.{key} must be a boolean")
            if key in merged and merged[key] != value:
                raise ValueError(
                    f"iterate setting {key!r} is {merged[key]!r} in {stated_in[key]} "
                    f"but {value!r} in {name}; state it once"
                )
            merged.setdefault(key, value)
            stated_in.setdefault(key, name)
    merged.setdefault("flag", False)
    merged.setdefault("to_target_value", False)
    return merged
