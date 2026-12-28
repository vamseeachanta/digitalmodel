"""Flatten feature attributes without displacing geometry columns."""

from collections.abc import Iterable, Iterator


def _features_with_properties(
    features: Iterable[dict], reserved: set[str],
) -> Iterator[tuple[dict, dict]]:
    """Map string property names once per collection, preserving nullable values."""
    rows = []
    names = set()
    for feature in features:
        props = feature.get("properties")
        if props is None:
            props = {}
        if not isinstance(props, dict) or not all(isinstance(key, str) for key in props):
            raise ValueError("feature properties must be a mapping with string keys")
        names.update(props)
        rows.append((feature, props))

    used = names | reserved
    replacements = {}
    for key in sorted(names & reserved):
        target = "property_" + key
        while target in used:
            target = "property_" + target
        replacements[key] = target
        used.add(target)

    for feature, props in rows:
        yield feature, {replacements.get(k, k): v for k, v in props.items()}
