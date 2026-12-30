"""Length corrections shared by the two umbilical installation stages."""

import re

from digitalmodel.common.validate import positive


def line_length_override(model, target):
    """Correct a one-based Length[n] in a YAML Lines table.

    Lines and LineType are nonempty lists of exact names. The target total,
    matching section lengths and rounded result must be finite positive reals.
    """
    lengths = {}
    try:
        for field in ("Lines", "LineType", "keychain_target"):
            names = target[field]
            if not isinstance(names, list) or not names or not all(
                isinstance(item, str) and item.strip() for item in names
            ):
                raise ValueError(f"{field} must be a nonempty list of names")
        section, name, key = target["keychain_target"]
        match = re.fullmatch(r"Length\[([1-9][0-9]*)\]", key)
        if section != "Lines" or not match:
            raise ValueError("expected a Lines target with a one-based Length index")
        selected = (name, int(match[1]))
        for line in target["Lines"]:
            rows = model["Lines"][line]["LineType, Length, TargetSegmentLength"]
            for index, row in enumerate(rows, 1):
                if not isinstance(row[0], str) or not row[0].strip():
                    raise ValueError("section LineType must be a name")
                if row[0] in target["LineType"]:
                    lengths[line, index] = positive("section Length", row[1])
        desired = positive("target length", target["value"])
    except (IndexError, KeyError, TypeError) as exc:
        raise ValueError("invalid or missing line Length data") from exc
    if selected not in lengths:
        raise ValueError("selected section is outside the target line types")
    delta = desired - sum(lengths.values())
    if not delta:
        return {}
    adjusted = positive("corrected length", round(lengths[selected] + delta, 1))
    return {"Lines": {name: {key: adjusted}}}
