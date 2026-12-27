"""Length corrections shared by the two umbilical installation stages."""

import re

from digitalmodel.common.validate import positive


def line_length_override(model, target):
    """Adjust one eligible section by the difference from the requested total."""
    section, name, key = target["keychain_target"]
    match = re.fullmatch(r"Length\[([1-9]\d*)\]", key)
    if section != "Lines" or not match:
        raise ValueError("expected a Lines target with a one-based Length index")
    selected = (name, int(match[1]))
    lengths = {}
    try:
        for line in target["Lines"]:
            rows = model["Lines"][line]["LineType, Length, TargetSegmentLength"]
            for index, row in enumerate(rows, 1):
                if row[0] in target["LineType"]:
                    lengths[line, index] = positive("section Length", row[1])
        desired = positive("target length", target["value"])
    except (IndexError, TypeError) as exc:
        raise ValueError("invalid or missing section length") from exc
    if selected not in lengths:
        raise ValueError("selected section is outside the target line types")
    delta = desired - sum(lengths.values())
    if not delta:
        return {}
    adjusted = positive("corrected length", round(lengths[selected] + delta, 1))
    return {"Lines": {name: {key: adjusted}}}
