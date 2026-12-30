"""Offline beam compatibility checks for CalculiX decks.

CIRC/B31 follows the v2.21 rejection recorded in issue #1676.
For PIPE and BOX, the CalculiX input reader checks for B32R only on
explicitly stored element IDs, including the endpoints of a generated range.
It checks intermediate members of a generated range only for a beam type
(src/beamgeneralsections.f, lines 196–242). This module therefore checks
every resolved member itself.
"""

from numbers import Integral

from digitalmodel.common.validate import non_negative_values


def validate_beam_sections(elements, element_sets, sections, *,
                           element_type_map, beam_types, shell_types):
    """Check normalized writer sections against the exported mesh and type map.

    CIRC requires B32 or B32R. PIPE and BOX require B32R. Each target must
    resolve to a nonempty set of global zero-based integer IDs in the export.
    Names are case-insensitive, matching CalculiX: repeated explicit sets and
    generated sets of the same name form a union, including case variants.
    Retain raw IDs until validation: True and 1.0 compare equal to integer 1.
    RECT retains the writer's existing behavior.
    """
    restricted = [s for s in sections if s["section_type"] != "RECT"]
    if not restricted:
        return

    groups, kinds = {}, []
    for name, data in elements.items():
        kind = element_type_map.get(name)
        if kind is None:
            continue
        start = len(kinds)
        kinds.extend([kind] * len(data["connectivity"]))
        if kind in beam_types:
            target = f"EBEAM_{kind}"
        elif kind in shell_types:
            target = f"ESHELL_{kind}"
        else:
            target = "EALL"
        groups.setdefault(target.upper(), []).extend(range(start, len(kinds)))
    for group in element_sets:
        groups.setdefault(group["name"].upper(), []).extend(group["ids"])

    for section in restricted:
        shape, target = section["section_type"], section["elset"]
        context = f"{shape} beam section target '{target}'"
        ids = groups.get(target.upper(), [])
        if not ids:
            raise ValueError(f"{context} requires a nonempty resolved element set")
        non_negative_values(f"{context}: exported element IDs", ids)
        for eid in ids:
            if not isinstance(eid, Integral) or eid >= len(kinds):
                raise ValueError(
                    f"{context}: invalid exported element ID {eid!r}; "
                    "require an integer global zero-based index into the exported mesh"
                )
        exported = {kinds[eid] for eid in ids}
        found = ", ".join(sorted(exported))
        if not exported <= beam_types:
            raise ValueError(
                f"{context} requires a beam-only set; found exported type(s): {found}"
            )
        if shape == "CIRC" and not exported <= {"B32", "B32R"}:
            raise ValueError(
                f"{context} requires B32 or B32R; found exported type(s): {found}. "
                "Issue #1676 policy follows recorded CalculiX v2.21 CIRC/B31 rejection; "
                "writer documentation baseline is 2.22"
            )
        if shape in {"PIPE", "BOX"} and exported != {"B32R"}:
            raise ValueError(
                f"{context} requires B32R; found exported type(s): {found}. "
                "Use quadratic beams with quadratic_beam_type='B32R'."
            )
