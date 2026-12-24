"""Riser-fatigue workflow keys and inputs the method does not read (#5415).

Called by the engine route before ``riser_fatigue.workflow.router``, which is
part of the riser-fatigue atlas basis and is left unchanged.
"""

from __future__ import annotations

from typing import Any

from digitalmodel.common.workflow_inputs import inputs_not_used, refuse_unknown_keys

SETTINGS_KEYS = (
    "design_life_years", "dff", "safety_class", "sn_curve", "output_dir", "segments",
)
SEGMENT_KEYS = (
    "id", "name", "material", "outer_diameter_mm", "wall_thickness_mm", "wave",
    "viv_cases", "sn_curve", "wave_exclusion", "viv_exclusion",
)
# The stress ranges are supplied; the wall thickness enters the DNV-RP-C203
# thickness correction, the outer diameter only the report.
SEGMENT_NOT_USED = {
    "outer_diameter_mm": (
        "reported only: stress ranges are supplied, and only the wall thickness "
        "enters the thickness correction"
    ),
}


def refuse_and_list(cfg: dict[str, Any]) -> list[dict[str, str]]:
    """Refuse unknown keys of the block and its segments; list unused inputs."""
    settings = cfg.get("riser_fatigue")
    refuse_unknown_keys("riser_fatigue", settings, SETTINGS_KEYS)
    not_used: list[dict[str, str]] = []
    if not isinstance(settings, dict):
        return not_used
    if settings.get("dff") is not None and settings.get("safety_class") is not None:
        not_used += inputs_not_used("riser_fatigue", settings, {
            "safety_class": "not used: the explicit dff wins over the safety-class value"})
    for segment in settings.get("segments") or []:
        if isinstance(segment, dict):
            where = f"riser_fatigue.segments[{segment.get('id', segment.get('name', 'segment'))}]"
            refuse_unknown_keys(where, segment, SEGMENT_KEYS)
            not_used += inputs_not_used(where, segment, SEGMENT_NOT_USED)
    return not_used
