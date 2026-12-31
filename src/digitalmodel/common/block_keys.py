"""Keys read by workflow routers that are pinned elsewhere; any other key is refused (#5415).

Called by the engine route before the router, so router files pinned by an
atlas fingerprint or the implementation map stay unchanged. Each entry maps a
block to the keys its router reads; a nested mapping declares a nested block.
``None`` marks a block whose keys this module does not check: a free block
(``case`` holds names and notes) or one noted beside its entry. Such a block is
only as strict as its own reader; a Pydantic model without ``extra="forbid"``
drops an unknown key. The geotechnical routers use
``digitalmodel.geotechnical.cfg_inputs``.
"""

from __future__ import annotations

from typing import Any

from digitalmodel.common.workflow_inputs import refuse_unknown_keys

_OUTPUTS = {"directory": None, "summary_json": None}
_VESSEL = dict.fromkeys(("length", "beam", "draft", "block_coefficient", "midship_coefficient", "name"))

BLOCK_KEYS: dict[str, dict[str, Any]] = {
    "weather_window": {
        "case": None,
        "operation": {"hs_limit_m": None, "required_duration_hours": None,
                      "required_workability_pct": None},
        "metocean": {"hs_timeseries_m": None, "time_step_hours": None},
        "outputs": _OUTPUTS,
    },
    # Not checked here: the ``lug`` and ``load`` keys depend on ``design.standard``,
    # and their readers do not refuse an unknown key (a known gap, #5415).
    "lifting_lug": {
        "case": None, "lug": None, "load": None,
        "design": {"standard": None},
        "outputs": _OUTPUTS,
    },
    # The fields of the passing-ship config models. They are Pydantic models
    # without ``extra="forbid"``, which drop an unknown key (``water_dept`` ran
    # as infinite depth), so the keys are declared here.
    "passing_ship": {
        "moored_vessel": _VESSEL, "passing_vessel": _VESSEL,
        "environment": dict.fromkeys(("water_depth", "water_density", "current_velocity")),
        "calculation": dict.fromkeys((
            "stagger_distance", "lateral_separation", "passing_velocity", "num_points",
            "integration_tolerance", "max_iterations", "cache_size", "depth_modes",
            "accept_placeholder_depth_factor")),
        "output_dir": None,
    },
    # ``grid`` is checked by the pitting workflow (rectangular, finite, in (0, WT]).
    "api579_pitting_screen": dict.fromkeys((
        "component_id", "nominal_od_in", "nominal_wt_in", "t_min_in",
        "row_spacing_in", "fca_in", "rsf_a", "rt_min", "pit_threshold_fraction",
        "grid", "output_dir")),
    "api579_dent_screen": dict.fromkeys((
        "component_id", "od_in", "wt_in", "dent_depth_in", "dent_length_axial_in",
        "dent_length_circ_in", "on_weld", "restrained", "with_gouge_or_metal_loss",
        "plain_dent_depth_limit", "weld_dent_depth_limit", "strain_limit",
        "output_dir")),
    # ``component`` holds FFSComponent keyword arguments, which already refuse
    # an unknown key; ``repair_context`` holds RepairContext fields.
    "ffs": {
        **dict.fromkeys(("input_units", "row_spacing_in", "output_dir", "report_date",
                         "component", "grid", "force_type")),
        "repair_context": dict.fromkeys((
            "active_leak", "through_wall_now", "through_wall_within_repair_life",
            "service", "pressure_psi", "repair_life_yr", "axial_load", "defect_type",
            "temperature_f")),
    },
    # The FIELD_SPECS paths of part9_inspection and the conditional fields it
    # requires; ``growth.parameters.values`` holds the caller's own names.
    "api579_part9_crack_fad": {
        **dict.fromkeys(("component_id", "standard_edition", "units")),
        "inspection": dict.fromkeys(("date", "method", "sizing_basis")),
        "geometry": dict.fromkeys(("shape", "thickness_mm", "location", "inside_radius_mm")),
        "flaw": dict.fromkeys(("depth_mm", "length_mm", "orientation", "position",
                               "sizing_uncertainty_mm", "ligament_mm")),
        "loads": dict.fromkeys(("pressure_mpa", "temperature_c", "cyclic", "membrane_mpa",
                                "bending_mpa", "secondary_mpa", "stress_basis",
                                "governing_case")),
        "material": dict.fromkeys(("yield_mpa", "ultimate_mpa", "toughness_mpa_sqrt_m",
                                   "toughness_temperature_c", "toughness_zone",
                                   "toughness_basis")),
        "fabrication": dict.fromkeys(("pwht", "pressure_test_after_weld", "weld_type",
                                      "distance_to_weld_mm")),
        "environment": dict.fromkeys(("hydrogen_service", "hydrogen_basis")),
        "growth": {**dict.fromkeys(("mechanism", "basis", "assessment_period_years")),
                   "parameters": dict.fromkeys(("model", "basis", "units", "values"))},
    },
    "part9_report": dict.fromkeys(("issue_date", "output_dir")),
}

# Engine basename -> the block its router reads, where the two differ.
BLOCK_OF = {"api579_pitting_screen": "pitting_assessment",
            "api579_dent_screen": "dent_assessment",
            "ffs": "ffs_assessment",
            "api579_part9_crack_fad": "part9_inspection"}


def _check(where: str, block: Any, spec: Any) -> None:
    if not isinstance(spec, dict):
        return
    refuse_unknown_keys(where, block, spec)
    if isinstance(block, dict):
        for key, sub in spec.items():
            if key in block:
                _check(f"{where}.{key}", block[key], sub)


def refuse_unknown_block_keys(cfg: dict[str, Any], basename: str) -> None:
    """Raise ``ValueError`` naming a key the ``basename`` router does not read."""
    block = BLOCK_OF.get(basename, basename)
    _check(block, cfg.get(block), BLOCK_KEYS[basename])
