"""Keys read by workflow routers that are pinned elsewhere; any other key is refused (#5415).

Called by the engine route before the router, so router files pinned by an
atlas fingerprint or the implementation map stay unchanged. Each entry maps a
block to the keys its router reads; a nested mapping declares a nested block.
``None`` marks a free block (``case`` holds names and notes) or a block whose
keys are checked downstream. The geotechnical routers use
``digitalmodel.geotechnical.cfg_inputs``.
"""

from __future__ import annotations

from typing import Any

from digitalmodel.common.workflow_inputs import refuse_unknown_keys

_OUTPUTS = {"directory": None, "summary_json": None}

BLOCK_KEYS: dict[str, dict[str, Any]] = {
    "weather_window": {
        "case": None,
        "operation": {"hs_limit_m": None, "required_duration_hours": None,
                      "required_workability_pct": None},
        "metocean": {"hs_timeseries_m": None, "time_step_hours": None},
        "outputs": _OUTPUTS,
    },
    # The ``lug`` and ``load`` keys depend on ``design.standard``.
    "lifting_lug": {
        "case": None, "lug": None, "load": None,
        "design": {"standard": None},
        "outputs": _OUTPUTS,
    },
    # The nested blocks are keyword arguments of the passing-ship config
    # dataclasses, which already refuse an unknown key.
    "passing_ship": {"moored_vessel": None, "passing_vessel": None,
                     "environment": None, "calculation": None, "output_dir": None},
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
