"""Keys read by the geotechnical cfg workflows; any other key is refused (#5415).

Called by the engine route before each router of cfg_workflows.py, which is
pinned by the scour implementation-map family and left unchanged. Each entry
maps a block to the keys its router reads; a nested mapping declares a nested
block, and a ``list`` holds the keys of each entry of a list block. ``case``
holds names and notes and is not checked.
"""

from __future__ import annotations

from typing import Any

from digitalmodel.common.workflow_inputs import refuse_unknown_keys

_FREE = None  # names and notes: any field accepted
_OUTPUTS = {"directory": (), "summary_json": ()}

BLOCK_KEYS: dict[str, dict[str, Any]] = {
    "anchor_capacity": {
        "case": _FREE,
        "drag_anchor": {
            "anchor_type": (), "soil_type": (), "weight_kn": (),
            "design": {"factor_of_safety": (), "required_holding_kn": ()},
        },
        "suction_anchor": {
            "caisson": {"diameter_m": (), "length_m": (), "wall_thickness_m": ()},
            "soil": {"Su_kpa": (), "alpha": (), "Nc": ()},
            "design": {"factor_of_safety": (), "required_capacity_kn": ()},
        },
        "outputs": _OUTPUTS,
    },
    "pile_capacity": {
        "case": _FREE,
        "pile": {"diameter_m": (), "wall_thickness_m": (), "embedded_length_m": (),
                 "Nc": (), "tip_condition": ()},
        "soil": {"Su_kpa": (), "sigma_v_kpa": ()},
        "soil_layers": [{"thickness_m": (), "Su_kpa": (), "sigma_v_kpa": ()}],
        "design": {"factor_of_safety": (), "applied_load_kn": ()},
        "outputs": _OUTPUTS,
    },
    # The pipeline, monopile and rock_armour blocks are passed as keyword
    # arguments, so their calculators already refuse an unknown key.
    "scour": {"case": _FREE, "pipeline": (), "monopile": (), "rock_armour": (),
              "outputs": _OUTPUTS},
    "mudmat_bearing_capacity": {
        "case": _FREE,
        "foundation": {"width_B_m": (), "length_L_m": (), "embedment_depth_m": ()},
        "soil": {"condition": (), "submerged_unit_weight_kN_m3": (),
                 "undrained_shear_strength_kpa": (), "friction_angle_deg": (),
                 "effective_cohesion_kpa": (), "interface_friction_angle_deg": ()},
        "loads": {"vertical_kN": (), "horizontal_kN": (), "moment_kNm": (),
                  "eccentricity_axis": ()},
        "design": {"factor_of_safety": ()},
        "outputs": _OUTPUTS,
    },
    # Layer entries are read by assess_liquefaction, which names a missing key.
    "liquefaction": {
        "case": _FREE,
        "seismic": {"pga_g": (), "magnitude": ()},
        "design": {"required_factor_of_safety": (), "k_sigma": ()},
        "layers": (),
        "outputs": _OUTPUTS,
    },
}


def _check(where: str, block: Any, spec: Any) -> None:
    if isinstance(spec, dict):
        refuse_unknown_keys(where, block, spec)
        if isinstance(block, dict):
            for key, sub in spec.items():
                if key in block:
                    _check(f"{where}.{key}", block[key], sub)
    elif isinstance(spec, list) and isinstance(block, list):
        for index, entry in enumerate(block):
            _check(f"{where}[{index}]", entry, spec[0])


def refuse_unknown_geotechnical_keys(cfg: dict[str, Any], basename: str) -> None:
    """Raise ``ValueError`` naming a key the ``basename`` router does not read."""
    _check(basename, cfg.get(basename), BLOCK_KEYS[basename])
