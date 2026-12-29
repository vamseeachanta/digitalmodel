"""Shared builders for offline structural finite-element workflows."""

from __future__ import annotations

import re
from collections.abc import Callable
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.common import validate
from digitalmodel.infrastructure.base_solvers.structural.elements.beam_element import (
    BeamElement,
)


REPO_ROOT = Path(__file__).resolve().parents[4]


# Keys of a beam-model workflow block (#5415).
BEAM_MODEL_KEYS = (
    "nodes", "elements", "boundary_conditions", "loads", "material", "output_dir",
)
# No load case of these static workflows applies self weight (#5415).
MATERIAL_NOT_USED = {
    "rho": "not used: no gravity or inertia load is applied",
}
# The 2-node element carries transverse displacement and rotation at each node
# and has no axial degree of freedom. Its coordinate change is exact only for
# an element along +x, so inclined or reversed elements are refused (#3324).
AXIS_TOLERANCE = 1e-9


@dataclass(frozen=True)
class BeamModel:
    nodes: dict[int, np.ndarray]
    elements: list[BeamElement]
    boundary_conditions: dict[str, Any]
    loads: list[dict[str, Any]]
    material: dict[str, Any]


def build_beam_model(
    settings: dict[str, Any],
    workflow_name: str,
    *,
    load_directions: tuple[str, ...] = ("x", "y"),
    boundary_condition_keys: tuple[str, ...] = (
        "fixed_nodes", "pinned_nodes", "fixed_dofs",
    ),
) -> BeamModel:
    """Build solver-ready beam model data from a workflow config section.

    ``load_directions`` and ``boundary_condition_keys`` name what the calling
    workflow's solver reads; anything else is refused rather than ignored.
    """
    material = _material(settings.get("material") or {})
    nodes = _nodes(settings.get("nodes"), workflow_name)
    elements = _elements(settings.get("elements"), nodes, material, workflow_name)
    boundary_conditions = _boundary_conditions(
        settings.get("boundary_conditions"), nodes, workflow_name,
        boundary_condition_keys,
    )
    loads = _loads(settings.get("loads"), nodes, workflow_name, load_directions)
    return BeamModel(
        nodes=nodes,
        elements=elements,
        boundary_conditions=boundary_conditions,
        loads=loads,
        material=material,
    )


def results_csv_path(
    cfg: dict[str, Any], settings: dict[str, Any], basename: str
) -> Path:
    cfg_dir = _config_dir(cfg)
    output_dir = Path(settings.get("output_dir", "results"))
    if not output_dir.is_absolute():
        output_dir = cfg_dir / output_dir
    return output_dir / f"{_input_stem(cfg, basename)}_{basename}.csv"


def display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(REPO_ROOT.resolve()))
    except ValueError:
        return str(resolved)


def _nodes(raw_nodes: Any, workflow_name: str) -> dict[int, np.ndarray]:
    """Read finite coordinate pairs under contiguous integer node IDs from zero."""
    if raw_nodes is None:
        raise ValueError(f"{workflow_name} nodes are required")

    nodes: dict[int, np.ndarray] = {}
    if isinstance(raw_nodes, list):
        for item in raw_nodes:
            node_id, coords = _node_item(item, workflow_name)
            nodes[node_id] = coords
    elif isinstance(raw_nodes, dict):
        for key, value in raw_nodes.items():
            node_id = validate.non_negative("node id", int(key) if isinstance(key, str) else key)
            if not node_id.is_integer():
                raise ValueError("node id must be an integer")
            node_id = int(node_id)
            nodes[node_id] = _node_coords(value, workflow_name)
    else:
        raise TypeError(f"{workflow_name} nodes must be a list or mapping")

    if not nodes:
        raise ValueError(f"{workflow_name} nodes must not be empty")
    expected_ids = set(range(len(nodes)))
    if set(nodes) != expected_ids:
        raise ValueError(
            f"{workflow_name} node ids must be zero-based contiguous: "
            f"expected {sorted(expected_ids)}, got {sorted(nodes)}"
        )
    return nodes


def _node_item(item: Any, workflow_name: str) -> tuple[int, np.ndarray]:
    """Read one finite coordinate pair with a nonnegative integer ID."""
    if not isinstance(item, dict) or item.get("id") is None:
        raise ValueError(f"{workflow_name} node entries require id, x, and y")
    node_id = validate.non_negative("node id", item["id"])
    if not node_id.is_integer():
        raise ValueError("node id must be an integer")
    return int(node_id), _node_coords(item, workflow_name)


def _node_coords(value: Any, workflow_name: str) -> np.ndarray:
    """Require exactly two finite real coordinates in metres."""
    if isinstance(value, dict):
        if value.get("coordinates") is not None:
            coords = value["coordinates"]
        else:
            coords = [value.get("x"), value.get("y")]
    elif isinstance(value, (list, tuple)):
        coords = value
    else:
        raise TypeError(f"{workflow_name} node coordinates must be a mapping or list")

    if isinstance(coords, (tuple, list)):
        coords = [_required_float("node coordinate", v, validate.finite) for v in coords]
    coords = validate.finite_values("node coordinates", coords)
    if coords.shape != (2,):
        raise ValueError(f"{workflow_name} node coordinates must have x and y")
    return coords


def _elements(
    raw_elements: Any,
    nodes: dict[int, np.ndarray],
    material: dict[str, Any],
    workflow_name: str,
) -> list[BeamElement]:
    """Read integer IDs, existing nodes and positive finite E, I and A."""
    if not isinstance(raw_elements, list) or not raw_elements:
        raise ValueError(f"{workflow_name} elements must be a non-empty list")

    elements: list[BeamElement] = []
    for item in raw_elements:
        if not isinstance(item, dict):
            raise TypeError(f"{workflow_name} element entries must be mappings")
        identifier = validate.non_negative("element id", item.get("id"))
        if not identifier.is_integer():
            raise ValueError("element id must be an integer")
        elem_id = int(identifier)
        node1 = _require_node(item.get("node1"), nodes, workflow_name)
        node2 = _require_node(item.get("node2"), nodes, workflow_name)
        _require_along_x(elem_id, nodes[node1], nodes[node2], workflow_name)
        elements.append(
            BeamElement(
                elem_id=elem_id,
                node1=node1,
                node2=node2,
                coord1=nodes[node1],
                coord2=nodes[node2],
                E=_required_float("E", item.get("E", material["E"])),
                I=_required_float("I", item.get("I")),
                A=_required_float("A", item.get("A")),
            )
        )
    return elements


def _boundary_conditions(
    raw_bcs: Any,
    nodes: dict[int, np.ndarray],
    workflow_name: str,
    allowed_keys: tuple[str, ...],
) -> dict[str, Any]:
    """Accept supported restraint keys with integer IDs of existing nodes."""
    if not isinstance(raw_bcs, dict) or not raw_bcs:
        raise ValueError(
            f"{workflow_name} boundary_conditions must be a non-empty mapping"
        )
    unknown = sorted(set(raw_bcs) - set(allowed_keys))
    if unknown:
        raise ValueError(
            f"{workflow_name} boundary_conditions {unknown} are not read by this "
            f"solver; supported: {list(allowed_keys)}"
        )

    bcs = dict(raw_bcs)
    for key in ("fixed_nodes", "pinned_nodes", "fixed_dofs"):
        if key not in bcs:
            continue
        normalized = []
        for entry in bcs[key]:
            value = entry["node"] if key == "fixed_dofs" else entry
            node = _require_node(value, nodes, workflow_name)
            normalized.append(dict(entry, node=node) if key == "fixed_dofs" else node)
        bcs[key] = normalized
    return bcs


def _loads(
    raw_loads: Any,
    nodes: dict[int, np.ndarray],
    workflow_name: str,
    allowed_directions: tuple[str, ...],
) -> list[dict[str, Any]]:
    """Read supported nodal loads with finite real magnitudes."""
    if not isinstance(raw_loads, list) or not raw_loads:
        raise ValueError(f"{workflow_name} loads must be a non-empty list")

    loads: list[dict[str, Any]] = []
    for item in raw_loads:
        if not isinstance(item, dict):
            raise TypeError(f"{workflow_name} load entries must be mappings")
        node = _require_node(item.get("node"), nodes, workflow_name)
        direction = str(item["direction"]).lower()
        if direction not in allowed_directions:
            raise ValueError(
                f"{workflow_name} load direction must be one of "
                f"{list(allowed_directions)}, got {direction!r}"
            )
        loads.append(
            {
                "node": node,
                "direction": direction,
                "magnitude": _required_float("load magnitude", item.get("magnitude"), validate.finite),
            }
        )
    return loads


def _material(raw_material: dict[str, Any]) -> dict[str, Any]:
    """Read finite material data with positive modulus and yield strength."""
    return {
        "E": _required_float("E", raw_material.get("E")),
        "nu": _required_float("nu", raw_material.get("nu"), validate.finite),
        "rho": _required_float("rho", raw_material.get("rho", 7850.0), validate.finite),
        "sigma_y": _required_float("sigma_y", raw_material.get("sigma_y")),
    }


def _required_float(
    name: str, value: object, check: Callable[[str, object], float] = validate.positive,
) -> float:
    """Read a finite real or YAML exponent literal, positive unless specified."""
    if value is None:
        raise ValueError(f"{name} is required")
    # PyYAML leaves some exponents as text. Never cast other objects
    # before validation, as that can hide booleans and time values.
    if isinstance(value, str) and re.fullmatch(
        r"[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)[eE][+-]?[0-9]+", value
    ):
        value = float(value)
    return check(name, value)


def _require_along_x(
    elem_id: int, coord1: np.ndarray, coord2: np.ndarray, workflow_name: str
) -> None:
    dx = float(coord2[0] - coord1[0])
    dy = float(coord2[1] - coord1[1])
    if dx <= 0.0 or abs(dy) > AXIS_TOLERANCE * dx:
        raise ValueError(
            f"{workflow_name} element {elem_id} must run along +x from node1 to "
            "node2: the beam element has no axial degree of freedom and its "
            "coordinate change is exact only for a straight beam on the x axis"
        )


def _require_node(
    node_id: object, nodes: dict[int, np.ndarray], workflow_name: str
) -> int:
    """Return an existing, nonnegative integer node ID without truncation."""
    number = validate.non_negative(f"{workflow_name} node id", node_id)
    if not number.is_integer() or number not in nodes:
        raise ValueError(f"{workflow_name} references missing node id {node_id}")
    return int(number)


def _config_dir(cfg: dict[str, Any]) -> Path:
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def _input_stem(cfg: dict[str, Any], basename: str) -> str:
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).stem
    return str(cfg.get("basename", basename))
