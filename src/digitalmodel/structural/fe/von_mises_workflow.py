"""UV-workflow router for Von Mises beam stress analysis."""

from __future__ import annotations

import csv
from pathlib import Path
from typing import Any

from digitalmodel.infrastructure.base_solvers.structural.stress.von_mises import (
    VonMisesSolver,
)
from digitalmodel.common.workflow_inputs import inputs_not_used, refuse_unknown_keys
from digitalmodel.structural.fe.model_builder import (
    BEAM_MODEL_KEYS,
    MATERIAL_NOT_USED,
    BeamModel,
    build_beam_model,
    display_path,
    results_csv_path,
)


# Workflow load direction -> the solver's per-node coordinate. The element's
# coordinates are transverse displacement (index 0) and rotation (index 1);
# the solver names them "x" and "y", so a "y" load used to act as a moment and
# an "x" load as a transverse force (#3324).
_SOLVER_DIRECTION = {"y": "x", "moment": "y"}


def router(cfg: dict) -> dict:
    settings = cfg.get("von_mises") or {}
    refuse_unknown_keys("von_mises", settings, BEAM_MODEL_KEYS)
    # The static solver applies fixed_nodes only; pinned_nodes and fixed_dofs
    # would be ignored, so they are refused.
    model = build_beam_model(
        settings,
        "von_mises",
        load_directions=tuple(_SOLVER_DIRECTION),
        boundary_condition_keys=("fixed_nodes",),
    )

    # A and I alone cannot identify the extreme fibre used for Mc/I.
    for element in settings["elements"]:
        if element.get("section") != "solid_rectangle":
            raise ValueError("von_mises requires section='solid_rectangle' on each element")

    solver = VonMisesSolver()
    solver.set_nodes(model.nodes)
    solver.set_elements(model.elements)
    solver.set_boundary_conditions(model.boundary_conditions)
    solver.set_loads(_solver_loads(model.loads))
    solver.set_material_properties(model.material)
    results = solver.solve()
    if results.get("status") != "completed":
        raise ValueError(f"von_mises solver failed: {results.get('error')}")

    summary = solver.get_results_summary()
    csv_path = results_csv_path(cfg, settings, "von_mises")
    _write_element_results_csv(csv_path, model, results)

    cfg["von_mises"] = {
        "status": results["status"],
        "num_elements": results["num_elements"],
        "num_nodes": results["num_nodes"],
        "max_stress": float(results["max_stress"]),
        "min_safety_factor": float(results["min_safety_factor"]),
        "n_critical": len(results["critical_elements"]),
        "max_displacement": summary["max_displacement"],
        "yield_strength": results["yield_strength"],
        "results_csv": display_path(csv_path),
        "inputs_not_used": inputs_not_used(
            "von_mises.material", settings.get("material"), MATERIAL_NOT_USED
        ),
    }
    return cfg


def _solver_loads(loads: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Map transverse force [N] ("y") and nodal moment [N m] ("moment")."""
    return [
        {**load, "direction": _SOLVER_DIRECTION[load["direction"]]} for load in loads
    ]


def _write_element_results_csv(
    path: Path, model: BeamModel, results: dict[str, Any]
) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as stream:
        writer = csv.writer(stream)
        writer.writerow(
            [
                "element_id",
                "von_mises_stress",
                "safety_factor",
                "axial_stress",
                "bending_stress_top",
                "bending_stress_bottom",
            ]
        )
        for index, stresses in sorted(results["stresses"].items()):
            writer.writerow(
                [
                    model.elements[int(index)].elem_id,
                    stresses["von_mises"],
                    results["safety_factors"][index],
                    stresses["axial_stress"],
                    stresses["bending_stress_top"],
                    stresses["bending_stress_bottom"],
                ]
            )
