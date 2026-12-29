"""UV-workflow router for elastic beam-column buckling analysis."""

from __future__ import annotations

import csv
import math
from pathlib import Path
from typing import Any

from digitalmodel.common import validate
from digitalmodel.infrastructure.base_solvers.structural.buckling.elastic_buckling import (
    ElasticBucklingSolver,
)
from digitalmodel.common.workflow_inputs import inputs_not_used, refuse_unknown_keys
from digitalmodel.structural.fe.model_builder import (
    BEAM_MODEL_KEYS,
    MATERIAL_NOT_USED,
    BeamModel,
    _required_float,
    build_beam_model,
    display_path,
    results_csv_path,
)


def router(cfg: dict) -> dict:
    """Solve a straight beam under positive finite reference compression.

    Supply 1 to 100 modes and, optionally, a finite nonnegative relative
    tolerance on the Euler load. Finite real values may use YAML exponent notation.
    """
    settings = cfg.get("elastic_buckling") or {}
    refuse_unknown_keys(
        "elastic_buckling", settings, (*BEAM_MODEL_KEYS, "axial_force", "num_modes", "reference")
    )
    # Nodal loads are not read (see _LOADS_NOT_USED); "x", "y" and "moment" are
    # accepted so an axial-load record can stay in the input for reference.
    model = build_beam_model(
        settings, "elastic_buckling", load_directions=("x", "y", "moment")
    )
    axial_force = _reference_axial_force(settings)
    for element in model.elements:
        element.axial_force = axial_force

    solver = ElasticBucklingSolver()
    modes = _required_float("num_modes", settings.get("num_modes", 5))
    modes = validate.in_range("num_modes", modes, 1, 100)
    if not modes.is_integer():
        raise ValueError("num_modes must be an integer")
    solver.set_num_modes(int(modes))
    solver.set_nodes(model.nodes)
    solver.set_elements(model.elements)
    solver.set_boundary_conditions(model.boundary_conditions)
    solver.set_loads(model.loads)
    solver.set_material_properties(model.material)
    results = solver.solve()
    if results.get("status") != "completed":
        raise ValueError(f"elastic_buckling solver failed: {results.get('error')}")

    load_factors = [float(value) for value in results["eigenvalues"]]
    critical_loads = [factor * axial_force for factor in load_factors]
    _validate_distinct_modes(critical_loads)

    euler_reference = _euler_reference_load(settings, model)
    relative_error = abs(critical_loads[0] - euler_reference) / euler_reference
    reference = settings.get("reference", {})
    if "euler_tolerance" in reference and relative_error > _required_float(
        "euler_tolerance", reference["euler_tolerance"], validate.non_negative
    ):
        raise ValueError(
            "elastic_buckling first critical load "
            f"{critical_loads[0]:.6g} differs from Euler reference "
            f"{euler_reference:.6g} by {relative_error:.3%}"
        )

    csv_path = results_csv_path(cfg, settings, "elastic_buckling")
    _write_mode_results_csv(csv_path, load_factors, critical_loads)

    cfg["elastic_buckling"] = {
        "status": results["status"],
        "num_elements": results["num_elements"],
        "num_nodes": results["num_nodes"],
        "num_modes": len(critical_loads),
        "axial_reference_load": axial_force,
        "first_load_factor": load_factors[0],
        "first_critical_load": critical_loads[0],
        "euler_reference_load": euler_reference,
        "euler_relative_error": relative_error,
        "results_csv": display_path(csv_path),
        "inputs_not_used": _buckling_inputs_not_used(settings),
    }
    return cfg


# The buckling eigenproblem uses the reference axial_force on every element and
# the bending stiffness EI; the 2-node element has no axial degree of freedom,
# so the area A does not enter, and the nodal loads are not read (#5415).
_LOADS_NOT_USED = (
    "not used: every element carries the reference axial_force; the eigenvalue "
    "problem does not read nodal loads"
)
_AREA_NOT_USED = (
    "not used: the Euler-Bernoulli element has no axial degree of freedom, so the "
    "buckling load depends on E I and length only"
)


def _buckling_inputs_not_used(settings: dict[str, Any]) -> list[dict[str, str]]:
    not_used = inputs_not_used(
        "elastic_buckling.material",
        settings.get("material"),
        {**MATERIAL_NOT_USED, "nu": "not used: the Euler-Bernoulli beam-column has no shear or plate term"},
    )
    if any(isinstance(item, dict) and "A" in item for item in settings.get("elements") or []):
        not_used.append({"input": "elastic_buckling.elements[*].A", "reason": _AREA_NOT_USED})
    if settings.get("loads"):
        not_used.append({"input": "elastic_buckling.loads[*].magnitude", "reason": _LOADS_NOT_USED})
    return not_used


def _reference_axial_force(settings: dict[str, Any]) -> float:
    """Return the finite positive compression magnitude in newtons."""
    return _required_float("elastic_buckling axial_force", settings.get("axial_force"))


def _validate_distinct_modes(critical_loads: list[float]) -> None:
    if not critical_loads or critical_loads[0] <= 0.0:
        raise ValueError("elastic_buckling produced no positive critical loads")
    if len(critical_loads) > 1 and critical_loads[1] <= critical_loads[0]:
        raise ValueError("elastic_buckling modes are not distinct and increasing")


def _euler_reference_load(settings: dict[str, Any], model: BeamModel) -> float:
    """Euler load for positive finite E, I, length (m) and effective length factor."""
    reference = settings.get("reference", {})
    if not isinstance(reference, dict):
        raise TypeError("Euler reference must be a mapping")
    if "length" in reference:
        length = _required_float("Euler length", reference["length"])
    else:
        length = sum(validate.positive("element length", e.L) for e in model.elements)
    if "effective_length_factor" in reference:
        factor = _required_float("effective_length_factor", reference["effective_length_factor"])
    else:
        factor = _default_euler_factor(model)

    element = model.elements[0]
    rigidity = validate.positive("E", element.E) * validate.positive("I", element.I)
    return math.pi**2 * rigidity / (factor * length) ** 2


def _default_euler_factor(model: BeamModel) -> float:
    """Infer K for a straight beam with finite coordinates and valid restraints."""
    constrained = ElasticBucklingSolver.constrained_dof_indices(
        model.boundary_conditions, 2 * len(model.nodes)
    )
    positions = {node: validate.finite("node x", xy[0]) for node, xy in model.nodes.items()}
    for end in (min(positions, key=positions.get), max(positions, key=positions.get)):
        if constrained == {2 * end, 2 * end + 1}:
            return 2.0
    return 1.0


def _write_mode_results_csv(
    path: Path,
    load_factors: list[float],
    critical_loads: list[float],
) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as stream:
        writer = csv.writer(stream)
        writer.writerow(["mode", "eigenvalue", "critical_load"])
        for mode_index, (load_factor, critical_load) in enumerate(
            zip(load_factors, critical_loads),
            start=1,
        ):
            writer.writerow([mode_index, load_factor, critical_load])
