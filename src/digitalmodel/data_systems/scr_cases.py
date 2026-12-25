# ABOUTME: Steel catenary riser rows from data/scr_configurations as solver-neutral case specs (#7289).
# ABOUTME: Line-type section properties by closed form; parametric matrices via parametrics.case_spec.
"""Steel catenary riser (SCR) case specs from the cited catalogue (#7289).

Rows come from ``data/scr_configurations`` only (the public Orcina A05 example
models, converted to SI; see the catalogue's ``sources.yml``).

``base_case_spec`` writes one row as a solver-neutral case spec with the eight
sections of ``digitalmodel.parametrics.case_spec.CASE_SPEC_SCHEMA``.
``line_type`` gives the riser pipe line type with closed-form steel section
properties:

- wall ``t = (OD - ID) / 2``;
- steel area ``A = pi/4 (OD^2 - ID^2)``, steel mass ``rho_s A``;
- ``EA = E A`` and ``EI = E pi/64 (OD^4 - ID^4)`` (steel only; coating
  stiffness neglected);
- coating mass ``rho_c pi/4 ((OD + 2 t_c)^2 - OD^2)``.

``expand_matrix`` varies dotted paths of a base spec with
``parametrics.case_spec.full_factorial``. A varied water depth or hang-off
angle changes the catenary, so the cited line length no longer applies: it is
set to ``None`` and the solver's static solution must supply it.

Not covered (see #7289): published field configurations, TLP and FPSO hosts,
site soil, cited parametric ranges, and a writer to the OrcaFlex modular
generator (the source models use a stress-joint profile that is not
catalogued; the flex-joint rows carry their End A moment-angle table as
``flex_joint_stiffness`` and every row its Reynolds-number drag table as
``normal_drag``). A bare-pipe
simplification of row ``a05-semisub-flexjoint`` that the OrcaFlex bridge takes
is example ``orcaflex_scr_a05_semisub_bare_pipe`` of ``data/case_spec_examples``.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any

from digitalmodel.data_systems.engineering_databases import load_scr_configurations
from digitalmodel.parametrics.case_spec import full_factorial, validate_case_spec

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[3] / "data" / "scr_configurations"

_GEOMETRY_PATHS = ("environment.water_depth_m", "structure.hang_off_angle_from_vertical_deg")


def scr_row(row_id: str, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Return one validated catalogue row with its citation."""
    rows = {row["id"]: row for row in load_scr_configurations(directory)}
    if row_id not in rows:
        raise ValueError(f"no SCR row {row_id!r}; known: {sorted(rows)}")
    return rows[row_id]


def line_type(row: dict[str, Any]) -> dict[str, Any]:
    """Riser pipe line type of a row, with closed-form steel section properties."""
    od, bore = row["od_m"], row["riser_pipe_id_m"]
    area = math.pi / 4.0 * (od**2 - bore**2)
    coated = od + 2.0 * row["coating_thickness_m"]
    coating_area = math.pi / 4.0 * (coated**2 - od**2)
    e = row["youngs_modulus_pa"]
    return {
        "name": f"{row['id']}-riser-pipe",
        "outer_diameter_m": od,
        "inner_diameter_m": bore,
        "wall_thickness_m": (od - bore) / 2.0,
        "coating_thickness_m": row["coating_thickness_m"],
        "coating_density_kg_per_m3": row["coating_density_kg_per_m3"],
        "steel_density_kg_per_m3": row["steel_density_kg_per_m3"],
        "youngs_modulus_pa": e,
        "poisson_ratio": row["poisson_ratio"],
        "smys_pa": row["smys_pa"],
        "steel_mass_kg_per_m": row["steel_density_kg_per_m3"] * area,
        "coating_mass_kg_per_m": row["coating_density_kg_per_m3"] * coating_area,
        "axial_stiffness_n": e * area,
        "bending_stiffness_n_m2": e * math.pi / 64.0 * (od**4 - bore**4),
        "flowline_inner_diameter_m": row["flowline_id_m"],
    }


def _source(row: dict[str, Any]) -> str:
    citation = row["citation"]
    return f"{citation['publisher']}, {citation['title']}; {citation['page']}"


def base_case_spec(row_id: str, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Write one catalogue row as a solver-neutral case spec."""
    row = scr_row(row_id, directory)
    spec = {
        "case_id": f"scr-{row['id']}",
        "basis": {"status": "cited", "statement": f"data/scr_configurations row {row['id']}: {_source(row)}"},
        "structure": {
            "riser_type": "SCR",
            "host_type": row["host_type"],
            "top_termination": row["top_termination"],
            "hang_off_angle_from_vertical_deg": row["hang_off_angle_from_vertical_deg"],
            "hang_off_angle_axes": "vessel axes; host trim not applied",
            "line_length_m": row["line_length_m"],
            "contents_density_kg_per_m3": row["contents_density_kg_per_m3"],
            "contents_pressure_pa": row["contents_pressure_pa"],
        },
        "line_types": [line_type(row)],
        "environment": {
            "water_depth_m": row["water_depth_m"],
            "seawater_density_kg_per_m3": row["seawater_density_kg_per_m3"],
            "wave": {"type": row["wave_type"], "height_m": row["wave_height_m"],
                     "period_s": row["wave_period_s"]},
            "current": {"reference_speed_m_per_s": row["current_reference_speed_m_per_s"],
                        "profile": row["current_profile"]},
        },
        "soil": {
            "model": "linear elastic seabed",
            "normal_stiffness_n_per_m_per_m2": row["seabed_normal_stiffness_pa_per_m"],
            "shear_stiffness_n_per_m_per_m2": row["seabed_shear_stiffness_pa_per_m"],
            "lateral_friction": row["seabed_lateral_friction"],
            "axial_friction": row["seabed_axial_friction"],
        },
        "load_case": {"type": "regular_wave_and_current",
                      "note": "wave and current as given in environment"},
        "analysis": {"note": "solver-neutral; statics and dynamics settings are the solver writer's"},
    }
    validate_case_spec(spec)
    return spec


def expand_matrix(
    row_id: str, axes: dict[str, list[Any]], directory: str | Path = DEFAULT_CATALOGUE,
) -> list[dict[str, Any]]:
    """Full-factorial matrix of one row's case spec over the caller's axes.

    Axis values are study inputs, not catalogue values: each case keeps them in
    ``parameters`` and its basis status is ``synthetic``. Pass ``line_types.0``
    with values from ``line_type`` to vary the pipe size.
    """
    base = base_case_spec(row_id, directory)
    if any(path in axes for path in _GEOMETRY_PATHS):
        base["structure"]["line_length_m"] = None
        base["structure"]["line_length_note"] = (
            "not established: water depth or hang-off angle is varied, so the solver's "
            "static catenary must set the length")
    base["basis"] = {
        "status": "synthetic",
        "statement": (f"parametric variation of cited row {row_id}; the values in parameters "
                      "are study axes chosen by the caller, not cited values"),
    }
    return full_factorial(base, axes)
