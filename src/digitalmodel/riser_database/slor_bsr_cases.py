"""Solver-neutral static cases from the public #3949 and #3950 examples.

All physical inputs and limits are assumed. See data/slor_bsr_configurations
for source revisions. Forces are in N and depths are positive downwards.
Run as a module to write a multi-document YAML stream to stdout.
"""

from dataclasses import asdict
from pathlib import Path

import yaml

from digitalmodel.data_systems.engineering_databases import _finite, load_database
from digitalmodel.subsea.riser.buoyancy_supported_riser import solve_equilibrium
from digitalmodel.subsea.riser.free_standing_riser import Limits, Riser, screen

DATABASE = "slor_bsr_configurations"
DATABASE_DIR = Path(__file__).resolve().parents[3] / "data" / DATABASE


def load_rows(directory: str | Path = DATABASE_DIR) -> list[dict]:
    """Resolve row citations and check quantities, counts and upright geometry."""
    return load_database(DATABASE, directory)


def _case(row, suffix, geometry, materials, environment, load, checks, missed):
    _finite(checks)
    return {
        "case_id": f"{row['id']}-{suffix}",
        "sources": {"row_id": row["id"], "citation_id": row["citation_id"],
                    "status": row["status"], "revision": row["citation"]["revision"]},
        "geometry": geometry,
        "materials": materials,
        "environment": environment,
        "soil": "not established: foundation and soil properties missing",
        "load_case": {"type": "static", **load},
        "limits": dict(row["limits"]),
        "hand_checks": checks,
        "missed_limits": missed,
        "screen": "fail" if missed else "within assumed static limits",
        "design_verification": "not established: stiffness, dynamics and fatigue missing",
    }


def _slor(row):
    # Free-standing risers, rev. 1, Static balance and Table B.
    inputs = row["inputs"]
    tower = Riser(variant="slor", **inputs)
    limits = Limits(**row["limits"])
    for flooded in row["flooded_compartments"]:
        result = screen(tower, flooded)
        checks = {
            **asdict(result), "base_tension_n": result.tension_at(1),
            "base_tension_factor": result.base_tension_factor,
            "inclination_deg": result.inclination_deg,
        }
        # A missing restoring moment cannot satisfy the inclination check.
        missed = [key for key, ok in limits.evaluate(result).items() if ok is not True]
        geometry = {"type": "single_line_offset_riser", "base": "pinned", **inputs}
        env = {name: geometry.pop(name) for name in (
            "water_depth_m", "water_density_kg_m3", "gravity_m_s2", "current_speed_m_s"
        )}
        materials = {name: geometry.pop(name) for name in (
            "line_weight_n_m", "jumper_weight_n_m", "can_mass_kg"
        )}
        yield _case(row, f"flooded-{flooded}", geometry, materials, env,
                    {"flooded_compartments": flooded}, checks, missed)


def _bsr(row):
    # Subsurface buoy equilibrium, Tables 1–3. Removing an SCR leaves its jumper.
    inputs = row["inputs"]
    for removed in (0, 1):
        for factor in row["uplift_factors"]:
            checks = solve_equilibrium({**inputs, **row["limits"]}, removed, factor)
            missed = [key for key, margin in checks["margins"].items() if margin < 0]
            geometry = {
                "type": "buoyancy_supported_riser", "base": "pinned",
                "tether_length_m": inputs["depth_m"] - inputs["buoy_depth_m"],
                "initial_buoy_depth_m": inputs["buoy_depth_m"],
                "riser_count": inputs["riser_count"] - removed,
                "departure_from_vertical_deg": inputs["departure_deg"],
                "jumper_count": inputs["jumper_count"], "host_x_m": inputs["host_x_m"],
                "jumper_length_m": inputs["jumper_length_m"],
            }
            materials = {key: inputs[key] for key in ("scr_weight_n_m", "jumper_weight_n_m")}
            env = {"water_depth_m": inputs["depth_m"], "current": "not established"}
            load = {"removed_scr": removed, "uplift_factor": factor, "uplift_n": checks["uplift_n"]}
            yield _case(row, f"removed-{removed}-uplift-{factor:g}", geometry, materials,
                        env, load, checks, missed)


def expand_cases(directory: str | Path = DATABASE_DIR) -> list[dict]:
    """Expand validated rows over the source flooding, removal and uplift ranges."""
    cases = []
    for row in load_rows(directory):
        try:
            cases.extend(_slor(row) if row["citation_id"] == "slor" else _bsr(row))
        except ArithmeticError as exc:
            raise ValueError(f"{row['id']}: outside supported numeric range") from exc
    return cases


if __name__ == "__main__":
    print(yaml.safe_dump_all(expand_cases(), sort_keys=False), end="")
