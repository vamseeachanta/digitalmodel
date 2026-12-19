"""submerged_pipe_weight: digitalmodel submerged_weight_per_meter (DNV-RP-F109 1.5, 2.3)."""

from __future__ import annotations

import math

from digitalmodel.mcp_public.tools._common import RefusedInput, load_spec
from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import (
    submerged_weight_per_meter,
)

SPEC = load_spec("submerged_pipe_weight")


def cross_check(args: dict) -> str | None:
    if args["outside_diameter_m"] <= 2 * args["wall_thickness_m"]:
        return "outside_diameter_m must exceed twice wall_thickness_m"
    if args["coating_thickness_m"] > 0 and args["coating_density_kg_m3"] == 0:
        return "coating_density_kg_m3 must be positive when coating_thickness_m is positive"
    return None


def compute(args: dict) -> dict:
    d = args["outside_diameter_m"]
    weight = submerged_weight_per_meter(
        d,
        args["wall_thickness_m"],
        args["steel_density_kg_m3"],
        args["coating_density_kg_m3"],
        args["coating_thickness_m"],
        args["contents_density_kg_m3"],
        args["water_density_kg_m3"],
    )
    # The function returns only the net weight; the masses restate its area terms.
    inner = d - 2 * args["wall_thickness_m"]
    coated = d + 2 * args["coating_thickness_m"]
    area = math.pi / 4
    result = {
        "submerged_weight_n_per_m": weight,
        "coated_diameter_m": coated,
        "steel_mass_kg_per_m": area * (args["steel_density_kg_m3"] * (d**2 - inner**2)),
        "coating_mass_kg_per_m": area
        * (args["coating_density_kg_m3"] * (coated**2 - d**2)),
        "contents_mass_kg_per_m": area * (args["contents_density_kg_m3"] * inner**2),
        "displaced_water_mass_kg_per_m": area
        * (args["water_density_kg_m3"] * coated**2),
    }
    if not all(math.isfinite(v) for v in result.values()):
        raise RefusedInput(
            "Submerged weight, diameter or mass falls outside the numeric range of this screen"
        )
    warnings = (
        [
            "Buoyancy exceeds the weight of the pipe, coating and contents. The net force is upward."
        ]
        if weight < 0
        else []
    )
    return {"result": result, "warnings": warnings}
