import math
from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import (
    submerged_weight_per_meter,
)


def run(a):
    w = submerged_weight_per_meter(
        a["outside_diameter_m"],
        a["wall_thickness_m"],
        a["steel_density_kg_m3"],
        a["coating_density_kg_m3"],
        a["coating_thickness_m"],
        a["contents_density_kg_m3"],
        a["water_density_kg_m3"],
    )
    # glue: Python returns only the weight; diameter and masses restated as in the golden generator
    d = a["outside_diameter_m"]
    inner = d - 2 * a["wall_thickness_m"]
    coated = d + 2 * a["coating_thickness_m"]
    k = math.pi / 4
    return {
        "submerged_weight_n_per_m": w,
        "coated_diameter_m": coated,
        "steel_mass_kg_per_m": k * a["steel_density_kg_m3"] * (d**2 - inner**2),
        "coating_mass_kg_per_m": k * a["coating_density_kg_m3"] * (coated**2 - d**2),
        "contents_mass_kg_per_m": k * a["contents_density_kg_m3"] * inner**2,
        "displaced_water_mass_kg_per_m": k * a["water_density_kg_m3"] * coated**2,
    }
