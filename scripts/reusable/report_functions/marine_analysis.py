"""Reviewed scalar projections of the simplified catenary solver."""

from digitalmodel.marine_ops.marine_analysis.catenary.simplified import (
    SimplifiedCatenarySolver,
    solve_catenary_dict,
)

UNITS = {
    "vertical_distance_m": "m",
    "angle_from_vertical_deg": "deg",
    "weight_per_length_N_per_m": "N/m",
    "fairlead_force_N": "N",
}


def angle_route(
    vertical_distance_m, angle_from_vertical_deg, weight_per_length_N_per_m
):
    solver = SimplifiedCatenarySolver()
    angle = solver.solve_from_angle(angle_from_vertical_deg, vertical_distance_m)
    fv, ft, fh = solver.calculate_forces(
        weight_per_length_N_per_m, angle.arc_length, 90.0 - angle_from_vertical_deg
    )
    return {
        "angle_bend_radius_m": angle.bend_radius,
        "angle_arc_length_m": angle.arc_length,
        "angle_horizontal_distance_m": angle.horizontal_distance,
        "fairlead_vertical_N": fv,
        "fairlead_total_N": ft,
        "fairlead_horizontal_N": fh,
    }


def force_route(fairlead_force_N, weight_per_length_N_per_m, vertical_distance_m):
    force = SimplifiedCatenarySolver().solve_from_force(
        fairlead_force_N, weight_per_length_N_per_m, vertical_distance_m
    )
    return {
        "force_horizontal_tension_N": force.horizontal_tension,
        "force_catenary_parameter_m": force.horizontal_tension
        / weight_per_length_N_per_m,
        "force_arc_length_m": force.arc_length,
        "force_horizontal_distance_m": force.horizontal_distance,
        "force_weight_suspended_N": force.weight_suspended,
        "force_shape_parameter_per_m": force.shape_parameter,
    }


def missing_weight(fairlead_force_N, vertical_distance_m):
    try:
        solve_catenary_dict({"F": fairlead_force_N, "d": vertical_distance_m})
    except (KeyError, ValueError) as exc:
        return {"f1_missing_w": f"{type(exc).__name__}: {exc}"}
    raise ValueError("Expected refusal of missing weight")


RESULT_UNITS = {
    "angle_bend_radius_m": "m",
    "angle_arc_length_m": "m",
    "angle_horizontal_distance_m": "m",
    "fairlead_vertical_N": "N",
    "fairlead_total_N": "N",
    "fairlead_horizontal_N": "N",
    "force_horizontal_tension_N": "N",
    "force_catenary_parameter_m": "m",
    "force_arc_length_m": "m",
    "force_horizontal_distance_m": "m",
    "force_weight_suspended_N": "N",
    "force_shape_parameter_per_m": "1/m",
    "f1_missing_w": "exception",
}

FUNCTIONS = {
    "solve_from_angle": angle_route,
    "solve_from_force": force_route,
    "missing_weight": missing_weight,
}
