"""Independent static balances from SI inputs only. No screen results are used."""

import math


def reference(tower, flooded):
    """Use the inverse-span catenary, retained dry volume and moments about the pin."""
    length = tower["tower_length_m"]
    depth = tower["water_depth_m"] - length
    rise = depth - tower["hang_off_depth_m"]
    arc, span = tower["jumper_length_m"], tower["jumper_span_m"]
    # Solve X(a) = 2a asinh(B/a) directly in length units. Then the can
    # supports w times the signed arc to the vertex, (S - Z coth(X/2a))/2.
    b = math.sqrt(arc**2 - rise**2) / 2
    low, high = 0.0, span
    while 2 * high * math.asinh(b / high) < span:
        high *= 2
    for _ in range(64):
        a = (low + high) / 2
        if 2 * a * math.asinh(b / a) < span:
            low = a
        else:
            high = a
    signed_arc = (arc - rise * math.hypot(1, a / b)) / 2
    horizontal = a * tower["jumper_weight_n_m"]
    downward = signed_arc * tower["jumper_weight_n_m"]

    rho, g = tower["water_density_kg_m3"], tower["gravity_m_s2"]
    dry_height = tower["can_height_m"] * (tower["compartments"] - flooded) / tower["compartments"]
    uplift = rho * g * math.pi / 4 * tower["can_diameter_m"]**2 * dry_height - g * tower["can_mass_kg"]
    weight = math.fsum(tower["line_weight_n_m"] * length for _ in range(tower["riser_count"]))
    base = math.fsum((uplift, -weight, -downward))
    drag_per_m = rho * tower["drag_coefficient"] * tower["drag_diameter_m"] * tower["current_speed_m_s"]**2 / 2
    restoring = base * length + weight * length / 2
    moment = horizontal * length
    with_drag = moment + drag_per_m * length**2 / 2
    return {
        "net_uplift_n": uplift,
        "submerged_weight_n": weight,
        "jumper_horizontal_n": horizontal,
        "jumper_downward_n": downward,
        "drag_n": drag_per_m * length,
        "top_tension_n": base + weight,
        "mid_tension_n": base + weight / 2,
        "base_tension_n": base,
        "base_tension_factor": base / weight,
        "zero_current_deg": math.degrees(math.atan(moment / restoring)) if restoring > 0 else None,
        "inclination_deg": math.degrees(math.atan(with_drag / restoring)) if restoring > 0 else None,
        "minimum_radius_m": a + min(0, signed_arc)**2 / a,
        "can_top_depth_m": tower["water_depth_m"] - (length + tower["can_height_m"]),
    }
