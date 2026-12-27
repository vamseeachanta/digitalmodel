# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Weight-only bounds and static QA for declared S-lay layouts."""

import math
from decimal import Decimal
from pathlib import Path

import yaml

from digitalmodel.common import validate
from .builders.linetype_builder import LineTypeBuilder
from digitalmodel.infrastructure.analysis_criteria import Criterion, Quantity

# Static-QA tolerances of #2560; maintainer-adopted, not from a published standard.
TABLE_B_CRITERIA = {
    "lift_off_arc": Criterion(
        "absolute_residual", "<=", "m", Quantity("5", "m"),
        "S-lay static QA: lift-off arc within 5 m of Table B (maintainer-adopted, #2560)"),
    "departure_angle": Criterion(
        "absolute_residual", "<=", "deg", Quantity("3", "deg"),
        "S-lay static QA: departure angle within 3 deg of Table B (maintainer-adopted, #2560)"),
}
# Absolute round-off in the row's unit (m or deg), independent of the limit.
TABLE_B_EDGE_ABS_TOL = Decimal("1e-12")


def stinger_layout_for_depth(basis, depth):
    """Match declared depth numerically; a present map must contain the depth."""
    if "stinger_by_depth" not in basis:
        return None
    layouts = basis["stinger_by_depth"]
    if not isinstance(layouts, dict):
        raise ValueError("Invalid stinger depth map")
    numeric = {}
    for key, layout in layouts.items():
        try:
            value = float(key)
        except (TypeError, ValueError) as error:
            raise ValueError("Invalid stinger depth key") from error
        if not math.isfinite(value) or value in numeric:
            raise ValueError("Nonfinite or duplicate stinger depth key")
        numeric[value] = layout
    layout = numeric.get(float(depth))
    if not layout:
        raise ValueError(f"No stinger layout declared for depth {depth} m")
    return layout


def end_a_support_reaction(end_a_x, support_x, forces):
    """Read contact resultant at the support nearest measured global End A X.

    The declared fixed, level supports and End A must use the same global
    frame. Ties use support order. Positive resultant denotes contact, as in
    the stinger lift-off readback; zero denotes loss of contact.
    """
    if len(support_x) == 0 or len(support_x) != len(forces):
        raise ValueError("Aligned nonempty support positions and forces required")
    if not all(math.isfinite(value) for value in [end_a_x, *support_x, *forces]):
        raise ValueError("Finite End A and support readbacks required")
    index = min(range(len(support_x)), key=lambda i: abs(support_x[i] - end_a_x))
    return forces[index]


def screen_case(campaign: Path, case_id: str) -> dict:
    """Separate length closure and tangent closure in a weight-only hand model.

    The approximation uses a smooth circular supported arc, horizontal
    touchdown, an inextensible empty pipe and frictionless supports. It cannot
    calculate bending, lift-off, free-end motion or native force residuals.
    """
    table = yaml.safe_load((campaign / "case-table.yml").read_text(encoding="utf-8"))
    basis = table["basis"]
    case = next(row for row in table["cases"] if row["id"] == case_id)
    pipe = basis["pipeline"]
    od = validate.positive("outer diameter", pipe["dimensions"]["outer_diameter"])
    wall = validate.positive("wall thickness", pipe["dimensions"]["wall_thickness"])
    if 2 * wall >= od:
        raise ValueError("Wall thickness must be less than half the outer diameter")
    steel = validate.positive("steel density", basis["steel_density_te_m3"])
    water = validate.positive("water density", basis["water_density_te_m3"])
    gravity = validate.positive("gravity", basis["gravity_m_s2"])
    mass = steel * math.pi / 4 * (od**2 - (od - 2 * wall)**2)
    segments = pipe["segments"]
    length = sum(validate.positive("segment length", seg["length"]) for seg in segments)
    coatings = pipe["coatings"]
    layers = {"coating": [coatings["corrosion"]]}
    for layer in coatings.get("weight", []):
        name = layer.get("name") or f'CWC{int(layer["thickness"] * 1000)}'
        layers[f"coating+{name}"] = [coatings["corrosion"], layer]
    selected = {LineTypeBuilder._resolve_coating_name(seg["type"], list(layers))
                for seg in segments}
    if len(selected) != 1 or not selected.issubset(layers):
        raise ValueError("Screen requires one resolved uniform coating")
    for coating in layers[selected.pop()]:
        outer = od + 2 * validate.non_negative("coating thickness", coating["thickness"])
        density = validate.positive("coating density", coating["density"])
        mass += density * math.pi / 4 * (outer**2 - od**2)
        od = outer
    weight = validate.positive("submerged weight", (mass - water * math.pi / 4 * od**2) * gravity)
    stinger = basis["equipment"]["stinger"]
    radius = validate.positive("stinger radius", stinger["radius"])
    level = validate.non_negative("firing line length", stinger.get("firing_line_length", 0))
    depth = validate.positive("water depth", case["depth_m"])
    tension = validate.positive("top tension", case["top_tension_kn"])
    layout = stinger_layout_for_depth(basis, depth)
    arc = (layout["length_m"] if layout else
           sum(validate.positive("section length", part["length"]) for part in stinger["sections"]))
    validate.positive("supported arc", arc)
    folder = campaign / "models" / case_id / "includes"
    support_types = yaml.safe_load((folder / "13_supports.yml").read_text(encoding="utf-8"))["SupportTypes"]
    vessel = yaml.safe_load((folder / "06_vessels.yml").read_text(encoding="utf-8"))["Vessels"][0]
    supports = vessel["Supports"]
    diameter = next(row["Diameter"] for row in support_types if row["Name"] == supports[-1]["SupportType"])
    axis_offset = stinger["rollers"][-1]["z_offset"] + diameter / 2 + od / 2
    origin = stinger["origin_position"]
    line = yaml.safe_load((folder / "07_lines.yml").read_text(encoding="utf-8"))["Lines"][0]
    connection_key = next(key for key in line if key.startswith("Connection, "))
    top, bottom = line[connection_key]
    span = validate.positive("span", math.hypot(top[1] - bottom[1], top[2] - bottom[2]))
    # End A is global. Project it onto the vessel's forward axis for the lead.
    vx, vy, vz = vessel.get("InitialPosition", [0, 0, 0])
    heading = math.radians(validate.finite("heading", vessel.get("InitialHeading", 0)))
    local_x = (top[1] - vx) * math.cos(heading) + (top[2] - vy) * math.sin(heading)
    effective_depth = validate.positive("effective depth", depth + top[3])
    winch = yaml.safe_load((folder / "11_winches.yml").read_text(encoding="utf-8"))["Winches"][0]
    lead = winch["Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"][0][1] - local_x
    validate.finite("lead", lead)
    if (origin[1:] != [0, 0] or not math.isclose(axis_offset, 0, abs_tol=1e-9)
            or not math.isclose(vz + origin[2], top[3], abs_tol=0.0005)):
        raise ValueError("Weight-only screen requires the declared level pipe-axis arc")

    def geometry(supported_arc):
        theta = supported_arc / radius
        z = vz + origin[2] - radius * (1 - math.cos(theta)) + axis_offset
        height = depth + z
        tip_tension = tension + weight * (z - top[3])
        horizontal = tip_tension - weight * height
        if min(height, horizontal) <= 0:
            raise ValueError("Screen requires positive suspended height and horizontal tension")
        a = horizontal / weight
        suspended = math.sqrt(height**2 + 2 * a * height)
        suspended_span = a * math.acosh(1 + height / a)
        projection = radius * math.sin(theta)
        if (length < level + supported_arc + suspended
                or span < level + projection + suspended_span):
            raise ValueError("Screen requires nonnegative grounded length and span")
        taut = supported_arc + suspended + span - projection - suspended_span
        return {"height_m": height, "tip_tension_kn": tip_tension,
                "horizontal_tension_kn": horizontal, "suspended_length_m": suspended,
                "suspended_span_m": suspended_span, "supported_arc_m": supported_arc,
                "projected_arc_m": projection, "taut_length_m": taut,
                "excess_m": length - taut, "tip_angle_deg": math.degrees(theta),
                "departure_deg": math.degrees(math.acos(horizontal / tip_tension)),
                "taut_anchor_span_m": projection + suspended_span + length - supported_arc - suspended}

    current = geometry(arc)
    # Change only arc length at the declared radius; solve T_tip cos(theta) = H.
    lo, hi = 0.0, math.acos(max(0.0, 1 - effective_depth / radius))
    for _ in range(100):
        theta = (lo + hi) / 2
        drop = radius * (1 - math.cos(theta))
        residual = (tension - weight * drop) * math.cos(theta) - (tension - weight * effective_depth)
        if residual > 0:
            lo = theta
        else:
            hi = theta
    angle_only = geometry(radius * (lo + hi) / 2)
    return {"case_id": case_id, "weight_kn_m": weight, "depth_m": depth,
            "top_tension_kn": tension, "pipe_length_m": length, "lead_m": lead,
            "length_tolerance_m": 0.1, "angle_tolerance_deg": 0.1,
            "tolerance_meaning": "arithmetic reproduction only; not physical model accuracy",
            "touchdown_assumption": "Touchdown at seabed surface. Coated radius omitted.",
            "current": current,
            "length_only": {"anchor_span_m": current["taut_anchor_span_m"],
                            "excess_m": current["excess_m"] - (current["taut_anchor_span_m"] - span),
                            "angle_mismatch_deg": current["departure_deg"] - current["tip_angle_deg"]},
            "angle_only": angle_only,
            "combined": {"supported_arc_m": angle_only["supported_arc_m"],
                         "anchor_span_m": angle_only["taut_anchor_span_m"],
                         "excess_m": angle_only["excess_m"] - (angle_only["taut_anchor_span_m"] - span),
                         "angle_mismatch_deg": angle_only["departure_deg"] - angle_only["tip_angle_deg"],
                         "qualification": "Weight-only counterfactual; not the declared stiff design basis."}}


PENDING_TABLE_B_ROWS = ("touchdown_x", "sag_bend_strain", "stiff_closure")
PENDING_REFERENCE_REASON = "published reference pending, #2608"


def table_b_reference_basis():
    """Describe the evidence still needed for the three pending Table B rows.

    A published mechanics equation does not establish a comparison band or a
    case-specific stiff-pipe answer. The inspected cable source explicitly
    omits bending stiffness. No source or allowable supplied by a caller can
    enable these rows; changing that policy requires a reviewed implementation.
    Each call returns a fresh, JSON-compatible record for retained QA output.
    """
    # Public equation source: NREL/TP-500-41958, November 2007, section 2.5,
    # printed pages 36, 39 and 41. Equation (2-38) gives grounded cable length;
    # (2-43a,b) give elastic cable coordinates. Page 36 excludes bending stiffness.
    # These are background mechanics, not published S-lay acceptance criteria.
    source = {
        "title": "Dynamics Modeling and Loads Analysis of an Offshore Floating Wind Turbine",
        "edition": "NREL/TP-500-41958, November 2007",
        "locator": "Section 2.5, equations (2-38), (2-43a,b)",
        "url": "https://www.osti.gov/servlets/purl/921803",
        "role": "background method only",
        "limitation": "The cable model neglects bending stiffness (printed page 36).",
    }
    requirements = {
        "touchdown_x": {
            "quantity": "Pipe-axis touchdown global X coordinate",
            "unit": "m",
            "required_evidence": [
                "Published stiff-pipe reference solution with inputs and coordinate frame",
                "Definition of touchdown and treatment of coated radius and seabed contact",
                "Published comparison criterion, edition and clause or table",
            ],
            "method_limitation": (
                "Cable coordinates alone do not establish the stiff-pipe touchdown position."
            ),
        },
        "sag_bend_strain": {
            "quantity": "Maximum sag-bend longitudinal strain",
            "unit": "dimensionless",
            "required_evidence": [
                "Published stiff-pipe reference solution with inputs and sag-bend region",
                "Definition of bending-only or total strain and the applicable pipe fibre",
                "Published strain comparison criterion, edition and clause or table",
            ],
            "method_limitation": (
                "A cable model without bending stiffness cannot supply sag-bend pipe strain."
            ),
        },
        "stiff_closure": {
            "quantity": "Stiff-pipe length-closure residual",
            "unit": "m",
            "required_evidence": [
                "Published stiff-pipe closure method and reproducible reference inputs",
                "Definition of residual sign, unstretched length, axial stretch and end motion",
                "Published residual criterion, edition and clause or table",
            ],
            "method_limitation": (
                "Grounded cable length does not qualify stiff-pipe closure or tensioner travel."
            ),
        },
    }
    return {
        "reviewed_sources": {"elastic_catenary": source},
        "rows": {
            name: {
                "status": "NOT_EVALUATED",
                "acceptance_source": None,
                "numeric_tolerance": None,
                **requirements[name],
            }
            for name in PENDING_TABLE_B_ROWS
        },
    }


def evaluate_static_acceptance(*, wire_length, end_a_reaction, last_support_force,
                               grounded_tension, overbend_strain, lift_off_arc,
                               departure_angle, reference, touchdown_x=None,
                               sag_bend_strain=None, diameter, radius):
    """Report static QA with separate pass, fail and NOT_EVALUATED counts.

    Touchdown, sag-bend and stiff closure await published references in #2608.
    Their readings and any supplied reference values do not affect acceptance.
    The reference_basis record identifies missing evidence without enabling rows.
    S1 bounds conformity; S2 design acceptance and convergence remain separate.
    Required diameter (pipe outer diameter) and radius (stinger radius) are in
    metres. The report retains both inputs, the dimensionless S1 limit
    1.10 * diameter / (2 * radius), and their units (m, m, 1). The 1.10 factor
    is maintainer-adopted; it is not derived from a published standard (#2625).
    Lift-off arc and departure angle use TABLE_B_CRITERIA (absolute_residual,
    <= 5 m and <= 3 deg), and each row keeps its criterion record.
    Every scalar, reference value and grounded-tension entry must be a finite
    real number (Python or NumPy); booleans, None, complex, time and text
    values raise ValueError.
    """
    inputs = dict(wire_length=wire_length, end_a_reaction=end_a_reaction,
                  last_support_force=last_support_force, overbend_strain=overbend_strain,
                  diameter=diameter, radius=radius, lift_off_arc=lift_off_arc,
                  departure_angle=departure_angle,
                  **{f"reference {name}": reference.get(name) for name in TABLE_B_CRITERIA})
    try:
        v = {name: validate.finite(name, value) for name, value in inputs.items()}
        grounded_tension = validate.finite_values("grounded_tension", grounded_tension)
    except (TypeError, ValueError) as error:
        raise ValueError(f"Finite native readings and reference values required: {error}") from error
    if min(v["lift_off_arc"], v["reference lift_off_arc"]) < 0:
        raise ValueError("Lift-off arc and reference must be nonnegative")
    if grounded_tension.ndim != 1 or grounded_tension.size == 0:
        raise ValueError("Grounded tension readback is required")
    try:
        diameter = validate.positive("diameter", v["diameter"])
        radius = validate.positive("radius", v["radius"])
    except ValueError as error:
        raise ValueError(f"Positive diameter and radius required: {error}") from error
    s1_limit = 1.10 * diameter / (2 * radius)
    checks = {
        "wire_length": (5 <= v["wire_length"] <= 15,
                        "Tensioner wire must remain between 5 and 15 m"),
        "end_a_reaction": (v["end_a_reaction"] > 0,
                           "End A must remain in contact with its nearest support"),
        "stinger_conformity": (
            0 <= v["overbend_strain"] <= s1_limit and v["last_support_force"] == 0,
            "S1 requires strain conformity and zero last-support force"),
    }
    rows = {name: {"status": "PASS" if passed else "FAIL", "reason": reason}
            for name, (passed, reason) in checks.items()}
    rows.update({name: _table_b_row(name, v[name], v[f"reference {name}"])
                 for name in TABLE_B_CRITERIA})
    rows["grounded_tension"] = {
        "status": "PASS" if grounded_tension.min() >= 0 else "FAIL",
        "reason": "Grounded effective tension must be nonnegative"}
    rows.update({name: {"status": "NOT_EVALUATED", "reason": PENDING_REFERENCE_REASON}
                 for name in PENDING_TABLE_B_ROWS})
    counts = {name: sum(row["status"] == status for row in rows.values())
              for name, status in (("passed", "PASS"), ("failed", "FAIL"),
                                   ("not_evaluated", "NOT_EVALUATED"))}
    status = ("rejected" if counts["failed"] else
              f"accepted with {counts['not_evaluated']} rows not evaluated")
    return {"status": status, "fully_accepted": False, "counts": counts, "rows": rows,
            "diameter": diameter, "radius": radius, "s1_limit": s1_limit,
            "units": {"diameter": "m", "radius": "m", "s1_limit": "1"},
            "reference_basis": table_b_reference_basis()}


def _table_b_row(name, reading, reference_value):
    """Compare |reading - reference| with the shared absolute_residual criterion.

    Floats enter as their shortest decimal text, so 60.3 against 55.3 gives
    exactly 5. A residual within TABLE_B_EDGE_ABS_TOL of the limit is on it.
    """
    criterion = TABLE_B_CRITERIA[name]
    unit = criterion.response_unit
    result = criterion.evaluate(Quantity(Decimal(repr(reading)), unit),
                                Quantity(Decimal(repr(reference_value)), unit))
    passed = result.status == "PASS" or (
        result.metric is not None and result.metric <= criterion.limit.value + TABLE_B_EDGE_ABS_TOL)
    return {"status": "PASS" if passed else "FAIL",
            "reason": f"{name} differs from Table B beyond its QA tolerance",
            "criterion": criterion.to_record(), "edge_rel_tol": 0.0,
            "edge_abs_tol": float(TABLE_B_EDGE_ABS_TOL)}


def assert_static_acceptance(**readings):
    """Reject failed evaluated rows and return an explicit partial QA report."""
    result = evaluate_static_acceptance(**readings)
    failed = [row["reason"] for row in result["rows"].values() if row["status"] == "FAIL"]
    if failed:
        raise ValueError("; ".join(failed))
    return result
