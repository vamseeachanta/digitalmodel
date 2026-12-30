"""A01 catenary riser: open-source static catenary against the committed readback.

Reads the public OrcaFlex example ``A01 Catenary riser`` and solves a simple
catenary between the same end positions with
:mod:`digitalmodel.riser.catenary_touchdown`. The result is compared with the
committed solver readback ``validation/results.json``.

Method: an inextensible catenary without bending stiffness (Faltinsen, *Sea
Loads on Ships and Offshore Structures*, 1990, ch. 8):
``s = sqrt(h^2 + 2 h H / w)``, ``x = (H / w) asinh(s w / H)``,
``T_top = H + w h``. The line touches down tangent to a flat seabed and the
grounded part runs straight to the anchor. Uniform submerged weight requires
the hang-off to be at or below the water surface. The model ignores bending
stiffness, axial stretch, current, seabed friction and seabed penetration.
Units: te, m, kN, s (the OrcaFlex SI set).
"""

from __future__ import annotations

import hashlib
import json
import math
from pathlib import Path

import yaml

from digitalmodel.common import validate
from digitalmodel.riser import catenary_touchdown as ct

_REPO = Path(__file__).resolve().parents[3]
A01_EXAMPLE_DIR = _REPO / "docs/domains/orcaflex/examples/modular/A01/A01 Catenary riser"
A01_READBACK = _REPO / "docs/domains/orcaflex/library/tier2_fast/a01_catenary_riser/validation/results.json"
NOT_ESTABLISHED = "not established"
TOP_TENSION_TOLERANCE_PCT = 2.0  # assumed comparison tolerance
TOUCHDOWN_TOLERANCE_PCT_OF_SUSPENDED = 1.0  # assumed comparison tolerance
METHOD = ("Inextensible catenary without bending stiffness (Faltinsen 1990, ch. 8); "
          "ignores bending stiffness, axial stretch, current and seabed friction.")


def _load(path: Path) -> dict:
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def extract_a01_inputs(example_dir: Path | str = A01_EXAMPLE_DIR, line_name: str = "Catenary Hose") -> dict:
    """Extract depth, line type, contents, sections and end positions of one line.

    ``example_dir`` must contain the A01 includes for the named line.
    Numeric inputs must be finite reals. Depth, water density, section
    lengths, mass per length and outer and contact diameters must be positive.
    Contents density is nonnegative and 0 <= ID < OD. All sections use one type.

    End A on a zero-orientation vessel must lie at or below WaterSurfaceZ
    (default zero) after adding the connection offset to the vessel position.
    End B must be anchored one contact radius above a horizontal, flat bed.
    """
    inc = Path(example_dir) / "includes"
    env = _load(inc / "03_environment.yml")["Environment"]
    line_types = {lt["Name"]: lt for lt in _load(inc / "05_line_types.yml")["LineTypes"]}
    vessels = {v["Name"]: v for v in _load(inc / "06_vessels.yml")["Vessels"]}
    lines = {ln["Name"]: ln for ln in _load(inc / "07_lines.yml")["Lines"]}
    if line_name not in lines:
        raise ValueError(f"line {line_name!r} not found in {inc}")
    line = lines[line_name]
    depth = validate.positive("WaterDepth", env["WaterDepth"])
    if env.get("SeabedType", "Flat") != "Flat" or validate.finite("SeabedSlope", env.get("SeabedSlope", 0)) != 0:
        raise ValueError("touchdown requires flat SeabedType and zero SeabedSlope")
    surface_z = validate.finite("WaterSurfaceZ", env.get("WaterSurfaceZ", 0))
    seabed_z = surface_z - depth
    sections = line["LineType, Length, TargetSegmentLength"]
    if not isinstance(sections, list) or any(not isinstance(row, list) or len(row) < 2 for row in sections):
        raise ValueError("each section requires a line type and length")
    type_names = {row[0] for row in sections}
    if len(type_names) != 1:
        raise ValueError(f"one line type is required for a simple catenary, got {sorted(type_names)}")
    lt = line_types[type_names.pop()]
    od = validate.positive("OD", lt["OD"])
    bore = validate.in_range("ID", lt["ID"], 0, od, high_inclusive=False)
    lengths = [validate.positive("section length", row[1]) for row in sections]
    ends = line["Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
                "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo"]
    if not isinstance(ends, list) or len(ends) != 2 or any(not isinstance(row, list) or len(row) < 4 for row in ends):
        raise ValueError("both Connection rows require a name and three coordinates")
    (conn_a, *off_a), (conn_b, *off_b) = (row[:4] for row in ends)
    if conn_a not in vessels or conn_b != "Anchored":
        raise ValueError(f"expected End A on a vessel and End B anchored, got {conn_a!r}, {conn_b!r}")
    vessel = vessels[conn_a]
    for field in ("Orientation", "InitialPosition"):
        if not isinstance(vessel.get(field), list) or len(vessel[field]) != 3:
            raise ValueError(f"vessel {field} requires three components")
    if any(validate.finite("vessel orientation", o) != 0.0 for o in vessel["Orientation"]):
        raise ValueError("vessel orientation must be zero")
    pos = [validate.finite("vessel position", p) for p in vessel["InitialPosition"]]
    end_a = [p + validate.finite("End A offset", o) for p, o in zip(pos, off_a)]
    if end_a[2] > surface_z:
        raise ValueError("End A must be at or below WaterSurfaceZ for uniform submerged weight")
    offset = validate.finite("End B z above seabed", off_b[2])
    contact = lt.get("OuterContactDiameter")
    diameter = od if contact is None else validate.positive("OuterContactDiameter", contact)
    if not math.isclose(offset, diameter / 2):
        raise ValueError("End B must lie one contact radius above the seabed")
    end_b = [validate.finite("End B x", off_b[0]), validate.finite("End B y", off_b[1]), seabed_z + offset]
    return {
        "line_name": line_name,
        "water_depth_m": depth,
        "model_water_density_te_m3": validate.positive("Density", env["Density"]),
        "line_type": lt["Name"],
        "mass_per_length_te_m": validate.positive("MassPerUnitLength", lt["MassPerUnitLength"]),
        "outer_diameter_m": od,
        "inner_diameter_m": bore,
        "contents_density_te_m3": validate.non_negative("ContentsDensity", line["ContentsDensity"]),
        "section_lengths_m": lengths,
        "total_length_m": math.fsum(lengths),
        "end_a_m": end_a,
        "end_b_m": end_b,
    }


def catenary_with_touchdown(submerged_weight: float, height: float, horizontal_span: float,
                            total_length: float) -> dict:
    """Simple catenary of a line of given length between a top end and a seabed anchor.

    ``submerged_weight`` w (> 0), ``height`` h of the top end above the
    touchdown level (> 0), ``horizontal_span`` X between the ends (> 0) and
    ``total_length`` L (> 0). Touchdown needs ``0 < (L - X) / h < 1`` and a
    suspended length no longer than L (a grounded part of zero length counts
    as touching down); otherwise ``ValueError``. The kernel's top angle
    solves ``S - x_TDP = L - X``.
    """
    w = validate.positive("submerged_weight", submerged_weight)
    h = validate.positive("height", height)
    span = validate.positive("horizontal_span", horizontal_span)
    length = validate.positive("total_length", total_length)
    ratio = (length - span) / h
    on_edge = math.isclose(length, span, rel_tol=1e-9) or math.isclose(length - span, h, rel_tol=1e-9)
    if on_edge or not 0.0 < ratio < 1.0:
        raise ValueError(f"(L - X) / h must be in (0, 1) for a catenary with touchdown, got {ratio}")
    angle = ct.top_angle_from_length_ratio(ratio)
    suspended = ct.catenary_length_to_touchdown(h, angle)
    if suspended > length and not math.isclose(suspended, length, rel_tol=1e-9):
        raise ValueError(f"line too short to touch down: suspended length {suspended} > {length}")
    horizontal_tension = ct.catenary_horizontal_tension(w, suspended, angle)
    return {
        "top_angle_rad": angle,
        "suspended_length_m": suspended,
        "touchdown_horizontal_from_top_m": ct.catenary_span_to_touchdown(h, angle),
        "horizontal_tension_kN": horizontal_tension,
        "top_tension_kN": ct.catenary_top_tension(horizontal_tension, angle),
    }


def _readback_value(record: dict, key: str) -> float | str:
    value = record.get(key)
    if value is None:
        return NOT_ESTABLISHED
    if key.startswith("touchdown_"):
        return validate.positive(key, value)
    tension = validate.finite(key, value)
    if tension == 0:
        raise ValueError(f"{key} must be nonzero for a percentage comparison")
    return tension


def _compare(open_source: float, readback: float | str, tolerance_pct: float, basis: float, criterion: str) -> dict:
    row = {"open_source": open_source, "readback": readback, "criterion": criterion}
    if readback == NOT_ESTABLISHED:
        row.update(difference_pct=NOT_ESTABLISHED, within_criterion=NOT_ESTABLISHED)
        return row
    diff_pct = 100.0 * (open_source - readback) / readback
    row["difference_pct"] = diff_pct
    limit = tolerance_pct / 100.0 * basis
    gap = abs(open_source - readback)
    row["within_criterion"] = gap <= limit or math.isclose(gap, limit, rel_tol=1e-9)
    return row


def a01_statics_comparison(seawater_density: float, gravity: float = 9.80665,
                           example_dir: Path | str = A01_EXAMPLE_DIR,
                           readback_path: Path | str = A01_READBACK) -> dict:
    """Top effective tension and touchdown of A01: open-source catenary against the readback.

    ``seawater_density`` [te/m^3] and ``gravity`` [m/s^2] must be finite
    positive reals giving positive submerged weight. Both are assumed.
    ``example_dir`` supplies the A01 includes for `extract_a01_inputs`.
    The rise and horizontal distance in the XY plane must admit touchdown.
    ``readback_path`` supplies the JSON record for the hose. Supplied tension
    must be finite and nonzero, and touchdown distances finite and positive.
    Missing or null quantities return ``"not established"``.
    """
    rho = validate.positive("seawater_density", seawater_density)
    g = validate.positive("gravity", gravity)
    inputs = extract_a01_inputs(example_dir)
    raw = Path(readback_path).read_bytes()
    record = json.loads(raw)["lines"][inputs["line_name"]]
    area = math.pi / 4.0
    mass = (inputs["mass_per_length_te_m"] + area * inputs["inner_diameter_m"] ** 2 * inputs["contents_density_te_m3"]
            - area * inputs["outer_diameter_m"] ** 2 * rho)
    if not mass > 0.0:
        raise ValueError("the line floats: submerged weight must be positive")
    (xa, ya, za), (xb, yb, zb) = inputs["end_a_m"], inputs["end_b_m"]
    span = math.hypot(xb - xa, yb - ya)
    cat = catenary_with_touchdown(mass * g, za - zb, span, inputs["total_length_m"])
    s = cat["suspended_length_m"]
    tdp = f"within {TOUCHDOWN_TOLERANCE_PCT_OF_SUSPENDED} % of suspended length (assumed)"
    top = _readback_value(record, "end_a_tension_kN")
    quantities = {
        "top_effective_tension_kN": _compare(
            cat["top_tension_kN"], top, TOP_TENSION_TOLERANCE_PCT, 0.0 if top == NOT_ESTABLISHED else abs(top),
            f"within {TOP_TENSION_TOLERANCE_PCT} % (assumed)"),
        "touchdown_horizontal_from_top_m": _compare(
            cat["touchdown_horizontal_from_top_m"], _readback_value(record, "touchdown_horizontal_from_top_m"),
            TOUCHDOWN_TOLERANCE_PCT_OF_SUSPENDED, s, tdp),
        "touchdown_arc_length_m": _compare(
            s, _readback_value(record, "touchdown_arc_length_m"), TOUCHDOWN_TOLERANCE_PCT_OF_SUSPENDED, s, tdp),
    }
    return {
        "method": METHOD,
        "assumed": {"seawater_density_te_m3": {"value": rho, "status": "assumed"},
                    "gravity_m_s2": {"value": g, "status": "assumed"}},
        "inputs": inputs,
        "submerged_weight_kN_m": mass * g,
        "catenary": cat,
        "readback": {"path": str(readback_path), "sha256": hashlib.sha256(raw).hexdigest()},
        "quantities": quantities,
    }
