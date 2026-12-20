"""Screen the worked SCR and SLWR offsets with API STD 2RD, once per wall.

Use the static section results where available. For unreported curvatures,
use the cable equilibrium of build_scr_slwr_worked_configurations.py:13-16.
Only tension and moment are scaled. The engine uses effective tension without
pressure thrust. Discard transient calc notes and compare retained bytes with --check.
"""

import importlib.util
import json
import math
from pathlib import Path
import sys
import tempfile

import yaml

ROOT = Path(__file__).resolve().parents[2]
HERE = Path(__file__).resolve().parent
INPUT = Path("examples/workflows/riser-worked-configurations/code-check-scr-slwr.yml")
OUTPUT = Path("docs/domains/risers/worked-configurations")
FIGURE = "figures/code-check-scr-slwr-wall-sensitivity.svg"
STRATEGY = "src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py"
ISSUE_878 = "https://github.com/vamseeachanta/digitalmodel/issues/878"
# name, value (None for a formula), unit, file, line, text held on that line
FACTORS = [
    ("burst design factor f_d", 0.8, "1", STRATEGY, 95, "f_d = 0.80"),
    ("collapse design factor f_c", 0.6, "1", STRATEGY, 138, "f_c = 0.60"),
    ("combined base design factor F_d", 0.8, "1", STRATEGY, 38, "COMBINED_DESIGN_FACTOR = 0.80"),
    ("burst resistance p_b = 0.45 (SMYS + SMTS) ln(OD/ID)", None, "Pa", STRATEGY, 93, "p_b = 0.45 * (smys + smts)"),
    ("collapse resistance p_c = p_el p_y / sqrt(p_el^2 + p_y^2)", None, "Pa", STRATEGY, 129, "p_c = p_el * p_y"),
    ("combined pressure capacity p_capacity = p_b for p_net ≥ 0, otherwise p_c", None, "Pa", STRATEGY, 206,
     "_, _, p_capacity = self._collapse_pressures(geometry, material)"),
    ("combined correction F_d_corr = sqrt(max(0, F_d² − (p_net/p_capacity)²))", None, "1", STRATEGY, 215,
     "f_d_corr = math.sqrt(max(remaining_factor, 0.0) * (f_d + abs(pressure_ratio)))"),
    ("yield tension T_y = SMYS A", None, "N", STRATEGY, 199, "T_y = A * smys"),
    ("first-yield moment M_y = (π/4) SMYS (OD − t)² t", None, "N·m", STRATEGY, 60, "(math.pi / 4) * smys"),
    ("utilisation limit 1.0", 1.0, "1", "src/digitalmodel/subsea/riser/riser_case_screening.py", 117,
     "within_limit(max_util, 1.0)"),
]
CHECKS = ("burst", "collapse", "combined")
WALLS = ("thinner", "base", "thicker")
SCENARIOS = ("operating", "extreme", "survival")


def sibling(name):
    """Load a sibling script module (renderer and writer reuse)."""
    spec = importlib.util.spec_from_file_location(name, HERE / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def value(entry):
    return entry["value"]


def validate_units(inputs):
    """Reject incompatible declared units before any screening calculation."""
    fields = {
        "material.smys": "Pa", "material.smts": "Pa", "material.youngs_modulus": "Pa",
        "material.poissons_ratio": "1", "corrosion_allowance": "m",
        "pressure.design_internal_pressure": "Pa",
        "pressure.seawater_density": "kg/m3", "pressure.gravity": "m/s2",
        "utilisation_limit": "1", "comparison_tolerance": "1", "locations.hang-off.depth": "m",
        **{f"scenarios.{name}.load_multiplier": "1" for name in SCENARIOS},
        "static_fields.water_depth": "m", "static_fields.content_density": "kg/m3",
        "static_fields.outer_diameter": "m", "static_fields.wall": "m", "static_fields.weight": "N/m",
        "static_fields.offset": "m", "static_fields.tension": "N", "static_fields.curvature": "1/m",
        "static_fields.elevation": "m",
    }
    for field, unit in fields.items():
        entry = inputs
        for key in field.split("."):
            entry = entry[key]
        if entry.get("unit") != unit:
            raise ValueError(f"{field}: expected unit {unit}, got {entry.get('unit')!r}")
        if entry.get("status") not in ("assumed", "cited") or not entry.get("source"):
            raise ValueError(f"{field}: missing status or source")


def offset_label(offset):
    if isinstance(offset, dict):
        return "cross"
    return "zero" if offset == 0 else ("near" if offset < 0 else "far")


def sag_point(shape):
    """The SLWR segment boundary is the interior minimum, distinct from touchdown."""
    minima = [point for before, point, after in zip(shape, shape[1:], shape[2:])
              if before[2] > point[2] < after[2]]
    if len(minima) != 1:
        raise ValueError("SLWR sag depth not established without a unique interior minimum")
    return minima[0]


def sections(static, step, offset, hang_off_depth):
    """Match by offset, including the cross vector, independently of stored order."""
    depth = static["inputs"]["water_depth_m"]
    base = step["wall_step"] == "base"
    row = offset if base else next(r for r in step["stress_comparisons"] if r["offset_m"] == offset["offset_m"])
    h, top, w = row["horizontal_tension_n"], row["top_tension_n"], step["submerged_weight_n_m"]
    yield "hang-off", hang_off_depth, top, w * h / top**2
    if static["inputs"]["riser_type"] == "SLWR":
        # For fixed grid coordinates, all segment weights scale together and
        # the inextensible shape is unchanged. Only the base shape is stored.
        if step["configuration"] != static["configuration"]:
            raise ValueError("sag depth not established for a different wall configuration without its shape")
        sag_depth = depth - sag_point(offset["shape"])[2]
        yield "sag bend", sag_depth, h, offset["sag_curvature_per_m"] if base else w / h
    yield ("touchdown", depth, offset["touchdown_effective_tension_n"] if base else h,
           offset["touchdown_curvature_per_m"] if base else w / h)


def load_cases(inputs, static, step, od):
    """Build named load cases for one wall from the static offset rows."""
    pressure, g = inputs["pressure"], value(inputs["pressure"]["gravity"])
    density = static["inputs"]["weight_basis"]["content_density_kg_m3"]
    hang_off_depth = value(inputs["locations"]["hang-off"]["depth"])
    inner = od - 2 * step["wall_thickness_m"]
    stiffness = value(inputs["material"]["youngs_modulus"]) * math.pi / 64 * (od**4 - inner**4)
    cases = []
    for row in static["offset_results"]:
        offset = offset_label(row["offset_m"])
        for location, depth, tension, curvature in sections(static, step, row, hang_off_depth):
            for scenario in SCENARIOS:
                factor = value(inputs["scenarios"][scenario]["load_multiplier"])
                cases.append({
                    "name": f"{offset}/{scenario}/{location}", "category": scenario,
                    "wall_step": step["wall_step"], "wall_thickness_m": step["wall_thickness_m"],
                    "offset": offset, "offset_m": row["offset_m"], "scenario": scenario,
                    "load_multiplier": factor, "location": location, "depth_m": depth,
                    "internal_pressure": value(pressure["design_internal_pressure"])
                    + density * g * (depth - hang_off_depth),
                    "external_pressure": value(pressure["seawater_density"]) * g * depth,
                    "static_tension_n": tension, "curvature_per_m": curvature,
                    "effective_tension": factor * tension, "bending_moment": factor * stiffness * curvature})
    return cases


def screen_wall(inputs, static, step, od, folder):
    """Run the unchanged engine; calc-note files go to a discarded folder."""
    from digitalmodel.subsea.riser.riser_case_screening import run_riser_screening

    cases = load_cases(inputs, static, step, od)
    keys = ("name", "category", "internal_pressure", "external_pressure", "bending_moment", "effective_tension")
    material = {k: (value(v) if isinstance(v, dict) else v) for k, v in inputs["material"].items()}
    config = {"riser_screening": {
        "label": f"{static['case_id']}-{step['wall_step']}", "code": inputs["code"],
        "safety_class": inputs["safety_class"], "output_dir": str(folder), "material": material,
        "geometry": {"outer_diameter": od, "wall_thickness": step["wall_thickness_m"],
                     "corrosion_allowance": value(inputs["corrosion_allowance"])},
        "load_cases": [{key: case[key] for key in keys} for case in cases]}}
    engine = {r["name"]: r for r in run_riser_screening(config)["riser_screening"]["result"]["cases"]}
    rows = []
    for case in cases:
        result = engine[case["name"]]
        applied = (result["details"]["burst"]["f_d"], result["details"]["collapse"]["f_c"],
                   result["details"]["combined"]["f_d"])
        if applied != tuple(f[1] for f in FACTORS[:3]):
            raise ValueError(f"engine factors {applied} differ from the cited lines")
        row = {k: v for k, v in case.items() if k not in keys[1:]}
        row.update({"internal_pressure_pa": case["internal_pressure"], "external_pressure_pa": case["external_pressure"],
                    "effective_tension_n": case["effective_tension"], "bending_moment_nm": case["bending_moment"],
                    **{f"{c}_utilisation": result["checks"][c] for c in CHECKS},
                    "combined_corrected_design_factor": result["details"]["combined"]["f_d_corrected"],
                    "governing_check": result["governing_check"], "max_utilisation": result["max_utilisation"],
                    "status": "pass" if result["max_utilisation"] <= value(inputs["utilisation_limit"]) else "violation"})
        rows.append(row)
    return rows


def hand_check(row, od, m):
    """Comparator: thin-wall burst, transition collapse, linear interaction; math only."""
    t, smys = row["wall_thickness_m"], m["smys"]
    inner = od - 2 * t
    p_b = 0.45 * (smys + m["smts"]) * math.log(od / inner)
    p_net = row["internal_pressure_pa"] - row["external_pressure_pa"]
    p_el = 2 * m["youngs_modulus"] * (t / od)**3 / (1 - m["poissons_ratio"]**2)
    p_y = 2 * smys * t / od
    p_c = p_el * p_y / math.hypot(p_el, p_y)
    t_y, m_y = smys * math.pi / 4 * (od**2 - inner**2), math.pi / 4 * smys * (od - t)**2 * t
    demand = abs(row["effective_tension_n"]) / t_y + abs(row["bending_moment_nm"]) / m_y
    capacity = p_b if p_net >= 0 else p_c
    limit = 0.80 * capacity
    if abs(p_net) > limit:
        combined = math.inf
    elif abs(p_net) == limit:
        combined = math.inf if demand > 0 else 0.0
    else:
        corrected = math.sqrt((limit - p_net) * (limit + p_net)) / capacity
        combined = demand / corrected
    return {"burst": p_net / (0.8 * p_b), "collapse": row["external_pressure_pa"] / (0.6 * p_c),
            "combined": combined}


def relative_difference(actual, expected):
    """Equal values (including equal infinities) differ by 0; a non-finite gap is infinite."""
    if actual == expected:
        return 0.0
    if not math.isfinite(actual - expected):
        return math.inf
    return abs(actual - expected) / (abs(expected) or 1.0)


def screen_configuration(inputs, static, folder):
    od = static["inputs"]["pipe"]["outer_diameter_m"]
    material = {k: value(v) for k, v in inputs["material"].items() if k != "grade"}
    steps = {s["wall_step"]: s for s in static["sensitivity"]}
    tolerance = value(inputs["comparison_tolerance"])
    rows, sensitivity = [], []
    for wall in WALLS:
        step = steps[wall]
        screened = screen_wall(inputs, static, step, od, folder)
        for row in screened:
            reference = hand_check(row, od, material)
            row["comparator_max_difference"] = max(
                relative_difference(row[f"{key}_utilisation"], reference[key]) for key in CHECKS)
            if row["comparator_max_difference"] > tolerance:
                row["status"] = "not established"
                row["missing_evidence"] = "agreement with the independent section check"
        rows.extend(screened)
        governing = max(screened, key=lambda r: r["max_utilisation"])
        sensitivity.append({"wall_step": wall, "wall_thickness_m": step["wall_thickness_m"],
                            "governing_utilisation": governing["max_utilisation"],
                            "governing_case": governing["name"], "governing_check": governing["governing_check"]})
    base = next(s for s in sensitivity if s["wall_step"] == "base")["governing_utilisation"]
    for step in sensitivity:
        step["change_percent"] = 100 * (step["governing_utilisation"] / base - 1) if math.isfinite(base) and base else None
    return {"case_id": static["case_id"], "outer_diameter_m": od, "water_depth_m": static["inputs"]["water_depth_m"],
            "content_density_kg_m3": static["inputs"]["weight_basis"]["content_density_kg_m3"],
            "zero_shape": next(r["shape"] for r in static["offset_results"] if r["offset_m"] == 0),
            "sensitivity": sensitivity, "rows": rows}


def build_results(input_path=INPUT):
    inputs = yaml.safe_load((ROOT / input_path).read_text(encoding="utf-8"))
    validate_units(inputs)
    static = json.loads((ROOT / inputs["static_results"]).read_text(encoding="utf-8"))
    with tempfile.TemporaryDirectory() as folder:
        cases = [screen_configuration(inputs, case, folder) for case in static["cases"]
                 if case["inputs"]["riser_type"] in ("SCR", "SLWR")]
    difference = max(row["comparator_max_difference"] for case in cases for row in case["rows"])
    return {"tier": "SCREEN", "issue": 3951, "code": inputs["code"], "cases": cases,
            "source_results": inputs["static_results"], "inputs": inputs,
            "criterion": {"checks": CHECKS, "relation": "<=", "basis": inputs["code"],
                          "limit": inputs["utilisation_limit"]},
            "factors": [{key: item for key, item in
                         dict(zip(("name", "value", "unit", "file", "line", "text"), f), status="cited").items()
                         if index >= 3 or key not in ("value", "text")}
                        for index, f in enumerate(FACTORS)],
            "comparator": {"method": "math-only thin-wall burst, transition collapse and linear interaction",
                           "maximum_relative_difference": difference,
                           "criterion": "relative difference (absolute at zero) <= tolerance",
                           "tolerance": inputs["comparison_tolerance"],
                           "status": "pass" if difference <= value(inputs["comparison_tolerance"]) else "not established"}}


def round_values(item):
    """Retain numeric precision; integers, strings and dicts unchanged in shape.

    Non-finite values use the engine's named strings ("Infinity", "-Infinity", "NaN").
    """
    if isinstance(item, float) and not math.isfinite(item):
        return "NaN" if math.isnan(item) else ("Infinity" if item > 0 else "-Infinity")
    if isinstance(item, dict):
        return {k: round_values(v) for k, v in item.items()}
    if isinstance(item, list):
        return [round_values(v) for v in item]
    return item


def dump_json(data):
    """Keep one row per line at full precision. Shapes remain in the static JSON."""
    metadata = {k: v for k, v in data.items() if k not in ("inputs", "cases")}
    metadata["input_file"] = INPUT.as_posix()
    text = json.dumps(round_values(metadata), indent=1, sort_keys=True, allow_nan=False)[:-2]
    cases = []
    for case in data["cases"]:
        header = {k: v for k, v in case.items() if k not in ("zero_shape", "rows")}
        rows = ",\n".join("   " + json.dumps(round_values(row), sort_keys=True, allow_nan=False)
                           for row in case["rows"])
        cases.append("  " + json.dumps(round_values(header), sort_keys=True, allow_nan=False)[:-1]
                     + ', "rows": [\n' + rows + "\n  ]}")
    return text + ',\n "cases": [\n' + ",\n".join(cases) + "\n ]\n}\n"


def percentage_label(value):
    """An unbounded or zero base has no defined percentage comparison."""
    return "n/a" if value is None else (format(value, "+.1f") if round(value, 1) else "0.0")


def render_svg(cases, limit):
    """Diverging bars share a zero and a single percentage scale across cases."""
    changes = [step["change_percent"] for case in cases for step in case["sensitivity"]]
    finite = [x for x in changes if x is not None and math.isfinite(x)]
    low, high = min([-1, *finite]), max([1, *finite])
    scale = 400 / (high - low)
    zero = 330 - low * scale
    bottom = 62 + 66 * len(cases)
    lines = [f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 850 {bottom + 14}" role="img">',
             '<title>Change in governing API STD 2RD utilisation against each base wall</title>',
             '<desc>Left bars show reductions. Right bars show increases. All bars share a percentage scale.</desc>',
             '<g fill="currentColor" font-family="sans-serif" font-size="15">',
             f'<text x="12" y="20">Utilisation limit {limit} · Change against base wall (%)</text>',
             '<text x="12" y="50" font-weight="bold">Configuration</text>',
             '<text x="175" y="50" font-weight="bold">Wall step (mm)</text>',
             '<text x="825" y="50" text-anchor="end" font-weight="bold">Change</text>',
             f'<text x="{zero:.2f}" y="50" text-anchor="middle">0%</text>',
             f'<path d="M{zero:.2f} 57 V{bottom}" stroke="currentColor"/>']
    for index, case in enumerate(cases):
        y = 77 + 66 * index
        lines.append(f'<text x="12" y="{y + 13}">{case["case_id"]}</text>')
        for step in case["sensitivity"]:
            if step["wall_step"] == "base":
                continue
            change = step["change_percent"]
            label = percentage_label(change) + ("%" if change is not None else "")
            length = (change or 0) * scale
            if not math.isfinite(length):
                length = 0  # unbounded changes have a label only
            lines += [f'<text x="175" y="{y}">{step["wall_step"]} {step["wall_thickness_m"] * 1000:.3f}</text>',
                      f'<rect x="{min(zero, zero + length):.2f}" y="{y - 13}" width="{abs(length):.2f}" '
                      f'height="16" fill-opacity="{0.85 if change and change > 0 else 0.5}"/>',
                      f'<text x="825" y="{y}" text-anchor="end">{label}</text>']
            y += 25
    return "\n".join(lines + ["</g>", "</svg>"]) + "\n"


def elevation(case):
    """Draw the static zero-offset shape at equal horizontal and vertical scales."""
    shape, depth = case["zero_shape"], case["water_depth_m"]
    scale = min(430 / shape[-1][1], 210 / depth)

    def project(point):
        return 80 + scale * point[1], 245 - scale * point[2]

    points = " ".join(f"{x:.1f},{y:.1f}" for x, y in map(project, shape))
    labels = [(shape[0], "Hang-off"), (shape[-1], "Touchdown")]
    if any(r["location"] == "sag bend" for r in case["rows"]):
        labels.insert(1, (sag_point(shape), "Sag bend"))
    lines = ['<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 650 280" role="img">',
             f'<title>{case["case_id"]} zero-offset elevation</title>',
             '<g stroke="currentColor" fill="none">',
             f'<path d="M50 {245 - scale * depth:.1f} H600 M50 245 H600" stroke-dasharray="4 4"/>',
             f'<polyline points="{points}" stroke-width="2.5"/></g>',
             '<g fill="currentColor" font-family="sans-serif" font-size="15">',
             f'<text x="600" y="{245 - scale * depth - 9:.1f}" text-anchor="end">Surface</text>',
             f'<text x="600" y="268" text-anchor="end">Seabed at {depth:g} m depth</text>']
    for point, label in labels:
        x, y = project(point)
        if label == "Sag bend":
            tx, ty = x - 32, y - 27
        else:
            tx, ty = x + 7, y - 9
        lines += [f'<circle cx="{x:.1f}" cy="{y:.1f}" r="4"/>',
                  f'<text x="{tx:.1f}" y="{ty:.1f}">{label}</text>']
    return "\n".join(lines + ["</g>", "</svg>"])


def inputs_section(data, table, n):
    inputs = data["inputs"]
    entries = [(f"Material {k}", v) for k, v in inputs["material"].items() if k != "grade"]
    entries += [("Corrosion allowance", inputs["corrosion_allowance"])]
    entries += [(k.replace("_", " ").capitalize(), v) for k, v in inputs["pressure"].items()]
    entries += [("Hang-off depth", inputs["locations"]["hang-off"]["depth"])]
    entries += [(f"Load multiplier, {k}", v["load_multiplier"]) for k, v in inputs["scenarios"].items()]
    entries += [("Utilisation limit", inputs["utilisation_limit"]), ("Comparison tolerance", inputs["comparison_tolerance"])]
    cells = [[name, n(e["value"]), e["unit"], e["status"], e["source"]] for name, e in entries]
    text = "## Inputs and factors\n\n" + table(
        ["Input", "Value", "Unit", "Status", "Source"], cells,
        "Table 2. Shared inputs for nominal API 5L X65 walls. The assumed multipliers scale static effective "
        "tension and bending moment only. They do not select code factors.")
    text += table(["Static input", "Unit", "Status", "Source within each case"],
                  [[k.replace("_", " "), v["unit"], v["status"], v["source"]]
                   for k, v in inputs["static_fields"].items()],
                  "Table 3. Field references in [the static results](scr-slwr-results.json). "
                  "The pressure head uses each case’s content density, including zero for the empty-pipe proxy.")
    text += table(["Configuration", "OD (mm)", "Depth (m)", "Content (kg/m³)", "Near / zero / far / cross (m)"],
                  [[case["case_id"], f'{case["outer_diameter_m"] * 1000:.3f}', n(case["water_depth_m"]),
                    n(case["content_density_kg_m3"]), " / ".join(
                        f'({off["x_m"]:g}, {off["y_m"]:g})' if isinstance(off, dict) else n(off)
                        for off in {r["offset"]: r["offset_m"] for r in case["rows"]}.values())]
                   for case in data["cases"]],
                  "Table 4. Assumed geometry, contents and offsets. Cross is a horizontal (x, y) vector.")
    return text + table(
        ["Factor or formula", "Unit", "Source line"],
        [[f["name"], f["unit"],
          f'[`{Path(f["file"]).name}:{f["line"]}`](../../../../{f["file"]}#L{f["line"]})'] for f in data["factors"]],
        "Table 5. Cited dimensionless factors and equations in the API STD 2RD strategy. All scenarios use "
        "the same factors. Design factors are identified by symbol and source line without reproducing their values. "
        "The engine uses its fixed limit for status. This report applies the Table 2 limit.")


def case_section(case, index, limit, table, n):
    rows = case["rows"]
    text = f'### {case["case_id"]}\n\n{elevation(case)}\n\n'
    text += (f'Figure {index + 1}. [Zero-offset elevation](figures/{case["case_id"]}.svg) at equal scales. '
             'The markers identify the screened locations.\n\n')
    # Only sag depth varies with offset. Pressures and pressure checks repeat across scenarios.
    pressure, combined = {}, {}
    for row in rows:
        location = row["location"]
        key = (location, row["offset"] if location == "sag bend" else "all")
        pressure.setdefault(key, {})[row["wall_step"]] = row
        combined.setdefault(row["name"], {})[row["wall_step"]] = row
    cells = []
    for (location, offset), group in pressure.items():
        base = group["base"]
        cells.append([location, offset, f'{base["depth_m"]:.3f}', n(base["internal_pressure_pa"] / 1e6),
                      n(base["external_pressure_pa"] / 1e6),
                      *[" / ".join(n(group[wall][field]) for wall in WALLS)
                        for field in ("burst_utilisation", "collapse_utilisation", "combined_corrected_design_factor")]])
    text += table(["Location", "Offset", "Depth (m)", "Internal (MPa)", "External (MPa)",
                   "Burst (1)", "Collapse (1)", "F_d_corr (1)"],
                  cells, f"Table {index + 5}a. Pressure checks for all three scenarios, limit {limit}. "
                  "Each triplet gives thinner / base / thicker.")
    cells = []
    for group in combined.values():
        base = group["base"]
        cells.append([base["offset"], base["location"], base["scenario"], n(base["effective_tension_n"] / 1e3),
                      n(base["bending_moment_nm"] / 1e3), *[n(group[wall]["combined_utilisation"]) for wall in WALLS]])
    return text + table(
        ["Offset", "Location", "Scenario", "Base T (kN)", "Base M (kN·m)", "Thinner (1)", "Base (1)", "Thicker (1)"],
        cells, f"Table {index + 5}b. Combined utilisation at factored loads, limit {limit}. "
        "The results JSON gives the tension, curvature, moment and corrected design factor for every wall.")


def render_report(data):
    helpers = sibling("worked_configuration_report")
    table, n = helpers.table, helpers.number
    cases, comp = data["cases"], data["comparator"]
    limit = value(data["criterion"]["limit"])
    rows = [r for case in cases for r in case["rows"]]
    def finite(x):  # an unbounded (inf) utilisation is evaluated; None and NaN are not
        return isinstance(x, (int, float)) and not math.isnan(x)

    exceedances = sum(finite(r.get("max_utilisation")) and r["max_utilisation"] > limit for r in rows)
    unevaluated = sum(not finite(r.get("max_utilisation")) for r in rows)
    steps = [(case["case_id"], step) for case in cases for step in case["sensitivity"]]
    # The headline names the worst evaluated row; a missing value never wins max() by position (#5438).
    evaluated = [pair for pair in steps if finite(pair[1].get("governing_utilisation"))]
    if evaluated:
        case_id, peak = max(evaluated, key=lambda pair: pair[1]["governing_utilisation"])
        headline = (f"The highest utilisation is **{n(peak['governing_utilisation'])}** for {peak['governing_check']} "
                    f"on `{case_id}` at {peak['wall_thickness_m'] * 1000:.3f} mm (`{peak['governing_case']}`). ")
    else:
        headline = "The highest utilisation is **not evaluated**. "
    if unevaluated or len(evaluated) < len(steps):
        headline += (f"{unevaluated} of {len(rows)} rows and {len(steps) - len(evaluated)} of {len(steps)} "
                     "wall maxima are not evaluated. ")
    text = ('# API STD 2RD, "Dynamic Risers for Floating Production Systems": worked SCR and SLWR load-case screen\n\n'
            + headline + f"{exceedances} of {len(rows)} rows exceed the limit {limit}. "
            f"The criterion is utilisation ≤ {limit} for each of burst, collapse and combined loading. "
            f"Independent arithmetic comparison status is **{comp['status']}**.\n\n"
            "## Revision history\n\n")
    text += table(
        ["Revision", "Date", "What changed and why"],
        [["0", "2026-12-14", "Six worked SCR and SLWR configurations replace the single-case screen."],
         ["1", "2026-12-14", "Pressure scope, standard title and factor source references clarified to bound the screen."],
         ["2", "2026-12-16", "Use collapse resistance for net external pressure in the combined check."]],
        "Table R1. Report issues and their basis.")
    text += "## Wall sensitivity\n\n"
    text += table(
        ["Configuration", "Step", "Wall (mm)", "Max (1)", "Offset / scenario / location", "Check", "Change (%)"],
        [[name, s["wall_step"], f"{s['wall_thickness_m'] * 1000:.3f}", n(s["governing_utilisation"]),
          s["governing_case"], s["governing_check"], percentage_label(s["change_percent"])] for name, s in steps],
        f"Table 1. Maximum utilisation over every check, offset, scenario and location per wall against {limit}. "
        "The first case in static offset and scenario order represents tied maxima. "
        "Change is 100 × (maximum / base maximum − 1). A zero or unbounded base gives n/a.")
    text += (f"![Change in governing utilisation by wall]({FIGURE})\n\n"
             "Figure 1. Percentage changes for the neighbouring walls. Each wall uses its own static weight and tensions. "
             "An unbounded change has a label only.\n\n")
    text += inputs_section(data, table, n)
    text += """## Loads and pressure by location

The repository's `run_riser_screening` workflow runs once per wall. Hang-off uses the static top tension and
κ = w H / Ttop², where w is submerged weight per length and H is horizontal tension. The base wall uses
the recorded touchdown tension and curvature and the SLWR sag curvature. The sag tension is H. For the
neighbouring walls, the static summaries give H and w. At each horizontal tangent T = H and κ = w / H,
following [the static cable equations](../../../../scripts/riser_capability/build_scr_slwr_worked_configurations.py#L13).
The SCR sag bend coincides with touchdown and shares its row. The static moment is M = EIκ with
`I = π (OD⁴ − ID⁴) / 64`. The combined check uses effective tension without pressure end force.

At depth z below the surface, internal pressure is p₀ + ρ_content g (z − z_hang-off) and external pressure
is ρ_seawater g z. The hang-off pressure is p₀. Touchdown is at water depth. SLWR sag depth is water
depth minus the interior minimum elevation of each offset shape. The selected grid coordinates match
across the three walls, so uniform scaling of the segment weights preserves the inextensible shape.
When external pressure exceeds internal pressure, the engine retains a negative burst utilisation.
The collapse check uses the full external pressure.
Combined loading is checked only at the design internal pressure plus the content head,
including for the empty-pipe proxy with zero content density. Depressurised combined loading is not screened.

"""
    for index, case in enumerate(cases, 1):
        text += case_section(case, index, limit, table, n)
    text += f"""## Independent comparison

The hand calculation uses the equations in Table 5. With p_net = p_i − p_e, the checks are

- Thin-wall burst uses p_b = 0.45 (SMYS + SMTS) ln(OD/ID) and utilisation p_net / (f_d p_b).
- Collapse uses p_el = 2E(t/OD)³ / (1 − ν²), p_y = 2 SMYS t / OD and utilisation p_e / (f_c p_c).
- Linear interaction uses (|T|/T_y + |M|/M_y) / F_d_corr. The pressure correction uses burst resistance
  for net internal pressure and collapse resistance for net external pressure. Utilisation is unbounded
  above the pressure limit or at the limit with positive mechanical demand.

Across {len(rows)} rows the maximum relative difference is {comp['maximum_relative_difference']:.3g}
against the assumed tolerance of {value(comp['tolerance']):g}, using absolute difference at zero.
The status is **{comp['status']}**. Each JSON row retains the largest difference across its checks.
Agreement outside tolerance leaves the result not established because independent numerical confirmation is missing.
The tests reconstruct the section loads, pressures and checks from the static results using only `math` for the arithmetic.

## Scope and missing evidence

- Worked TTR results are absent. This screen covers the SCR and SLWR configurations only.
- DNV-ST-F201 is not implemented in this engine as a full three-check screen. The separate
  [DNV-ST-F201 strategy](../../../../src/digitalmodel/structural/analysis/wall_thickness_codes/dnv_st_f201.py#L128)
  implements pressure containment and combined loading without a standalone collapse check. See [#878]({ISSUE_878}).
- The generic static inputs omit joint stiffness, waves, currents and vessel motions. Joint moments, dynamic response,
  fatigue and vortex-induced vibration are not established.
- Agreement with the repository equations establishes arithmetic consistency. Compliance with a particular edition
  of API STD 2RD is not established because the strategy lacks edition-specific citations for its factors.

## Reproduce

Run from the repository root with the repository test dependencies available. The calculation uses Python only.

```bash
PYTHONPATH=src uv run python scripts/riser_capability/build_riser_code_check_worked_configurations.py
PYTHONPATH=src uv run python scripts/riser_capability/build_riser_code_check_worked_configurations.py --check
PYTHONPATH=src uv run python -m pytest tests/riser_capability/test_riser_code_check_worked_configurations.py -q
```

The [shared inputs](../../../../{INPUT.as_posix()}) and [static results](scr-slwr-results.json)
produce the [full results](code-check-scr-slwr-results.json).

## Run-it-yourself prompt

> Rebuild the worked SCR and SLWR screen with the commands above. Check the governing row for each wall by hand. Change the assumed survival multiplier in a local copy, regenerate and compare the governing checks and percentage changes. Identify any missing evidence. Use only generic data.
"""
    return text


def build_outputs():
    data = build_results()
    return {OUTPUT / "code-check-scr-slwr-results.json": dump_json(data),
            OUTPUT / "code-check-scr-slwr.md": render_report(data),
            OUTPUT / FIGURE: render_svg(data["cases"], value(data["criterion"]["limit"]))}


def write_or_check(outputs, root=ROOT, check=False):
    return sibling("build_scr_slwr_worked_configurations").write_or_check(outputs, root=root, check=check)


if __name__ == "__main__":
    if sys.argv[1:] not in ([], ["--check"]):
        raise SystemExit("usage: build_riser_code_check_worked_configurations.py [--check]")
    raise SystemExit(write_or_check(build_outputs(), check="--check" in sys.argv))
