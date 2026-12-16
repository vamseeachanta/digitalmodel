"""API STD 2RD load-case screen of the worked SCR case; --check compares every byte.

Reads scr-1000m-8in static tensions and wall steps from scr-slwr-results.json and
the explicit inputs in examples/workflows/riser-worked-configurations/
code-check-scr-1000m-8in.yml, then runs the unchanged engine
digitalmodel.subsea.riser.riser_case_screening.run_riser_screening once per wall:
3 walls x 4 offsets x 3 scenarios x 2 locations = 72 rows.

Section loads are derived with the cable equilibrium of the static builder
(build_scr_slwr_worked_configurations.py lines 13-16 and 86-87): hang-off uses
T = Ttop and kappa = w*H/Ttop**2; touchdown uses T = H and kappa = w/H.
M = E*I*kappa with I = pi/64*(OD**4 - ID**4). The scenario multiplier scales T
and M only. Pressures at depth z: pi = p_design + rho_content*g*(z-z_hangoff) and
pe = rho_seawater*g*z. Static effective tension enters the combined check
without a pressure end force, which is the engine convention.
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
INPUT = Path("examples/workflows/riser-worked-configurations/code-check-scr-1000m-8in.yml")
OUTPUT = Path("docs/domains/risers/worked-configurations")
FIGURE = "figures/code-check-scr-1000m-wall-sensitivity.svg"
STRATEGY = "src/digitalmodel/structural/analysis/wall_thickness_codes/api_std_2rd.py"
ISSUE_878 = "https://github.com/vamseeachanta/digitalmodel/issues/878"
# name, value (None for a formula), file, line, text held on that line
FACTORS = [("burst design factor f_d", 0.8, STRATEGY, 95, "f_d = 0.80"),
           ("collapse design factor f_c", 0.6, STRATEGY, 138, "f_c = 0.60"),
           ("combined base design factor F_d", 0.8, STRATEGY, 38, "COMBINED_DESIGN_FACTOR = 0.80"),
           ("burst resistance p_b = 0.45 (SMYS + SMTS) ln(OD/ID)", None, STRATEGY, 93, "p_b = 0.45 * (smys + smts)"),
           ("collapse resistance p_c = p_el p_y / sqrt(p_el^2 + p_y^2)", None, STRATEGY, 129, "p_c = p_el * p_y"),
           ("combined correction F_d_corr = sqrt(F_d^2 - (p_net/p_b)^2)", None, STRATEGY, 215, "f_d_corr = math.sqrt(max(remaining_factor, 0.0) * (f_d + abs(pressure_ratio)))"),
           ("yield tension T_y = SMYS A", None, STRATEGY, 199, "T_y = A * smys"),
           ("first-yield moment M_y = (pi/4) SMYS (OD - t)^2 t", None, STRATEGY, 60, "(math.pi / 4) * smys"),
           ("utilisation limit 1.0", 1.0, "src/digitalmodel/subsea/riser/riser_case_screening.py", 116, "max_util <= 1.0")]
CHECKS = ("burst", "collapse", "combined")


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
        "pressure.design_internal_pressure": "Pa", "pressure.content_density": "kg/m3",
        "pressure.seawater_density": "kg/m3", "pressure.gravity": "m/s2",
        "utilisation_limit": "1",
        **{f"locations.{name}.depth": "m" for name in inputs["locations"]},
        **{f"scenarios.{name}.load_multiplier": "1" for name in inputs["scenarios"]},
    }
    for field, unit in fields.items():
        entry = inputs
        for key in field.split("."):
            entry = entry[key]
        if entry.get("unit") != unit:
            raise ValueError(f"{field}: expected unit {unit}, got {entry.get('unit')!r}")


def offset_label(offset):
    if isinstance(offset, dict):
        return "cross"
    return "zero" if offset == 0 else ("near" if offset < 0 else "far")


def load_cases(inputs, step, od):
    """Build named load cases for one wall from the static offset rows."""
    pressure, g = inputs["pressure"], value(inputs["pressure"]["gravity"])
    hang_off_depth = value(inputs["locations"]["hang-off"]["depth"])
    inner = od - 2 * step["wall_thickness_m"]
    stiffness = value(inputs["material"]["youngs_modulus"]) * math.pi / 64 * (od**4 - inner**4)
    weight, cases = step["submerged_weight_n_m"], []
    for row in step["stress_comparisons"]:
        h, top = row["horizontal_tension_n"], row["top_tension_n"]
        sections = {"hang-off": (top, weight * h / top**2), "touchdown": (h, weight / h)}
        for scenario, settings in inputs["scenarios"].items():
            factor = value(settings["load_multiplier"])
            for location, (tension, curvature) in sections.items():
                depth = value(inputs["locations"][location]["depth"])
                cases.append({
                    "name": f"{offset_label(row['offset_m'])}/{scenario}/{location}", "category": scenario,
                    "wall_step": step["wall_step"], "wall_thickness_m": step["wall_thickness_m"],
                    "offset": offset_label(row["offset_m"]), "offset_m": row["offset_m"], "scenario": scenario,
                    "load_multiplier": factor, "location": location, "depth_m": depth,
                    "internal_pressure": value(pressure["design_internal_pressure"])
                    + value(pressure["content_density"]) * g * (depth - hang_off_depth),
                    "external_pressure": value(pressure["seawater_density"]) * g * depth,
                    "static_tension_n": tension, "curvature_per_m": curvature,
                    "effective_tension": factor * tension, "bending_moment": factor * stiffness * curvature})
    return cases


def screen_wall(inputs, step, od, folder):
    """Run the unchanged engine; calc-note files go to a discarded folder."""
    from digitalmodel.subsea.riser.riser_case_screening import run_riser_screening

    cases = load_cases(inputs, step, od)
    keys = ("name", "category", "internal_pressure", "external_pressure", "bending_moment", "effective_tension")
    material = {k: (value(v) if isinstance(v, dict) else v) for k, v in inputs["material"].items()}
    config = {"riser_screening": {
        "label": f"{inputs['case_id']}-{step['wall_step']}", "code": inputs["code"],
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
    # Net pressure above F_d p_b leaves no interaction capacity: unbounded demand, as in the strategy.
    arg = 0.64 - (p_net / p_b)**2
    combined = demand / math.sqrt(arg) if arg > 0 else (math.inf if demand > 0 else 0.0)
    return {"burst": p_net / (0.8 * p_b), "collapse": row["external_pressure_pa"] / (0.6 * p_c),
            "combined": combined}


def relative_difference(actual, expected):
    """Equal values (including equal infinities) differ by 0; a non-finite gap is infinite."""
    if actual == expected:
        return 0.0
    if not math.isfinite(actual - expected):
        return math.inf
    return abs(actual - expected) / (abs(expected) or 1.0)


def build_results():
    inputs = yaml.safe_load((ROOT / INPUT).read_text(encoding="utf-8"))
    validate_units(inputs)
    static = next(c for c in json.loads((ROOT / inputs["static_results"]).read_text(encoding="utf-8"))["cases"]
                  if c["case_id"] == inputs["case_id"])
    if value(inputs["locations"]["touchdown"]["depth"]) != static["inputs"]["water_depth_m"]:
        raise ValueError("touchdown depth differs from the static water depth")
    od = static["inputs"]["pipe"]["outer_diameter_m"]
    with tempfile.TemporaryDirectory() as folder:
        rows = [row for step in static["sensitivity"] for row in screen_wall(inputs, step, od, folder)]
    material = {k: value(v) for k, v in inputs["material"].items() if k != "grade"}
    # Zero expected values (collapse at a surface hang-off) compare by absolute difference.
    difference = max(relative_difference(row[f"{c}_utilisation"], expected) for row in rows
                     for c, expected in hand_check(row, od, material).items())
    sensitivity = []
    for step in static["sensitivity"]:
        governing = max((r for r in rows if r["wall_step"] == step["wall_step"]), key=lambda r: r["max_utilisation"])
        sensitivity.append({"wall_step": step["wall_step"], "wall_thickness_m": step["wall_thickness_m"],
                            "governing_utilisation": governing["max_utilisation"],
                            "governing_case": governing["name"], "governing_check": governing["governing_check"]})
    base = next(s for s in sensitivity if s["wall_step"] == "base")["governing_utilisation"]
    for step in sensitivity:
        step["change_percent"] = 100 * (step["governing_utilisation"] / base - 1) if math.isfinite(base) and base else None
    return {"tier": "SCREEN", "issue": 3951, "case_id": inputs["case_id"], "code": inputs["code"],
            "source_results": inputs["static_results"], "outer_diameter_m": od, "inputs": inputs,
            "factors": [dict(zip(("name", "value", "file", "line", "text"), f)) for f in FACTORS],
            "comparator": {"method": "math-only thin-wall burst, transition collapse and linear interaction",
                           "maximum_relative_difference": difference, "criterion": "relative difference <= 1e-9",
                           "status": "pass" if difference <= 1e-9 else "not established"},
            "sensitivity": sensitivity, "rows": rows}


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
    """Pretty metadata, one compact line per factor and row; inputs stay in the YAML."""
    data = round_values({**{k: v for k, v in data.items() if k != "inputs"}, "input_file": INPUT.as_posix()})
    lists = ("factors", "rows")
    text = json.dumps({k: v for k, v in data.items() if k not in lists}, indent=1, sort_keys=True, allow_nan=False)[:-2]
    for key in lists:
        text += f',\n "{key}": [\n' + ",\n".join("  " + json.dumps(r, sort_keys=True, allow_nan=False)
                                                  for r in data[key]) + "\n ]"
    return text + "\n}\n"


def percentage_label(value):
    """An unbounded or zero base has no defined percentage comparison."""
    return "n/a" if value is None else (format(value, "+.1f") if round(value, 1) else "0.0")


def render_svg(sensitivity, limit=1.0):
    """Hand-written bar chart; currentColor strokes and no background fill."""
    # An unbounded utilisation is drawn to the axis top and labelled inf.
    top = max(1.0, limit, *(s["governing_utilisation"] for s in sensitivity if math.isfinite(s["governing_utilisation"])))
    lines = ['<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 640 380" role="img" aria-labelledby="title desc">',
             '<title id="title">scr-1000m-8in: governing API STD 2RD utilisation per wall step</title>',
             '<desc id="desc">Bar height is the governing utilisation over 24 load cases of each wall; '
             f'the dashed line is the utilisation limit {limit}.</desc>',
             '<g fill="currentColor" stroke="currentColor" font-family="sans-serif" font-size="15">',
             '<path d="M90 300 V50 M90 300 H600" fill="none" stroke-width="1.5"/>',
             f'<path d="M90 {300 - 240 * limit / top:.3f} H600" fill="none" stroke-dasharray="6 6"/>',
             f'<text x="96" y="{294 - 240 * limit / top:.3f}" stroke="none">Utilisation limit {limit}</text>',
             '<text x="70" y="305" stroke="none">0</text>',
             '<text x="20" y="30" stroke="none">Governing utilisation (1), percentage change against base wall</text>']
    for i, step in enumerate(sensitivity):
        x, height = 140 + 160 * i, 240 * min(step["governing_utilisation"], top) / top
        lines += [f'<rect x="{x}" y="{300 - height:.3f}" width="90" height="{height:.3f}" fill-opacity="0.35"/>',
                  f'<text x="{x - 10}" y="{292 - height:.3f}" stroke="none">'
                  f'{step["governing_utilisation"]:.3f} ({percentage_label(step["change_percent"])}'
                  f'{" %" if step["change_percent"] is not None else ""})</text>',
                  f'<text x="{x - 10}" y="325" stroke="none">{step["wall_step"]}</text>',
                  f'<text x="{x - 10}" y="345" stroke="none">{step["wall_thickness_m"] * 1000:.3f} mm</text>']
    return "\n".join(lines + ["</g>", "</svg>"]) + "\n"


def render_report(data):
    """Markdown report; captions below tables via the static report helper."""
    table, n = sibling("worked_configuration_report").table, lambda x: format(x, ".6g")
    inputs, rows, steps = data["inputs"], data["rows"], data["sensitivity"]
    limit = value(inputs["utilisation_limit"])
    exceedances = sum(r["status"] == "violation" for r in rows)
    base = next(s for s in steps if s["wall_step"] == "base")
    text = ("# SCR 1000 m worked configuration: API STD 2RD load-case screen\n\n## Summary\n\n"
            f"The worked case `{data['case_id']}` is screened with the unchanged engine "
            "`run_riser_screening` (code `API-STD-2RD`) for 3 walls, 4 static offsets, 3 load scenarios and "
            f"2 locations (72 rows). Criterion: utilisation ≤ {limit} for burst, collapse and combined checks, with the "
            "design factors of Table 2 applied inside each utilisation. The base wall "
            f"({base['wall_thickness_m'] * 1000:.3f} mm) gives a governing utilisation of "
            f"{n(base['governing_utilisation'])} ({base['governing_check']}, case `{base['governing_case']}`) "
            f"against the limit {limit}. {exceedances} of {len(rows)} rows exceed the limit {limit}. "
            "Inputs are generic and assumed for demonstration; the load multipliers are example values, "
            "not code load factors. Results are a screening tier only.\n\n"
            "## Revision history\n\n")
    text += table(["Revision", "Date", "Change and reason"],
                  [["1", "2026-12-12", "Units and the pressure datum are checked; the configured limit and "
                    "exceedance count are applied consistently. Retained JSON keeps calculation precision."]],
                  "Table R1. Report revision history.")
    text += "## Inputs\n\n"
    entries = [(f"Material {k}", v) for k, v in inputs["material"].items() if k != "grade"]
    entries += [("Corrosion allowance", inputs["corrosion_allowance"])]
    entries += [(k.replace("_", " ").capitalize(), v) for k, v in inputs["pressure"].items()]
    entries += [(f"Depth below surface, {k}", v["depth"]) for k, v in inputs["locations"].items()]
    entries += [(f"Load multiplier, {k}", v["load_multiplier"]) for k, v in inputs["scenarios"].items()]
    entries += [("Utilisation limit", inputs["utilisation_limit"])]
    cells = [[name, n(e["value"]), e["unit"], e["status"], e["source"]] for name, e in entries]
    cells += [["Outer diameter", n(data["outer_diameter_m"]), "m", "assumed", "scr-slwr-results.json inputs.pipe (generic nominal 8 in)"],
              ["Wall steps", ", ".join(f"{s['wall_thickness_m'] * 1000:.3f}" for s in steps), "mm", "assumed",
               "scr-slwr-results.json sensitivity (generic nominal steps)"],
              ["Submerged weight, H and Ttop per wall and offset", "see JSON", "N/m, N", "cited",
               "scr-slwr-results.json sensitivity[].stress_comparisons (static screen results)"]]
    text += table(["Input", "Value", "Unit", "Status", "Source"], cells,
                  "Table 1. Inputs with unit, status and source. The static results keep their uniform 20 MPa / 0 MPa "
                  "pressure pair; the depth-dependent pressures here are applied only in this screen.")
    text += "## Design factors and where the code holds them\n\n" + table(
        ["Factor or formula", "Value", "Source line"],
        [[f["name"], "formula" if f["value"] is None else n(f["value"]), f"`{Path(f['file']).name}:{f['line']}` ({f['file']})"]
         for f in data["factors"]],
        "Table 2. Factors applied by the registered API STD 2RD strategy. The strategy applies the same factors to "
        "every case; the scenario name is a label and does not select a limit-state factor. The code carries no "
        "clause number for these factors, so none is restated here. The engine status uses its fixed limit 1.0; "
        "this report classifies the engine utilisations against the configured limit in Table 1.")
    cells = [[s, f"{s_t * 1000:.3f}", loc, n(r["depth_m"]), n(r["internal_pressure_pa"] / 1e6),
              n(r["external_pressure_pa"] / 1e6), n(r["burst_utilisation"]), n(r["collapse_utilisation"])]
             for s, s_t in ((s["wall_step"], s["wall_thickness_m"]) for s in steps) for loc in ("hang-off", "touchdown")
             for r in [next(r for r in rows if r["wall_step"] == s and r["location"] == loc)]]
    text += "## Burst and collapse\n\n" + table(
        ["Wall step", "Wall (mm)", "Location", "Depth (m)", "p_i (MPa)", "p_e (MPa)", "Burst (1)", "Collapse (1)"], cells,
        f"Table 3. Pressure checks per wall and location; limit {limit}. Pressures are not scaled by the load multiplier, "
        "and internal content head is measured from the hang-off depth. "
        "These values hold for every offset and scenario.")
    cells = []
    for r in (r for r in rows if r["wall_step"] == "base"):
        same = [x for x in rows if x["name"] == r["name"]]
        cells.append([r["offset"], r["scenario"], r["location"], n(r["load_multiplier"]), n(r["effective_tension_n"] / 1e3),
                      n(r["bending_moment_nm"] / 1e3), *[n(x["combined_utilisation"]) for x in same]])
    text += "## Combined tension and moment\n\n" + table(
        ["Offset", "Scenario", "Location", "Multiplier", "T base (kN)", "M base (kN·m)",
         *[f"Combined {s['wall_step']} (1)" for s in steps]], cells,
        f"Table 4. Linear interaction (|T|/T_y + |M|/M_y)/F_d_corr per case and location; limit {limit}. "
        "T is static effective tension without pressure end force (engine convention); the moment M = EIκ, with "
        "second moment of area π(OD⁴ − ID⁴)/64, is derived.")
    text += "## Wall sensitivity\n\n" + table(
        ["Wall step", "Wall (mm)", "Governing utilisation (1)", "Governing case", "Check", "Change against base (%)"],
        [[s["wall_step"], f"{s['wall_thickness_m'] * 1000:.3f}", n(s["governing_utilisation"]), s["governing_case"],
          s["governing_check"], percentage_label(s["change_percent"])]
         for s in steps],
        "Table 5. Governing utilisation over 24 cases per wall and its change against the base wall. Static tensions "
        "and weight change with each wall, as recorded in the static results. A percentage is n/a when the base "
        "utilisation is unbounded or zero.")
    text += (f"![Wall sensitivity bar chart]({FIGURE})\n\nFigure 1. Governing utilisation per wall step; dashed line "
             f"is the limit {limit}.\n\n![scr-1000m-8in elevation schematic](figures/scr-1000m-8in.svg)\n\nFigure 2. "
             "Zero-offset elevation of the case from the static worked configuration; the labelled hang-off and "
             "touchdown points are the two screened locations.\n\n")
    comp = data["comparator"]
    text += ("## Comparator\n\nEach of the 72 rows is recomputed with `math` only: p_b = 0.45 (SMYS + SMTS) ln(OD/ID), "
             "burst = (p_i − p_e)/(0.80 p_b), collapse = p_e/(0.60 p_c) with p_c = p_el p_y/√(p_el² + p_y²), and "
             "combined = (|T|/T_y + |M|/M_y)/√(0.80² − ((p_i − p_e)/p_b)²). Criterion: relative difference ≤ 1e-9. "
             f"Maximum relative difference: {comp['maximum_relative_difference']:.3g}; status {comp['status']}. "
             "The test file recomputes the section loads and the three checks again from the static results without "
             "importing the builder's comparator. The comparator uses the same formulas as the strategy, so it "
             "establishes implementation agreement, not the correctness of those formulas against the standard.\n\n")
    text += ("## Scope and what is not established\n\n"
             "- DNV-ST-F201 is not applied in this screen. The registered DNV-ST-F201 strategy holds pressure "
             "containment and combined checks only (`dnv_st_f201.py:128`) and no collapse check; the remaining "
             f"DNV-ST-F201 scope is tracked in [#878]({ISSUE_878}).\n"
             "- Sag bend: for an SCR the static results carry no separate sag-bend section; in the cable model the "
             "sag bend coincides with touchdown (T = H, κ = w/H), so the touchdown rows represent it.\n"
             "- Hang-off curvature is the cable curvature w H/Ttop²; flex-joint or stress-joint moments are not "
             "established; joint stiffness and vessel motions are absent.\n"
             "- Dynamic response, fatigue and VIV are not established; wave, current and vessel-motion inputs are absent.\n"
             "- Other worked cases (SCR 1500 m and 2000 m, three SLWR cases) and TTR cases are not covered; TTR worked "
             "results are not present in the repository.\n"
             "- Compliance with a named edition of API STD 2RD is not established; the strategy carries no edition or "
             "clause reference for its factors.\n\n")
    return text + f"""## Reproduce

Run from the repository root in the existing environment; no network access is required.

```bash
PYTHONPATH=src uv run --no-sync python scripts/riser_capability/build_riser_code_check_worked_configurations.py
PYTHONPATH=src uv run --no-sync python scripts/riser_capability/build_riser_code_check_worked_configurations.py --check
PYTHONPATH=src uv run --no-sync python -m pytest tests/riser_capability/test_riser_code_check_worked_configurations.py -q
```

Full rows are in [code-check-scr-1000m-results.json](code-check-scr-1000m-results.json); inputs are in
[code-check-scr-1000m-8in.yml](../../../../{INPUT.as_posix()}).

## Run-it-yourself prompt

> In this repository, read the engineering register, the static worked-configuration results and the API STD 2RD strategy. Rerun the code-check builder, its --check mode and its tests with the commands above. Change one assumed input in the YAML (for example a load multiplier or the hang-off depth), regenerate, and compare the governing utilisation against an independent math-only hand calculation. Name every missing qualification. Use no project data, network, commits or pushes.
"""


def build_outputs():
    data = build_results()
    return {OUTPUT / "code-check-scr-1000m-results.json": dump_json(data),
            OUTPUT / "code-check-scr-1000m.md": render_report(data),
            OUTPUT / FIGURE: render_svg(data["sensitivity"], limit=value(data["inputs"]["utilisation_limit"]))}


def write_or_check(outputs, root=ROOT, check=False):
    return sibling("build_scr_slwr_worked_configurations").write_or_check(outputs, root=root, check=check)


if __name__ == "__main__":
    if sys.argv[1:] not in ([], ["--check"]):
        raise SystemExit("usage: build_riser_code_check_worked_configurations.py [--check]")
    raise SystemExit(write_or_check(build_outputs(), check="--check" in sys.argv))
