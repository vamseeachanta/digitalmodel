"""Build the three generic free-standing riser examples or check the saved bytes."""

import argparse
from dataclasses import asdict, replace
import json
import math
from pathlib import Path

import yaml

from digitalmodel.subsea.riser.free_standing_riser import Limits, Riser, jumper_catenary, screen

if __name__ == "__main__" and not __package__:
    from build_scr_slwr_worked_configurations import write_or_check
    from free_standing_riser_comparator import reference
    from worked_configuration_report import number, percentage, table
else:
    from scripts.riser_capability.build_scr_slwr_worked_configurations import write_or_check
    from scripts.riser_capability.free_standing_riser_comparator import reference
    from scripts.riser_capability.worked_configuration_report import number, percentage, table

ROOT = Path(__file__).resolve().parents[2]
INPUTS = Path("examples/workflows/riser-worked-configurations")
OUTPUT = Path("docs/domains/risers/worked-configurations")
CASES = ("hybrid-slor-1500m", "hybrid-slor-2500m", "hybrid-bundle-2000m")
UNITS = {
    "tower": {
        "water_depth_m": "m", "tower_length_m": "m", "riser_count": "1", "line_weight_n_m": "N/m",
        "drag_diameter_m": "m", "drag_coefficient": "1", "current_speed_m_s": "m/s",
        "water_density_kg_m3": "kg/m3", "gravity_m_s2": "m/s2", "can_diameter_m": "m",
        "can_height_m": "m", "can_mass_kg": "kg", "compartments": "1", "hang_off_depth_m": "m",
        "jumper_span_m": "m", "jumper_length_m": "m", "jumper_weight_n_m": "N/m",
    },
    "limits": {
        "minimum_tension_factor": "1", "maximum_inclination_deg": "deg",
        "minimum_bend_radius_m": "m", "minimum_submergence_m": "m",
    },
    "study": {"intact_flooded": "1", "damaged_flooded": "1", "diameter_step_m": "m", "relative_tolerance": "1"},
}
QUANTITIES = {
    "net_uplift_n": "Can net uplift (N)",
    "submerged_weight_n": "Tower submerged weight (N)",
    "jumper_horizontal_n": "Jumper horizontal load (N)",
    "jumper_downward_n": "Jumper downward load (N)",
    "drag_n": "Tower drag (N)",
    "top_tension_n": "Top effective tension (N)",
    "mid_tension_n": "Midpoint effective tension (N)",
    "base_tension_n": "Base effective tension (N)",
    "base_tension_factor": "Base tension factor (1)",
    "zero_current_deg": "Zero-current inclination (deg)",
    "inclination_deg": "Inclination in current (deg)",
    "minimum_radius_m": "Minimum jumper radius (m)",
    "can_top_depth_m": "Can top depth (m)",
}


def values(document, group):
    """Read each numeric input with its expected SI unit and provenance."""
    fields = document[group]
    if set(fields) != set(UNITS[group]):
        raise ValueError(f"unexpected or missing inputs in {group}")
    for key, unit in UNITS[group].items():
        entry = fields[key]
        if (not isinstance(entry, dict) or entry.get("unit") != unit
                or entry.get("status") not in ("assumed", "cited")
                or not isinstance(entry.get("source"), str) or not entry["source"].strip()
                or type(entry.get("value")) not in (int, float) or not math.isfinite(entry["value"])):
            raise ValueError(f"{group}.{key} requires a finite value in {unit}, status and source")
    return {key: entry["value"] for key, entry in fields.items()}


def criteria(limits):
    result = {"base_tension_n": {"relation": ">", "limit": 0, "unit": "N",
                                 "basis": "Positive effective tension required by issue 3949"}}
    for metric, field, relation in (
        ("base_tension_factor", "minimum_tension_factor", ">="),
        ("inclination_deg", "maximum_inclination_deg", "<="),
        ("minimum_radius_m", "minimum_bend_radius_m", ">="),
        ("can_top_depth_m", "minimum_submergence_m", ">="),
    ):
        entry = limits[field]
        result[metric] = {"relation": relation, "limit": entry["value"], "unit": entry["unit"],
                          "basis": f"{entry['source']} ({entry['status']})"}
    return result


def compare(name, actual, expected, tolerance, satisfied=True):
    """Apply the numerical comparison before reporting a physical disposition."""
    row = {"value": actual, "comparator": expected}
    if name == "change_percent" and (actual is None or expected is None):
        reason = "Nonzero reference factor required for a percentage change"
    elif actual is None and name in ("inclination_deg", "zero_current_deg"):
        reason = "Positive restoring moment coefficient required for inclination"
    elif actual is None or expected is None:
        reason = f"Both screen and independent values required for {name}"
    elif abs(actual - expected) > tolerance * max(1, abs(expected)):
        reason = f"Independent {name} agreement within the stated tolerance is missing"
    else:
        return {**row, "status": "pass" if satisfied else "violation"}
    return {**row, "status": "not established", "missing_evidence": reason}


def evaluate(riser, limits, flooded, tolerance):
    result = screen(riser, flooded)
    checks = limits.evaluate(result)
    actual = {
        **asdict(result),
        "top_tension_n": result.tension_at(0),
        "mid_tension_n": result.tension_at(0.5),
        "base_tension_n": result.tension_at(1),
        "base_tension_factor": result.base_tension_factor,
        "inclination_deg": result.inclination_deg,
        "zero_current_deg": screen(replace(riser, current_speed_m_s=0), flooded).inclination_deg,
    }
    expected = reference(vars(riser), flooded)
    return {name: compare(name, actual[name], expected.get(name), tolerance, checks.get(name, True))
            for name in QUANTITIES}


def sensitivity(riser, limits, study, flooded, base):
    """Rerun both methods with only diameter changed, for this ballast state."""
    rows = []
    tolerance = study["relative_tolerance"]
    for step in (-1, 0, 1):
        diameter = riser.can_diameter_m + step * study["diameter_step_m"]
        model = replace(riser, can_diameter_m=diameter)
        result = screen(model, flooded)
        factor = result.base_tension_factor
        other = reference(vars(model), flooded).get("base_tension_factor")
        factor_row = compare("base_tension_factor", factor, other, tolerance,
                             limits.evaluate(result)["base_tension_factor"])
        change = 100 * (factor / base["value"] - 1) if base["value"] else None
        check = None
        if base["comparator"] and other is not None:
            check = 100 * (other - base["comparator"]) / base["comparator"]
        delta = compare("change_percent", change, check, tolerance)
        if "not established" in (base["status"], factor_row["status"]):
            delta.update(status="not established", missing_evidence="Independent base and stepped factors required")
        rows.append({"diameter_m": diameter, "base_tension_factor": factor_row, "change_percent": delta})
    return rows


def build_case(document):
    riser = Riser(variant=document["variant"], **values(document, "tower"))
    bounds = Limits(**values(document, "limits"))
    study = values(document, "study")
    if study["diameter_step_m"] <= 0 or not 0 < study["relative_tolerance"] < 1:
        raise ValueError("positive diameter step and relative tolerance below one required")
    states = {}
    for state, count in (("intact", 0), ("damaged", 1)):
        flooded = study[f"{state}_flooded"]
        if flooded != count:
            raise ValueError(f"{state} requires {count} flooded compartments")
        metrics = evaluate(riser, bounds, flooded, study["relative_tolerance"])
        states[state] = {
            "flooded_compartments": flooded, "metrics": metrics,
            "sensitivity": sensitivity(riser, bounds, study, flooded, metrics["base_tension_factor"]),
        }
    return {"case_id": document["case_id"], "variant": riser.variant, "tower": document["tower"],
            "input_file": (INPUTS / f"{document['case_id']}.yml").as_posix(),
            "criteria": criteria(document["limits"]),
            "comparison": {"name": "Independent agreement", "relation": "<=", "unit": "1",
                           "limit": study["relative_tolerance"], "basis": document["study"]["relative_tolerance"]["source"],
                           "measure": "abs(value - comparator) / max(1, abs(comparator)) in the tabulated units"},
            "states": states}


def render_svg(case):
    """Draw the upright layout with an expanded can and a compressed tower."""
    t = values(case, "tower")
    rise = t["water_depth_m"] - t["tower_length_m"] - t["hang_off_depth_m"]
    span = t["jumper_span_m"]
    cable = jumper_catenary(span, rise, t["jumper_length_m"], t["jumper_weight_n_m"])
    curve = " ".join(f"{212 + 360*i/32:.2f},{194 - 120*cable.elevation_m(span*i/32)/rise:.2f}"
                     for i in range(33))
    tower = " ".join(f"M{212 + 8*i - 4*(t['riser_count'] - 1)} 194V394" for i in range(t["riser_count"]))
    kind = "SLOR" if case["variant"] == "slor" else "Bundle"
    partitions = " ".join(f"M184 {114 + 80*i/t['compartments']:g}h56" for i in range(1, t["compartments"]))
    return f"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 760 450" role="img" aria-label="{case['case_id']} elevation">
  <title>{kind} at {t['water_depth_m']} m water depth</title>
  <g fill="none" stroke="currentColor" stroke-width="1.6" stroke-linejoin="round">
    <path d="M20 56H740 M20 408H740" opacity=".65"/>
    <path d="M32 56V408 M26 62L32 56L38 62 M26 402L32 408L38 402"/>
    <path d="M526 36H708L686 69H548Z M584 36V14H638V36 M572 69V74" stroke-width="2.5"/>
    <path d="M184 114H240V194H184Z M170 114H105 M170 194H105" stroke-width="2"/>
    <path d="{partitions}" stroke-width="1"/>
    <path d="{tower}" stroke-width="3"/>
    <polyline points="{curve}" stroke-width="3"/>
    <path d="M186 408L212 394L238 408Z M163 408H261 M171 416L179 408 M191 416L199 408 M211 416L219 408 M231 416L239 408 M251 416L259 408"/>
    <path d="M122 288H180L171 283 M180 288L171 293 M122 310H180L171 305 M180 310L171 315"/>
    <path d="M212 107V73L207 82 M212 73L217 82 M247 155H315 M232 317H307" />
    <g fill="currentColor"><circle cx="212" cy="194" r="4"/><circle cx="572" cy="74" r="4"/><circle cx="212" cy="394" r="4"/></g>
  </g>
  <g fill="currentColor" font-family="sans-serif" font-size="15">
    <text x="24" y="34">Sea surface</text><text x="656" y="26" font-weight="bold">Host</text>
    <text x="588" y="96">Hang-off · {t['hang_off_depth_m']:g} m</text>
    <text x="227" y="96">Uplift</text><text x="177" y="103" text-anchor="end">Can top</text>
    <text x="325" y="151" font-weight="bold">Buoyancy can</text>
    <text x="325" y="171">Ø {t['can_diameter_m']:g} × {t['can_height_m']:g} m</text>
    <text x="178" y="215" text-anchor="end">Gooseneck</text>
    <text x="407" y="269" font-weight="bold">Flexible jumper</text>
    <text x="407" y="290">{span:g} m span · {t['jumper_length_m']:g} m arc</text>
    <text x="111" y="271">Current</text><text x="316" y="322" font-weight="bold">{kind} tower · {t['tower_length_m']:g} m</text>
    <text x="248" y="393">Pinned base</text><text x="25" y="435">Seabed</text>
    <text x="57" y="243" transform="rotate(-90 57 243)" text-anchor="middle">{t['water_depth_m']:g} m water depth</text>
    <text x="738" y="435" text-anchor="end">Upright reference · not to scale</text>
  </g>
</svg>
"""


def disposition(row):
    return row["status"] + (" — " + row["missing_evidence"] if "missing_evidence" in row else "")


def case_section(case, figure, index):
    case_id, states = case["case_id"], case["states"]
    text = f"## {case_id}\n\n[Input YAML](../../../../{case['input_file']}) · [Elevation SVG](figures/{case_id}.svg)\n\n"
    text += figure + f"\nFigure {index}. Intact upright arrangement. Flooding adds seawater mass at unchanged dimensions.\n\n"
    rows = []
    for key, label in QUANTITIES.items():
        rule = case["criteria"].get(key)
        limit = f"{rule['relation']} {number(rule['limit'])}" if rule else "Agreement"
        row = [label, limit]
        for state in states.values():
            result = state["metrics"][key]
            row.extend([number(result["value"]), number(result["comparator"]), disposition(result)])
        rows.append(row)
    tol = number(case["comparison"]["limit"])
    text += table(["Quantity", "Limit", "Intact", "Comparator", "Status", "One flooded", "Comparator", "Status"],
                  rows, f"Table {index}a. Nominal diameter. Each row requires numerical agreement ≤ {tol}. "
                  "Physical limits use the units in the first column and the bases in the criteria table.")
    rows = []
    for state, data in states.items():
        for step in data["sensitivity"]:
            factor, delta = step["base_tension_factor"], step["change_percent"]
            rows.append([state, number(step["diameter_m"]), number(factor["value"]), number(factor["comparator"]),
                         disposition(factor), percentage(delta["value"]), percentage(delta["comparator"]), disposition(delta)])
    minimum = number(case["criteria"]["base_tension_factor"]["limit"])
    return text + table(["State", "Diameter (m)", "Factor", "Comparator", f"Factor ≥ {minimum}", "Change (%)",
                         "Comparator (%)", "Agreement"], rows,
                        f"Table {index}b. Base tension factor sensitivity. Both comparisons require agreement ≤ {tol}.")


def render_report(cases, figures):
    text = """# Free-standing risers · static worked configurations

## Summary

The two single-line offset risers (SLORs) and the bundle tower each have a pinned base, a submerged buoyancy can and a free-hanging jumper. Each nominal diameter is checked with the can intact and with one compartment flooded. All physical inputs and limits are generic assumptions. The [results file](free-standing-riser-results.json) retains both calculations.

"""
    rows, exceptions = [], []
    for case in cases:
        for state, data in case["states"].items():
            metrics = data["metrics"]
            statuses = [f"{QUANTITIES[key]} {disposition(metric)}" for key, metric in metrics.items()
                        if metric["status"] != "pass"]
            rows.append([case["case_id"], state, f"{metrics['base_tension_n']['value'] / 1000:.3f}",
                         number(metrics["base_tension_factor"]["value"]), number(metrics["inclination_deg"]["value"]),
                         ", ".join(statuses) or "pass"])
            for step in data["sensitivity"]:
                factor = step["base_tension_factor"]
                if factor["status"] == "violation":
                    minimum = case["criteria"]["base_tension_factor"]["limit"]
                    exceptions.append(
                        f"For {case['case_id']} in the {state} state, the {number(step['diameter_m'])} m can "
                        f"gives a base tension factor of {number(factor['value'])} "
                        f"(comparator {number(factor['comparator'])}), below the assumed minimum of {number(minimum)}."
                    )
    text += table(["Case", "Can", "Base tension (kN)", "Factor", "Inclination (deg)", "Nominal checks"], rows,
                  "Table A. A pass requires all five physical criteria and independent agreement for every listed quantity. "
                  "Tables 1a to 3a give the limits and comparator values.")
    for exception in exceptions:
        text += exception + "\n\n"
    text += """## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 0 | 2026-12-14 | Initial static worked configurations to show buoyancy, tension and jumper screening for SLOR and bundle towers. |
| 1 | 2026-12-14 | Stated the static simplifications and fixed base-tension decimals to make the limits and precision explicit. |

Table D. Report revision history.

## Criteria and inputs

"""
    rows = []
    for case in cases:
        for name, rule in case["criteria"].items():
            row = [QUANTITIES[name], f"{rule['relation']} {number(rule['limit'])}", rule["basis"]]
            if row not in rows:
                rows.append(row)
    text += table(["Criterion", "Limit", "Basis"], rows,
                  "Table B. The physical limits apply to both states. Each linked YAML supplies the value, unit, status and source of each numeric input.")
    rows = []
    for case in cases:
        t = values(case, "tower")
        rows.append([case["case_id"], t["riser_count"], t["line_weight_n_m"], t["current_speed_m_s"],
                     t["drag_diameter_m"], t["can_diameter_m"], t["can_height_m"], t["can_mass_kg"],
                     t["compartments"], t["jumper_weight_n_m"]])
    text += table(["Case", "Lines", "Weight per line (N/m)", "Current (m/s)", "Drag width (m)",
                   "Can diameter (m)", "Height (m)", "Dry mass (kg)", "Compartments", "Jumper (N/m)"],
                  rows, "Table C. Assumed loads and dimensions for the nominal configurations. Line and jumper weights include contents and displacement.")
    text += """## Static balance

Depth increases downwards. For water depth d and upright tower length L, the gooseneck at the can underside is at d − L. Can top depth is d − L − h for cylinder height h. The vertical, pin-connected can transfers its net lift through the gooseneck. With diameter D, structural mass m and f of N equal compartments flooded, displacement is V = πD²h/4. Archimedes uplift less structural and ballast weights gives U = g(ρV − m − ρVf/N). This idealisation assigns all gross volume to the compartments.

The jumper has span X, rise Z to the hang-off, arc length S and submerged weight w per metre. For scale a and vertex x₀ the elevation above the gooseneck is y(x) = a[cosh((x − x₀)/a) − cosh(x₀/a)]. Integrating the arc gives 2a sinh(X/2a) = √(S² − Z²). Bisection sets the scale in this closed form and x₀ = X/2 − a atanh(Z/S). The can carries H = wa towards the host and P = H sinh(x₀/a) downwards. The minimum of R(x) = a cosh²((x − x₀)/a) occurs at the vertex or the nearest endpoint.

For n identical lines of submerged weight p per metre, tower weight W = npL. The vertical effective tension at distance s below the can is T(s) = U − P − nps. The factor is T(L)/W. A bundle uses one equivalent drag width B and one equivalent jumper. Uniform current v towards the host gives total tower drag F = ρ Cᴅ B v² L/2. Can and jumper drag are omitted.

At inclination α from vertical, a horizontal load at distance r from the base has moment arm r cos α. A vertical load has arm r sin α. Distributed drag and weight act at L/2. Equating moments gives (HL + FL/2) cos α = [(U − P)L − WL/2] sin α. Thus tan α = (H + F/2)/(U − P − W/2). A nonpositive restoring coefficient leaves inclination unestablished. The screen holds span, rise and tension at the upright geometry. It does not iterate the tower displacement against the jumper load. The tower is a rigid straight column; its bending and the projection of drag onto the tilted axis are neglected.

## Independent comparisons and diameter steps

The [math-only comparator](../../../../scripts/riser_capability/free_standing_riser_comparator.py) uses the unflooded volume, sums individual line weights and reconstructs tension upwards from the base. It inverts X = 2a asinh(√(S² − Z²)/(2a)), finds P from the signed arc to the vertex and checks radius from the squared tension. The restoring moment coefficient is T(L)L + WL/2. Removing drag leaves HL as the sole overturning coefficient for the zero-current check.

The numerical criterion is absolute difference divided by max(1, absolute comparator) in the listed units, evaluated before rounding. The tolerance in each input is assumed for numerical agreement. A disagreement leaves the quantity unestablished. Each diameter step holds structural mass, height, compartment count and all line loads fixed. Percentage change is 100 × (stepped factor / nominal factor − 1) for the same ballast state. The sensitivity tables assess the factor alone.

"""
    for index, case in enumerate(cases, 1):
        text += case_section(case, figures[case["case_id"]], index)
    return text + """## What is not established

- Static simplifications retain the upright jumper geometry, one-way inclination and a rigid tower; bending, drag projection onto the tilted axis, and can and jumper drag are omitted.
- Dynamic response is not established without wave and host motion histories and a coupled dynamic model.
- VIV of the tower is not established without modal properties, current profiles and a vortex-induced vibration analysis.
- Can-tether fatigue is not established without local stress cycles, connection details and fatigue curves.
- Installation is not established without deployment load cases, handling limits and installation sequence analysis.

## Reproduce appendix

Run from the repository root. The check compares the JSON, this report and all three elevation files byte for byte without writing them.

```bash
PYTHONPATH=src uv run python scripts/riser_capability/build_free_standing_riser_worked_configurations.py
PYTHONPATH=src uv run python scripts/riser_capability/build_free_standing_riser_worked_configurations.py --check
PYTHONPATH=src uv run python -m pytest tests/subsea/riser/test_free_standing_riser.py tests/riser_capability/test_free_standing_riser_worked_configurations.py -q
PYTHONPATH=src uv run python scripts/enforcement/check-engineering-register.py docs/domains/risers/worked-configurations/free-standing-riser-worked-configurations.md
```

## Run-it-yourself prompt

> Rebuild the three generic riser cases and run the checks above. For the bundle with one flooded compartment, calculate the retained dry volume, base tension and factor by hand. Compare both diameter steps with the nominal factor and the input limit. Explain which evidence is still missing for dynamic response, VIV, fatigue and installation.
"""


def rounded(value):
    """Keep floating-point noise out of committed JSON, after the checks."""
    if isinstance(value, float):
        return float(format(value, ".11g")) if value else 0.0
    if isinstance(value, list):
        return [rounded(item) for item in value]
    if isinstance(value, dict):
        return {key: rounded(item) for key, item in value.items()}
    return value


def build_outputs():
    cases = []
    for name in CASES:
        document = yaml.safe_load((ROOT / INPUTS / f"{name}.yml").read_text(encoding="utf-8"))
        if document["case_id"] != name:
            raise ValueError(f"case_id must match {name}")
        cases.append(build_case(document))
    figures = {case["case_id"]: render_svg(case) for case in cases}
    return {
        OUTPUT / "free-standing-riser-results.json": json.dumps(
            {"tier": "SCREEN", "cases": rounded(cases)}, indent=2, allow_nan=False) + "\n",
        OUTPUT / "free-standing-riser-worked-configurations.md": render_report(cases, figures),
        **{OUTPUT / "figures" / f"{name}.svg": svg for name, svg in figures.items()},
    }


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true", help="compare all saved outputs without writing")
    raise SystemExit(write_or_check(build_outputs(), root=ROOT, check=parser.parse_args().check))
