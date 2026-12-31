"""Build three illustrative pinned TTR cases, with no design-code verdict."""
import argparse
import json
import math
from pathlib import Path

import yaml

from digitalmodel.subsea.riser.ttr_screening import STANDARD_GRAVITY, screen_ttr

ROOT = Path(__file__).resolve().parents[2]
INPUT = ROOT / "examples/workflows/riser-worked-configurations"
OUT = ROOT / "docs/domains/risers/worked-configurations"


def cases():
    for depth in (1000, 1500, 2000):
        yield yaml.safe_load((INPUT / f"ttr-{depth}m.yml").read_text(encoding="utf8"))


def end_stress(d, t, tension, pi, po):
    """Bore von Mises in Pa from Lame stresses and closed-end wall force."""
    a, b = d / 2 - t, d / 2
    if not 0 < a < b:
        raise ValueError("invalid cross section")
    area = math.pi * (b*b - a*a)
    axial = (tension + math.pi * (pi*a*a - po*b*b)) / area
    hoop = (pi*(a*a + b*b) - 2*po*b*b) / (b*b - a*a)
    radial = -pi
    return math.sqrt(((axial-hoop)**2 + (hoop-radial)**2 + (radial-axial)**2)/2)


def stretch_change(length, joint, area, joint_area, modulus, increment):
    if not 0 <= joint <= length or min(area, joint_area, modulus) <= 0:
        raise ValueError("invalid section or modulus")
    return increment / modulus * ((length-joint)/area + joint/joint_area)


def calculate(case):
    args = case.copy()
    for key in ("status", "source", "top_pressure_pa", "yield_pa", "allowable_ratio",
                "tension_change_n", "joint_length_m", "wall_step_m", "trial_factors"):
        del args[key]
    r = screen_ttr(**args)
    d, t, length = (case[k] for k in ("outer_diameter_m", "wall_thickness_m", "length_m"))
    area = math.pi * t * (d-t)
    change = stretch_change(length, case["joint_length_m"], area, area,
                            case["youngs_modulus_pa"], case["tension_change_n"])
    stroke = r.geometric_stroke_m + abs(change)
    pi = case["top_pressure_pa"]
    top = end_stress(d, t, r.top_tension_n, pi, 0)
    head = STANDARD_GRAVITY * length
    base = end_stress(d, t, r.base_tension_n, pi + head*case["contents_density_kg_m3"],
                      head*case["seawater_density_kg_m3"])
    ratio = max(top, base) / case["yield_pa"]
    margins = dict(factor=case["tension_factor"] - r.minimum_tension_factor,
                   base_N=r.base_tension_n, stroke_m=r.stroke_capacity_m - stroke,
                   stress_ratio=case["allowable_ratio"] - ratio)
    return dict(length_m=length, wall_mm=round(t*1000, 6), factor=case["tension_factor"],
                top_N=r.top_tension_n, base_N=r.base_tension_n, weight_N_m=r.submerged_weight_n_per_m,
                geometry_m=r.geometric_stroke_m, stretch_m=change, stroke_m=stroke,
                top_vm_MPa=top/1e6, base_vm_MPa=base/1e6, stress_ratio=ratio,
                lower_rad=round(float(r.response.angle_lower_rad), 9),
                upper_rad=round(float(r.response.angle_upper_rad), 9),
                margins=margins, criterion_met=all(v >= 0 for v in margins.values()))


def study(case):
    base = calculate(case)
    trials = []
    for tf in case["trial_factors"]:
        for step in (-1, 0, 1):
            wall = case["wall_thickness_m"] + step * case["wall_step_m"]
            r = calculate(dict(case, tension_factor=tf, wall_thickness_m=wall))
            r["change_pct"] = {k: 100*(r[k]/base[k]-1) for k in
                               ("top_N", "base_N", "stroke_m", "stress_ratio")}
            trials.append(r)
    return {"inputs": case, "base": base, "trials": trials}


def drawing(length, offset):
    return f"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 460 210" width="460">
<title>{length} m pinned casing, offset exaggerated</title>
<g stroke="currentColor" fill="none" stroke-width="2">
<path d="M105 20h95l-12 16h-71z M150 36L90 182 M50 188h80"/>
<path d="M90 182V36H150" stroke-dasharray="4 4"/>
<circle cx="90" cy="182" r="5"/><circle cx="150" cy="36" r="5"/>
<path d="M38 104h55l-8 -5m8 5l-8 5"/></g>
<g fill="currentColor" font-size="13" font-family="sans-serif">
<text x="215" y="31">Top offset {offset} m</text>
<text x="144" y="108">Casing length {length} m</text>
<text x="145" y="186">Pinned wellhead</text><text x="14" y="94">Drag</text></g>
</svg>"""


def report(rows):
    lines = ["# Top-tensioned casing under offset", "",
             "The 1.2 tension factor falls below the assumed minimum of 1.25 at every depth. "
             "Read each remaining check separately. The JSON contains full precision margins.",
             "", "All inputs are assumed in the three ttr-*.yml examples. "
             "The screen requires positive base tension, stroke at most 0.5 m and "
             "end stress divided by 450 MPa at most 0.67. These are illustrative limits. "
             "API STD 2RD compliance is not established.", "",
             "Steel and fluid weight less displaced seawater gives w. Tension rises "
             "from top tension minus wL at the wellhead to the specified factor times wL "
             "at the surface. The pinned variable-tension solver supplies end slopes. "
             "No rotation limit was supplied. The figures exaggerate offset.", "",
             "Stroke budgets the chord increase plus the magnitude of the elastic change "
             "for a prescribed 100 kN tension increment at fixed pressure. The bottom 5 m "
             "joint has the same section as the casing. No clamp stiffness is modelled. "
             "The closed-end wall force includes internal and external pressure thrust. "
             "Hydrostatic gradients use the case densities and standard gravity. "
             "The bore stress includes radial stress. The inner string adds weight only.", ""]
    for i, row in enumerate(rows, 1):
        c, r = row["inputs"], row["base"]
        length = c["length_m"]
        lines.extend([f"## {length} m casing", "",
                      f"![Pinned casing at {length} m](figures/ttr-{length}m.svg)", "",
                      f"At the base choice the top and lower bore stresses are {r['top_vm_MPa']:.2f} "
                      f"and {r['base_vm_MPa']:.2f} MPa. End slopes from bottom to top are "
                      f"{r['lower_rad']:.5f} and {r['upper_rad']:.5f} rad. "
                      f"Chord and elastic contributions are {r['geometry_m']:.4f} and "
                      f"{r['stretch_m']:.4f} m.", "",
                      "| Factor | Wall (mm) | Top (kN) | Base (kN) | Stroke (m) | Stress ratio | Change (%) | Missed limits |",
                      "|---:|---:|---:|---:|---:|---:|---:|---|"])
        for trial in row["trials"]:
            failed = ", ".join(k for k, v in trial["margins"].items() if v < 0) or "None"
            lines.append("| {factor:.1f} | {wall_mm:.3f} | {top:.1f} | {bottom:.1f} | "
                         "{stroke_m:.4f} | {stress_ratio:.4f} | {delta:+.2f} | {failed} |".format(
                             **trial, top=trial["top_N"]/1000, bottom=trial["base_N"]/1000,
                             delta=trial["change_pct"]["stress_ratio"], failed=failed))
        lines.extend(["", f"Table {i}. Stress ratio change relative to factor 1.4 and "
                      f"{r['wall_mm']:.3f} mm wall at {length} m.", ""])
    lines.extend(["Dynamic tensioner response, keel-joint contact, clamped joint bending, "
                  "VIV and fatigue are not established. Limit comparisons in the tests "
                  "check the uniform beam only. The variable-tension slopes have no "
                  "independent case-specific reference.", "", "## Reproduce", "",
                  "```sh", "export PYTHONPATH=src",
                  "python scripts/riser_capability/build_ttr_worked_configurations.py --check",
                  "python -m pytest tests/subsea/riser/test_ttr_screening.py tests/riser_capability/test_ttr_worked_configurations.py -q",
                  "```", "", "## Run-it-yourself prompt", "",
                  "Change the tension increment in one case. Rebuild without --check and "
                  "explain which stroke margins change and why the final stresses stay fixed."])
    return "\n".join(lines)


def main(argv=None):
    parser = argparse.ArgumentParser()
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args(argv)
    rows = [study(case) for case in cases()]
    outputs = {"ttr-results.json": json.dumps(rows, indent=2, allow_nan=False),
               "ttr-worked-configurations.md": report(rows)}
    for row in rows:
        case = row["inputs"]
        length = case["length_m"]
        outputs[f"figures/ttr-{length}m.svg"] = drawing(length, case["top_offset_m"])
    drift = []
    for name, text in outputs.items():
        path = OUT / name
        if args.check:
            if not path.exists() or path.read_text(encoding="utf8") != text + "\n":
                drift.append(name)
        else:
            path.write_text(text + "\n", encoding="utf8")
    if drift:
        print("Out of date", *drift)
    return int(bool(drift))


if __name__ == "__main__":
    raise SystemExit(main())
