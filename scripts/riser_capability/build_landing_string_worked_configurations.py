"""Static landing-string cases with explicit SI input provenance."""
import argparse
import json
from dataclasses import asdict
from pathlib import Path

import yaml

from digitalmodel.drilling_riser.landing_string import (
    LandingStringCase, Payload, Quantity, StringSection, analyse_landing_string, bore_stress,
)

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "docs/domains/risers/worked-configurations"


def cases():
    folder = ROOT / "examples/workflows/riser-worked-configurations"
    for depth in (1000, 2000, 3000):
        yield yaml.safe_load((folder / f"landing-string-{depth}m.yml").read_text(encoding="utf8"))


def evaluate(c):
    def q(key, unit):
        return Quantity(c[key], unit, c["status"], c["source"])

    section = StringSection("uniform", q("od_m", "m"), q("wall_m", "m"),
                            q("length_m", "m"), q("steel_kg_m3", "kg/m3"),
                            q("modulus_pa", "Pa"))
    case = LandingStringCase(
        (section,), Payload(q("payload_n", "N"), "effective"),
        q("inside_kg_m3", "kg/m3"), q("outside_kg_m3", "kg/m3"),
        q("surface_pa", "Pa"), q("overpull_n", "N"), q("gravity_m_s2", "m/s2"),
    )
    result = analyse_landing_string(case)
    s = result.sections[0]
    ends = []
    for depth, axial in [(0, s.axial_stress_top_pa), (c["length_m"], s.axial_stress_bottom_pa)]:
        head = depth*c["gravity_m_s2"]
        stress = bore_stress(c["od_m"], c["wall_m"], axial,
                             c["surface_pa"] + c["inside_kg_m3"]*head,
                             c["outside_kg_m3"]*head, c["yield_pa"], c["allowable_ratio"])
        ends.append(dict(depth_m=depth, **asdict(stress)))
    maximum = max(end["utilisation"] for end in ends)
    return dict(**asdict(result), ends=ends, wall_mm=1000*c["wall_m"],
                utilisation=maximum, margin=1-maximum, within_limit=maximum <= 1)


def schematic(depth):
    return f"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 450 215" width="450">
<title>Landing string, {depth} m</title>
<g fill="none" stroke="currentColor" stroke-width="2">
<path d="M60 40h90 M75 40v125h60V40 M100 175V15h10v160 M105 15V5"/>
<rect x="84" y="175" width="42" height="23"/>
<path d="M115 24h58 M135 78h38 M110 125h63 M126 187h47" stroke-width="1"/>
</g><g fill="currentColor" font-size="14" font-family="sans-serif">
<text x="185" y="29">Hook and overpull</text><text x="185" y="83">Marine riser</text>
<text x="185" y="130">{depth} m landing string</text>
<text x="185" y="192">Suspended payload in fluid</text></g></svg>"""


def build():
    results = []
    files = {}
    lines = ["# Landing string in a marine riser", "",
             "Compare the highest bore stress with the assumed limit of 0.67 times "
             "550 MPa, or 368.5 MPa. A negative margin means that limit is exceeded. "
             "Hook capacity and available travel are not established. The inputs in "
             "landing-string-*.yml are assumed, including both fluid densities.", "",
             "The hook carries the effective payload, overpull and submerged string. "
             "Add internal pressure thrust and subtract external thrust for wall force. "
             "Use the average wall force for axial elongation. The bore hoop and radial "
             "stresses enter von Mises with the axial stress. All three vary linearly "
             "in depth here, so the norm of their differences is largest at an end.", "",
             "The tests compare the hook with displaced volume, the stretch with a "
             "uniform hanging bar and the stress with a thick cylinder. The JSON "
             "records both end forces and stresses. Changes use the middle wall.", ""]
    for i, c in enumerate(cases(), 1):
        depth = c["length_m"]
        base = evaluate(c)
        name = f"figures/landing-string-{depth}m.svg"
        files[name] = schematic(depth)
        lines.extend([f"## {depth} m string", "", f"![Elevation]({name})", "",
                      "| Wall (mm) | Hook (kN) | Stretch (m) | Change (%) | Peak (MPa) | Ratio | Change (%) | Margin |",
                      "|---:|---:|---:|---:|---:|---:|---:|---:|"])
        trials = []
        for sign in (-1, 0, 1):
            row = evaluate(dict(c, wall_m=c["wall_m"] + sign*c["step_m"]))
            for key in ("axial_stretch_m", "utilisation"):
                row[key + "_pct"] = 100*(row[key]/base[key]-1)
            peak = max(e["von_mises_pa"] for e in row["ends"])
            lines.append("| {wall_mm:.3f} | {hook:.2f} | {axial_stretch_m:.4f} | "
                         "{axial_stretch_m_pct:+.2f} | {peak:.2f} | {utilisation:.4f} | "
                         "{utilisation_pct:+.2f} | {margin:+.4f} |".format(
                             **row, hook=row["hook_load_n"]/1000, peak=peak/1e6))
            trials.append(row)
        results.append(dict(inputs=c, trials=trials))
        lines.extend(["", f"Table {i}. Wall sensitivity at {depth} m. Margin equals one minus the stress ratio.", ""])
    lines.extend(["Pressure-driven Poisson strain, slip-crush, dynamic heave loads and "
                  "shear/seal operations in the BOP are not established.", "",
                  "## Reproduce", "", "```sh", "export PYTHONPATH=src",
                  "python scripts/riser_capability/build_landing_string_worked_configurations.py --check",
                  "python -m pytest tests/drilling_riser/test_landing_string.py tests/riser_capability/test_landing_string_worked_configurations.py -q",
                  "```", "", "## Run-it-yourself prompt", "",
                  "Increase the overpull by 10 kN. Rebuild without --check and compare "
                  "the hook change with the change in elastic stretch at each depth."])
    files["landing-string-results.json"] = json.dumps(results, indent=2, allow_nan=False)
    files["landing-string-worked-configurations.md"] = "\n".join(lines)
    return files


def main(argv=None):
    parser = argparse.ArgumentParser()
    parser.add_argument("--check", action="store_true")
    check = parser.parse_args(argv).check
    drift = []
    for name, text in build().items():
        path = OUT / name
        if check:
            if not path.exists() or path.read_text(encoding="utf8") != text + "\n":
                drift.append(name)
        else:
            path.write_text(text + "\n", encoding="utf8")
    if drift:
        print("Out of date", *drift)
    return int(bool(drift))


if __name__ == "__main__":
    raise SystemExit(main())
