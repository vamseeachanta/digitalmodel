"""Static equilibrium with prescribed SCR departure and fixed jumper length."""
import argparse
import importlib.util
import json
import math
from dataclasses import asdict, replace
from pathlib import Path

from scipy.optimize import brentq
import yaml

from digitalmodel.subsea.riser.buoyancy_supported_riser import (
    jumper_load, scr_load, tether_reaction,
)

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "docs/domains/risers/worked-configurations"


def _round_values(value):
    """Six significant figures, so the saved JSON matches on every platform (issue #5482)."""
    path = Path(__file__).with_name("build_scr_slwr_worked_configurations.py")
    spec = importlib.util.spec_from_file_location("scr_worked_builder", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module.round_values(value)


def cases():
    folder = ROOT / "examples/workflows/riser-worked-configurations"
    for depth in (1500, 2000, 2200):
        yield yaml.safe_load((folder / f"bsr-{depth}m.yml").read_text(encoding="utf8"))


def solve(c, removed, factor):
    length = c["depth_m"] - c["buoy_depth_m"]
    uplift = c["uplift_n"] * factor

    def forces(x):
        h = math.sqrt(length**2-x*x)
        scr, tension = scr_load(h, c["scr_weight_n_m"], c["departure_deg"])
        jumper, radius = jumper_load(c["host_x_m"]-x, c["depth_m"]-h,
                                     c["jumper_length_m"], c["jumper_weight_n_m"])
        loads = [replace(scr, name=f"scr{i}") for i in range(c["riser_count"]-removed)]
        loads.extend(replace(jumper, name=f"jumper{i}") for i in range(c["jumper_count"]))
        return tether_reaction(uplift, loads), tension, radius

    def residual(x):
        r, _, _ = forces(x)
        return r.sum_fx_n - (uplift+r.sum_fz_n)*x/math.sqrt(length**2-x*x)

    # Find a sign change from the vertical position without crossing a taut jumper.
    direction = math.copysign(1, residual(0))
    bound = min(length, c["host_x_m"])
    for i in range(1, 100):
        trial = direction*bound*i/100
        if direction*residual(trial) <= 0:
            break
    else:
        raise ValueError("no equilibrium bracket in the suspended span")
    x = brentq(residual, *sorted((0, trial)))
    r, scr, radius = forces(x)
    if r.slack or abs(residual(x)) > 1e-9*uplift:
        raise ValueError("no taut closed equilibrium")
    margins = dict(tension_ratio=r.tension_ratio-c["min_ratio"],
                   angle_deg=c["max_angle_deg"]-r.inclination_deg,
                   scr_n=c["allowable_scr_n"]-scr, radius_m=radius-c["min_radius_m"])
    return dict(**asdict(r), offset_m=x, scr_n=scr, radius_m=radius, removed=removed,
                uplift_factor=factor, scr_ratio=scr/c["allowable_scr_n"], margins=margins)


def drawing(c, row):
    length = c["depth_m"] - c["buoy_depth_m"]
    x = round(190 + row["offset_m"], 2)
    return f"""<svg xmlns="http://www.w3.org/2000/svg" width="450" height="300" viewBox="0 0 450 300">
<title>Buoy and tether at {c['depth_m']} m, schematic only</title>
<g stroke="currentColor" fill="none" stroke-width="2">
<path d="M10 30H430 M10 266H430 M{x:.2f} 86L190 266 M{x:.2f} 75Q105 266 20 266 M{x:.2f} 75Q280 190 380 30"/>
<rect x="{x-20:.2f}" y="65" width="40" height="21"/><rect x="350" y="12" width="60" height="18"/>
</g><g fill="currentColor" font-size="14" font-family="sans-serif">
<text x="15" y="57">Buoy {c['buoy_depth_m']} m below surface</text>
<text x="30" y="173">{c['riser_count']} SCRs</text><text x="296" y="144">{c['jumper_count']} jumpers</text>
<text x="202" y="219">{length} m tether</text><text x="148" y="288">Foundation</text></g></svg>"""


def build():
    rows, files = [], {}
    lines = ["# Subsurface buoy equilibrium", "",
             "The tether must remain taut with tension at least 35% of uplift and inclination "
             "at most 5 degrees. Compare each SCR with 1250 kN and each jumper radius with "
             "10 m. All values in bsr-*.yml are assumed. Negative margins in the JSON identify "
             "missed criteria. The SCR check covers axial tension only.", "",
             "The inextensible tether rotates about its foundation. Positive offset is toward "
             "the host. Touchdown moves to preserve SCR departure. The jumper length stays fixed. "
             "Removing one SCR leaves all jumpers connected. The horizontal residual uses the "
             "vertical reaction times the tether slope. Tests independently resolve both axes "
             "and compare catenary forces with the weight times elevation change.", ""]
    for i, c in enumerate(cases(), 1):
        depth = c["depth_m"]
        name = f"figures/bsr-{depth}m.svg"
        files[name] = drawing(c, solve(c, 0, 1))
        trials = []
        lines.extend([f"## {depth} m water depth", "", f"![Schematic, not to scale]({name})", "",
                      "| Removed | Uplift factor | Offset m | Tether kN | Change % | Tilt deg | Change % | T/U | SCR ratio | Radius m | Missed limits |",
                      "|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---|"])
        for removed in (0, 1):
            base = solve(c, removed, 1)
            for factor in c["uplift_factors"]:
                r = solve(c, removed, factor)
                for key in ("tension_n", "inclination_deg"):
                    r[key+"_pct"] = 100*(r[key]/base[key]-1) if base[key] else None
                missed = ", ".join(k for k, v in r["margins"].items() if v < 0) or "None"
                lines.append("| {removed} | {uplift_factor} | {offset_m:.2f} | {kn:.2f} | "
                             "{tension_n_pct:+.2f} | {inclination_deg:.3f} | {inclination_deg_pct:+.2f} | "
                             "{tension_ratio:.3f} | {scr_ratio:.3f} | {radius_m:.2f} | {missed} |".format(
                                 **r, kn=r["tension_n"]/1000, missed=missed))
                # Relative closure is solver noise. Twelve decimals keep a real misclosure visible.
                r["closure_residual"] = round(r["closure_residual"], 12)
                trials.append(r)
        lines.extend(["", f"Table {i}. Changes relative to nominal uplift for the same SCR count.", ""])
        rows.append(dict(inputs=c, trials=_round_values(trials)))
    lines.extend(["Dynamic response, tether fatigue and installation sequence loads are not established.",
                  "", "## Reproduce", "", "```sh", "export PYTHONPATH=src",
                  "python scripts/riser_capability/build_bsr_worked_configurations.py --check",
                  "python -m pytest tests/subsea/riser/test_buoyancy_supported_riser.py tests/riser_capability/test_bsr_worked_configurations.py -q",
                  "```", "", "## Run-it-yourself prompt", "",
                  "Vary the host offset and rebuild without --check. Trace the change in jumper "
                  "radius and compare intact and one-riser-removed tether inclinations."])
    files["bsr-results.json"] = json.dumps(rows, indent=2, allow_nan=False)
    files["bsr-worked-configurations.md"] = "\n".join(lines)
    return files


def main(argv=None):
    parser = argparse.ArgumentParser()
    parser.add_argument("--check", action="store_true")
    check = parser.parse_args(argv).check
    drift = []
    for name, text in build().items():
        path = OUT / name
        if check:
            if not path.exists() or path.read_text(encoding="utf8") != text+"\n":
                drift.append(name)
        else:
            path.write_text(text+"\n", encoding="utf8", newline="\n")
    if drift:
        print("Out of date", *drift)
    return int(bool(drift))


if __name__ == "__main__":
    raise SystemExit(main())
