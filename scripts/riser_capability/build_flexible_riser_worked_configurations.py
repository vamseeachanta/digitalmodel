"""Build planar flexible-riser examples and check saved outputs."""
import argparse
import importlib.util
import json
import math
from pathlib import Path

import yaml

from digitalmodel.subsea.flexible_pipes.static_configuration import (
    INPUT_UNITS, free_hanging_configuration, supported_shape,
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


def case(c, scale):
    w = c["gravity_m_s2"] * (c["empty_kg_m"] + math.pi/4 * (
        c["contents_kg_m3"]*c["id_m"]**2 - c["seawater_kg_m3"]*c["od_m"]**2))
    depth = c["depth_m"]
    if c["form"] == "free":
        values = dict(water_depth_m=depth, submerged_weight_n_m=w,
                      hangoff_angle_deg=c["angle_deg"], grounded_length_m=c["grounded_m"],
                      bending_stiffness_n_m2=c["ei_nm2"], operating_mbr_m=c["operating_mbr_m"],
                      allowable_top_tension_n=c["allowable_n"])
        free = free_hanging_configuration({
            k: dict(value=v, unit=INPUT_UNITS[k], source=c["source"], status=c["status"])
            for k, v in values.items()})
        points = [(x, depth+z) for _, x, z in free["shape"]]
        r = dict(top_n=free["top_tension_n"], touchdown_n=free["touchdown_tension_n"],
                 radius_m=free["minimum_bend_radius_m"], points=points, location="touchdown")
    elif c["form"] == "wave":
        r = supported_shape(depth, w, horizontal_n=c["horizontal_n"], lower_m=c["lower_m"],
                            uplift_n_m=c["uplift_n_m"], buoyed_m=c["buoyed_m"]*scale)
    else:
        r = supported_shape(depth, w, arch_x_m=c["arch_x_m"], arch_z_m=c["arch_z_m"]*scale,
                            upper_fraction=c["upper_fraction"])
    r.update(scale=scale, weight_n_m=w, top_layer_m=math.sqrt(c["ei_nm2"]/r["top_n"]),
             bottom_layer_m=math.sqrt(c["ei_nm2"]/r["touchdown_n"]),
             radius_margin_m=r["radius_m"]-c["operating_mbr_m"],
             tension_margin_n=c["allowable_n"]-r["top_n"])
    if "sag_m" in r:
        r.update(sag_margin_m=r["sag_m"]-c["min_sag_m"],
                 hog_margin_m=depth-r["hog_m"]-c["min_hog_clearance_m"])
    return r


def drawing(r, depth):
    width = max(x for x, _ in r["points"])
    pts = " ".join(f"{24+340*x/width:.2f},{260-230*z/depth:.2f}" for x, z in r["points"])
    return f"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 410 295" width="410">
<title>Static cable profile at {depth} m, axes scaled separately</title>
<path d="M10 30H400 M10 260H400" stroke="currentColor" stroke-dasharray="5 4"/>
<polyline points="{pts}" stroke="currentColor" stroke-width="2" fill="none"/>
<g fill="currentColor" font-size="14" font-family="sans-serif"><text x="12" y="19">Surface</text>
<text x="12" y="281">Seabed at {depth} m</text></g></svg>"""


def build():
    records, outputs = [], {}
    lines = ["# Static flexible riser profiles", "",
             "Check the cable radius against 6 m and top tension against 1200 kN. "
             "For supported configurations require 25 m below the sag and 30 m above the crest. "
             "All limits and product inputs in flexible-*.yml are assumed. API 17J and API RP 17B "
             "identify the method family only. Storage MBR is recorded separately.", "",
             "Integrate the inextensible cable from horizontal touchdown. The wave cases "
             "vary buoyed length at fixed horizontal tension and lower length. The arch cases "
             "vary elevation at fixed horizontal position and upper horizontal force fraction. "
             "These are separate installations with different suspended lengths. "
             "The arch transmits equal tension, with the support balancing both tangent forces. "
             "Its contact radius is not established, so the reported minimum excludes contact.", ""]
    for i, name in enumerate(("free", "wave", "arch"), 1):
        path = ROOT / f"examples/workflows/riser-worked-configurations/flexible-{name}.yml"
        c = yaml.safe_load(path.read_text(encoding="utf8"))
        base = case(c, 1)
        figure = f"figures/flexible-{name}.svg"
        outputs[figure] = drawing(base, c["depth_m"])
        lines.extend([f"## {dict(free='Free hanging', wave='Lazy wave', arch='Lazy S')[name]}", "",
                      f"![Elevation with independent axis scales]({figure})", "",
                      "| Scale | Top kN | Change % | Touchdown kN | Crest kN | Radius m | Sag m | Above crest m |",
                      "|---:|---:|---:|---:|---:|---:|---:|---:|"])
        trials = []
        for scale in ([1] if name == "free" else [0.9, 1, 1.1]):
            row = case(c, scale)
            row.pop("points")
            row["change_pct"] = {k: 100*(row[k]/base[k]-1) for k in
                                 ("top_n", "radius_m", "touchdown_n", "sag_m", "hog_m") if k in row}
            trials.append(row)
            support = (f"{row['support_tension_n']/1000:.2f} | {row['radius_m']:.2f} | "
                       f"{row['sag_m']:.2f} | {c['depth_m']-row['hog_m']:.2f}" if name != "free"
                       else f"n/a | {row['radius_m']:.2f} | n/a | n/a")
            lines.append(f"| {scale} | {row['top_n']/1000:.2f} | {row['change_pct']['top_n']:+.2f} | "
                         f"{row['touchdown_n']/1000:.2f} | {support} |")
        records.append(dict(inputs=c, trials=_round_values(trials)))
        lines.extend(["", f"Table {i}. Top tension change from scale 1. Base minimum at {base['location']}.", "",
                      f"Bending is neglected. The base boundary lengths sqrt(EI/T) are "
                      f"{base['top_layer_m']:.3f} m at the top and {base['bottom_layer_m']:.3f} m at touchdown.", ""])
    lines.extend(["Dynamic curvature at the hang-off, bend-stiffener sizing, armour stresses and fatigue "
                  "are not established. See bend_stiffener.py and design_checks_17J.py for separate checks.", "",
                  "## Reproduce", "", "```sh", "export PYTHONPATH=src",
                  "python scripts/riser_capability/build_flexible_riser_worked_configurations.py --check",
                  "python -m pytest tests/subsea/flexible_pipes/test_static_configuration.py tests/riser_capability/test_flexible_riser_worked_configurations.py -q",
                  "```", "", "## Run-it-yourself prompt", "",
                  "Change the net uplift per metre. Rebuild without --check and compare the sag clearance margins."])
    outputs["flexible-results.json"] = json.dumps(records, indent=2, allow_nan=False)
    outputs["flexible-worked-configurations.md"] = "\n".join(lines)
    return outputs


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
            path.write_text(text + "\n", encoding="utf8", newline="\n")
    if drift:
        print("Out of date", *drift)
    return int(bool(drift))


if __name__ == "__main__":
    raise SystemExit(main())
