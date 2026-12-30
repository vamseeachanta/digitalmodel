"""Build the static TTR current and tension lookup from the worked examples."""

import argparse
import csv
import gzip
import hashlib
import io
import json
import math
import sys
import time
from decimal import Decimal, InvalidOperation
from itertools import product
from pathlib import Path

import yaml
from jsonschema import Draft202012Validator

if __name__ == "__main__":
    sys.path.insert(0, str(Path(__file__).resolve().parents[2]))
    sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "src"))

from digitalmodel.common.validate import finite
from digitalmodel.drilling_riser.riser_response import SMALL_ANGLE_LIMIT_DEG
from digitalmodel.subsea.riser.ttr_screening import screen_ttr
from scripts.riser_capability.build_ttr_worked_configurations import cases

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "data/ttr_static"


def current_sweep(inputs, study):
    """Bracket the first absolute end-slope crossings, then solve every sample.

    For fixed tension the beam is linear in load, hence each signed slope is
    a + b U². Search both signs at both ends, including a reversal at the top.
    """
    rotation_limit = finite("rotation_limit_deg", study["rotation_limit_deg"])
    drag = (0.5 * inputs["seawater_density_kg_m3"] * study["drag_coefficient"]
            * inputs["outer_diameter_m"])

    def solve(speed):
        return screen_ttr(**inputs, current_load_n_per_m=drag * speed**2)

    def angles(result):
        return result.response.angle_lower_deg, result.response.angle_upper_deg

    speeds = set(study["currents_m_s"])
    step = study["crossing_step_m_s"]
    zero, unit = angles(solve(0)), angles(solve(1))
    for limit in (rotation_limit, SMALL_ANGLE_LIMIT_DEG):
        if max(map(abs, zero)) >= limit:
            continue
        crossings = [
            math.sqrt((math.copysign(limit, b - a) - a) / (b - a))
            for a, b in zip(zero, unit) if b != a
        ]
        if crossings and min(crossings) < max(speeds):
            index = math.floor(min(crossings) / step)
            speeds.update(round(i * step, 9) for i in (index, index + 1))

    for speed in sorted(speeds):
        result = solve(speed)
        lower, upper = angles(result)
        margin = rotation_limit - max(abs(lower), abs(upper))
        low = not result.tension_factor_within_criterion
        if result.response.small_angle_exceeded:
            status = "outside_model"
        elif margin < 0:
            status = "both" if low else "rotation"
        else:
            status = "low_tension" if low else "within"
        yield dict(
            current_m_s=speed,
            top_tension_n=round(result.top_tension_n, 3),
            base_tension_n=round(result.base_tension_n, 3),
            lower_deg=round(lower, 7),
            upper_deg=round(upper, 7),
            factor_margin=round(result.tension_factor - result.minimum_tension_factor, 6),
            rotation_margin_deg=round(margin, 7),
            status=status,
        )


def rows(study):
    examples = list(cases())
    for site, section, step, density, factor in product(
        examples, examples, (-1, 0, 1), study["contents_kg_m3"], study["tension_factors"]
    ):
        inputs = {key: site[key] for key in (
            "length_m", "top_offset_m", "inner_strings", "youngs_modulus_pa",
            "seawater_density_kg_m3", "steel_density_kg_m3", "minimum_tension_factor",
            "stroke_capacity_m",
        )}
        diameter = section["outer_diameter_m"]
        wall = section["wall_thickness_m"] + step * section["wall_step_m"]
        inputs.update(outer_diameter_m=diameter, wall_thickness_m=wall,
                      contents_density_kg_m3=density, tension_factor=factor)
        for result in current_sweep(inputs, study):
            yield dict(
                water_depth_m=site["length_m"], od_mm=round(diameter * 1000, 3),
                wall_mm=round(wall * 1000, 3), contents_kg_m3=density,
                tension_factor=factor, **result, source_id=f"ttr-{section['length_m']}m",
            )


def limit_plot(table):
    """Draw only the last sampled speeds within each angle bound."""
    sample = [r for r in table if (r["water_depth_m"], r["od_mm"], r["wall_mm"],
                                  r["contents_kg_m3"]) == (1500, 298.45, 22, 850)]
    factors = sorted({r["tension_factor"] for r in sample})

    def x(factor):
        return round(80 + 1120 * (factor - 1.1))

    def y(speed):
        return round(306 - 176 * speed, 2)

    svg = ['<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 840 370" '
           'font-family="sans-serif" font-size="14" fill="#17354a">',
           '<title>Current at the rotation limits of the 1500 m example</title>',
           '<rect width="840" height="370" fill="white"/>',
           '<text x="22" y="24" font-weight="bold">Uniform current (m/s)</text>',
           f'<rect x="80" y="42" width="{x(1.25)-80}" height="264" fill="#f4e9e0"/>']
    for i in range(7):
        height = y(i / 4)
        svg += [f'<path d="M80 {height}H640" stroke="#d5dfe6"/>',
                f'<text x="66" y="{height+5}" text-anchor="end">{i/4:.2f}</text>']
    for factor in (1.1, 1.2, 1.25, 1.3, 1.4, 1.5, 1.6):
        svg.append(f'<text x="{x(factor)}" y="328" text-anchor="middle">{factor}</text>')
    svg += ['<text x="360" y="355" text-anchor="middle">Top tension / submerged weight</text>',
            f'<path d="M{x(1.25)} 42V306" stroke="#98501e" stroke-dasharray="5 4"/>',
            '<text x="164" y="68" text-anchor="middle" fill="#85421b">Below 1.25</text>']
    for key, color, label in (("rotation", "#007369", "5° study limit"),
                              ("model", "#964011", "10° model limit")):
        points = []
        for factor in factors:
            selected = [r for r in sample if r["tension_factor"] == factor]
            limit = max(r["current_m_s"] for r in selected if (
                r["rotation_margin_deg"] >= 0 if key == "rotation"
                else r["status"] != "outside_model"))
            points.append((x(factor), y(limit)))
        coords = " ".join(f"{a},{b}" for a, b in points)
        svg.append(f'<polyline points="{coords}" stroke="{color}" stroke-width="2.5" fill="none"/>')
        for a, b in points:
            if a == x(1.4):
                speed = (306 - b) / 176
                svg.append(f'<text x="{a-6}" y="{b-10}" text-anchor="end" fill="{color}">{speed:.3f}</text>')
            svg.append(f'<circle cx="{a}" cy="{b}" r="4" fill="{color}"/>')
        svg.append(f'<text x="658" y="{points[-1][1]+5}" fill="{color}">{label}</text>')
    return "\n".join(svg + ["</svg>", ""])


def verified_csv(data, manifest):
    if hashlib.sha256(data).hexdigest() != manifest["csv_sha256"]:
        raise ValueError("CSV differs from the revision in sources.yml")
    return data


def lookup(values):
    """Exact decimal key in CSV units. Never return out-of-model predictions."""
    try:
        key = tuple(map(Decimal, values))
    except InvalidOperation as exc:
        raise ValueError("Expected six decimal numbers") from exc
    if len(key) != 6 or not all(n.is_finite() for n in key):
        raise ValueError("Expected six finite decimal numbers")
    manifest = yaml.safe_load((OUT / "sources.yml").read_text())
    data = verified_csv(gzip.decompress((OUT / "results.csv.gz").read_bytes()), manifest)
    with io.StringIO(data.decode()) as stream:
        for row in csv.DictReader(stream):
            if tuple(map(Decimal, list(row.values())[:6])) == key:
                if row["status"] == "outside_model":
                    raise ValueError("Outside the 10 degree model limit")
                return {k: v if k in ("source_id", "status") else json.loads(v)
                        for k, v in row.items()}
    raise ValueError("No exact sample in ttr_static revision 1")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--check", action="store_true", help="compare without writing")
    mode.add_argument("--lookup", nargs=6, metavar=("DEPTH_M", "OD_MM", "WALL_MM",
                                                  "RHO_KG_M3", "FACTOR", "SPEED_M_S"))
    args = parser.parse_args()
    if args.lookup:
        try:
            print(json.dumps(lookup(args.lookup)))
        except ValueError as exc:
            parser.error(str(exc))
        return
    start = time.perf_counter()
    manifest = yaml.safe_load((OUT / "sources.yml").read_text())
    table = list(rows(manifest["study"]))
    buf = io.StringIO()
    writer = csv.DictWriter(buf, fieldnames=table[0], lineterminator="\n")
    writer.writeheader()
    writer.writerows(table)
    data = verified_csv(buf.getvalue().encode(), manifest)
    plot = limit_plot(table).encode()
    path, chart = OUT / "results.csv.gz", OUT / "limits.svg"
    if args.check:
        schema = json.loads((OUT / "schema.json").read_text())
        validator = Draft202012Validator(schema)
        for row in table:
            validator.validate(row)
        for entry in manifest["sources"].values():
            if hashlib.sha256((ROOT / entry["path"]).read_bytes()).hexdigest() != entry["sha256"]:
                raise SystemExit(f"Source changed: {entry['path']}")
        if gzip.decompress(path.read_bytes()) != data or chart.read_bytes() != plot:
            raise SystemExit("TTR results or plot differ. Rebuild with build_ttr_static.py")
    else:
        path.write_bytes(gzip.compress(data, compresslevel=9, mtime=0))
        chart.write_bytes(plot)
    print(f"{len(table)} rows, {path.stat().st_size / 1e6:.6f} MB, "
          f"{time.perf_counter() - start:.2f} s")


if __name__ == "__main__":
    main()
