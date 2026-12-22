"""Regenerate the "Environmental loads as pressure" page: tables, figures and HTML edition.

``python -m digitalmodel.wind.pressure_report --write`` rewrites the generated blocks of
``docs/domains/wind/loads-as-pressure.md``, its figures and its HTML edition.
"""
from __future__ import annotations

import argparse
import hashlib
from pathlib import Path

import yaml

from digitalmodel.reporting.provenance import Provenance, provenance_block
from digitalmodel.wind.benchmark_report import render
from digitalmodel.wind.mooring import KNOT
from digitalmodel.wind.mooring_codes import MISSING, load_methods
from digitalmodel.wind.mooring_html import render_html
from digitalmodel.wind.mooring_report import _aligned
from digitalmodel.wind.pressure_chain import (
    COMMON_AIR, Barge, Dolphin, Ship, _froya, chain_summary, current_rows, current_spread, equal_pressure_speed,
    froya_height_factor,
    ship_parts, ufc_chi, ufc_cyc, ufc_height_factor, ufc_transverse_current, ufc_wind_shape, wind_force_matrix,
    wind_models, wind_pressure_rows, wind_spread,
)
from digitalmodel.wind import pressure_figures as pf
from digitalmodel.wind.sources import REGISTER_PATH, load_register

DOCS = Path("docs/domains/wind")
PAGE = DOCS / "loads-as-pressure.md"
CODES_PATH = Path(__file__).with_name("data") / "pressure_chain_codes.yml"
EVIDENCE = {"public": "read in the public copy, 22 December 2026",
            "records": "from the mooring method records or confirmed register entries"}
WIND_FIELDS = ("wind_speed", "height", "air", "wind_coefficient", "direction")
CURRENT_FIELDS = ("current_speed", "water", "current_coefficient")
KINDS = {"Averaging period and gust ratio (steady codes)": "speed",
         "Averaging, hourly mean to the largest steady": "speed",
         "Area: laden or ballast windage": "area", "Coefficient model": "coefficient", "Height treatment": "height",
         "Air density": "density", "Direction, beam sector": "direction",
         "Coefficient: underkeel clearance (deep water to T/d)": "coefficient", "Area: laden or ballast draft": "area",
         "Coefficient: exponent K": "coefficient", "Speed profile over the draft": "height",
         "Water density": "density"}

#: UFC 4-159-03 (12 March 2020) worked example, Table 4-6, p73, with the FFG-7 data of Figure 4-11, p74.
FFG7 = dict(waterline_length=124.36, beam=11.58, draft=4.389, volume=3555.7, midship_coefficient=0.78, speed=1.5,
            printed_chi=14.89, printed_c0=0.8489,
            rows=((0.096, 45.7, 547.0), (0.288, 15.2, 658.0), (0.576, 7.6, 1028.0), (0.72, 6.1, 1303.0),
                  (0.96, 4.6, 1899.0)))
#: UFC worked example for Cyw (destroyer), p59-60: hs, hh, As, Ay and the printed height part.
DESTROYER = dict(superstructure_height=23.9, hull_height=6.43, superstructure_area=1203.0, total_area=2239.0,
                 printed=0.940)
#: UFC Figure 4-4, p59: tabulated shape function.
FIG_4_4 = ((5, 0.069), (30, 0.500), (45, 0.782), (60, 0.957), (75, 1.003), (90, 1.000))


def load_codes(path: Path = CODES_PATH) -> dict:
    """Return the per-code chain records after checking them."""
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    seen = set()
    for record in data["codes"]:
        if record["code"] in seen:
            raise ValueError(f"{record['code']}: listed twice")
        seen.add(record["code"])
        if record["evidence"] not in EVIDENCE:
            raise ValueError(f"{record['code']}: unknown evidence")
        for key in data["fields"]:
            text, clause = record[key]["text"], record[key]["clause"]
            if not text.strip():
                raise ValueError(f"{record['code']}.{key}: empty; write {MISSING!r}")
            if text == MISSING and clause:
                raise ValueError(f"{record['code']}.{key}: a clause is cited for a missing statement")
            if text != MISSING and not clause:
                raise ValueError(f"{record['code']}.{key}: a statement needs its clause and page")
    return data


def _area(a):
    return f"{a:.0f}" if a >= 100 else f"{a:.1f}"


def _cell(entry):
    return entry["text"] + (f" ({entry['clause']})" if entry["clause"] else "")


def code_table(data, keys):
    head = ["Code", *[data["fields"][k] for k in keys]]
    rows = [[r["code"], *[_cell(r[k]) for k in keys]] for r in data["codes"]]
    return "\n".join("| " + " | ".join(row) + " |" for row in [head, ["---"] * len(head), *rows])


def evidence_table(data):
    rows = [[r["code"], str(r["edition"]), EVIDENCE[r["evidence"]],
             str(sum(1 for k in data["fields"] if r[k]["text"] != MISSING)) + f" of {len(data['fields'])}"]
            for r in data["codes"]]
    return _aligned(["Code", "Edition", "How it is known", "Fields established"], rows, {3})


def pressure_table(rows):
    return _aligned(["Code", "Period", "Speed at 10 m (m/s)", "Air density (kg/m3)", "Density from",
                     "q at 10 m (Pa)", "q at 1.225 kg/m3 (Pa)", "Speed basis"],
                    [[r["code"], r["period"], f'{r["U10_m_s"]:.3f}', f'{r["rho"]:g}', r["rho_source"],
                      f'{r["q10_Pa"]:.1f}', f'{r["q10_common_Pa"]:.1f}', r["clause"]] for r in rows], {2, 3, 5, 6})


def height_table():
    ship = Ship()
    parts = ship_parts(ship)
    u = wind_pressure_rows()
    meg4 = next(r for r in u if r["code"] == "OCIMF MEG4")["U10_m_s"]
    hour = next(r for r in u if r["period"] == "1 h")["U10_m_s"]
    rows = [["Flat: speed and pressure taken at 10 m", "1.000", "MEG4, PIANC, BS 6349-1 as quoted"],
            ["UFC Eq. 4-2: (h/10)^(2/7) at mid heights", f"{ufc_height_factor(ship.hull_area, ship.superstructure_area, ship.waterline_length, ship.superstructure_height):.3f}",
             "UFC 4-159-03, p55"],
            ["Froya profile, 30 s", f"{froya_height_factor(parts, meg4, 30.0):.3f}", "DNV-RP-C205 2.3.2.12, p16-17"],
            ["Froya profile, 1 h", f"{froya_height_factor(parts, hour, 3600.0):.3f}", "DNV-RP-C205 2.3.2.12, p16-17"]]
    return _aligned(["Height treatment", "Area-weighted q(z) / q(10 m)", "Source"], rows, {1})


def coefficient_table():
    out = []
    for name, system in (("Ship", Ship()), ("Barge", Barge()), ("Dolphin", Dolphin())):
        for model, (c, treatment, area, parts, clause) in wind_models(system).items():
            out.append([name, model, f"{c:.3f}", "UFC (h/10)^(2/7)" if treatment == "UFC" else "Froya U(T, z)",
                        _area(area), clause])
    ship = Ship()
    volume = ship.block_coefficient * ship.waterline_length * ship.beam * ship.draft
    chi = ufc_chi(ship.waterline_length, ship.beam, ship.draft, volume, ship.midship_coefficient)
    out.append(["Ship", "UFC Cyc, current", f"{ufc_cyc(chi, ship.draft/ship.water_depth):.3f}",
                f"T/d {ship.draft/ship.water_depth:.2f}, chi {chi:.2f}", f"{ship.underwater_area():.0f}",
                "UFC 2020 Eq. 4-9 to 4-13, p68-71"])
    out.append(["Dolphin", "DNV CD, current", "0.650 to 0.894", "painted to highly corroded steel (k 3 mm)",
                f"{Dolphin().diameter*Dolphin().water_depth:.1f}", "DNV-RP-C205 6.7.1.5, p56; Table 6-1, p56"])
    return _aligned(["System", "Model", "Coefficient", "Height or condition", "Area (m2)", "Source"], out, {2, 4})


def input_table():
    s, b, d = Ship(), Barge(), Dolphin()
    rows = [["Ship", f"LwL {s.waterline_length:g} m, B {s.beam:g} m, T {s.draft:g} m laden and {s.ballast_draft:g} m ballast, "
             f"Cb {s.block_coefficient:g}, Cm {s.midship_coefficient:g}",
             f"hull {s.hull_area:g} m2 laden, superstructure {s.superstructure_area:g} m2 to {s.superstructure_height:g} m",
             f"{s.water_depth:g} m"],
            ["Barge", f"{b.length:g} m x {b.beam:g} m, depth {b.depth:g} m, draft {b.draft:g} m, no deck cargo",
             f"{b.wind_area:g} m2 side above water", f"{b.water_depth:g} m"],
            ["Dolphin", f"one tubular pile, D {d.diameter:g} m", f"{d.height_above_water:g} m above water",
             f"{d.water_depth:g} m"]]
    return _aligned(["System", "Geometry", "Wind area", "Water depth"], rows, set())


def summary_table(rows):
    return _aligned(["System", "Load", "Speed", "q (Pa)", "Height x coefficient (or profile x coefficient)", "Area (m2)",
                     "Force (kN)", "Basis"],
                    [[r["system"], r["load"], r["speed"], f'{r["q_Pa"]:.1f}', f'{r["factor"]:.3f}', _area(r["A_m2"]),
                      f'{r["F_kN"]:.1f}', r["note"]] for r in rows], {3, 4, 5, 6})


def matrix_table(cells):
    models = list(dict.fromkeys(c["model"] for c in cells))
    bases = list(dict.fromkeys(c["basis"] for c in cells))
    rows = []
    for b in bases:
        row = [c for c in cells if c["basis"] == b]
        rows.append([b, f'{row[0]["q10_Pa"]:.1f}', *[f'{next(c for c in row if c["model"] == m)["F_kN"]:.1f}' for m in models]])
    return _aligned(["Pressure basis", "q at 10 m (Pa)", *[f"{m} (kN)" for m in models]], rows, set(range(1, 2 + len(models))))


def current_table(rows):
    return _aligned(["System", "Case", "q (Pa)", "Profile factor", "Coefficient", "Area (m2)", "Force (kN)", "Source",
                     "Range and assumptions"],
                    [[r["system"], r["case"], f'{r["q_Pa"]:.1f}', f'{r["profile"]:.3f}', f'{r["C"]:.3f}', _area(r["A_m2"]),
                      f'{r["F_kN"]:.1f}', r["clause"], r["check"]] for r in rows], {2, 3, 4, 5, 6})


def spread_table(rows):
    out = [[r["step"], f'{r["ratio"]:.3f}', f'{(r["ratio"]-1)*100:+.1f} %', r["between"]] for r in rows]
    return _aligned(["Step", "Max / min force", "As a change", "Between"], out, {1, 2})


def ufc_check_table():
    f = FFG7
    chi = ufc_chi(f["waterline_length"], f["beam"], f["draft"], f["volume"], f["midship_coefficient"])
    rho = load_register()["current.ufc.water_density"].require()["salt"]
    rows = [["chi (Figure 4-11)", f'{f["printed_chi"]:g}', f"{chi:.3f}", f"{(chi/f['printed_chi']-1)*100:+.2f} %"],
            ["C0 (Figure 4-11)", f'{f["printed_c0"]:g}', f"{ufc_cyc(chi, 0.0):.4f}",
             f"{(ufc_cyc(chi, 0.0)/f['printed_c0']-1)*100:+.2f} %"]]
    for td, depth, printed in f["rows"]:
        force = ufc_transverse_current(rho, f["speed"], f["waterline_length"], f["draft"], ufc_cyc(chi, td)) / 1000
        rows.append([f"Fyc at T/d {td:g}, d {depth:g} m (kN, Table 4-6)", f"{printed:g}", f"{force:.1f}",
                     f"{(force/printed-1)*100:+.2f} %"])
    d = DESTROYER
    lwl = (d["total_area"] - d["superstructure_area"]) / d["hull_height"]
    h = ufc_height_factor(d["total_area"] - d["superstructure_area"], d["superstructure_area"], lwl, d["superstructure_height"])
    rows.append(["Cyw / C, destroyer (p59-60)", f'{d["printed"]:.3f}', f"{h:.3f}", f"{(h/d['printed']-1)*100:+.2f} %"])
    for theta, printed in FIG_4_4:
        rows.append([f"fyw at {theta} deg (Figure 4-4)", f"{printed:.3f}", f"{ufc_wind_shape(theta):.3f}",
                     f"{(ufc_wind_shape(theta)/printed-1)*100:+.2f} %"])
    return _aligned(["Quantity", "Printed", "This module", "Difference"], rows, {1, 2, 3})


def figures():
    reg = load_register()
    p = wind_pressure_rows()
    meg4 = next(r for r in p if r["code"] == "OCIMF MEG4")
    hour = next(r for r in p if r["period"] == "1 h")
    rho_w = reg["current.ufc.water_density"].require()["salt"]
    ship, barge = Ship(), Barge()
    volume = ship.block_coefficient * ship.waterline_length * ship.beam * ship.draft
    chi = ufc_chi(ship.waterline_length, ship.beam, ship.draft, volume, ship.midship_coefficient)
    curves = {(f"K = {k:g}", k): [(t/50, ufc_cyc(chi, t/50, k)) for t in range(51)]
              for k in reg["current.ufc.cyc"].require()["k"].values()}
    ballast_v = ship.block_coefficient * ship.waterline_length * ship.beam * ship.ballast_draft
    chi_ballast = ufc_chi(ship.waterline_length, ship.beam, ship.ballast_draft, ballast_v, ship.midship_coefficient)
    chi_b = ufc_chi(barge.length, barge.beam, barge.draft, barge.length*barge.beam*barge.draft, 1.0)
    points = [("ship laden", ship.draft/ship.water_depth, ufc_cyc(chi, ship.draft/ship.water_depth), "#D55E00"),
              ("ship ballast", ship.ballast_draft/ship.water_depth,
               ufc_cyc(chi_ballast, ship.ballast_draft/ship.water_depth), "#56B4E9"),
              ("barge", barge.draft/barge.water_depth, ufc_cyc(chi_b, barge.draft/barge.water_depth), "#009E73")]
    models = {}
    for name, system in (("Ship", ship), ("Barge", barge), ("Dolphin", Dolphin())):
        entries = {}
        for model, cell in ((c["model"], c) for c in wind_force_matrix(system) if c["basis"] == "OCIMF MEG4"):
            entries[model] = (cell["C"], cell["height"])
        models[name] = entries
    cells = wind_force_matrix(ship)
    alpha = reg["ship.ufc.cyw_form"].require()["exponent"] / 2
    return {
        "pressure-chain": pf.chain_chart(),
        "pressure-air-water": pf.pressure_curves(COMMON_AIR, rho_w, meg4["U10_m_s"], 1.0, KNOT,
                                                 equal_m_s=equal_pressure_speeds()["1.225 kg/m3 air"]),
        "pressure-by-code": pf.pressure_bars(p),
        "pressure-height": pf.height_chart(_froya(), meg4["U10_m_s"], hour["U10_m_s"], alpha, ship_parts(ship)),
        "pressure-coefficients": pf.coefficient_chart(models),
        "pressure-current-cyc": pf.cyc_chart(curves, points),
        "pressure-ship-matrix": pf.matrix_chart(cells, list(dict.fromkeys(c["model"] for c in cells))),
        "pressure-spread": pf.spread_tornado(wind_spread(), current_spread(), KINDS),
    }


def equal_pressure_speeds():
    """Sea-water speed with the pressure of the 60 kn, 30 s wind at 10 m, by air density."""
    meg4 = next(r for r in wind_pressure_rows() if r["code"] == "OCIMF MEG4")
    rho_w = load_register()["current.ufc.water_density"].require()["salt"]
    return {"1.225 kg/m3 air": equal_pressure_speed(meg4["U10_m_s"], COMMON_AIR, rho_w),
            f'MEG4 {meg4["rho"]:g} kg/m3 air': equal_pressure_speed(meg4["U10_m_s"], meg4["rho"], rho_w)}


def generated_parts():
    codes = load_codes()
    summary, equal = chain_summary()
    return {
        "chain-wind": code_table(codes, WIND_FIELDS),
        "chain-current": code_table(codes, CURRENT_FIELDS),
        "chain-evidence": evidence_table(codes),
        "pressure": pressure_table(wind_pressure_rows()),
        "height": height_table(),
        "coefficients": coefficient_table(),
        "inputs": input_table(),
        "summary": summary_table(summary),
        "matrix": matrix_table(wind_force_matrix(Ship())),
        "current": current_table(current_rows()),
        "spread-wind": spread_table(wind_spread()),
        "spread-current": spread_table(current_spread()),
        "ufc-check": ufc_check_table(),
    }


def html_page(text):
    provenance = Provenance(code_edition="listed by code in Tables 1 and 2", units_system="SI", validated_path="screening")
    for path, description in ((REGISTER_PATH, "code values"), (CODES_PATH, "how each code builds the force")):
        digest = hashlib.sha256(path.read_text(encoding="utf-8").encode("utf-8")).hexdigest()
        provenance.add("file", f"src/digitalmodel/wind/data/{path.name}", digest=digest, description=description)
    block = provenance_block(provenance.require())
    return render_html(text, load_methods(), DOCS, f'<div class="wide">{block}</div>')


def write():
    for name, svg in figures().items():
        (DOCS / "figures" / f"{name}.svg").write_text(svg, encoding="utf-8", newline="\n")
    text = render(PAGE.read_text(encoding="utf-8"), generated_parts())
    PAGE.write_text(text, encoding="utf-8", newline="\n")
    PAGE.with_suffix(".html").write_text(html_page(text), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--write", action="store_true")
    args = parser.parse_args()
    if args.write:
        write()
    summary, equal = chain_summary()
    print(summary_table(summary))
    for air, speed in equal_pressure_speeds().items():
        print(f"Sea-water speed with the pressure of the 60 kn, 30 s wind in {air}: {speed:.3f} m/s")


if __name__ == "__main__":
    main()
