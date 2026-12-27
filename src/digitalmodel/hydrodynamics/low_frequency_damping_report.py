"""Print a berth damping screen; --write regenerates the public page and its table."""
from __future__ import annotations

import argparse
import csv
import json
import math
from html import escape
from pathlib import Path

from digitalmodel.hydrodynamics import low_frequency_damping as lf

DOCS = Path("docs/domains/hydrodynamics")
STEM = "low-frequency-damping"
ISSUE = "https://github.com/vamseeachanta/digitalmodel/issues/5003"
KILNER_URL = "https://icce-ojs-tamu.tdl.org/icce/article/download/2199/1893/0"

# Synthetic hull: 180 x 30 m, 10 m deep draft and 5 m light draft, block coefficient 0.80.
REFERENCE = dict(length_m=180.0, beam_m=30.0, block=0.80, stiffness_kN_m=1000.0)
CLEARANCES = (0.05, 0.1, 0.2, 0.5, 1.0, 2.0)

SURVEY = [
    ("API RP 2SK (2005)", "5.1.5, p. 18-19; I.7.6, p. 158; 5.6 step 6, p. 21-22",
     "Names hull drag, wave drift, mooring and riser damping. Says the estimate is uncertain and that leaving "
     "parts out can overstate the motion.",
     "None for a ship at a berth. A deepwater study gives 20 to 40% for a spar and about critical for a "
     "semisubmersible, with lines and risers. Yaw may be derived from sway."),
    ("ISO/DIS 19901-7 (2004)", "8.3.3, p. 21; equation (8)",
     "Same four sources and the same warning on uncertainty.", "None. Same yaw rule."),
    ("DNV-OS-E301 (2010)", "Ch. 2 Sec. 1 C612, p. 31-32",
     "Same sources plus thrusters. Requires the effect of current to be considered and recommends comparison "
     "with model tests.", "None."),
    ("DNV-RP-F205 (2010)", "5.2.3, p. 21-22",
     "Treats radiated waves as negligible for most slow-drift cases, which are deepwater cases. Bases hull drag on decay tests.",
     "None in the text; Figure 5-1 is for one FPSO."),
    ("Journee and Massie, Offshore Hydromechanics (2001)", "10.4.4, p. 10-25",
     "Reports that some papers use a fixed share for slow surge on a soft spring.",
     "About 5% of critical, surge only, no source test given."),
    ("OCIMF MEG4 (2018); PIANC WG 153B (2022)", "Not checked for damping",
     "Not established in this study.", "Not established."),
]

# Kilner (1960), Table 1, transverse rows with the 0.8 lb/in and 0.6 lb/in springs.
KILNER = [(7.2, 4.00), (8.2, 2.89), (9.5, 2.36), (10.7, 2.14)]


def hull(draft_m, clearance_ratio, length_m=None, beam_m=None):
    length_m = length_m or REFERENCE["length_m"]
    beam_m = beam_m or REFERENCE["beam_m"]
    mass = lf.RHO_SEA * REFERENCE["block"] * length_m * beam_m * draft_m
    return lf.Hull(length_m, beam_m, draft_m, draft_m * (1 + clearance_ratio), mass)


def solve_period(ship, stiffness_n_m, bank_m=None, panels=60):
    """Natural sway period with its own added mass, and the radiation result there."""
    # Start long: at small clearance the added mass turns negative at short periods.
    period = lf.natural_period(ship.mass_kg, 6 * ship.mass_kg, stiffness_n_m)
    for _ in range(200):
        result = lf.long_wave_sway(ship, period, panels=panels, bank_m=bank_m)
        new = lf.natural_period(ship.mass_kg, result.added_mass_kg, stiffness_n_m)
        if abs(new - period) < 1e-3:
            return new, result
        period = 0.5 * (period + new)
    raise ArithmeticError("natural period did not converge")


def row(ship, stiffness_kN_m, amplitude_m=1.0, cd=1.0, current_m_s=0.0, bank_m=None):
    period, wave = solve_period(ship, stiffness_kN_m * 1000, bank_m)
    critical = lf.critical_damping(ship.mass_kg, wave.added_mass_kg, period)
    drag = lf.crossflow_damping_with_current(ship, cd, amplitude_m, period, current_m_s)
    return dict(length_m=ship.length_m, beam_m=ship.beam_m, draft_m=ship.draft_m, depth_m=ship.depth_m,
                clearance_over_draft=ship.clearance_ratio, stiffness_kN_m=stiffness_kN_m,
                amplitude_m=amplitude_m, cd=cd, along_current_m_s=current_m_s,
                bank_m="" if bank_m is None else bank_m, period_s=period,
                added_mass_over_mass=wave.added_mass_kg / ship.mass_kg,
                wave_damping_kN_s_m=wave.damping / 1000, wave_percent=100 * wave.damping / critical,
                drag_damping_kN_s_m=drag / 1000, drag_percent=100 * drag / critical)


def clearance_table():
    k = REFERENCE["stiffness_kN_m"]
    return [row(hull(t, c), k) for t in (5.0, 10.0) for c in CLEARANCES]


def effect_table():
    k = REFERENCE["stiffness_kN_m"]
    light = hull(5.0, 1.0)
    return [
        ("Reference: 5 m draft, clearance equal to draft", row(light, k)),
        ("Mooring half as stiff", row(light, k / 2)),
        ("Mooring twice as stiff", row(light, 2 * k)),
        ("Beam 40 m instead of 30 m", row(hull(5.0, 1.0, beam_m=40.0), k)),
        ("Length 240 m instead of 180 m", row(hull(5.0, 1.0, length_m=240.0), k)),
        ("Sway amplitude 3 m instead of 1 m", row(light, k, amplitude_m=3.0)),
        ("Drag coefficient 3 instead of 1", row(light, k, cd=3.0)),
        ("Current 1 m/s along the hull", row(light, k, current_m_s=1.0)),
        ("Vertical bank 30 m from the centreline", row(light, k, bank_m=30.0)),
        ("Vertical bank 100 m from the centreline", row(light, k, bank_m=100.0)),
    ]


def surge_yaw_table():
    out = []
    for draft, c in ((5.0, 1.0), (10.0, 0.2)):
        ship = hull(draft, c)
        inertia = ship.mass_kg * (0.25 * ship.length_m)**2
        for period in (30.0, 60.0, 100.0):
            surge = lf.long_wave_surge_damping(ship, period)
            yaw = lf.long_wave_sway(ship, period, mode="yaw", panels=60)
            out.append((draft, c, period,
                        100 * surge / lf.critical_damping(ship.mass_kg, 0.1 * ship.mass_kg, period),
                        100 * yaw.damping / lf.critical_damping(inertia, yaw.added_mass_kg, period)))
    return out


def barge_table():
    """Shallow box barge 120 x 20 m, 1 m draft, side on, as a cross-section problem."""
    out = []
    for depth in (3.0, 6.0):
        for period in (2.0, 3.0, 4.0, 6.0):
            added, damping = lf.section_sway(20.0, 1.0, depth, period, cells_draft=10)
            mass = lf.RHO_SEA * 0.85 * 20.0 * 1.0
            out.append((depth, period, added / mass, damping * 120 / 1000,
                        100 * damping / lf.critical_damping(mass, added, period)))
    return out


def kilner_table():
    """Measured sway added mass of a towing-flume model against the open-water long-wave limit."""
    inch = 0.0254
    length, beam, draft, mass = 80 * inch, 10 * inch, 6 * inch, 135 * 0.45359237
    out = []
    for depth_in, measured in KILNER:
        ship = lf.Hull(length, beam, draft, depth_in * inch, mass, rho=1000.0)
        slow = lf.long_wave_sway(ship, 1000.0)
        out.append((depth_in, (depth_in - 6) / 6, measured, slow.added_mass_kg / mass))
    return out


def chart():
    """Damping share against clearance for both drafts; log scale in clearance."""
    rows = clearance_table()
    x0, y0, w, h, top = 70, 40, 620, 270, 12.0

    def px(c):
        return x0 + w * math.log(c / 0.04) / math.log(2.5 / 0.04)

    def py(v):
        return y0 + h * (1 - v / top)

    out = ['<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 860 370" width="860" height="370" role="img">',
           '<title>Sway radiation damping against keel clearance</title><rect width="860" height="370" fill="white"/>',
           '<style>text{font:13px sans-serif;fill:black}</style>',
           '<text x="70" y="22">Sway damping from radiated waves, percent of critical; mooring stiffness 1,000 kN/m</text>']
    for v in range(0, 13, 2):
        out.append(f'<line x1="{x0}" x2="{x0+w}" y1="{py(v):.1f}" y2="{py(v):.1f}" stroke="#ddd"/>'
                   f'<text x="{x0-10}" y="{py(v)+4:.1f}" text-anchor="end">{v}</text>')
    for c in CLEARANCES:
        out.append(f'<text x="{px(c):.1f}" y="{y0+h+20}" text-anchor="middle">{c:g}</text>')
    out.append(f'<text x="{x0+w/2}" y="{y0+h+42}" text-anchor="middle">Under-keel clearance divided by draft (log scale)</text>')
    for draft, dash, fill in ((5.0, "none", "black"), (10.0, "7 5", "white")):
        points = [(px(r["clearance_over_draft"]), py(r["wave_percent"])) for r in rows if r["draft_m"] == draft]
        out.append('<polyline fill="none" stroke="black" stroke-width="2" stroke-dasharray="%s" points="%s"/>'
                   % (dash, " ".join(f"{x:.1f},{y:.1f}" for x, y in points)))
        out.extend(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="5" fill="{fill}" stroke="black"/>' for x, y in points)
        out.append(f'<text x="{points[-1][0]+14:.1f}" y="{points[-1][1]+4:.1f}">{draft:g} m draft</text>')
    return "\n".join(out + ["</svg>"])


def blocks():
    """The page as (kind, value) blocks; one source for the Markdown and HTML versions."""
    clear, effect = clearance_table(), effect_table()
    by = {(r["draft_m"], r["clearance_over_draft"]): r for r in clear}
    ref = effect[0][1]
    half, twice, bank30, bank100 = (effect[i][1]["wave_percent"] for i in (1, 2, 8, 9))
    deep, shallow = by[(10.0, 2.0)], by[(10.0, 0.05)]
    kil = kilner_table()
    low, high = (f(1 - r[3] / r[2] for r in kil) * 100 for f in (min, max))
    return [
        ("h1", "Low-frequency damping of moored ships and barges"),
        ("p", f"Damping rises as keel clearance falls, but no single percentage fits a berth. For the synthetic "
              f"ship at 10 m draft, waves radiated in sway give {deep['wave_percent']:.1f}% of critical damping at a "
              f"clearance of 200% of draft and {shallow['wave_percent']:.1f}% at 5%. Loading a ship in the same water "
              f"depth lowers the clearance and also adds mass, so its percentage may hardly change. Mooring stiffness "
              f"and a nearby bank matter as much as clearance. These are screening values: no measured damping has "
              f"been compared with them."),
        ("p", f"Reference study, revision 1, 21 December 2026, [issue #5003]({ISSUE})."),
        ("h2", "What the codes and papers say"),
        ("p", "The clauses were read in held copies on 21 December 2026 and are paraphrased. "
              "None gives a percentage of critical damping for a ship at a berth."),
        ("table", (["Source", "Where", "What it says", "Number given"], SURVEY)),
        ("p", "Table 1. Guidance on low-frequency damping."),
        ("p", f"Two open papers were also read. [Kilner (1960)]({KILNER_URL}) measured sway added mass of 2.1 to 4.0 "
              "times the ship mass as clearance fell from 78 to 20% of draft, and 0.08 to 0.11 in surge. "
              "[HR Wallingford SR 232 (1990)](https://eprints.hrwallingford.com/260/1/SR232.pdf) shows that a solid "
              "quay a few metres away changes both added mass and damping sharply near one resonant period, and that "
              "friction under the keel then matters."),
        ("h2", "Method"),
        ("p", "Critical damping is 2 (M + Ma) w, with w = 2 pi / T and T the natural period of the ship on its mooring. "
              "A percentage has no meaning unless mass, added mass and period are stated with it."),
        ("list", ["Hull drag: B = 8 / (3 pi) x 0.5 rho Cd L T w a for sway amplitude a, which gives a share of "
                  "2 / (3 pi) x Cd a / (Cb B (1 + Ma/M)). With a current along the hull, the cross-flow force is averaged over the cycle.",
                  "Radiated waves, ship: the hull is a thin barrier in shallow water that passes flow only under the keel. "
                  "Long waves spread from it in plan. The clearance enters through the length of the channel under the keel and its end losses in potential flow.",
                  "Radiated waves, barge: the cross section is solved with a free surface by finite differences, because the "
                  "period is too short for the long-wave method.",
                  "Surge: two equal and opposite long-wave sources at bow and stern, B = rho w (B T)^2 [1 - J0(kL)] / (2 h). Fine ends give less."]),
        ("h2", "Effect of keel clearance"),
        ("figure", ("low-frequency-damping.svg", "Figure 1. Sway damping from radiated waves. Table 2 is the table view.")),
        ("table", (["Draft (m)", "Depth (m)", "Clearance / draft", "Added mass / mass", "Period (s)",
                    "Wave damping (kN s/m)", "Waves (% critical)", "Drag, 1 m sway, Cd 1 (% critical)"],
                   [[f'{r["draft_m"]:.0f}', f'{r["depth_m"]:.2f}', f'{r["clearance_over_draft"]:.2f}',
                     f'{r["added_mass_over_mass"]:.2f}', f'{r["period_s"]:.1f}', f'{r["wave_damping_kN_s_m"]:,.0f}',
                     f'{r["wave_percent"]:.1f}', f'{r["drag_percent"]:.1f}'] for r in clear])),
        ("p", f"Table 2. Hull 180 x 30 m, block coefficient 0.80, mooring stiffness 1,000 kN/m, open water. "
              f"[Full table](low-frequency-damping.csv). At 10 m draft the damping coefficient grows "
              f"{shallow['wave_damping_kN_s_m'] / deep['wave_damping_kN_s_m']:.1f} times from a clearance of 200% to 5% "
              f"of draft, while the share of critical goes from {deep['wave_percent']:.1f} to {shallow['wave_percent']:.1f}%."),
        ("h2", "What else changes it"),
        ("table", (["Change", "Period (s)", "Waves (% critical)", "Drag (% critical)"],
                   [[name, f'{r["period_s"]:.1f}', f'{r["wave_percent"]:.1f}', f'{r["drag_percent"]:.1f}'] for name, r in effect])),
        ("p", f"Table 3. One change at a time from the reference. Halving or doubling the mooring stiffness moves the wave part from "
              f"{ref['wave_percent']:.1f}% to {half:.1f} or {twice:.1f}%. A vertical bank 30 m away cuts it to {bank30:.1f}%; one "
              f"100 m away raises it to {bank100:.1f}%. A current of 1 m/s along the hull raises the drag part from "
              f"{ref['drag_percent']:.1f} to {effect[7][1]['drag_percent']:.1f}%."),
        ("p", "A ship held off the berth by its lines is on a softer spring than one bearing on fenders. The same hull and water "
              "therefore give a lower share in the first state than in the second."),
        ("h2", "Surge and yaw"),
        ("table", (["Draft (m)", "Clearance / draft", "Period (s)", "Surge (% critical)", "Yaw (% critical)"],
                   [[f"{a:.0f}", f"{b:.2f}", f"{c:.0f}", f"{d:.1f}", f"{e:.1f}"] for a, b, c, d, e in surge_yaw_table()])),
        ("p", "Table 4. Radiated waves only, at a stated period. Surge uses an added mass of 0.10 M and blunt ends, so it is an upper "
              "estimate. Yaw uses a gyration radius of 0.25 L. Codes also allow yaw to be taken from sway as B L^2 / 12 about midships."),
        ("h2", "Box barge on piles or spuds"),
        ("table", (["Depth (m)", "Period (s)", "Added mass / mass", "Damping (kN s/m)", "Waves (% critical)"],
                   [[f"{a:.0f}", f"{b:.0f}", f"{c:.2f}", f"{d:.0f}", f"{e:.1f}"] for a, b, c, d, e in barge_table()])),
        ("p", "Table 5. Barge 120 x 20 m, 1 m draft, block coefficient 0.85, side on, open water on both sides. Pile and soil damping are not included."),
        ("h2", "Checks"),
        ("table", (["Depth (in)", "Clearance / draft", "Measured added mass / mass", "This method, open water"],
                   [[f"{a:.1f}", f"{b:.2f}", f"{c:.2f}", f"{d:.2f}"] for a, b, c, d in kil])),
        ("p", f"Table 6. Sway added mass against Kilner (1960), Table 1. The method is {low:.0f} to {high:.0f}% low with the right trend. "
              "The model was in a 5 ft wide flume and the method assumes open water; side walls raise the added mass."),
        ("list", ["Damping from the force on the hull agrees with the energy carried away by the waves to 0.1%, with and without a bank.",
                  "The cross-section method reproduces the closed-form damping of a full-depth piston within 1%.",
                  "In deep water it agrees with the source-panel solver in `section_radiation_2d.py` within 5% on added mass and damping, for three sections.",
                  "At long periods the two sway methods agree within 10%.",
                  "A hull with no flow under it recovers the added mass of a flat plate, rho pi (L/2)^2 h, within 2%.",
                  "These check the arithmetic and the added mass. No measured damping has been compared."]),
        ("h2", "Limits"),
        ("list", ["Friction and flow separation under the keel are not included. They add damping, most at small clearance.",
                  "Constant depth. Slopes, slipways and other hulls alongside are not modelled. A solid quay close to the hull is outside the method.",
                  "Fender, rope, pile and soil energy losses are not included.",
                  "Drag coefficients in shallow water are inputs. Values against clearance are not established here.",
                  "Do not add hull drag to a model that already applies current drag to the moving hull."]),
        ("h2", "How a project uses this"),
        ("p", "Keep the project's hull, depth, mooring stiffness and results in the project, and cite this page and the module version. "
              "Give the solver a coefficient in N s/m, and report the mass, added mass and period behind any percentage."),
        ("code", "python -m digitalmodel.hydrodynamics.low_frequency_damping_report --input examples/hydrodynamics/berth-damping.json\n"
                 "python -m digitalmodel.hydrodynamics.low_frequency_damping_report --write"),
        ("h2", "Continual improvement"),
        ("list", ["Read DTIC report ADA362378, navy tests of sway damping in shallow water. A search summary reports data against "
                  "draft and depth. The site refused an automated request. The report itself is unread.",
                  "Read van Oortmerssen (1976) and Wichers (1988) for tanker tests, and compare damping, not only added mass.",
                  "Add friction under the keel, as SR 232 does for a ship at a quay.",
                  "Check MEG4 and PIANC WG 153B for any damping guidance.",
                  "Compare one berth with a diffraction solver that includes the bed slope."]),
    ]


def _inline(text):
    import re

    text = escape(text, quote=False)
    return re.sub(r"\[([^\]]+)\]\(([^)]+)\)", r'<a href="\2">\1</a>', text)


def markdown():
    out = []
    for kind, value in blocks():
        if kind in ("h1", "h2"):
            out.append("#" * int(kind[1]) + " " + value)
        elif kind == "p":
            out.append(value)
        elif kind == "list":
            out.append("\n".join(f"- {item}" for item in value))
        elif kind == "code":
            out.append(f"```sh\n{value}\n```")
        elif kind == "figure":
            out.append(f"![{value[1]}](figures/{value[0]})\n\n{value[1]}")
        else:
            head, rows = value
            lines = ["| " + " | ".join(head) + " |", "|" + " --- |" * len(head)]
            out.append("\n".join(lines + ["| " + " | ".join(map(str, r)) + " |" for r in rows]))
    return "\n\n".join(out) + "\n"


def html():
    out = ['<!DOCTYPE html>', '<html lang="en"><head><meta charset="utf-8">',
           '<meta name="viewport" content="width=device-width, initial-scale=1">',
           '<title>Low-frequency damping of moored ships and barges</title>',
           '<style>body{font:16px/1.5 system-ui,sans-serif;max-width:60rem;margin:2rem auto;padding:0 1rem;color:#111;background:#fff}'
           'table{border-collapse:collapse;width:100%;font-size:.85rem}td,th{border:1px solid #bbb;padding:.3rem .5rem;text-align:left;'
           'vertical-align:top}th{background:#f2f2f2}pre{background:#f5f5f5;padding:.8rem;overflow:auto}svg{max-width:100%;height:auto}'
           '.scroll{overflow-x:auto}</style></head><body>']
    for kind, value in blocks():
        if kind in ("h1", "h2", "p"):
            out.append(f"<{kind}>{_inline(value)}</{kind}>")
        elif kind == "list":
            out.append("<ul>" + "".join(f"<li>{_inline(item)}</li>" for item in value) + "</ul>")
        elif kind == "code":
            out.append(f"<pre><code>{escape(value)}</code></pre>")
        elif kind == "figure":
            out.append(f"<figure>{chart()}<figcaption>{escape(value[1])}</figcaption></figure>")
        else:
            head, rows = value
            out.append('<div class="scroll"><table><thead><tr>' + "".join(f"<th>{escape(x)}</th>" for x in head)
                       + "</tr></thead><tbody>" + "".join(
                           "<tr>" + "".join(f"<td>{_inline(str(x))}</td>" for x in r) + "</tr>" for r in rows)
                       + "</tbody></table></div>")
    return "\n".join(out + ["</body></html>", ""])


def write(folder=DOCS):
    rows = clearance_table() + [r for _, r in effect_table()[1:]]
    with (folder / f"{STEM}.csv").open("w", newline="", encoding="utf-8") as stream:
        writer = csv.writer(stream, lineterminator="\n")
        writer.writerow(rows[0])
        writer.writerows([f"{v:.6g}" if isinstance(v, float) else v for v in r.values()] for r in rows)
    (folder / "figures").mkdir(exist_ok=True)
    for path, text in ((folder / "figures" / f"{STEM}.svg", chart() + "\n"),
                       (folder / f"{STEM}.md", markdown()), (folder / f"{STEM}.html", html())):
        path.write_text(text, encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", type=Path, help="JSON berth inputs; see examples/hydrodynamics/berth-damping.json")
    parser.add_argument("--write", action="store_true")
    args = parser.parse_args()
    if args.write:
        write()
    if args.input:
        data = json.loads(args.input.read_text(encoding="utf-8"))
        ship = lf.Hull(**data.pop("hull"))
        result = row(ship, **data)
    else:
        result = effect_table()[0][1]
    for key, value in result.items():
        print(f"{key}: {value:.4g}" if isinstance(value, float) else f"{key}: {value}")
    print("Screening result: radiated waves and hull drag only. Under-keel friction is not included.")


if __name__ == "__main__":
    main()
