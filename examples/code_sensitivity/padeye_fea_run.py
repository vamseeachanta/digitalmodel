"""Write, solve and summarise the padeye FEA ladder of the 40 t code-spread report (r3).

Run from the repository root:

    python examples/code_sensitivity/padeye_fea_run.py --mapdl "C:/Program Files/ANSYS Inc/v261/ansys/bin/winx64/MAPDL.exe" --work D:/scratch/padeye-fea

Decks go to ``docs/domains/lifting/padeye-fea/decks`` (committed). Each deck is solved in its own
directory under ``--work`` (result files stay there, not in the repository). The summary goes
to ``docs/domains/lifting/padeye-fea/results.json`` and the contour picture to ``contour.png``.
Without ``--mapdl`` only the decks are written.
"""
from __future__ import annotations

import argparse
import datetime as dt
import hashlib
import json
import re
import subprocess
from pathlib import Path

from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.padeye_fea import PadeyeFe, apdl_deck, change, metrics, read_run

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "docs/domains/lifting/padeye-fea"
CASE = dict(gross_mass_t=40.0, plate_thickness_mm=50.0, pin_diameter_mm=80.0,
            hole_diameter_mm=82.0, outer_radius_mm=100.0, yield_strength_mpa=355.0)
CODES = ("DNVGL-ST-N001 (2016-06)", "DNV 2.7-3 (2011-05)")
LADDER_MM = (8.0, 4.0, 2.0, 1.0)
CONTOUR_MM = 1.0


def code_loads() -> dict[str, dict]:
    result = code_sensitivity("lifting_padeye", CASE, CODES[0])
    return {r["code"]: {"design_load_kn": r["steps"]["design load"]["value"],
                        "allowable_mpa": r["steps"]["allowable stress"]["value"],
                        "utilisation": r["value"], "verdict": r["verdict"]}
            for r in result["codes"] if r["available"]}


def runs(loads: dict[str, dict]) -> list[tuple[str, PadeyeFe]]:
    geometry = dict(plate_thickness_mm=CASE["plate_thickness_mm"], pin_diameter_mm=CASE["pin_diameter_mm"],
                    hole_diameter_mm=CASE["hole_diameter_mm"], outer_radius_mm=CASE["outer_radius_mm"])
    out = []
    for code in CODES:
        load = loads[code]["design_load_kn"]
        for model in ("contact", "cosine"):
            # the cosine model is linear: one load (N001) gives the other by scaling
            if model == "cosine" and code != CODES[0]:
                continue
            for h in LADDER_MM:
                out.append((code, PadeyeFe(**geometry, load_kn=load, element_mm=h, load_model=model,
                                           export_mesh=(model == "contact" and h == CONTOUR_MM
                                                        and code == CODES[0]))))
    return out


def solve(mapdl: Path, deck: Path, work: Path, reuse: bool = False) -> dict:
    """Solve ``deck`` in ``work``; with ``reuse``, a finished run of the identical deck is read instead."""
    copy = work / deck.name
    done = (reuse and copy.is_file() and copy.read_bytes() == deck.read_bytes()
            and (work / "summary.csv").is_file() and (work / "out.txt").is_file())
    returncode = 0
    if not done:
        work.mkdir(parents=True, exist_ok=True)
        copy.write_bytes(deck.read_bytes())
        returncode = subprocess.run([str(mapdl), "-b", "-np", "2", "-i", deck.name, "-o", "out.txt", "-j", "run"],
                                    cwd=work, capture_output=True, text=True, timeout=1800).returncode
    text = (work / "out.txt").read_text(encoding="latin-1", errors="replace")
    errors = re.findall(r"NUMBER OF ERROR\s+MESSAGES ENCOUNTERED=\s+(\d+)", text)
    product = re.search(r"^\s*(Ansys Mechanical \w+)\s*$", text, re.M)
    release = re.search(r"Mechanical Products (\d{4} R\d)", text)
    if returncode != 0 or not errors or int(errors[-1]) != 0 or not (work / "summary.csv").is_file():
        raise RuntimeError(f"{deck.name}: MAPDL exit {returncode}, errors {errors[-1:] or 'unknown'}")
    return {"program": f"{product.group(1) if product else 'Ansys MAPDL'} "
                       f"{release.group(1) if release else ''}".strip(),
            "errors": int(errors[-1])}


def contour_png(run: dict, path: Path, load_kn: float) -> None:
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    import matplotlib.tri as mtri
    import numpy as np

    nodes, elements = run["mesh_nodes"], run["mesh_elements"].astype(int)
    index = {int(n): i for i, n in enumerate(nodes[:, 0])}
    tris = []
    for i, j, k, m in elements:
        tris.append((index[i], index[j], index[k]))
        if m != k:
            tris.append((index[i], index[k], index[m]))
    x, y, s = nodes[:, 1], nodes[:, 2], nodes[:, 3]
    # mirror the half model about the load axis for the picture
    n = len(x)
    tri = mtri.Triangulation(np.concatenate([x, -x]), np.concatenate([y, y]),
                             np.array(tris + [(a + n, c + n, b + n) for a, b, c in tris]))
    fig, ax = plt.subplots(figsize=(5.2, 3.9), dpi=150)
    levels = np.linspace(0.0, float(s.max()), 13)
    filled = ax.tricontourf(tri, np.concatenate([s, s]), levels=levels, cmap="viridis")
    ax.tricontour(tri, np.concatenate([s, s]), levels=[355.0], colors="#D55E00", linewidths=1.2)
    bar = fig.colorbar(filled, ax=ax, shrink=0.9)
    bar.set_label("von Mises stress (MPa)")
    ax.set_aspect("equal")
    ax.set_xlim(-105, 105)
    ax.set_ylim(-90, 105)
    ax.set_xlabel("x (mm)")
    ax.set_ylabel("y (mm), hole centre at 0")
    ax.set_title(f"Pin contact, {load_kn:.1f} kN, 1 mm mesh; orange line: 355 MPa (yield)", fontsize=8)
    fig.tight_layout()
    fig.savefig(path, metadata={"Software": None})
    plt.close(fig)


def main(argv=None) -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--mapdl", type=Path)
    parser.add_argument("--work", type=Path, default=Path("results/padeye-fea"))
    parser.add_argument("--reuse", action="store_true", help="read finished runs of identical decks")
    args = parser.parse_args(argv)
    loads = code_loads()
    decks = OUT / "decks"
    decks.mkdir(parents=True, exist_ok=True)
    plan = runs(loads)
    for _, model in plan:
        (decks / f"{model.name}.inp").write_text(apdl_deck(model), encoding="ascii", newline="\n")
    if not args.mapdl:
        return
    records, contour = [], None
    for code, model in plan:
        deck = decks / f"{model.name}.inp"
        work = args.work / model.name
        evidence = solve(args.mapdl, deck, work, args.reuse)
        run = read_run(work)
        row = metrics(model, run)
        row.update(code=code, deck=f"decks/{deck.name}",
                   deck_sha256=hashlib.sha256(deck.read_bytes()).hexdigest(), **evidence)
        records.append(row)
        if model.export_mesh:
            contour = (run, model.load_kn)
    for code in CODES:
        for model in ("contact", "cosine"):
            ladder = [r for r in records if r["code"] == code and r["load_model"] == model]
            for key in ("tearout.pm_mpa", "tearout.pm_pb_mpa", "tearout.peak_mpa", "net.pm_mpa",
                        "net.pm_pb_mpa", "net.peak_mpa", "peak_seqv_mpa", "peak_contact_pressure_mpa"):
                section, _, item = key.rpartition(".")
                values = [(r[section][item] if section else r.get(item)) for r in ladder]
                if None in values:
                    continue
                for r, c in zip(ladder, change(values)):
                    r.setdefault("change", {})[key] = c
    if contour:
        contour_png(contour[0], OUT / "contour.png", contour[1])
    payload = {"case": CASE, "codes": loads, "ladder_mm": list(LADDER_MM), "solved": dt.date.today().isoformat(),
               "host_note": "batch MAPDL on a licensed workstation; result files not committed",
               "runs": records}
    (OUT / "results.json").write_text(json.dumps(payload, indent=1, sort_keys=True) + "\n",
                                      encoding="utf-8", newline="\n")


if __name__ == "__main__":
    main()
