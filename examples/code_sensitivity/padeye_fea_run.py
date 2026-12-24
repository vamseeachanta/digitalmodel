"""Write, solve and summarise the padeye FEA of the 40 t code-spread report (r3 elastic, r4 plastic).

Run from the repository root:

    python examples/code_sensitivity/padeye_fea_run.py --mapdl "C:/Program Files/ANSYS Inc/v261/ansys/bin/winx64/MAPDL.exe" --work D:/scratch/padeye-fea --part plastic

Decks go to ``docs/domains/lifting/padeye-fea/decks`` (committed). Each deck is solved in its own
directory under ``--work`` (result files stay there, not in the repository), one solve at a time.
The summary goes to ``docs/domains/lifting/padeye-fea/results.json``: ``--part elastic`` rewrites
the r3 linear ladder (``runs``), ``--part plastic`` the r4 elastic-plastic ladder (``plastic``) and
the contour picture ``contour.png``; the other part is kept as it is. Without ``--mapdl`` only the
decks are written.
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
from digitalmodel.code_sensitivity.padeye_fea import (
    PIN_TRAVEL_MM, PLASTIC_LADDER_MM, TANGENT_MPA, TRAVEL_SUBSTEPS, YIELD_15S_SU_MPA, YIELD_MPA, PadeyeFe,
    apdl_deck, change,
    metrics, plastic_record, read_run,
)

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


def plastic_runs(loads: dict[str, dict]) -> list[PadeyeFe]:
    """Elastic-plastic ladder at the N001 load (then pin travel past the limit), plus a zero-tangent check."""
    geometry = dict(plate_thickness_mm=CASE["plate_thickness_mm"], pin_diameter_mm=CASE["pin_diameter_mm"],
                    hole_diameter_mm=CASE["hole_diameter_mm"], outer_radius_mm=CASE["outer_radius_mm"])
    common = dict(**geometry, load_kn=loads[CODES[0]]["design_load_kn"], load_model="contact",
                  yield_mpa=YIELD_MPA, pin_travel_mm=PIN_TRAVEL_MM, travel_substeps=TRAVEL_SUBSTEPS)
    out = [PadeyeFe(**common, element_mm=h, tangent_mpa=TANGENT_MPA, export_mesh=(h == CONTOUR_MM))
           for h in PLASTIC_LADDER_MM]
    out.append(PadeyeFe(**common, element_mm=2.0, tangent_mpa=0.0))
    # ASME 5.2.3 with S set by the minimum tensile strength: yield 1.5S = 293.75 MPa
    out.append(PadeyeFe(**{**common, "yield_mpa": YIELD_15S_SU_MPA}, element_mm=CONTOUR_MM,
                        tangent_mpa=TANGENT_MPA))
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
        # below-normal priority on a shared machine; one solve at a time, two cores
        flags = getattr(subprocess, "BELOW_NORMAL_PRIORITY_CLASS", 0)
        returncode = subprocess.run([str(mapdl), "-b", "-np", "2", "-i", deck.name, "-o", "out.txt", "-j", "run"],
                                    cwd=work, capture_output=True, text=True, timeout=3600,
                                    creationflags=flags).returncode
    text = (work / "out.txt").read_text(encoding="latin-1", errors="replace")
    errors = re.findall(r"NUMBER OF ERROR\s+MESSAGES ENCOUNTERED=\s+(\d+)", text)
    product = re.search(r"^\s*(Ansys Mechanical \w+)\s*$", text, re.M)
    release = re.search(r"Mechanical Products (\d{4} R\d)", text)
    if returncode != 0 or not errors or int(errors[-1]) != 0 or not (work / "summary.csv").is_file():
        raise RuntimeError(f"{deck.name}: MAPDL exit {returncode}, errors {errors[-1:] or 'unknown'}")
    return {"program": f"{product.group(1) if product else 'Ansys MAPDL'} "
                       f"{release.group(1) if release else ''}".strip(),
            "errors": int(errors[-1])}


def _triangulation(run: dict, key: str):
    import matplotlib.tri as mtri
    import numpy as np

    nodes, elements = run[key], run["mesh_elements"].astype(int)
    index = {int(n): i for i, n in enumerate(nodes[:, 0])}
    tris = []
    for i, j, k, m in elements:
        tris.append((index[i], index[j], index[k]))
        if m != k:
            tris.append((index[i], index[k], index[m]))
    x, y = nodes[:, 1], nodes[:, 2]
    n = len(x)  # mirror the half model about the load axis for the picture
    tri = mtri.Triangulation(np.concatenate([x, -x]), np.concatenate([y, y]),
                             np.array(tris + [(a + n, c + n, b + n) for a, b, c in tris]))
    return tri, nodes


def contour_titles(load_kn: float, end_kn: float) -> tuple[str, str]:
    """Panel titles; the white line is drawn at yield less 1 MPa, and the title names that level."""
    return (f"(a) von Mises at the N001 load {load_kn:.1f} kN;\nwhite line: {YIELD_MPA - 1.0:g} MPa "
            f"(yield {YIELD_MPA:g} MPa less 1 MPa)",
            f"(b) plastic strain at the end of the solve, {end_kn:.0f} kN\n(the load had flattened)")


def plastic_contour_png(run: dict, path: Path, load_kn: float, end_kn: float) -> None:
    """Two panels: von Mises at the N001 load and plastic strain at the limit, check lines marked."""
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    from matplotlib.colors import BoundaryNorm
    import numpy as np

    rh, rr = CASE["hole_diameter_mm"] / 2.0, CASE["outer_radius_mm"]
    fig, axes = plt.subplots(1, 2, figsize=(7.6, 3.5), dpi=130)
    tri, nodes = _triangulation(run, "mesh_nodes")
    s = np.concatenate([nodes[:, 3], nodes[:, 3]])
    filled = axes[0].tricontourf(tri, s, levels=np.linspace(0.0, 360.0, 13), cmap="viridis", extend="max")
    axes[0].tricontour(tri, s, levels=[YIELD_MPA - 1.0], colors="white", linewidths=0.8)
    bar0 = fig.colorbar(filled, ax=axes[0], shrink=0.85)
    bar0.set_label("von Mises (MPa)", fontsize=7)
    bar0.ax.tick_params(labelsize=6)
    titles = contour_titles(load_kn, end_kn)
    axes[0].set_title(titles[0], fontsize=7.5)
    tri2, nodes2 = _triangulation(run, "mesh_nodes_limit")
    e = np.concatenate([nodes2[:, 4], nodes2[:, 4]]).clip(0.0, None)
    bounds = [0.0, 0.002, 0.01, 0.05, 0.1, 0.2, 0.5, 1.0]
    norm = BoundaryNorm(bounds, 256)
    filled2 = axes[1].tricontourf(tri2, e.clip(None, 0.999), levels=bounds, cmap="magma_r", norm=norm)
    bar = fig.colorbar(filled2, ax=axes[1], shrink=0.85, ticks=bounds)
    bar.set_label("equivalent plastic strain", fontsize=7)
    bar.ax.tick_params(labelsize=6)
    axes[1].set_title(titles[1], fontsize=7.5)
    for ax in axes:
        ax.plot([0.0, 0.0], [rh, rr], color="#009E73", lw=2.2, ls=(0, (4, 2)))
        for sign in (1.0, -1.0):
            ax.plot([sign * rh, sign * rr], [0.0, 0.0], color="#E69F00", lw=2.2, ls=(0, (4, 2)))
        ax.annotate("tear-out line", (0.0, rr), (18.0, rr + 6.0), fontsize=6.5, color="#007a5a",
                    arrowprops=dict(arrowstyle="-", color="#007a5a", lw=0.6))
        ax.annotate("net section", (rr, 0.0), (62.0, -22.0), fontsize=6.5, color="#9a6300",
                    arrowprops=dict(arrowstyle="-", color="#9a6300", lw=0.6))
        ax.set_aspect("equal")
        ax.set_xlim(-105, 105)
        ax.set_ylim(-90, 112)
        ax.tick_params(labelsize=6)
        ax.set_xlabel("x (mm)", fontsize=7)
    axes[0].set_ylabel("y (mm), hole centre at 0", fontsize=7)
    fig.tight_layout()
    fig.savefig(path, metadata={"Software": None, "Title": " | ".join(titles)})
    plt.close(fig)


def main(argv=None) -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--mapdl", type=Path)
    parser.add_argument("--work", type=Path, default=Path("results/padeye-fea"))
    parser.add_argument("--reuse", action="store_true", help="read finished runs of identical decks")
    parser.add_argument("--part", choices=("elastic", "plastic"), default="plastic")
    args = parser.parse_args(argv)
    loads = code_loads()
    decks = OUT / "decks"
    decks.mkdir(parents=True, exist_ok=True)
    plan = runs(loads)
    plastic = plastic_runs(loads)
    for model in [m for _, m in plan] + plastic:
        (decks / f"{model.name}.inp").write_text(apdl_deck(model), encoding="ascii", newline="\n")
    if not args.mapdl:
        return
    target = OUT / "results.json"
    payload = json.loads(target.read_text(encoding="utf-8")) if target.is_file() else {}
    if args.part == "plastic":
        records, contour = [], None
        for model in plastic:
            deck = decks / f"{model.name}.inp"
            work = args.work / model.name
            evidence = solve(args.mapdl, deck, work, args.reuse)
            run = read_run(work)
            row = plastic_record(model, run)
            row.update(code=CODES[0], deck=f"decks/{deck.name}",
                       deck_sha256=hashlib.sha256(deck.read_bytes()).hexdigest(), **evidence)
            records.append(row)
            if model.export_mesh:
                contour = (run, model.load_kn, row["curve"][-1][0])
        payload["plastic"] = {"solved": dt.date.today().isoformat(), "yield_mpa": YIELD_MPA,
                              "ladder_mm": list(PLASTIC_LADDER_MM), "runs": records}
        if contour:
            plastic_contour_png(*contour[:1], OUT / "contour.png", contour[1], contour[2])
        target.write_text(json.dumps(payload, indent=1, sort_keys=True) + "\n", encoding="utf-8", newline="\n")
        return
    records = []
    for code, model in plan:
        deck = decks / f"{model.name}.inp"
        work = args.work / model.name
        evidence = solve(args.mapdl, deck, work, args.reuse)
        run = read_run(work)
        row = metrics(model, run)
        row.update(code=code, deck=f"decks/{deck.name}",
                   deck_sha256=hashlib.sha256(deck.read_bytes()).hexdigest(), **evidence)
        records.append(row)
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
    payload.update({"case": CASE, "codes": loads, "ladder_mm": list(LADDER_MM),
                    "solved": dt.date.today().isoformat(),
                    "host_note": "batch MAPDL on a licensed workstation; result files not committed",
                    "runs": records})
    target.write_text(json.dumps(payload, indent=1, sort_keys=True) + "\n", encoding="utf-8", newline="\n")


if __name__ == "__main__":
    main()
