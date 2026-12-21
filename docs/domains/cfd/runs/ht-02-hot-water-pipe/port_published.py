"""HT-02 on the published mesh: port of Zenodo 7635861 (CC BY 4.0) from OpenFOAM 8 to v2606.

    python port_published.py <case> --mode free|forced --source <unpacked archive folder> [--run]

Keeps the published in-plane mesh, first-order convection, Euler time stepping
and water properties. Changes, all needed or made for cost:

1. ``ideasUnvToFoam`` has no ``-region`` option in v2606, so each region is
   imported in its own folder.
2. The mesh is cut to one axial layer (16 published); the air flow is two-dimensional.
3. ``sutherland`` with ``hConst`` is not available in the v2606 transient solver;
   JANAF coefficients with the same constant heat capacity replace it.
4. The water uses constant density instead of ``rPolynomial``.
5. Open bottom boundary (free mode) uses a total-pressure condition.
6. Fixed time step instead of a Courant limit of 0.1, which the 5 m/s water sets.
"""

from __future__ import annotations

import argparse
import copy
import json
import shutil
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import make_case as mc  # noqa: E402

of = mc.of
FOLDER = {"free": "FreeConvectionCHT", "forced": "ForcedConvectionCHT"}
MAP = {"air": {"airToCopper": ["airToCopperSalome_extruded"], "bottom": ["inlet_extruded"], "top": ["outlet_extruded"],
               "sides": ["top_extruded", "bottom_extruded"], "frontBack": ["mainFace", "mainFace_top"]},
       "copper": {"copperToWater": ["copperToWaterSalome_extruded"], "copperToAir": ["copperToAirSalome_extruded"],
                  "frontBack": ["mainFace", "mainFace_top"]},
       "water": {"waterToCopper": ["waterToCopperSalome_extruded"], "inlet": ["mainFace_top"], "outlet": ["mainFace"]}}
PAIR = {"airToCopper": ("copper", "copperToAir"), "copperToAir": ("air", "airToCopper"),
        "copperToWater": ("water", "waterToCopper"), "waterToCopper": ("copper", "copperToWater")}


def mesh(case, source):
    """Import each region, extrude its end face to one layer, rename the patches.

    After the extrusion mainFace lies at x = LX and mainFace_top at x = 0, the water inlet.
    """
    for r in mc.REGIONS:
        tmp = case / "import" / r
        base = {"application": "none", "startTime": 0, "endTime": 1, "deltaT": 1, "writeInterval": 1,
                "writePrecision": 12, "writeFormat": "binary"}
        for d in (tmp / "full", tmp / "layer"):
            of.write(d / "system/controlDict", base)
            shutil.copy(case / f"system/{r}/fvSchemes", d / "system/fvSchemes")
            of.write(d / "system/fvSolution", {})
        of.foam(f'ideasUnvToFoam "{Path(source).resolve()}/3DConformalUnvFiles/{r}.unv"', tmp / "full", "log.unv")
        of.write(tmp / "layer/system/extrudeMeshDict", {
            "constructFrom": "patch", "sourceCase": f'"{(tmp / "full").resolve()}"', "sourcePatches": "(mainFace)",
            "exposedPatchName": "mainFace_top", "flipNormals": True, "extrudeModel": "linearDirection", "nLayers": 1,
            "expansionRatio": 1, "linearDirectionCoeffs": {"direction": "(1 0 0)", "thickness": mc.LX},
            "mergeFaces": False, "mergeTol": 0})
        of.foam("extrudeMesh", tmp / "layer", "log.extrude")
        patches = []
        for name, olds in MAP[r].items():
            info = {"type": "empty" if name == "frontBack" else "patch"}
            if name in PAIR:
                info = {"type": "mappedWall", "sampleMode": "nearestPatchFace", "sampleRegion": PAIR[name][0],
                        "samplePatch": PAIR[name][1], "offsetMode": "uniform", "offset": "(0 0 0)"}
            patches.append({"name": name, "patchInfo": info, "constructFrom": "patches", "patches": tuple(olds)})
        of.write(tmp / "layer/system/createPatchDict", {"pointSync": False, "patches": patches})
        of.foam("createPatch -overwrite", tmp / "layer", "log.createPatch")
        dst = case / "constant" / r / "polyMesh"
        shutil.rmtree(dst, ignore_errors=True)
        shutil.copytree(tmp / "layer/constant/polyMesh", dst)
    shutil.rmtree(case / "import")


def write(case, mode, np=1):
    case = Path(case)
    s = mc.write(case, mode, "medium", np=np, upwind=True)
    water = copy.deepcopy(mc.WATER)
    water["mixture"]["transport"] = {"mu": 1.0e-3, "Pr": 0.7}          # as published
    water["mixture"]["equationOfState"]["rho"] = 991
    mc.constants(case, mode, water)
    for r in mc.REGIONS:
        (case / "system" / r / "blockMeshDict").unlink()
    s.update(grid="published", refinement=None, cells_around=139, radial_cells=None, source="Zenodo 7635861, CC BY 4.0")
    (case / "case_setup.json").write_text(json.dumps(s, indent=2) + "\n", encoding="utf-8")
    return s


if __name__ == "__main__":
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("case", type=Path)
    ap.add_argument("--mode", choices=FOLDER, required=True)
    ap.add_argument("--source", type=Path, required=True)
    ap.add_argument("--np", type=int, default=1)
    ap.add_argument("--run", action="store_true")
    a = ap.parse_args()
    write(a.case, a.mode, a.np)
    mesh(a.case, a.source / FOLDER[a.mode])
    if a.run:
        print(json.dumps(of.execute(a.case, mc.REGIONS, a.np, "chtMultiRegionFoam", [])))
