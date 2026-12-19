"""Write an OpenFOAM v2606 calm-water resistance case (LTS interFoam, half domain) for one grid.

The case is derived from the v2606 ``multiphase/interFoam/RAS/DTCHull`` tutorial
(LTS ``localEuler``, k-omega SST, MULES VoF, half domain with a symmetry plane),
changed as follows:

* hull: any closed STL with the bow at +x, AP at x = 0, calm waterline z = 0,
  already at the run attitude (``jbc_geometry.py`` writes it for JBC);
* smooth-wall ``nutkWallFunction`` (the tutorial uses a rough wall) with prism
  layers of constant first-layer thickness on every grid, sized for a y+ target;
* a grid family with a constant refinement ratio: every cell size (background,
  hull zone, free-surface band) is ``base / ratio**level``, so the three grids
  are geometrically similar except for the fixed near-wall layer;
* parallel snappyHexMesh and a function-object write policy that suits
  ``scripts/cfd/rerun_case.sh`` (only the final time is written).

All mesh rules are in units of Lpp and of the Kelvin wavelength
lambda = 2 pi Fr^2 Lpp, so the same rules apply to a client hull of similar form
(see MESH_RULES and the README).

    python jbc_case.py --stl hull.stl --grid medium --out <case dir>
"""

from __future__ import annotations

import argparse
import json
import math
import shutil
from pathlib import Path

# Case 1.1a, Tokyo 2015 (https://t2015.nmri.go.jp/Instructions_JBC/Case_1-1a.html).
CONDITION = {
    "lpp_m": 7.0,
    "U_mps": 1.179,
    "rho_kgm3": 998.2,
    "nu_m2s": 1.107e-6,
    "g_mps2": 9.80,
    "s0_m2": 0.2494 * 7.0**2,  # wetted area at rest, without ESD
}

# Mesh rules, nondimensional. "lpp" multiplies Lpp; hull spans x = 0 .. ~1.02 Lpp.
MESH_RULES = {
    "domain_lpp": {"x": [-2.0, 2.5], "y": [-1.2, 0.0], "z": [-1.0, 0.5]},
    "h0_lpp_medium": 0.07,           # background cell, medium grid
    "ratio": math.sqrt(2.0),         # grid refinement ratio in h
    # nested refineMesh boxes (x-y halving each); the last two give hull-zone cells h0/16
    "boxes_lpp": [
        {"x": [-1.0, 2.0], "y": [-0.75, 0.0], "z": [-0.36, 0.22]},
        {"x": [-0.5, 1.5], "y": [-0.40, 0.0], "z": [-0.17, 0.09]},
        {"x": [-0.25, 1.25], "y": [-0.20, 0.0], "z": [-0.115, 0.05]},
        {"x": [-0.07, 1.085], "y": [-0.115, 0.0], "z": [-0.093, 0.043],
         "fs": {"x": [-0.40, 1.10], "y": [-0.25, 0.0]}},
    ],
    # vertical layout (z / Lpp): hull zone uniform at h0/16, free-surface band at h0/fs_div
    "z_hull_zone_lpp": [-0.093, 0.043],
    "z_fs_band_lpp": [-0.005, 0.007],
    "fs_div": 80,
    "hull_surface_level": [1, 1],    # snappy (min max) on top of the h0/16 hull zone
    "resolve_feature_angle_deg": 30,
    "yplus_target": 60.0,            # wall functions; first-cell centre
    "layer_expansion": 1.3,
    "last_layer_frac": 0.5,          # last layer thickness / hull surface cell
    # Vertical-velocity damping zones (coded fvOption): outlet x < x_out, inlet x > x_in, side y < y_side.
    # Quadratic ramp from 0 at the zone edge to lambda at the boundary; lambda in units of U/Lpp.
    # The tutorial set-up has none, and an undamped LTS run sloshed at domain scale.
    "damping": {"x_out_lpp": -1.0, "x_in_lpp": 1.75, "y_side_lpp": -0.8, "lambda_U_over_L": 30.0},
}

GRIDS = {"coarse": -1, "medium": 0, "fine": 1}


def _geometric(length: float, a: float, b: float) -> tuple[int, float]:
    """Cells and simpleGrading (last/first) for a block of `length` from size a to size b."""
    if abs(b - a) < 1e-12 * a:
        return max(1, round(length / a)), 1.0
    r = (length - a) / (length - b)
    n = max(1, round(1 + math.log(b / a) / math.log(r)))
    return n, b / a


def plan(grid: str, rules=MESH_RULES, cond=CONDITION) -> dict:
    L = cond["lpp_m"]
    lev = GRIDS[grid]
    h0 = rules["h0_lpp_medium"] * L / rules["ratio"] ** lev
    hz = h0 / 16.0
    dzfs = h0 / rules["fs_div"]
    fr = cond["U_mps"] / math.sqrt(cond["g_mps2"] * L)
    lam = 2 * math.pi * fr**2 * L
    re = cond["U_mps"] * L / cond["nu_m2s"]
    cf = 0.075 / (math.log10(re) - 2) ** 2
    utau = cond["U_mps"] * math.sqrt(cf / 2)
    y1 = 2 * rules["yplus_target"] * cond["nu_m2s"] / utau  # first-layer thickness, centre at y+ target
    hs = hz / 2 ** rules["hull_surface_level"][0]
    nl = max(2, round(1 + math.log(rules["last_layer_frac"] * hs / y1) / math.log(rules["layer_expansion"])))
    return {"grid": grid, "level": lev, "h0_m": h0, "hull_zone_m": hz, "fs_dz_m": dzfs, "Fr": fr,
            "Re": re, "kelvin_wavelength_m": lam, "cells_per_wavelength_hull_zone": lam / hz,
            "cells_per_wavelength_fs_box": lam / hz, "cf_ittc57": cf, "u_tau_mps": utau,
            "first_layer_m": y1, "n_layers": nl, "layer_expansion": rules["layer_expansion"]}


def block_mesh(p: dict, rules=MESH_RULES, L=CONDITION["lpp_m"]) -> str:
    d = {k: [v * L for v in vals] for k, vals in rules["domain_lpp"].items()}
    h0, hz, dzfs = p["h0_m"], p["hull_zone_m"], p["fs_dz_m"]
    zh = [v * L for v in rules["z_hull_zone_lpp"]]
    zf = [v * L for v in rules["z_fs_band_lpp"]]
    # z blocks: bottom (graded h0 -> hz), hull zone below FS, FS band, hull zone above FS, top (hz -> h0)
    zs = [d["z"][0], zh[0], zf[0], zf[1], zh[1], d["z"][1]]
    nb, gb = _geometric(zs[1] - zs[0], h0, hz)
    n1, g1 = _geometric(zs[2] - zs[1], hz, dzfs * 1.0)
    n1 = max(n1, round((zs[2] - zs[1]) / hz))
    n2 = round((zs[3] - zs[2]) / dzfs)
    n3, g3 = _geometric(zs[4] - zs[3], dzfs, hz)
    n3 = max(n3, round((zs[4] - zs[3]) / hz))
    nt, gt = _geometric(zs[5] - zs[4], hz, h0)
    # Below and above the FS band, grade the hull-zone blocks from hz down to the FS cell over the last cells.
    zb = [(nb, gb), (n1, dzfs / hz if n1 > 1 else 1.0), (n2, 1.0), (n3, hz / dzfs if n3 > 1 else 1.0), (nt, gt)]
    # Keep the hull zone close to uniform hz: grade only when the block is long enough.
    nx = round((d["x"][1] - d["x"][0]) / h0)
    ny = round((d["y"][1] - d["y"][0]) / h0)
    x0, x1 = d["x"]
    y0, y1 = d["y"]
    verts = []
    for z in zs:
        verts += [(x0, y0, z), (x1, y0, z), (x1, y1, z), (x0, y1, z)]
    vtxt = "\n".join(f"    ({a:.6g} {b:.6g} {c:.6g})" for a, b, c in verts)
    blocks = []
    for i, (n, g) in enumerate(zb):
        o = 4 * i
        blocks.append(f"    hex ({o} {o+1} {o+2} {o+3} {o+4} {o+5} {o+6} {o+7}) ({nx} {ny} {n}) "
                      f"simpleGrading (1 1 {g:.6g})")

    def faces(fn):
        return "\n".join("            " + fn(4 * i) for i in range(len(zb)))

    return f"""{HEADER('blockMeshDict')}
scale 1;
vertices
(
{vtxt}
);
blocks
(
{chr(10).join(blocks)}
);
boundary
(
    atmosphere {{ type patch; faces ( ({4*len(zb)} {4*len(zb)+1} {4*len(zb)+2} {4*len(zb)+3}) ); }}
    inlet {{ type patch; faces (
{faces(lambda o: f"({o+1} {o+2} {o+6} {o+5})")}
    ); }}
    outlet {{ type patch; faces (
{faces(lambda o: f"({o} {o+4} {o+7} {o+3})")}
    ); }}
    bottom {{ type symmetryPlane; faces ( (0 3 2 1) ); }}
    side {{ type symmetryPlane; faces (
{faces(lambda o: f"({o} {o+1} {o+5} {o+4})")}
    ); }}
    midPlane {{ type symmetry; faces (
{faces(lambda o: f"({o+3} {o+7} {o+6} {o+2})")}
    ); }}
);
""", {"nx": nx, "ny": ny, "nz": [n for n, _ in zb], "z_breaks_m": zs}


RETYPE_MIDPLANE = r'''"""Retype patch midPlane from symmetryPlane to symmetry in a source case (mesh and fields).

mapFieldsPar cannot map between the two constraint types; earlier grids used symmetryPlane.
"""
import re, sys
from pathlib import Path
case = Path(sys.argv[1])
n = 0
for f in [case / "constant/polyMesh/boundary"] + [p for p in case.glob("[0-9]*/*") if p.is_file()]:
    b = f.read_bytes()
    nb = re.sub(rb"(midPlane\s*\{[^}]*?type\s+)symmetryPlane", rb"\1symmetry", b, count=1, flags=re.S)
    nb = re.sub(rb"(midPlane\s*\{[^}]*?inGroups\s+[^;]*?)symmetryPlane", rb"\1symmetry", nb, count=1, flags=re.S)
    if nb != b:
        f.write_bytes(nb)
        n += 1
print(f"midPlane retyped in {n} files")
'''


def HEADER(obj: str, cls: str = "dictionary", loc: str | None = None) -> str:
    l = f'    location    "{loc}";\n' if loc else ""
    return (f"FoamFile\n{{\n    version     2.0;\n    format      ascii;\n    class       {cls};\n{l}"
            f"    object      {obj};\n}}\n")


def write_case(stl: Path, grid: str, out: Path, np_: int = 16, end_time: int = 4000,
               warm: Path | None = None) -> dict:
    cond, rules = CONDITION, MESH_RULES
    L, U = cond["lpp_m"], cond["U_mps"]
    p = plan(grid)
    if out.exists():
        raise SystemExit(f"{out} exists")
    for sub in ("system", "constant/triSurface", "0.orig"):
        (out / sub).mkdir(parents=True)
    shutil.copy(stl, out / "constant/triSurface/hull.stl")

    bm, bm_info = block_mesh(p)
    p["blockMesh"] = bm_info
    (out / "system/blockMeshDict").write_text(bm)

    # refineMesh boxes: one topoSet + refineMesh per box; the last box adds the wide FS-band box.
    zf = [v * L for v in rules["z_fs_band_lpp"]]
    nbox = 0
    for b in rules["boxes_lpp"]:
        sources = [f"{{ source boxToCell; box ({b['x'][0]*L:.6g} {b['y'][0]*L:.6g} {b['z'][0]*L:.6g}) "
                   f"({b['x'][1]*L:.6g} {b['y'][1]*L:.6g} {b['z'][1]*L:.6g}); }}"]
        if "fs" in b:
            fs = b["fs"]
            sources.append(f"{{ source boxToCell; box ({fs['x'][0]*L:.6g} {fs['y'][0]*L:.6g} {zf[0]:.6g}) "
                           f"({fs['x'][1]*L:.6g} {fs['y'][1]*L:.6g} {zf[1]:.6g}); }}")
        nbox += 1
        actions = "\n".join(
            f"    {{ name c0; type cellSet; action {'new' if i == 0 else 'add'}; source {s[s.index('source')+7:s.index(';')]}; "
            f"{s[s.index(';')+1:].rstrip('} ').strip()} }}" for i, s in enumerate(sources))
        (out / f"system/topoSetDict.{nbox}").write_text(f"{HEADER('topoSetDict')}\nactions\n(\n{actions}\n);\n")
    (out / "system/refineMeshDict").write_text(f"""{HEADER('refineMeshDict')}
set c0;
coordinateSystem global;
globalCoeffs {{ tan1 (1 0 0); tan2 (0 1 0); }}
directions (tan1 tan2);
useHexTopology no;
geometricCut yes;
writeMesh no;
""")
    (out / "system/surfaceFeatureExtractDict").write_text(f"""{HEADER('surfaceFeatureExtractDict')}
hull.stl
{{
    extractionMethod extractFromSurface;
    includedAngle 150;
    subsetFeatures {{ nonManifoldEdges no; openEdges yes; }}
    writeObj no;
}}
""")
    lo, hi = rules["hull_surface_level"]
    (out / "system/snappyHexMeshDict").write_text(f"""{HEADER('snappyHexMeshDict')}
castellatedMesh true;
snap true;
addLayers true;
geometry
{{
    hull.stl {{ type triSurfaceMesh; name hull; regions {{ hull {{ name hull; }} deck {{ name deck; }} }} }}
}}
castellatedMeshControls
{{
    maxLocalCells 4000000;
    maxGlobalCells 40000000;
    minRefinementCells 0;
    nCellsBetweenLevels 3;
    features ( {{ file "hull.eMesh"; level {hi}; }} );
    refinementSurfaces {{ hull {{ level ({lo} {hi}); patchInfo {{ type wall; }}
        regions {{ deck {{ level ({lo} {hi}); patchInfo {{ type wall; }} }} }} }} }}
    resolveFeatureAngle {rules['resolve_feature_angle_deg']};
    refinementRegions {{ }}
    locationInMesh ({-0.5*L:.6g} {-0.3*L:.6g} {-0.05*L:.6g});
    allowFreeStandingZoneFaces true;
}}
snapControls
{{
    nSmoothPatch 3;
    tolerance 1.0;
    nSolveIter 100;
    nRelaxIter 5;
    nFeatureSnapIter 10;
    implicitFeatureSnap false;
    explicitFeatureSnap true;
    multiRegionFeatureSnap false;
}}
addLayersControls
{{
    relativeSizes false;
    layers {{ hull {{ nSurfaceLayers {p['n_layers']}; }} }}
    firstLayerThickness {p['first_layer_m']:.6g};
    expansionRatio {p['layer_expansion']};
    minThickness {0.3*p['first_layer_m']:.6g};
    nGrow 0;
    featureAngle 120;
    slipFeatureAngle 30;
    nRelaxIter 5;
    nSmoothSurfaceNormals 1;
    nSmoothNormals 3;
    nSmoothThickness 10;
    maxFaceThicknessRatio 0.5;
    maxThicknessToMedialRatio 0.3;
    minMedialAxisAngle 90;
    nBufferCellsNoExtrude 0;
    nMedialAxisIter 10;
    nLayerIter 50;
    nRelaxedIter 20;
}}
meshQualityControls
{{
    maxNonOrtho 65;
    maxBoundarySkewness 20;
    maxInternalSkewness 4;
    maxConcave 80;
    minVol 1e-13;
    minTetQuality 1e-15;
    minArea -1;
    minTwist 0.02;
    minDeterminant 0.001;
    minFaceWeight 0.05;
    minVolRatio 0.01;
    minTriangleTwist -1;
    nSmoothScale 4;
    errorReduction 0.75;
    relaxed {{ maxNonOrtho 75; }}
}}
mergeTolerance 1e-6;
""")
    (out / "system/decomposeParDict").write_text(f"{HEADER('decomposeParDict')}\nnumberOfSubdomains {np_};\nmethod scotch;\n")
    rho = cond["rho_kgm3"]
    (out / "system/controlDict").write_text(f"""{HEADER('controlDict')}
application interFoam;
startFrom latestTime;
startTime 0;
stopAt endTime;
endTime {end_time};
deltaT 1;
writeControl timeStep;
writeInterval {end_time};
purgeWrite 0;
writeFormat binary;
writePrecision 8;
writeCompression off;
timeFormat general;
timePrecision 6;
runTimeModifiable yes;
functions
{{
    forces
    {{
        type forces; libs (forces); patches (hull); rhoInf {rho};  // rho: the VoF mixture density field
        log on; writeControl timeStep; writeInterval 1; CofR ({0.5*L:.6g} 0 0);
    }}
}}
""")
    (out / "system/fvSchemes").write_text(f"""{HEADER('fvSchemes')}
ddtSchemes {{ default localEuler; }}
gradSchemes {{ default Gauss linear; limitedGrad cellLimited Gauss linear 1; }}
divSchemes
{{
    div(rhoPhi,U) Gauss linearUpwind grad(U);
    div(phi,alpha) Gauss vanLeer;
    div(phirb,alpha) Gauss linear;
    div(phi,k) Gauss linearUpwind limitedGrad;
    div(phi,omega) Gauss linearUpwind limitedGrad;
    div(((rho*nuEff)*dev2(T(grad(U))))) Gauss linear;
}}
laplacianSchemes {{ default Gauss linear limited corrected 0.5; }}
interpolationSchemes {{ default linear; }}
snGradSchemes {{ default limited corrected 0.5; }}
wallDist {{ method meshWave; }}
""")
    tut = Path("/usr/lib/openfoam/openfoam2606/tutorials/multiphase/interFoam/RAS/DTCHull/system/fvSolution")
    fvs = tut.read_text(encoding="utf-8")
    fvs = fvs.replace("nNonOrthogonalCorrectors 0;", "nNonOrthogonalCorrectors 1;")
    (out / "system/fvSolution").write_text(fvs, encoding="utf-8")
    dmp = rules.get("damping")
    if dmp:
        d = {k: [v * L for v in vals] for k, vals in rules["domain_lpp"].items()}
        lam = dmp["lambda_U_over_L"] * U / L
        (out / "system/fvOptions").write_text(f"""{HEADER('fvOptions')}
verticalDamping
{{
    type vectorCodedSource;
    active true;
    name verticalDamping;
    vectorCodedSourceCoeffs
    {{
        selectionMode all;
        fields (U);
        codeInclude #{{ #}};
        codeCorrect #{{ #}};
        codeConstrain #{{ #}};
        codeAddSupRho
        #{{
            // Explicit vertical-momentum sink -lambda(x, y) rho w e_z. The coefficient is capped at
            // 0.5/dt_local (LTS rDeltaT) for stability. The matrix diagonal is left alone so the
            // pressure-velocity coupling is unchanged (an implicit diagonal sink choked the outflow).
            const vectorField& C = mesh_.C();
            const scalarField& V = mesh_.V();
            const vectorField& Uc = eqn.psi().primitiveField();
            const scalarField* rDt = nullptr;
            if (mesh_.foundObject<volScalarField>("rDeltaT"))
            {{
                rDt = &mesh_.lookupObject<volScalarField>("rDeltaT").primitiveField();
            }}
            vectorField& src = eqn.source();
            const scalar xo = {dmp['x_out_lpp']*L:.6g}, xmin = {d['x'][0]:.6g};
            const scalar xi = {dmp['x_in_lpp']*L:.6g}, xmax = {d['x'][1]:.6g};
            const scalar ys = {dmp['y_side_lpp']*L:.6g}, ymin = {d['y'][0]:.6g};
            forAll(C, i)
            {{
                scalar s = max((xo - C[i].x())/(xo - xmin), (C[i].x() - xi)/(xmax - xi));
                s = max(s, (ys - C[i].y())/(ys - ymin));
                if (s <= 0) continue;
                s = min(s, scalar(1));
                scalar lam = {lam:.6g}*sqr(s);
                if (rDt) lam = min(lam, 0.5*(*rDt)[i]);
                // eqn += f V with f = -lam rho w e_z  ->  source -= f V
                src[i] += vector(0, 0, lam*rho[i]*Uc[i].z()*V[i]);
            }}
        #}};
    }}
}}
""")
    (out / "system/setFieldsDict").write_text(f"""{HEADER('setFieldsDict')}
defaultFieldValues ( volScalarFieldValue alpha.water 0 );
regions
(
    boxToCell {{ box (-999 -999 -999) (999 999 0); fieldValues ( volScalarFieldValue alpha.water 1 ); }}
    boxToFace {{ box (-999 -999 -999) (999 999 0); fieldValues ( volScalarFieldValue alpha.water 1 ); }}
);
""")
    nu_w = cond["nu_m2s"]
    (out / "constant/transportProperties").write_text(f"""{HEADER('transportProperties')}
phases (water air);
water {{ transportModel Newtonian; nu {nu_w}; rho {rho}; }}
air {{ transportModel Newtonian; nu 1.48e-05; rho 1; }}
sigma 0;
""")
    (out / "constant/turbulenceProperties").write_text(
        f"{HEADER('turbulenceProperties')}\nsimulationType RAS;\nRAS {{ RASModel kOmegaSST; turbulence on; printCoeffs on; }}\n")
    (out / "constant/g").write_text(
        f"{HEADER('g', 'uniformDimensionedVectorField', 'constant')}\ndimensions [0 1 -2 0 0 0 0];\nvalue (0 0 {-cond['g_mps2']});\n")
    (out / "constant/hRef").write_text(
        f"{HEADER('hRef', 'uniformDimensionedScalarField', 'constant')}\ndimensions [0 1 0 0 0 0 0];\nvalue 0;\n")

    # Inflow turbulence: 1 % intensity, viscosity ratio 1 (tutorial-like small values).
    k_in = 1.5 * (0.01 * U) ** 2
    om_in = k_in / (1.0 * nu_w)
    common = '#includeEtc "caseDicts/setConstraintTypes"'
    fields = {
        "U": ("volVectorField", "[0 1 -1 0 0 0 0]", f"uniform ({-U} 0 0)", f"""
    inlet {{ type fixedValue; value $internalField; }}
    outlet {{ type outletPhaseMeanVelocity; alpha alpha.water; Umean {U}; value $internalField; }}
    atmosphere {{ type pressureInletOutletVelocity; value uniform (0 0 0); }}
    "(hull|deck)" {{ type movingWallVelocity; value uniform (0 0 0); }}"""),
        "alpha.water": ("volScalarField", "[0 0 0 0 0 0 0]", "uniform 0", """
    inlet { type fixedValue; value $internalField; }
    outlet { type variableHeightFlowRate; lowerBound 0; upperBound 1; value $internalField; }
    atmosphere { type inletOutlet; inletValue $internalField; value $internalField; }
    "(hull|deck)" { type zeroGradient; }"""),
        "p_rgh": ("volScalarField", "[1 -1 -2 0 0 0 0]", "uniform 0", """
    inlet { type fixedFluxPressure; value $internalField; }
    outlet { type zeroGradient; }
    atmosphere { type totalPressure; p0 uniform 0; }
    "(hull|deck)" { type fixedFluxPressure; value $internalField; }"""),
        "k": ("volScalarField", "[0 2 -2 0 0 0 0]", f"uniform {k_in:.6g}", """
    inlet { type fixedValue; value $internalField; }
    outlet { type inletOutlet; inletValue $internalField; value $internalField; }
    atmosphere { type inletOutlet; inletValue $internalField; value $internalField; }
    "(hull|deck)" { type kqRWallFunction; value $internalField; }"""),
        "omega": ("volScalarField", "[0 0 -1 0 0 0 0]", f"uniform {om_in:.6g}", """
    inlet { type fixedValue; value $internalField; }
    outlet { type inletOutlet; inletValue $internalField; value $internalField; }
    atmosphere { type inletOutlet; inletValue $internalField; value $internalField; }
    "(hull|deck)" { type omegaWallFunction; value $internalField; }"""),
        "nut": ("volScalarField", "[0 2 -1 0 0 0 0]", "uniform 0", """
    inlet { type calculated; value $internalField; }
    outlet { type calculated; value $internalField; }
    atmosphere { type calculated; value $internalField; }
    "(hull|deck)" { type nutkWallFunction; value $internalField; }"""),
    }
    for name, (cls, dims, internal, bcs) in fields.items():
        (out / f"0.orig/{name}").write_text(
            f"{HEADER(name, cls, '0')}\ndimensions {dims};\ninternalField {internal};\nboundaryField\n{{\n    {common}\n{bcs}\n}}\n")

    allrun = out / "Allrun"
    refine_loop = " ".join(str(i) for i in range(1, nbox + 1))
    warm_block = ""
    if warm:
        # Warm start: map the final fields of a coarser grid (rerun_case.sh final.tar.zst) onto
        # this mesh after setFields. The convergence rule is still applied to this run in full.
        shutil.copy(warm, out / "warm_source.tar.zst")
        (out / "system/retype_midplane.py").write_text(RETYPE_MIDPLANE)
        warm_block = """mkdir -p warmSource/system && cp system/controlDict system/fvSchemes system/fvSolution warmSource/system/
zstd -dc warm_source.tar.zst | tar -C warmSource -xf -
cp system/decomposeParDict warmSource/system/
python3 -I system/retype_midplane.py warmSource || exit 1
runApplication -s warm decomposePar -case warmSource -latestTime
runParallel mapFieldsPar warmSource -consistent -sourceTime latestTime -fields '(U p_rgh alpha.water k omega nut)' || exit 1
"""
    allrun.write_text(f"""#!/bin/sh
# JBC calm-water resistance, grid {grid}. Generated by jbc_case.py; see the README.
cd "${{0%/*}}" || exit
. ${{WM_PROJECT_DIR:?}}/bin/tools/RunFunctions

runApplication surfaceCheck constant/triSurface/hull.stl
runApplication surfaceFeatureExtract
runApplication blockMesh
for i in {refine_loop}
do
    runApplication -s "$i" topoSet -dict system/topoSetDict.$i
    runApplication -s "$i" refineMesh -dict system/refineMeshDict -overwrite
done
runApplication -s background checkMesh -constant

runApplication decomposePar -force
runParallel snappyHexMesh -overwrite
runParallel -s snappy checkMesh -constant
restore0Dir -processor
runParallel setFields
{warm_block}runParallel renumberMesh -overwrite
runParallel $(getApplication)
runApplication reconstructParMesh -constant
runApplication reconstructPar -latestTime
""")
    allrun.chmod(0o755)
    (out / "Allclean").write_text('#!/bin/sh\ncd "${0%/*}" || exit\n. ${WM_PROJECT_DIR:?}/bin/tools/CleanFunctions\ncleanCase0\n')
    (out / "Allclean").chmod(0o755)
    p["warm_start"] = str(warm) if warm else None
    p["condition"] = cond
    p["rules"] = rules
    (out / "case_plan.json").write_text(json.dumps(p, indent=2))
    return p


def main(argv=None) -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--stl", type=Path, required=True)
    ap.add_argument("--grid", choices=list(GRIDS), required=True)
    ap.add_argument("--out", type=Path, required=True)
    ap.add_argument("--np", type=int, default=16)
    ap.add_argument("--end-time", type=int, default=4000)
    ap.add_argument("--warm", type=Path, help="final.tar.zst of a coarser grid to map as initial fields")
    ap.add_argument("--plan-only", action="store_true")
    a = ap.parse_args(argv)
    if a.plan_only:
        p = plan(a.grid)
        p["blockMesh"] = block_mesh(p)[1]
        print(json.dumps(p, indent=2))
        return 0
    print(json.dumps(write_case(a.stl, a.grid, a.out, a.np, a.end_time, a.warm), indent=2, default=str))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
