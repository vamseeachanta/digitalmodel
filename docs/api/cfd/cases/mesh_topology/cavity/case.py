"""Laminar natural convection in a differentially heated square cavity.

Reference: de Vahl Davis, G. (1983). Natural convection of air in a square
cavity: a bench mark numerical solution. Int. J. Numer. Methods Fluids 3,
249-264. Ra = 1e5, Pr = 0.71; left wall hot, right wall cold, top and
bottom adiabatic, no slip everywhere.

Benchmark values at Ra = 1e5 (de Vahl Davis 1983, Table IV, extrapolated):

* mean Nusselt number on the hot wall      Nu_avg = 4.519
* max horizontal velocity on x = 0.5       u_max  = 34.73 at y = 0.855
* max vertical velocity on y = 0.5         v_max  = 68.59 at x = 0.066

Velocities are scaled by alpha / L. The case uses L = 1 m, Delta T = 1 K,
g = 9.81 m/s2, beta = 1e-3 1/K and sets nu so that Ra = 1e5 exactly.

Solver: buoyantBoussinesqSimpleFoam (OpenFOAM v2606), steady SIMPLE, second
order convection (linearUpwind), the same numerics on every mesh.
"""

from __future__ import annotations

import math
import re
import sys
from pathlib import Path

import numpy as np

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "common"))
import foam  # noqa: E402
import meshgen  # noqa: E402

RA = 1.0e5
PR = 0.71
L = 1.0
DT = 1.0
G = 9.81
BETA = 1.0e-3
T_REF = 300.0
NU = math.sqrt(G * BETA * DT * L ** 3 * PR / RA)
ALPHA = NU / PR
DEPTH = 0.01
WALL_BAND = 0.1  # wall band meshed at h/2 (fraction of L)

REFERENCE = {
    "source": "de Vahl Davis (1983), Int. J. Numer. Methods Fluids 3, 249-264, Ra = 1e5",
    "Nu_avg": 4.519,
    "u_max": 34.73,
    "y_umax": 0.855,
    "v_max": 68.59,
    "x_vmax": 0.066,
}

PATCHES = {
    "left": ("hot", "wall"),
    "right": ("cold", "wall"),
    "bottom": ("floor", "wall"),
    "top": ("ceiling", "wall"),
}

MAX_ITER = 20000

HDR = """FoamFile
{{
    version 2.0;
    format ascii;
    class {cls};
    location "{loc}";
    object {obj};
}}
"""


def spec(h: float) -> meshgen.Spec:
    b = WALL_BAND * L
    return meshgen.Spec(
        width=L, height=L, h=h,
        refine=[(0, 0, b, L), (L - b, 0, L, L), (0, 0, L, b), (0, L - b, L, L)],
        patches=dict(PATCHES), depth=DEPTH,
    )


def _w(path: Path, cls: str, obj: str, body: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(HDR.format(cls=cls, loc=path.parent.name, obj=obj) + body, encoding="utf-8")


def write_case(case: Path) -> None:
    """Fields and dictionaries; the mesh must already be in constant/polyMesh."""
    walls = ("hot", "cold", "floor", "ceiling")

    def bf(values: dict[str, str]) -> str:
        rows = "\n".join(f"    {p} {{ {values[p]} }}" for p in walls)
        return f"boundaryField\n{{\n{rows}\n    frontAndBack {{ type empty; }}\n}}\n"

    th, tc = T_REF + 0.5 * DT, T_REF - 0.5 * DT
    _w(case / "0" / "T", "volScalarField", "T",
       f"dimensions [0 0 0 1 0 0 0];\ninternalField uniform {T_REF};\n"
       + bf({"hot": f"type fixedValue; value uniform {th};",
             "cold": f"type fixedValue; value uniform {tc};",
             "floor": "type zeroGradient;", "ceiling": "type zeroGradient;"}))
    _w(case / "0" / "U", "volVectorField", "U",
       "dimensions [0 1 -1 0 0 0 0];\ninternalField uniform (0 0 0);\n"
       + bf({p: "type noSlip;" for p in walls}))
    _w(case / "0" / "p_rgh", "volScalarField", "p_rgh",
       "dimensions [0 2 -2 0 0 0 0];\ninternalField uniform 0;\n"
       + bf({p: "type fixedFluxPressure; value uniform 0;" for p in walls}))
    _w(case / "0" / "p", "volScalarField", "p",
       "dimensions [0 2 -2 0 0 0 0];\ninternalField uniform 0;\n"
       + bf({p: "type calculated; value uniform 0;" for p in walls}))
    _w(case / "0" / "alphat", "volScalarField", "alphat",
       "dimensions [0 2 -1 0 0 0 0];\ninternalField uniform 0;\n"
       + bf({p: "type calculated; value uniform 0;" for p in walls}))

    _w(case / "constant" / "transportProperties", "dictionary", "transportProperties",
       f"transportModel Newtonian;\nnu {NU:.10g};\nbeta {BETA:.10g};\nTRef {T_REF};\nPr {PR};\nPrt 0.85;\n")
    _w(case / "constant" / "turbulenceProperties", "dictionary", "turbulenceProperties",
       "simulationType laminar;\n")
    _w(case / "constant" / "g", "uniformDimensionedVectorField", "g",
       f"dimensions [0 1 -2 0 0 0 0];\nvalue (0 {-G} 0);\n")

    z = 0.5 * DEPTH
    _w(case / "system" / "controlDict", "dictionary", "controlDict",
       f"""application buoyantBoussinesqSimpleFoam;
startFrom startTime;
startTime 0;
stopAt endTime;
endTime {MAX_ITER};
deltaT 1;
writeControl timeStep;
writeInterval {MAX_ITER};
purgeWrite 0;
writeFormat ascii;
writePrecision 10;
timeFormat general;
runTimeModifiable false;
functions
{{
    centrelines
    {{
        type sets;
        libs (sampling);
        writeControl writeTime;
        interpolationScheme cellPoint;
        setFormat raw;
        fields (U T);
        sets
        {{
            vertical {{ type uniform; axis y; start (0.5 0 {z}); end (0.5 1 {z}); nPoints 801; }}
            horizontal {{ type uniform; axis x; start (0 0.5 {z}); end (1 0.5 {z}); nPoints 801; }}
        }}
    }}
    cellCentres
    {{
        type writeCellCentres;
        libs (fieldFunctionObjects);
        writeControl writeTime;
    }}
}}
""")
    _w(case / "system" / "fvSchemes", "dictionary", "fvSchemes",
       """ddtSchemes { default steadyState; }
gradSchemes { default Gauss linear; }
divSchemes
{
    default none;
    div(phi,U) bounded Gauss linearUpwind grad(U);
    div(phi,T) bounded Gauss linearUpwind grad(T);
    div((nuEff*dev2(T(grad(U))))) Gauss linear;
}
laplacianSchemes { default Gauss linear corrected; }
interpolationSchemes { default linear; }
snGradSchemes { default corrected; }
""")
    _w(case / "system" / "fvSolution", "dictionary", "fvSolution",
       """solvers
{
    p_rgh { solver GAMG; smoother DIC; tolerance 1e-10; relTol 0.01; }
    "(U|T)" { solver PBiCGStab; preconditioner DILU; tolerance 1e-12; relTol 0.1; }
}
SIMPLE
{
    momentumPredictor yes;
    nNonOrthogonalCorrectors 0;
    pRefCell 0;
    pRefValue 0;
    residualControl { p_rgh 1e-6; U 1e-7; T 1e-7; }
}
relaxationFactors
{
    fields { p_rgh 0.7; }
    equations { U 0.5; T 0.5; }
}
""")


def wall_nusselt(case: Path, patch: str) -> tuple[float, np.ndarray, np.ndarray]:
    """Area-mean and local Nu on a vertical wall from the wall-adjacent cell:
    Nu = |T_w - T_P| / d_n * L / Delta T, d_n the wall-normal centre distance."""
    mesh = case / "constant" / "polyMesh"
    tdir = foam.latest_time(case)
    bnd = foam.read_boundary(mesh / "boundary")[patch]
    start, n = bnd["startFace"], bnd["nFaces"]
    owner = foam.read_labels(mesh / "owner")[start:start + n]
    faces = foam.read_faces(mesh / "faces")[start:start + n]
    pts = foam.read_points(mesh / "points")
    cc = foam.read_internal(tdir / "C")[owner]
    t_cell = foam.read_internal(tdir / "T")[owner]
    t_wall = foam.read_patch_value(tdir / "T", patch, n)
    fc = np.array([pts[f].mean(axis=0) for f in faces])
    area = np.array([np.ptp(pts[f][:, 1]) * np.ptp(pts[f][:, 2]) for f in faces])
    dn = np.abs(cc[:, 0] - fc[:, 0])
    nu_local = np.abs(t_wall - t_cell) / dn * L / DT
    order = np.argsort(fc[:, 1])
    return float(np.sum(nu_local * area) / np.sum(area)), fc[order, 1], nu_local[order]


def _set_file(case: Path, name: str) -> Path:
    hits = sorted((case / "postProcessing" / "centrelines").glob(f"*/{name}*"))
    if not hits:
        raise FileNotFoundError(f"no {name} sample in {case}")
    return hits[-1]


def analyze(case: Path) -> dict:
    case = Path(case)
    log = case / "log.buoyantBoussinesqSimpleFoam"
    text = log.read_text(errors="replace")
    m = re.search(r"SIMPLE solution converged in (\d+) iterations", text)
    iters = int(m.group(1)) if m else len(re.findall(r"^Time = ", text, re.M))
    nu_hot, y_hot, nu_loc = wall_nusselt(case, "hot")
    nu_cold, _, _ = wall_nusselt(case, "cold")
    vert = np.loadtxt(_set_file(case, "vertical"))      # columns: y T Ux Uy Uz
    horz = np.loadtxt(_set_file(case, "horizontal"))
    scale = L / ALPHA
    y_u, u_max = foam.parabolic_peak(vert[:, 0], vert[:, 2] * scale)
    x_v, v_max = foam.parabolic_peak(horz[:, 0], horz[:, 3] * scale)
    out = {
        "converged": bool(m),
        "iterations": iters,
        "wall_time_s": foam.clock_time(log),
        "Nu_avg": nu_hot,
        "Nu_avg_cold": nu_cold,
        "energy_balance_pct": 100.0 * (nu_hot - nu_cold) / nu_hot,
        "u_max": u_max, "y_umax": y_u,
        "v_max": v_max, "x_vmax": x_v,
    }
    for k in ("Nu_avg", "u_max", "v_max"):
        out[f"{k}_err_pct"] = 100.0 * (out[k] - REFERENCE[k]) / REFERENCE[k]
    out["_profiles"] = {
        "hot_wall_y": y_hot.tolist(), "hot_wall_Nu": nu_loc.tolist(),
        "vertical_y": vert[:, 0].tolist(), "vertical_u": (vert[:, 2] * scale).tolist(),
        "horizontal_x": horz[:, 0].tolist(), "horizontal_v": (horz[:, 3] * scale).tolist(),
    }
    return out
