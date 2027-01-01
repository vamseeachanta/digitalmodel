#!/usr/bin/env python3
"""Run Capytaine and pyHAMS on the public truncated cylinder; write common-schema results.

Body: the case 2.1 cylinder of ``scripts/oss_pilots/pyhams_cylinder_pilot.py``
(#5779): radius 1 m, draft 0.5 m, axis at still water level, in 10 m of water,
density 1000 kg/m3, g = 9.81 m/s2. It floats freely with its centre of gravity
at the waterline centre (0, 0, 0) and mass rho V of the exact cylinder.
The heave added mass and damping have an independent reference, the
eigenfunction solution in ``hydrodynamics.diffraction.analytical_cylinder``
(Yeung 1981), written here as a third result named ``analytical``.

Grid: omega = 0.50 to 4.50 rad/s in 0.25 rad/s steps (17 periods), heading
0 deg. The first irregular frequency of this cylinder (interior Dirichlet mode,
omega^2 = g k coth(k d), k = 2.405 / a) is near 5.3 rad/s; the grid stops
below it because neither program here removes irregular frequencies.

Meshes: coarse 32 x 6 x 6 (384 panels) and fine 48 x 9 x 9 (864 panels), the
same panels for both programs. Each program reports its own coefficients; the
heave RAO and heave natural period are formed from them with the same mass
and closed-form restoring (inputs to the motion equation, not results):

    RAO3 = |X3| / |C33 - omega^2 (m + A33) - i omega B33|
    natural period: omega^2 (m + A33(omega)) = C33, A33 interpolated linearly

HAMS does not compute hydrostatics, so the pyHAMS result has none and the
scorer reports them as not compared. Capytaine's come from its own
``compute_hydrostatics``.

Needs capytaine 3.1.0 and pyhams 1.3.1. Their published metadata does not
require numpy 2 (both resolve with numpy 1.26.4 on Python 3.12); run them in
their own environment so the solver installs leave the project's untouched::

    uv venv bem && VIRTUAL_ENV=bem uv pip install pyhams==1.3.1 capytaine==3.1.0 pyyaml
    bem/bin/python benchmarks/hydrodynamics/diffraction/generate_cylinder.py
"""

from __future__ import annotations

import argparse
import json
import math
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
OUT = HERE / "cylinder_r1_t0.5_d10"
sys.path.insert(0, str(ROOT / "scripts" / "oss_pilots"))

import pyhams_cylinder_pilot as pilot  # noqa: E402

RADIUS, DRAFT, DEPTH, RHO, G = pilot.RADIUS, pilot.DRAFT, 10.0, pilot.RHO, pilot.G
OMEGAS = [0.5 + 0.25 * i for i in range(17)]  # rad/s, ascending
MESHES = {"coarse": (32, 6, 6), "fine": (48, 9, 9)}
VOLUME = math.pi * RADIUS**2 * DRAFT  # m3, exact cylinder
MASS = RHO * VOLUME  # kg
C33 = RHO * G * math.pi * RADIUS**2  # N/m
# From the keel: KB = draft/2, BM = r^2/(4 draft), KG = draft (CoG at the waterline):
# GM = 0.25 + 0.5 - 0.5 = 0.25 m; C44 = C55 = rho g V GM, N m/rad.
GM = DRAFT / 2 + RADIUS**2 / (4 * DRAFT) - DRAFT
C44 = C55 = RHO * G * VOLUME * GM


def _order(omegas):
    """Indices that sort the omega grid by ascending period."""
    return sorted(range(len(omegas)), key=lambda i: 2 * math.pi / omegas[i])


def heave_rao(x3, a33, b33, omegas):
    return [abs(x) / abs(complex(C33 - w * w * (MASS + a), -w * b))
            for x, a, b, w in zip(x3, a33, b33, omegas)]


def heave_natural_period(a33, omegas):
    """Root of f(w) = w^2 (m + A33(w)) - C33 on the grid, A33 linear between points."""
    f = [w * w * (MASS + a) - C33 for w, a in zip(omegas, a33)]
    for i in range(len(f) - 1):
        if f[i] <= 0 < f[i + 1]:
            lo, hi = omegas[i], omegas[i + 1]
            for _ in range(80):
                mid = 0.5 * (lo + hi)
                a = a33[i] + (a33[i + 1] - a33[i]) * (mid - omegas[i]) / (omegas[i + 1] - omegas[i])
                if mid * mid * (MASS + a) - C33 > 0:
                    hi = mid
                else:
                    lo = mid
            return 2 * math.pi / (0.5 * (lo + hi))
    raise RuntimeError("heave natural frequency lies outside the grid")


def _result(solver, version, mesh_label, panels, raw):
    """Common schema, periods ascending."""
    idx = _order(OMEGAS)
    pick = lambda seq: [float(seq[i]) for i in idx]  # noqa: E731
    out = {"solver": solver, "version": version,
           "body": "truncated vertical cylinder r 1 m, draft 0.5 m, depth 10 m, rho 1000, g 9.81",
           "mesh": {"label": mesh_label, "panels": panels},
           "periods_s": [2 * math.pi / OMEGAS[i] for i in idx], "headings_deg": [0.0],
           "cog_m": [0.0, 0.0, 0.0],
           "added_mass": {"surge": pick(raw["A11_kg"]), "heave": pick(raw["A33_kg"])},
           "damping": {"surge": pick(raw["B11_Ns_m"]), "heave": pick(raw["B33_Ns_m"])}}
    if "X3_N_m" in raw:
        out["excitation"] = {"surge": [pick(raw["X1_N_m"])], "heave": [pick(raw["X3_N_m"])]}
        out["rao"] = {"heave": [pick(heave_rao(raw["X3_N_m"], raw["A33_kg"], raw["B33_Ns_m"], OMEGAS))]}
    out["natural_periods_s"] = {"heave": heave_natural_period(raw["A33_kg"], OMEGAS)}
    out["units"] = {"added_mass": "kg", "damping": "N s/m", "excitation": "N/m",
                    "rao": "m/m", "hydrostatics": "m3, m2, N/m, N m/rad"}
    return out


def run_capytaine(mesh):
    import capytaine as cpt
    import numpy as np

    raw = pilot.run_capytaine(DEPTH, OMEGAS, mesh)
    nodes, panels = pilot.cylinder_panels(RADIUS, DRAFT, *mesh)
    faces = [[v - 1 for v in p] + [p[-1] - 1] * (4 - len(p)) for p in panels]
    body = cpt.FloatingBody(mesh=cpt.Mesh(vertices=np.array(nodes), faces=np.array(faces)),
                            dofs=cpt.rigid_body_dofs(rotation_center=(0.0, 0.0, 0.0)),
                            center_of_mass=(0.0, 0.0, 0.0), mass=MASS)
    hs = body.compute_hydrostatics(rho=RHO, g=G)
    k = np.asarray(hs["hydrostatic_stiffness"])
    result = _result("capytaine", raw["capytaine_version"], "", raw["panels"], raw)
    result["hydrostatics"] = {"displacement_m3": float(hs["disp_volume"]),
                              "waterplane_area_m2": float(hs["waterplane_area"]),
                              "C33": float(k[2, 2]), "C44": float(k[3, 3]), "C55": float(k[4, 4])}
    return result


def run_pyhams(mesh):
    raw = pilot.run_pyhams(DEPTH, OMEGAS, mesh, threads=4)
    return _result("pyhams", raw["pyhams_version"], "", raw["panels"], raw)


def run_analytical():
    # Loaded by path: the diffraction package __init__ imports the licensed-program
    # backends and their dependencies, which this environment does not need.
    import importlib.util

    path = ROOT / "src/digitalmodel/hydrodynamics/diffraction/analytical_cylinder.py"
    spec = importlib.util.spec_from_file_location("analytical_cylinder", path)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    CylinderGeometry, heave_added_mass_damping = module.CylinderGeometry, module.heave_added_mass_damping

    geometry = CylinderGeometry(RADIUS, DRAFT, DEPTH)
    rows = [heave_added_mass_damping(w, geometry, water_density=RHO, gravity=G, modes=60) for w in OMEGAS]
    idx = _order(OMEGAS)
    a33 = [rows[i].added_mass for i in range(len(OMEGAS))]
    return {"solver": "analytical", "version": "Yeung (1981) eigenfunction, 60 modes",
            "body": "truncated vertical cylinder r 1 m, draft 0.5 m, depth 10 m, rho 1000, g 9.81",
            "mesh": {"label": "", "panels": 0},
            "periods_s": [2 * math.pi / OMEGAS[i] for i in idx], "headings_deg": [0.0],
            "cog_m": [0.0, 0.0, 0.0],
            "hydrostatics": {"displacement_m3": VOLUME, "waterplane_area_m2": math.pi * RADIUS**2,
                             "C33": C33, "C44": C44, "C55": C55},
            "added_mass": {"heave": [a33[i] for i in idx]},
            "damping": {"heave": [rows[i].damping for i in idx]},
            "natural_periods_s": {"heave": heave_natural_period(a33, OMEGAS)},
            "units": {"added_mass": "kg", "damping": "N s/m", "hydrostatics": "m3, m2, N/m, N m/rad"}}


def _write(name, result):
    OUT.mkdir(exist_ok=True)
    path = OUT / f"{name}.json"
    path.write_text(json.dumps(result, indent=1) + "\n", encoding="utf-8")
    print(f"wrote {path.relative_to(ROOT)}")


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.parse_args(argv)
    _write("analytical", run_analytical())
    for label, mesh in MESHES.items():
        for solver, fn in (("capytaine", run_capytaine), ("pyhams", run_pyhams)):
            result = fn(mesh)
            result["mesh"]["label"] = label
            _write(f"{solver}_{label}", result)
    return 0


if __name__ == "__main__":
    sys.exit(main())
