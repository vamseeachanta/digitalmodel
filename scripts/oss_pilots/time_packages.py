#!/usr/bin/env python3
"""Time open-source hydro and mooring packages against the repository on shared jobs.

Companion to ``docs/oss-landscape/hydro-mooring.md`` (section "Timing and tool
choice"). Each job is an existing worked example, and every package that can do
the job runs it with the same inputs. The script reports wall time and the result,
so speed is never quoted without agreement. A package that is not installed is
reported as ``not installed`` and skipped; none is a required dependency.

Jobs:

* ``import``: cold import time of each package in a fresh interpreter.
* ``catenary``: the two static cases of ``moordyn_catenary_pilot.py``: the
  suspended elastic line of the fixture
  ``tests/fixtures/test_vectors/mooring_risers/mooring_catenary_solver.yaml``
  (fixture H = 671447.442408 N) and the grounded line of
  ``test_solver_seabed_contact.py``. Repository ``CatenarySolver``, MoorPy
  ``Catenary.catenary`` and MoorDyn (40 segments, static hold).
* ``line_dynamics``: grounded line with a 5 m, 10 s fairlead surge (MoorDyn only;
  no repository or other open tool covers it).
* ``bem``: case 2.1 floating cylinder (R 1 m, draft 0.5 m, infinite depth,
  rho 1000 kg/m^3), WAMIT ``test01.gdf`` panels expanded to the full 1024-panel
  mesh, 10 frequencies 0.5-5.0 rad/s, heading 0. Capytaine and pyHAMS on the same
  mesh; reference is the held OrcaWave entry of
  ``docs/domains/orcawave/L00_validation_wamit/2.1/benchmark/hydro_data.yml``.
  Same-mesh agreement is a representation check, not an independent validation.
* ``spectrum``: JONSWAP Hs 3 m, Tp 10 s, gamma 3.3 on 200 frequencies 0.1-3.0 rad/s:
  repository ``WaveSpectra.jonswap`` and wavespectra ``construct.frequency.jonswap``.

Usage::

    python scripts/oss_pilots/time_packages.py [--jobs import,catenary,bem,spectrum,line_dynamics]
                                              [--repeat 3] [--json out.json]
"""

from __future__ import annotations

import argparse
import importlib.util
import json
import math
import os
import statistics
import subprocess
import sys
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CASE21 = ROOT / "docs/domains/orcawave/L00_validation_wamit/2.1"
GDF = CASE21 / "Wamit v7.3 files/test01.gdf"
REFERENCE = CASE21 / "benchmark/hydro_data.yml"
RHO_BEM = 1000.0
G_BEM = 9.80665
OMEGAS = [0.5 * k for k in range(1, 11)]  # rad/s, a subset of the reference grid
PACKAGES = ("numpy", "scipy", "moorpy", "moordyn", "capytaine", "pyhams", "wavespectra")


def _load(path: Path, name: str):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def _installed(name: str) -> bool:
    return importlib.util.find_spec(name) is not None


def _timed(fn, repeat: int):
    """Return (result, first-call seconds, median seconds of ``repeat`` calls)."""
    t0 = time.perf_counter()
    result = fn()
    first = time.perf_counter() - t0
    runs = []
    for _ in range(max(repeat - 1, 0)):
        t0 = time.perf_counter()
        fn()
        runs.append(time.perf_counter() - t0)
    return result, first, statistics.median(runs) if runs else first


# --------------------------------------------------------------------------- import
def job_import(repeat: int) -> list[dict]:
    rows = []
    for name in PACKAGES:
        if not _installed(name):
            rows.append({"job": "import", "tool": name, "status": "not installed"})
            continue
        code = f"import time; t=time.perf_counter(); import {name}; print(time.perf_counter()-t)"
        times = []
        for _ in range(repeat):
            out = subprocess.run([sys.executable, "-c", code], capture_output=True,
                                 text=True, check=True, encoding="utf-8")
            times.append(float(out.stdout.strip().splitlines()[-1]))
        rows.append({"job": "import", "tool": name, "status": "ok",
                     "seconds": statistics.median(times)})
    return rows


# ------------------------------------------------------------------------- catenary
def job_catenary(repeat: int) -> list[dict]:
    pilot = _load(ROOT / "scripts/oss_pilots/moordyn_catenary_pilot.py", "_md_pilot")
    rows = []
    for key in ("suspended", "grounded"):
        case = pilot.CASES[key]
        job = f"catenary_{key}"
        res, first, med = _timed(lambda c=case: pilot.repo_catenary(c), repeat)
        rows.append({"job": job, "tool": "repository CatenarySolver", "status": "ok",
                     "H_N": res["H"], "T_N": res["T"], "first_s": first, "seconds": med})
        if _installed("moorpy"):
            from moorpy.Catenary import catenary

            # MoorPy 1.3.0: CB = 0 puts end A on a frictionless seabed; a negative CB
            # is the seabed depth below end A, so -inf means no seabed contact.
            cb = 0.0 if case.seabed else -math.inf

            def run(c=case, cb=cb):
                _, _, fBH, fBV, _ = catenary(c.span_x, c.rise, c.length, c.ea, c.weight,
                                             CB=cb)
                return fBH, fBV

            (fBH, fBV), first, med = _timed(run, repeat)
            rows.append({"job": job, "tool": "MoorPy 1.3.0 catenary", "status": "ok",
                         "H_N": abs(fBH), "T_N": math.hypot(fBH, fBV), "first_s": first,
                         "seconds": med})
        else:
            rows.append({"job": job, "tool": "MoorPy", "status": "not installed"})
        if _installed("moordyn"):
            md = pilot.run_moordyn_line(case, segments=40)
            rows.append({"job": job, "tool": "MoorDyn 2.7.2, 40 seg", "status": "ok",
                         "H_N": md["H"], "T_N": md["T"], "first_s": md["seconds"],
                         "seconds": md["seconds"]})
        else:
            rows.append({"job": job, "tool": "MoorDyn", "status": "not installed"})
    return rows


def job_line_dynamics(repeat: int) -> list[dict]:
    pilot = _load(ROOT / "scripts/oss_pilots/moordyn_catenary_pilot.py", "_md_pilot")
    if not _installed("moordyn"):
        return [{"job": "line_dynamics", "tool": "MoorDyn", "status": "not installed"}]
    case = pilot.CASES["grounded_surge"]
    md = pilot.run_moordyn_line(case, segments=40)
    qs = pilot.repo_catenary(case, offset=case.surge_amp)
    return [{"job": "line_dynamics", "tool": "MoorDyn 40 seg", "status": "ok",
             "T_max_N": md["T_max_dynamic"], "T_quasi_static_N": qs["T"],
             "seconds": md["seconds"], "first_s": md["seconds"]}]


# ------------------------------------------------------------------------------ BEM
def _full_mesh():
    import capytaine as cpt

    mesh = cpt.load_mesh(str(GDF), file_format="gdf")
    return mesh.merged() if hasattr(mesh, "merged") else mesh


def _reference():
    bench = _load(ROOT / "src/digitalmodel/hydrodynamics/capytaine/cylinder_benchmark.py",
                  "_cyl_bench")
    import numpy as np

    ref = bench.load_cylinder_reference(REFERENCE)
    idx = [int(np.argmin(abs(ref["omegas"] - w))) for w in OMEGAS]
    return {"A11": ref["added_mass"][idx, 0, 0], "A33": ref["added_mass"][idx, 2, 2],
            "B33": ref["damping"][idx, 2, 2]}


def _run_capytaine(mesh):
    import capytaine as cpt
    import numpy as np

    body = cpt.FloatingBody(mesh=mesh, dofs=cpt.rigid_body_dofs(rotation_center=(0, 0, 0)))
    problems = [cpt.RadiationProblem(body=body, radiating_dof=dof, omega=w, rho=RHO_BEM,
                                     g=G_BEM, water_depth=np.inf)
                for w in OMEGAS for dof in ("Surge", "Heave")]
    problems += [cpt.DiffractionProblem(body=body, wave_direction=0.0, omega=w,
                                        rho=RHO_BEM, g=G_BEM, water_depth=np.inf)
                 for w in OMEGAS]
    results = cpt.BEMSolver().solve_all(problems, progress_bar=False)
    out = {"A11": [], "A33": [], "B33": []}
    for w in OMEGAS:
        for r in results:
            if isinstance(r.problem, cpt.RadiationProblem) and math.isclose(r.omega, w):
                if r.radiating_dof == "Surge":
                    out["A11"].append(r.added_masses["Surge"])
                elif r.radiating_dof == "Heave":
                    out["A33"].append(r.added_masses["Heave"])
                    out["B33"].append(r.radiation_dampings["Heave"])
    return {k: np.array(v) for k, v in out.items()}


def _write_pnl(mesh, path: Path) -> None:
    lines = ["    --------------Hull Mesh File---------------", "",
             "    # Number of Panels, Nodes, X-Symmetry and Y-Symmetry",
             f"         {mesh.nb_faces}         {mesh.nb_vertices}         0         0", "",
             "    #Start Definition of Node Coordinates     ! node_number   x   y   z"]
    for i, (x, y, z) in enumerate(mesh.vertices, start=1):
        lines.append(f"{i:>5}{x:>18.8f}{y:>18.8f}{z:>18.8f}")
    lines += ["   #End Definition of Node Coordinates", "",
              "   #Start Definition of Node Relations   ! panel_number  number_of_vertices"
              "   Vertex1_ID   Vertex2_ID   Vertex3_ID   (Vertex4_ID)"]
    for i, face in enumerate(mesh.faces, start=1):
        ids = [int(v) + 1 for v in face]
        if ids[3] == ids[2] or ids[3] == ids[0]:
            lines.append(f"{i:>5}{3:>5}" + "".join(f"{v:>10}" for v in ids[:3]))
        else:
            lines.append(f"{i:>5}{4:>5}" + "".join(f"{v:>10}" for v in ids))
    lines += ["   #End Definition of Node Relations", "",
              "    --------------End Hull Mesh File---------------", ""]
    path.write_text("\n".join(lines), encoding="utf-8")


def _run_pyhams(mesh, threads: int, depth: float = 1000.0):
    import pyhams.pyhams as ph

    with tempfile.TemporaryDirectory() as tmp:
        ph.create_hams_dirs(tmp)
        _write_pnl(mesh, Path(tmp) / "Input/HullMesh.pnl")
        ph.write_hydrostatic_file(projectDir=tmp)
        # pyHAMS takes a positive depth and writes it negated. 1000 m gives kh >= 25
        # at 0.5 rad/s, deep water for this 1 m cylinder. Observed with 1.3.1: depth 0
        # returns NaN; -1 (written as +1) ran the finite-depth path and gave A33 1.8 times
        # the reference with no error. Check results, not the return status.
        ph.write_control_file(projectDir=tmp, waterDepth=depth, incFLim=0, iFType=3,
                              oFType=3, numFreqs=len(OMEGAS), freqList=OMEGAS,
                              numHeadings=1, headingList=[0.0], numThreads=threads)
        ph.run_hams(tmp)
        added, damping, w = ph.read_wamit1(str(Path(tmp) / "Output/Wamit_format/Buoy.1"))
    keep = w > 0
    w, added, damping = w[keep], added[:, :, keep], damping[:, :, keep]
    # WAMIT non-dimensional form with L = 1 m: A = rho * Abar, B = rho * omega * Bbar.
    return {"A11": RHO_BEM * added[0, 0], "A33": RHO_BEM * added[2, 2],
            "B33": RHO_BEM * w * damping[2, 2], "omega": w}


def job_bem(repeat: int) -> list[dict]:
    import numpy as np

    if not _installed("capytaine"):
        return [{"job": "bem", "tool": "Capytaine", "status": "not installed (needed for mesh)"}]
    mesh = _full_mesh()
    ref = _reference()

    def summary(tool, res, first, med):
        row = {"job": "bem", "tool": tool, "status": "ok", "first_s": first, "seconds": med,
               "panels": int(mesh.nb_faces), "frequencies": len(OMEGAS)}
        for ch in ("A11", "A33", "B33"):
            err = np.abs(np.asarray(res[ch]) - ref[ch]) / np.max(np.abs(ref[ch]))
            row[f"{ch}_max_err_pct_of_peak"] = 100.0 * float(np.max(err))
            row[f"{ch}_at_0.5"] = float(np.asarray(res[ch])[0])
        return row

    rows = [{"job": "bem", "tool": "reference OrcaWave (held)", "status": "ok",
             **{f"{ch}_at_0.5": float(ref[ch][0]) for ch in ref}}]
    res, first, med = _timed(lambda: _run_capytaine(mesh), repeat)
    rows.append(summary("Capytaine 3.1.0", res, first, med))
    if _installed("pyhams"):
        for threads in (1, os.cpu_count() or 1):
            res, first, med = _timed(lambda t=threads: _run_pyhams(mesh, t), repeat)
            rows.append(summary(f"pyHAMS 1.3.1 ({threads} thread{'s' if threads > 1 else ''})",
                                res, first, med))
    else:
        rows.append({"job": "bem", "tool": "pyHAMS", "status": "not installed"})
    return rows


# ------------------------------------------------------------------------- spectrum
def _repo_spectra():
    """Repository WaveSpectra; the package import pulls optional plotting modules."""
    try:
        from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

        return WaveSpectra
    except ImportError:
        _load(ROOT / "src/digitalmodel/hydrodynamics/models.py", "_dm_hydro_models")
        import types

        pkg = types.ModuleType("_dm_hydro")
        pkg.__path__ = [str(ROOT / "src/digitalmodel/hydrodynamics")]
        sys.modules["_dm_hydro"] = pkg
        sys.modules["_dm_hydro.models"] = sys.modules["_dm_hydro_models"]
        spec = importlib.util.spec_from_file_location(
            "_dm_hydro.wave_spectra", ROOT / "src/digitalmodel/hydrodynamics/wave_spectra.py")
        module = importlib.util.module_from_spec(spec)
        sys.modules[spec.name] = module
        spec.loader.exec_module(module)
        return module.WaveSpectra


def job_spectrum(repeat: int) -> list[dict]:
    import numpy as np

    rows = []
    n, w_min, w_max = 200, 0.1, 3.0  # rad/s
    omega = np.linspace(w_min, w_max, n)
    try:
        spectra = _repo_spectra()()

        def repo():
            w, s = spectra.jonswap(3.0, 10.0, gamma=3.3, freq_min=w_min, freq_max=w_max,
                                   n_points=n)
            return 4.0 * math.sqrt(float(np.trapezoid(s, w)))

        hm0, first, med = _timed(repo, repeat)
        rows.append({"job": "spectrum", "tool": "repository WaveSpectra.jonswap",
                     "status": "ok", "Hm0_m": hm0, "first_s": first, "seconds": med})
    except Exception as exc:  # report rather than hide a failed import
        rows.append({"job": "spectrum", "tool": "repository WaveSpectra.jonswap",
                     "status": f"not run: {type(exc).__name__}: {exc}"[:160]})
    if _installed("wavespectra"):
        from wavespectra.construct.frequency import jonswap

        freqs_hz = omega / (2.0 * math.pi)

        def ws():
            da = jonswap(freq=freqs_hz, fp=0.1, gamma=3.3, hs=3.0)
            return 4.0 * math.sqrt(float(np.trapezoid(da.values, freqs_hz)))

        hm0, first, med = _timed(ws, repeat)
        rows.append({"job": "spectrum", "tool": "wavespectra 4.10.1 jonswap", "status": "ok",
                     "Hm0_m": hm0, "first_s": first, "seconds": med})
    else:
        rows.append({"job": "spectrum", "tool": "wavespectra", "status": "not installed"})
    return rows


JOBS = {"import": job_import, "catenary": job_catenary, "line_dynamics": job_line_dynamics,
        "bem": job_bem, "spectrum": job_spectrum}


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--jobs", default=",".join(JOBS))
    parser.add_argument("--repeat", type=int, default=3)
    parser.add_argument("--json", type=Path)
    args = parser.parse_args(argv)
    rows = []
    for name in args.jobs.split(","):
        rows += JOBS[name](args.repeat)
    for row in rows:
        print(json.dumps(row))
    if args.json:
        args.json.write_text(json.dumps({"python": sys.version.split()[0],
                                         "cpus": os.cpu_count(), "rows": rows}, indent=2),
                             encoding="utf-8")
    return 0


if __name__ == "__main__":
    sys.exit(main())
