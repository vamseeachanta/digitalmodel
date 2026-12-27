#!/usr/bin/env python3
"""MoorDyn pilot: lumped-mass mooring line against the repository catenary solver.

Optional open-source pilot for the hydrodynamics and mooring landscape review
(``docs/oss-landscape/hydro-mooring.md``). MoorDyn (BSD-3-Clause,
https://github.com/FloatingArrayDesign/MoorDyn, PyPI ``moordyn``) is imported
only inside :func:`run_moordyn_line`; the module itself imports without it.

Cases are existing worked examples of
``digitalmodel.marine_ops.marine_analysis.catenary.CatenarySolver``:

* ``suspended``: elastic fully suspended line of the test-vector fixture
  ``tests/fixtures/test_vectors/mooring_risers/mooring_catenary_solver.yaml``
  (L = 1000 m, X = 800 m, Y = 100 m, w = 1962 N/m, EA = 6.4e10 N; fixture
  H = 671447.442408 N).
* ``grounded``: grounded line with horizontal touchdown on a frictionless bed,
  ``tests/marine_ops/marine_engineering/catenary/test_solver_seabed_contact.py``
  (a = z = 100 m, w = 100 N/m, 200 m on the bed; closed form H = 10 kN,
  T_top = 20 kN). MoorDyn requires a finite EA; both solvers use EA = 1e9 N here.
* ``grounded_surge``: the grounded line with a prescribed harmonic fairlead
  surge (amplitude 5 m, period 10 s). The quasi-static comparator is the
  repository solver at the maximum offset; MoorDyn adds line inertia and drag.

MoorDyn uses unstretched mass per length and hydrodynamic diameter; the
submerged weight w = (m - rho * pi d^2 / 4) g is matched to the worked example.
Line drag and added-mass coefficients (Cdn 1.2, Can 1.0, Cdt 0.2, Cat 0) are
pilot assumptions, not sourced design values, and affect only the dynamic case.

Usage::

    python scripts/oss_pilots/moordyn_catenary_pilot.py [--segments 40] [--json out.json]
"""

from __future__ import annotations

import argparse
import json
import math
import sys
import contextlib
import os
import tempfile
import time
from dataclasses import dataclass
from pathlib import Path

RHO = 1025.0  # seawater density, kg/m^3 (MoorDyn input, matched below)
G = 9.81  # m/s^2


@dataclass(frozen=True)
class LineCase:
    name: str
    length: float  # unstretched, m
    span_x: float  # anchor to fairlead, m
    rise: float  # fairlead above anchor, m
    weight: float  # submerged weight per unstretched length, N/m
    ea: float  # axial stiffness, N
    diameter: float  # hydrodynamic diameter, m
    depth: float  # water depth below the fairlead datum, m
    seabed: bool  # anchor lies on the bed (bed at anchor elevation)
    surge_amp: float = 0.0  # prescribed fairlead surge amplitude, m
    surge_period: float = 0.0  # s

    @property
    def mass_per_length(self) -> float:
        """Dry mass per length that gives the stated submerged weight."""
        return self.weight / G + RHO * math.pi * self.diameter**2 / 4.0


_GROUNDED_S = math.sqrt(100.0**2 + 2.0 * 100.0 * 100.0)  # 173.205 m
_GROUNDED_XS = 100.0 * math.acosh(2.0)  # 131.696 m

CASES = {
    "suspended": LineCase(
        "suspended", 1000.0, 800.0, 100.0, 1962.0, 6.4e10, 0.10,
        depth=2000.0, seabed=False,
    ),
    "grounded": LineCase(
        "grounded", 200.0 + _GROUNDED_S, 200.0 + _GROUNDED_XS, 100.0, 100.0, 1.0e9,
        0.05, depth=100.0, seabed=True,
    ),
    "grounded_surge": LineCase(
        "grounded_surge", 200.0 + _GROUNDED_S, 200.0 + _GROUNDED_XS, 100.0, 100.0,
        1.0e9, 0.05, depth=100.0, seabed=True, surge_amp=5.0, surge_period=10.0,
    ),
}


_SOLVER_PATH = (
    Path(__file__).resolve().parents[2]
    / "src/digitalmodel/marine_ops/marine_analysis/catenary/solver.py"
)


def _repo_solver_module():
    """Load the repository catenary solver.

    The package import is preferred; the file is loaded directly when the
    package's optional plotting dependencies are absent (the solver itself
    needs only NumPy and SciPy).
    """
    try:
        from digitalmodel.marine_ops.marine_analysis.catenary import solver

        return solver
    except ImportError:
        import importlib.util

        spec = importlib.util.spec_from_file_location("_dm_catenary_solver", _SOLVER_PATH)
        module = importlib.util.module_from_spec(spec)
        sys.modules[spec.name] = module  # dataclasses resolve the module by name
        spec.loader.exec_module(module)
        return module


def repo_catenary(case: LineCase, offset: float = 0.0) -> dict:
    """Fairlead loads from the repository catenary solver."""
    solver = _repo_solver_module()
    CatenaryInput, CatenarySolver = solver.CatenaryInput, solver.CatenarySolver

    t0 = time.perf_counter()
    res = CatenarySolver(tolerance=1e-10).solve(
        CatenaryInput(
            length=case.length,
            horizontal_span=case.span_x + offset,
            vertical_span=case.rise,
            weight_per_length=case.weight,
            ea_stiffness=case.ea,
            water_depth=case.rise if case.seabed else None,
        )
    )
    return {
        "H": res.horizontal_tension,
        "V": res.vertical_tension_fairlead,
        "T": res.total_tension_fairlead,
        "converged": bool(res.converged),
        "seconds": time.perf_counter() - t0,
    }


def _input_file(case: LineCase, segments: int, dt: float) -> str:
    anchor_z = -case.depth if case.seabed else -case.depth / 2.0
    fair_z = anchor_z + case.rise
    m = case.mass_per_length
    return f"""--------------------- MoorDyn Input File ------------------------------------
digitalmodel OSS pilot: {case.name}
---------------------- LINE TYPES -----------------------------------
TypeName   Diam    Mass/m     EA        BA/-zeta  EI   Cd    Ca    CdAx  CaAx
(name)     (m)     (kg/m)     (N)       (N-s/-)   (-)  (-)   (-)   (-)   (-)
pilot      {case.diameter}   {m:.6f}  {case.ea:.6e}  -1.0  0.0  1.2  1.0  0.2  0.0
---------------------- POINTS --------------------------------
ID  Attachment  X       Y     Z      M      V      CdA   CA
(#)   (-)       (m)     (m)   (m)    (kg)   (m^3)  (m^2) (-)
1     Fixed     0.0     0.0   {anchor_z}   0      0      0     0
2     Coupled   {case.span_x:.9f}  0.0   {fair_z}   0      0      0     0
---------------------- LINES --------------------------------------
ID   LineType  AttachA  AttachB  UnstrLen  NumSegs  Outputs
(#)  (name)    (#)      (#)      (m)       (-)      (-)
1    pilot     1        2        {case.length:.9f}  {segments}  -
---------------------- OPTIONS -----------------------------------------
0        writeLog
{dt}     dtM
3.0e6    kbot
3.0e5    cbot
{case.depth}   WtrDpth
{RHO}    rho
{G}      g
1.0      dtIC
300.0    TmaxIC
1.0e-6   threshIC
4.0      CdScaleIC
0.0      FrictionCoefficient
-------------------------- OUTPUTS --------------------------------
END
------------------------- need this line --------------------------------------
"""


@contextlib.contextmanager
def _quiet_stdout():
    """Silence MoorDyn's C-level progress output on file descriptor 1."""
    sys.stdout.flush()
    try:
        saved = os.dup(1)
    except OSError:  # pragma: no cover - no real descriptor (some test runners)
        yield
        return
    with open(os.devnull, "w", encoding="utf-8") as null:
        os.dup2(null.fileno(), 1)
        try:
            yield
        finally:
            os.dup2(saved, 1)
            os.close(saved)


def run_moordyn_line(case: LineCase, segments: int = 40, dt: float = 2.0e-4,
                     cycles: int = 3, hold: float = 2.0) -> dict:
    """Run MoorDyn for one case and return fairlead loads.

    Static cases: mean fairlead load over the second half of a ``hold``-second
    fixed-fairlead run after MoorDyn's dynamic-relaxation initial condition.
    Surge case: after the hold, maximum fairlead tension over the last of
    ``cycles`` periods.

    Raises:
        ImportError: MoorDyn is not installed.
        RuntimeError: MoorDyn fails to initialise or step.
    """
    import moordyn  # optional; BSD-3-Clause

    anchor_z = -case.depth if case.seabed else -case.depth / 2.0
    x0 = [case.span_x, 0.0, anchor_z + case.rise]
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "pilot.txt"
        path.write_text(_input_file(case, segments, dt), encoding="utf-8")
        t0 = time.perf_counter()
        with _quiet_stdout():
            out = _simulate(moordyn, case, path, x0, dt, cycles, hold)
        out["seconds"] = time.perf_counter() - t0
    out["segments"] = segments
    out["moordyn_version"] = _moordyn_version()
    return out


def _simulate(moordyn, case: LineCase, path: Path, x0: list, dt: float,
              cycles: int, hold: float) -> dict:
    system = moordyn.Create(str(path))
    try:
        moordyn.SetVerbosity(system, moordyn.LEVEL_ERR)
        if moordyn.Init(system, x0, [0.0, 0.0, 0.0]) != 0:
            raise RuntimeError("MoorDyn initial condition failed")
        # The first Step after Init can return incomplete internal tensions
        # (observed with 20 and 30 segments in MoorDyn 2.7.2: H about
        # 0.2 % of the converged value). Hold the fairlead fixed and average
        # the coupled force over the second half of the hold instead.
        t, fx, fz, count = 0.0, 0.0, 0.0, 0
        hold_step = hold / 40.0
        for k in range(40):
            force = moordyn.Step(system, x0, [0.0, 0.0, 0.0], t, hold_step)
            t += hold_step
            if k >= 20:
                fx, fz, count = fx + force[0], fz + force[2], count + 1
        fx, fz = fx / count, fz / count
        out = {"H": abs(fx), "V": abs(fz), "T": math.hypot(fx, fz)}
        if case.surge_amp > 0.0:
            omega = 2.0 * math.pi / case.surge_period
            t_start = t
            t_end = t_start + cycles * case.surge_period
            step = case.surge_period / 200.0  # coupling step, MoorDyn substeps dtM
            t_peak = 0.0
            tmax = 0.0
            while t < t_end - 1e-12:
                tn = t + step
                # MoorDyn 2.7.2 advances the supplied point over the interval.
                phase = omega * (t - t_start)
                x = [x0[0] + case.surge_amp * math.sin(phase), 0.0, x0[2]]
                delta = math.sin(phase + omega * step) - math.sin(phase)
                v = [case.surge_amp * delta / step, 0.0, 0.0]
                f = moordyn.Step(system, x, v, t, step)
                if tn >= t_end - case.surge_period:
                    tension = math.hypot(f[0], f[2])
                    if tension > tmax:
                        tmax, t_peak = tension, tn
                t = tn
            out["T_max_dynamic"] = tmax
            out["t_peak"] = t_peak - t_start
    finally:
        moordyn.Close(system)
    return out


def _moordyn_version() -> str:
    try:
        from importlib.metadata import version

        return version("moordyn")
    except Exception:  # pragma: no cover - metadata absent
        return "unknown"


def compare(segments: int = 40) -> list[dict]:
    rows = []
    for case in CASES.values():
        ours = repo_catenary(case, offset=case.surge_amp)
        md = run_moordyn_line(case, segments=segments)
        row = {"case": case.name, "ours": ours, "moordyn": md}
        if case.surge_amp > 0.0:
            row["dynamic_amplification"] = md["T_max_dynamic"] / ours["T"]
        else:
            row["dH_rel"] = md["H"] / ours["H"] - 1.0
            row["dT_rel"] = md["T"] / ours["T"] - 1.0
        rows.append(row)
    return rows


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--segments", type=int, default=40)
    parser.add_argument("--json", type=Path)
    args = parser.parse_args(argv)
    rows = compare(args.segments)
    for r in rows:
        o, m = r["ours"], r["moordyn"]
        if "dynamic_amplification" in r:
            print(f"{r['case']:>15}: quasi-static T(+{CASES[r['case']].surge_amp} m) = "
                  f"{o['T']:.1f} N; MoorDyn max T = {m['T_max_dynamic']:.1f} N; "
                  f"ratio {r['dynamic_amplification']:.3f}; MoorDyn {m['seconds']:.2f} s")
        else:
            print(f"{r['case']:>15}: H ours {o['H']:.1f} N, MoorDyn {m['H']:.1f} N "
                  f"({100 * r['dH_rel']:+.3f} %); T ours {o['T']:.1f} N, MoorDyn "
                  f"{m['T']:.1f} N ({100 * r['dT_rel']:+.3f} %); time ours "
                  f"{1e3 * o['seconds']:.2f} ms, MoorDyn {m['seconds']:.2f} s")
    if args.json:
        args.json.write_text(json.dumps(rows, indent=2), encoding="utf-8")
    return 0


if __name__ == "__main__":
    sys.exit(main())
