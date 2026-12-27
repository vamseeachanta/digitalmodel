"""Solver legs of the baseline pack (#2300).

Each leg builds its fixed case from ``cases.py``, times the end-to-end run
(``wall_s``) and the solver-only phase (``solve_s``), proves the thread/rank
count the solver actually used and returns a numerical fingerprint sampled at
fixed points. Licence checkout happens before the solve timer starts.

Solver imports and executables are resolved inside each leg, so this module
imports on hosts that have none of them.
"""

from __future__ import annotations

import glob
import math
import os
import re
import shutil
import subprocess
import sys
import time
from pathlib import Path

if __package__ == "benchmark":  # stdlib-only solver_benchmark.py
    from launch_packet import (
        LaunchPacket,
        LaunchPacketMismatch,
        record_launch_packet,
        sha256_file,
        verify_launch_packet,
    )
    from openfoam_runtime import resolve_openfoam
else:
    from ..launch_packet import (
        LaunchPacket,
        LaunchPacketMismatch,
        record_launch_packet,
        sha256_file,
        verify_launch_packet,
    )
    from ..openfoam_runtime import resolve_openfoam
from . import cases
from .compare import UNKNOWN_VERSION
from .runner import Case

_now = time.perf_counter


def _round(value: float, digits: int = 9) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"nonfinite result {value!r}")
    return float(f"{value:.{digits}g}")


# ------------------------------------------------------------------ OrcaFlex


def orcaflex_version() -> str | None:
    try:
        import OrcFxAPI

        return OrcFxAPI.DLLVersion()
    except Exception:
        return None


def run_orcaflex(work_dir: Path, threads: int) -> dict:
    import OrcFxAPI as api

    p = cases.ORCAFLEX
    start = _now()
    model = api.Model(threadCount=threads)  # licence checkout: outside solve_s
    env = model.environment
    env.WaterDepth = p["water_depth_m"]
    env.WaveType = p["wave"]["type"]
    env.WaveJONSWAPParameters = "Partially Specified"
    env.WaveHs = p["wave"]["hs_m"]
    env.WaveTp = p["wave"]["tp_s"]
    env.UserSpecifiedRandomWaveSeeds = "Yes"
    env.WaveSeed = p["wave"]["seed"]
    env.WaveNumberOfComponents = p["wave"]["components"]
    model.general.StageDuration = list(p["stage_durations_s"])
    # The constant step is read only by implicit integration with the variable
    # step off (Orcina online help, General data: Implicit integration), so
    # set both before the step instead of relying on the model defaults.
    model.general.DynamicsSolutionMethod = "Implicit time domain"
    model.general.ImplicitUseVariableTimeStep = "No"
    model.general.ImplicitConstantTimeStep = p["time_step_s"]
    lines = []
    for k in range(p["risers"]):
        angle = 2 * math.pi * k / p["risers"]
        c, s = math.cos(angle), math.sin(angle)
        line = model.CreateObject(api.otLine, f"Riser{k + 1}")
        line.EndAConnection = "Fixed"
        line.EndBConnection = "Fixed"
        line.EndAX, line.EndAY, line.EndAZ = (p["end_a_radius_m"] * c,
                                              p["end_a_radius_m"] * s, 0.0)
        line.EndBX, line.EndBY, line.EndBZ = (p["end_b_radius_m"] * c,
                                              p["end_b_radius_m"] * s, p["end_b_z_m"])
        line.Length[0] = p["riser_length_m"]
        line.TargetSegmentLength[0] = p["segment_length_m"]
        lines.append(line)

    if model.threadCount != threads:
        raise ValueError(f"OrcaFlex thread count {model.threadCount} != {threads}")
    t0 = _now()
    model.CalculateStatics()
    t1 = _now()
    model.RunSimulation()
    t2 = _now()
    if not model.simulationComplete:
        raise ValueError("OrcaFlex simulation did not complete")

    riser = lines[0]
    static = riser.StaticResult("Effective Tension", api.oeEndA)
    samples = []
    for t in p["sample_times_s"]:
        value = riser.TimeHistory("Effective Tension", api.SpecifiedPeriod(t, t),
                                  api.oeEndA)
        samples.append(_round(value[0], 7))
    history = riser.TimeHistory("Effective Tension", api.Period(1), api.oeEndA)
    return {
        "ok": True,
        "wall_s": round(_now() - start, 3),
        "solve_s": round(t2 - t0, 3),
        "phases": {"statics_s": round(t1 - t0, 3), "dynamics_s": round(t2 - t1, 3)},
        "threads_observed": int(model.threadCount),
        "input_sha256": cases.digest(p),
        "fingerprint": {
            "static_tension_end_a_kN": _round(static, 7),
            "tension_end_a_at_samples_kN": samples,
            "tension_end_a_max_kN": _round(max(history), 7),
            "tension_end_a_min_kN": _round(min(history), 7),
        },
    }


# ---------------------------------------------------------- OrcaWave / AQWA


def _write_diffraction_inputs(work_dir: Path):
    import yaml

    from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec

    gdf = cases.write_barge_gdf(work_dir / "barge.gdf")
    spec_path = work_dir / "spec.yml"
    spec_path.write_text(yaml.safe_dump(cases.diffraction_spec("barge.gdf"),
                                        sort_keys=False))
    sha = cases.digest({"gdf": cases.digest(gdf),
                        "spec": cases.diffraction_spec("barge.gdf")})
    return DiffractionSpec.from_yaml(spec_path), spec_path, sha


def _sampled(values, indices):
    return [_round(values[i], 7) for i in indices]


def run_orcawave(work_dir: Path, threads: int) -> dict:
    import numpy as np
    import OrcFxAPI as api

    from digitalmodel.hydrodynamics.diffraction.orcawave_runner import (
        OrcaWaveRunner,
        RunConfig,
    )

    start = _now()
    spec, spec_path, sha = _write_diffraction_inputs(work_dir)
    runner = OrcaWaveRunner(RunConfig(output_dir=work_dir / "out", dry_run=True,
                                      use_api=True, thread_count=threads,
                                      validate_outputs=False))
    prepared = runner.prepare(spec, spec_path=spec_path)
    diffraction = api.Diffraction(str(prepared.input_file), threadCount=threads)
    if diffraction.threadCount != threads:
        raise ValueError(f"OrcaWave thread count {diffraction.threadCount} != {threads}")
    t0 = _now()
    diffraction.Calculate()
    solve = _now() - t0

    # OrcaWave frequencies are Hz, descending; the pack's are rad/s, ascending.
    order = np.argsort(np.asarray(diffraction.frequencies, dtype=float))
    added = np.asarray(diffraction.addedMass, dtype=float)[order, 2, 2]
    raos = np.asarray(diffraction.displacementRAOs)
    head0 = list(np.asarray(diffraction.headings, dtype=float)).index(0.0)
    heave = np.abs(raos[head0, order, 2])
    idx = cases.DIFFRACTION_SAMPLE_INDICES
    return {
        "ok": True,
        "wall_s": round(_now() - start, 3),
        "solve_s": round(solve, 3),
        "threads_observed": int(diffraction.threadCount),
        "input_sha256": sha,
        "fingerprint": {
            "frequencies": len(added),
            "a33_te_at_samples": _sampled(added, idx),
            "heave_rao_0deg_at_samples": _sampled(heave, idx),
        },
    }


def orcawave_version() -> str | None:
    return orcaflex_version()


def aqwa_executable() -> str | None:
    try:
        from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
            WINDOWS_AQWA_CANDIDATES,
        )
    except Exception:
        return None
    return next((str(p) for p in WINDOWS_AQWA_CANDIDATES if Path(p).exists()), None)


def aqwa_version() -> str | None:
    exe = aqwa_executable()
    if not exe:
        return None
    # ...\ANSYS Inc\v261\aqwa\bin\winx64\Aqwa.exe -> v261
    return next((part for part in Path(exe).parts if part.lower().startswith("v")
                 and part[1:].isdigit()), UNKNOWN_VERSION)


def run_aqwa(work_dir: Path, variant: int) -> dict:
    from digitalmodel.hydrodynamics.diffraction.aqwa_lis_parser import (
        extract_aqwa_added_mass,
        extract_aqwa_raos,
    )
    from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
        AQWARunConfig,
        AQWARunner,
    )

    start = _now()
    spec, spec_path, sha = _write_diffraction_inputs(work_dir)
    out = work_dir / "out"
    run = AQWARunner(AQWARunConfig(output_dir=out, dry_run=False,
                                   timeout_seconds=3600)).run(spec, spec_path=spec_path)
    wall = _now() - start
    status = str(getattr(run.status, "name", run.status))
    if status != "COMPLETED":
        return {"ok": False, "error": f"AQWA status {status}: {run.error_message}"}
    lis = sorted(out.rglob("*.LIS")) + sorted(out.rglob("*.lis"))
    if not lis:
        return {"ok": False, "error": "AQWA completed without a .LIS file"}

    added = extract_aqwa_added_mass(lis[0])
    freqs = sorted(added)
    a33 = [added[f][2][2] for f in freqs]
    raos = extract_aqwa_raos(lis[0])
    heave = []
    for f in freqs:
        match = next((v for (freq, head), v in raos.items()
                      if math.isclose(freq, f, rel_tol=1e-3) and abs(head) < 1e-6), None)
        heave.append(match["heave"][0] if match else math.nan)
    idx = cases.DIFFRACTION_SAMPLE_INDICES
    return {
        "ok": True,
        "wall_s": round(wall, 3),
        "solve_s": round(float(run.duration_seconds or wall), 3),
        # AQWA reports no solver-only time: this includes process start and
        # licence checkout, so it is only compared with the same basis.
        "timing_basis": "process",
        "note": "AQWA core count is the solver default (not controlled by the pack)",
        "input_sha256": sha,
        "fingerprint": {
            "frequencies": len(freqs),
            "a33_kg_at_samples": _sampled(a33, idx),
            "heave_rao_0deg_at_samples": _sampled(heave, idx),
        },
    }


# --------------------------------------------------------------------- MAPDL


def mapdl_executable() -> str | None:
    if sys.platform == "win32":
        found = sorted(glob.glob(r"C:\Program Files\ANSYS Inc\v*\ansys\bin\winx64\MAPDL.exe"))
    else:
        found = sorted(glob.glob("/ansys_inc/v*/ansys/bin/mapdl")
                       + glob.glob("/usr/ansys_inc/v*/ansys/bin/mapdl"))
    return found[-1] if found else None


def mapdl_version() -> str | None:
    exe = mapdl_executable()
    if not exe:
        return None
    return next((part for part in Path(exe).parts if part.lower().startswith("v")
                 and part[1:].isdigit()), UNKNOWN_VERSION)


def _mapdl_cores(cores) -> int:
    from digitalmodel.common.validate import positive

    value = positive("cores", cores)
    if not value.is_integer():
        raise ValueError(f"cores must be a whole number, got {cores!r}")
    return int(value)


def _mapdl_command(work_dir: Path, cores) -> tuple[Path, list[str]] | None:
    """Write the deck and return it with the exact argv; None without MAPDL."""
    cores = _mapdl_cores(cores)
    exe = mapdl_executable()
    if exe is None:
        return None
    work_dir = Path(work_dir).resolve()
    deck = work_dir / "block.inp"
    deck.write_text(cases.apdl_deck())
    return deck, [exe, "-b", "-smp", "-np", str(cores), "-j", "bench",
                  "-dir", str(work_dir), "-i", str(deck), "-o", str(work_dir / "bench.out")]


def mapdl_launch_packet(work_dir: Path, cores: int) -> LaunchPacket | None:
    """Packet ``run_mapdl(work_dir, cores)`` would launch with, for approval (C1, #7049).

    Writes the deck into ``work_dir``; None when no MAPDL executable is found.
    """
    staged = _mapdl_command(work_dir, cores)
    if staged is None:
        return None
    deck, command = staged
    return record_launch_packet(command, {"deck": deck}, cwd=work_dir)


def run_mapdl(work_dir: Path, cores: int, approved_launch_packet=None) -> dict:
    """Run the MAPDL block case on ``cores`` SMP cores (a positive whole number).

    A licence denial on bench.out, stdout or stderr is classed ahead of the
    exit code as ``failure_kind`` = ``license``, even with exit code 0 (#7050);
    any other failed launch is ``solver_error``.

    Before launch the deck, the resolved executable and its SHA-256 and the argv
    are recorded (C1, #7049). With ``approved_launch_packet`` (a LaunchPacket or
    its ``to_dict()``, from :func:`mapdl_launch_packet`) a launch that differs is
    refused with ``failure_kind`` = ``launch_packet``; a deck whose bytes change
    during the run fails the same way, with or without an approved packet.
    """
    from digitalmodel.ansys.runner import license_failure_excerpt

    if approved_launch_packet is not None and not isinstance(approved_launch_packet,
                                                             LaunchPacket):
        try:
            approved_launch_packet = LaunchPacket.from_dict(approved_launch_packet)
        except KeyError as exc:
            raise ValueError(f"approved_launch_packet is missing {exc}") from None
    staged = _mapdl_command(work_dir, cores)
    if staged is None:
        return {"ok": False, "error": "MAPDL executable not found"}
    deck, command = staged
    try:
        if approved_launch_packet is None:
            packet = record_launch_packet(command, {"deck": deck}, cwd=work_dir)
        else:
            packet = verify_launch_packet(approved_launch_packet, command,
                                          {"deck": deck}, cwd=work_dir)
    except (LaunchPacketMismatch, ValueError) as exc:
        return {"ok": False, "failure_kind": "launch_packet",
                "error": f"MAPDL launch refused: {exc}"}
    start = _now()
    proc = subprocess.run(command, cwd=work_dir, capture_output=True, text=True,
                          timeout=7200)
    wall = _now() - start
    if not deck.is_file() or sha256_file(deck) != packet.inputs["deck"]:
        return {"ok": False, "failure_kind": "launch_packet",
                "error": "MAPDL deck changed or was removed during the run"}
    out_file = work_dir / "bench.out"
    text = out_file.read_text(errors="replace") if out_file.exists() else ""
    for where, stream in (("bench.out", text), ("stdout", proc.stdout),
                          ("stderr", proc.stderr)):
        excerpt = license_failure_excerpt(stream or "")
        if excerpt is not None:
            return {"ok": False, "failure_kind": "license",
                    "error": f"MAPDL {where} reported a licence failure: {excerpt!r}"}
    fp_file = work_dir / "fingerprint.txt"
    if proc.returncode not in (0, 8) or not fp_file.exists():
        tail = " | ".join(text.strip().splitlines()[-3:]) or (proc.stderr or "")[-300:]
        return {"ok": False, "failure_kind": "solver_error",
                "error": f"MAPDL rc={proc.returncode}, fingerprint missing: {tail}"}
    elapsed = cases.parse_mapdl_elapsed(text)
    if "solution_s" not in elapsed:
        return {"ok": False, "error": "MAPDL output has no solution elapsed time"}
    # "Total number of cores requested : 4 (Shared Memory Parallel)" is the
    # count MAPDL ran its SMP solve with; anything else is not accepted as proof.
    m = re.search(r"Total number of cores requested\s*:\s*(\d+)\s*\(Shared Memory Parallel\)",
                  text)
    threads = int(m.group(1)) if m else None
    return {
        "ok": True,
        "wall_s": round(wall, 3),
        "solve_s": elapsed["solution_s"],
        "phases": elapsed,
        "threads_observed": threads,
        "input_sha256": cases.digest(cases.apdl_deck()),
        "fingerprint": cases.parse_mapdl_fingerprint(fp_file),
    }


# ------------------------------------------------------------------ OpenFOAM


def openfoam_version() -> str | None:
    try:
        return resolve_openfoam().version
    except (OSError, ValueError):
        return None


def _foam(case_dir: Path, env: dict[str, str], command: str, log: str, timeout: int = 7200) -> str:
    proc = subprocess.run(command.split(), cwd=case_dir, env=env, capture_output=True,
                          text=True, timeout=timeout)
    text = proc.stdout + proc.stderr
    (case_dir / f"log.{log}").write_text(text)
    if proc.returncode != 0:
        tail = " | ".join(text.strip().splitlines()[-3:])
        raise RuntimeError(f"{log} failed rc={proc.returncode}: {tail}")
    return text


def run_openfoam(work_dir: Path, n_procs: int) -> dict:
    try:
        foam = resolve_openfoam()
        env = foam.environment()
    except (OSError, ValueError, RuntimeError) as exc:
        return {"ok": False, "error": str(exc)}
    root = foam.root
    case = work_dir / "motorBike"
    shutil.copytree(root / "tutorials" / cases.OPENFOAM_TUTORIAL, case)
    cases.prepare_openfoam_case(case, n_procs)
    tri = case / "constant" / "triSurface"
    tri.mkdir(parents=True, exist_ok=True)
    shutil.copy(root / "tutorials" / "resources" / "geometry" / "motorBike.obj.gz", tri)

    # Digest the effective inputs (dictionaries, initial fields, geometry), not
    # labels; the solve decomposition is excluded so variants share one digest.
    input_sha = cases.digest({
        str(p.relative_to(case)).replace("\\", "/"): cases.digest(p)
        for p in sorted(case.rglob("*"))
        if p.is_file() and p.name != "decomposeParDict"
    })
    # Parallel snappyHexMesh is not deterministic (two 6-rank runs gave 354,143
    # and 353,909 cells and Cd 0.423 vs 0.415), so the mesh is built serially,
    # once per pack run, and every repeat and rank variant solves that mesh.
    cache = work_dir.parent / f"_openfoam_mesh_{foam.version}_{input_sha[:16]}"
    start = _now()
    if not (cache / "polyMesh").is_dir():
        _foam(case, env, "surfaceFeatureExtract", "surfaceFeatureExtract")
        _foam(case, env, "blockMesh", "blockMesh")
        _foam(case, env, "snappyHexMesh -overwrite", "snappyHexMesh", timeout=14400)
        tmp = cache.with_name(cache.name + ".tmp")
        shutil.rmtree(tmp, ignore_errors=True)
        shutil.copytree(case / "constant" / "polyMesh", tmp / "polyMesh")
        tmp.rename(cache)
    else:
        shutil.rmtree(case / "constant" / "polyMesh", ignore_errors=True)
        shutil.copytree(cache / "polyMesh", case / "constant" / "polyMesh")
    # serial snappyHexMesh leaves cellLevel/pointLevel in 0/; start both the
    # fresh and the cached path from the same initial fields
    shutil.rmtree(case / "0", ignore_errors=True)
    shutil.copytree(case / "0.orig", case / "0")
    check = _foam(case, env, "checkMesh -constant", "checkMesh")
    if "Mesh OK." not in check or re.search(r"Failed\s+[1-9]\d*\s+mesh checks?", check):
        raise ValueError("mesh verification failed or incomplete")
    mesh_s = _now() - start

    t0 = _now()
    _foam(case, env, "decomposePar", "decomposePar")
    _foam(case, env, f"mpirun -np {n_procs} potentialFoam -parallel -writephi",
          "potentialFoam")
    t1 = _now()
    log = _foam(case, env, f"mpirun -np {n_procs} simpleFoam -parallel", "simpleFoam")
    t2 = _now()

    procs = cases.parse_openfoam_procs(log)
    last = cases.parse_openfoam_last_time(log)
    if procs != n_procs:
        raise ValueError(f"simpleFoam ran on {procs} ranks, expected {n_procs}")
    if last != cases.OPENFOAM_ITERATIONS:
        raise ValueError(f"simpleFoam stopped at {last}, expected "
                         f"{cases.OPENFOAM_ITERATIONS} iterations")
    coeff = sorted(case.glob("postProcessing/forceCoeffs*/0/coefficient.dat"))
    if not coeff:
        raise ValueError("forceCoeffs output missing")
    forces = cases.parse_force_coeffs(coeff[0])
    if forces["iterations"] != last:
        raise ValueError(f"drag coefficient missing at iteration {last}")
    return {
        "ok": True,
        **foam.metadata,
        "wall_s": round(_now() - start, 3),
        "solve_s": round(t2 - t1, 3),
        "phases": {"mesh_s": round(mesh_s, 3), "decompose_init_s": round(t1 - t0, 3),
                   "simpleFoam_s": round(t2 - t1, 3)},
        "threads_observed": procs,
        "input_sha256": input_sha,
        "fingerprint": {"cells": cases.parse_cell_count(check),
                        "cd": _round(forces["cd"], 7),
                        "iterations": forces["iterations"]},
    }


# --------------------------------------------------------------------- pack

# OrcaFlex threads above the line count only add overhead: on a 64-core host the
# 8-riser case took 2x longer at 64 threads than at 1, so the parallel variant is
# one thread per riser.

CASES = {
    "orcaflex": lambda: Case("orcaflex_risers", "orcaflex", [1, 8], run_orcaflex,
                             orcaflex_version, rel_tol=1e-6, abs_tol=1e-6),
    "orcawave": lambda: Case("orcawave_barge", "orcawave", [1, "all"], run_orcawave,
                             orcawave_version, rel_tol=1e-6, abs_tol=1e-9),
    "aqwa": lambda: Case("aqwa_barge", "aqwa", ["default"], run_aqwa, aqwa_version,
                         rel_tol=1e-4, abs_tol=1e-6, variant_label="cores"),
    "mapdl": lambda: Case("mapdl_block", "mapdl", [1, 4], run_mapdl, mapdl_version,
                          rel_tol=1e-6, abs_tol=1e-12, variant_label="smp_cores"),
    "openfoam": lambda: Case("openfoam_motorbike", "openfoam", [8, "all"],
                             run_openfoam, openfoam_version, rel_tol=1e-3,
                             abs_tol=1e-6, variant_label="mpi_ranks",
                             cores_kind="physical"),
}
