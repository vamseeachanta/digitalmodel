"""Checkpoint rules R1--R6 and automatic cold fallback."""
from __future__ import annotations

import math
import re
import shutil
import subprocess
import time
from dataclasses import dataclass
from datetime import datetime, timezone
from pathlib import Path

import numpy as np

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, non_negative, positive

from ..force_cycle_average import analyse, load_force

# The solver log layout the R3 bounding and R4 mass-drift checks accept (#7149).
# Observed in the interFoam log excerpt of OpenFOAM v2312,
# docs/reports/issue-1528-outlet-vent/log.interFoam.baseline_full_height_outlet.excerpt.
# A bounding warning is optional. Drift requires two volume readings.
ALPHA_PREFIX = "Phase-1 volume fraction"
ALPHA_LINE = re.compile(
    r"Phase-1 volume fraction = (\S+)  Min\(alpha\.water\) = (\S+)  Max\(alpha\.water\) = (\S+)")
BOUND_LINE = re.compile(
    r"bounding alpha\.water, min: (\S+) max: (\S+)(?: average: (\S+))?")
LOG_LAYOUT = ("R3/R4 not established: need two interFoam lines 'Phase-1 volume "
              "fraction = <v>  Min(alpha.water) = <v>  Max(alpha.water) = <v>' "
              "(observed in OpenFOAM v2312)")


@dataclass(frozen=True)
class CheckResult:
    verdict: str
    reason: str | None
    iteration: int
    details: tuple[str, ...] = ()


def force_file(case: Path) -> Path:
    candidates = list((case / "postProcessing" / "forces_hull").glob("*/force.dat"))
    candidates += list((case / "postProcessing" / "forces").glob("*/force.dat"))
    if not candidates:
        raise FileNotFoundError(f"no force.dat under {case}")
    return max(candidates, key=lambda p: float(p.parent.name))


def _alpha_history(log_text: str) -> tuple[list[float], str | None]:
    """Read one interFoam history, refusing conflicting headers or malformed rows."""
    volumes = []
    for raw in log_text.splitlines():
        line = raw.strip()
        if re.match(r"Exec\s*:", line) and not re.match(r"Exec\s*:\s*interFoam(?:\s|$)", line):
            return [], "log_unrecognised"
        if line.startswith(("Build", "|", "Version")):
            versions = re.findall(r"(?:OPENFOAM=|Version:\s*|version=)(\S+)", line)
            if any(version != "2312" for version in versions):
                return [], "log_unrecognised"
        if line.startswith(ALPHA_PREFIX):
            match = ALPHA_LINE.fullmatch(line)
        elif line.startswith("bounding alpha.water"):
            match = BOUND_LINE.fullmatch(line)
        else:
            continue
        if not match or "_" in line or not line.isascii():
            return [], "log_unrecognised"
        try:
            values = [float(token) for token in match.groups() if token is not None]
        except ValueError:
            return [], "log_unrecognised"
        if not all(math.isfinite(v) for v in values):
            return [], "alpha_not_finite"
        if any(v < -.001 or v > 1.001 for v in values):
            return [], "bounding"
        if match.re is ALPHA_LINE:
            volume, low, high = values
            if not low <= volume <= high:
                return [], "log_unrecognised"
            volumes.append(volume)
        elif values[0] > values[1]:
            return [], "log_unrecognised"
    return volumes, None if len(volumes) >= 2 else "log_unrecognised"


def power_gate(total: np.ndarray, pressure: np.ndarray, window=400) -> bool:
    if len(total) < 2 * window:
        return False
    a, b = total[-2*window:-window].mean(), total[-window:].mean()
    drift = abs(a-b) / max(abs(b), 1e-12)
    wobble = pressure[-window:].max() - pressure[-window:].min()
    return drift < .01 and wobble < .02 * max(abs(b), 1e-12)


def cold_reference_statistics(case_or_force: Path) -> dict:
    """Reduce a cold history to the checkpoint reference bundle."""
    path = Path(case_or_force)
    reduced = analyse(path, start=0)
    extrema = reduced.get("extrema", [])
    cycles = reduced.get("cycles", [])
    if len(extrema) < 3 or not cycles:
        raise ValueError(f"cold reference {path} needs at least 3 pressure extrema")
    first_three = [float(item[1]) for item in extrema[:3]]
    settling = reduced.get("iteration_amp_below_pct", cycles[0]["to"])
    return {
        "first_cycle_amplitude_pressure": max(first_three) - min(first_three),
        "settled_viscous": float(cycles[0]["viscous"]),
        "cold_settling_iteration": int(round(float(settling))),
    }


def evaluate_checkpoint(case: Path, reference: dict, *, n_cold: int,
                        n_abort: int, checkpoint=400, hop="speed") -> CheckResult:
    """Return the R1--R6 verdict for the warm case at its latest force iteration.

    Iteration limits are whole and positive except that n_abort may be zero.
    The cold reference needs a positive pressure amplitude and finite viscous
    force. Without two ALPHA_LINE readings the log cannot give OK. The cold
    cap still applies while waiting for the checkpoint.
    """
    n_cold = positive("n_cold", n_cold)
    n_abort = non_negative("n_abort", n_abort)
    checkpoint = positive("checkpoint", checkpoint)
    for name, count in (("n_cold", n_cold), ("n_abort", n_abort), ("checkpoint", checkpoint)):
        if not count.is_integer():
            raise ValueError(f"{name} must be a whole number of iterations")
    amplitude = positive("first_cycle_amplitude_pressure",
                         reference["first_cycle_amplitude_pressure"])
    visc_ref = reference.get("settled_viscous")
    if isinstance(visc_ref, dict):
        visc_ref = visc_ref.get(str(reference.get("target_speed", "")))
    visc_ref = finite("settled_viscous", visc_ref)
    path = force_file(case)
    try:
        _, t, total, pressure, viscous = load_force(path)
    except IndexError as exc:
        raise ValueError("empty or incomplete force history") from exc
    if not np.isfinite(t).all() or np.any(t < 0):
        raise ValueError("force times must be finite and non-negative")
    current = int(t[-1])
    if not all(np.isfinite(a).all() for a in (total, pressure, viscous)):
        return CheckResult("ABORT", "force_not_finite", current)
    details = []
    excursion = float(pressure.max() - pressure.min())
    details.append(f"R1 pressure excursion={excursion:g}, limit={.5*amplitude:g}")
    if current >= checkpoint and excursion >= .5 * amplitude:
        return CheckResult("ABORT", "pressure_excursion", current, tuple(details))
    logs = {p.name: p.read_text(errors="replace") for p in case.glob("log*") if p.is_file()}
    if any("FOAM FATAL" in text for text in logs.values()):
        return CheckResult("ABORT", "fatal", current, tuple(details))
    # Never splice endpoints from different runs or fill a missing current row
    # with a line from a rotated log.
    log_text = logs.get("log.interFoam", next(iter(logs.values())) if len(logs) == 1 else "")
    volumes, failure = _alpha_history(log_text)
    if failure == "log_unrecognised":
        details.append(LOG_LAYOUT)
        if current < checkpoint and current >= n_cold:
            return CheckResult("ABORT", "cap", current, tuple(details))
        verdict = "ABORT" if current >= checkpoint else "CONTINUE"
        return CheckResult(verdict, "log_unrecognised" if verdict == "ABORT" else None,
                           current, tuple(details))
    if failure:
        return CheckResult("ABORT", failure, current, tuple(details))
    drift = abs(volumes[-1] - volumes[0]) / max(abs(volumes[0]), 1e-12)
    if not within_limit(drift, .005):
        return CheckResult("ABORT", "mass_drift", current, tuple(details))
    if current >= checkpoint:
        error = abs(viscous[-100:].mean()-visc_ref)/max(abs(visc_ref), 1e-12)
        details.append(f"R2 viscous error={error:.4%}")
        if not within_limit(error, .03):
            return CheckResult("ABORT", "viscous_off", current, tuple(details))
        if power_gate(total, pressure) and current <= .75 * n_cold:
            return CheckResult("OK", None, current, tuple(details))
    if current >= n_cold:
        return CheckResult("ABORT", "cap", current, tuple(details))
    if current >= n_abort:
        try:
            fit = analyse(path, start=max(0, checkpoint))
            cycle = fit.get("cycles", [{}])[0].get("total")
            valid = cycle is not None and all(k in fit for k in ("aitken_total", "fit_total"))
            valid &= all(abs(fit[k]-cycle)/max(abs(cycle), 1e-12) < .02 for k in ("aitken_total", "fit_total"))
        except Exception:
            valid = False
        if not valid:
            return CheckResult("ABORT", "no_asymptote", current, tuple(details))
    return CheckResult("CONTINUE", None, current, tuple(details))


def stop_and_fallback(case: Path, reason: str, relaunch: str | None = None,
                      pid: int | None = None) -> Path:
    subprocess.run(["foamDictionary", "system/controlDict", "-entry", "stopAt", "-set", "writeNow"],
                   cwd=case, check=True)
    if pid:
        proc_cwd = Path(f"/proc/{pid}/cwd")
        while proc_cwd.exists():
            try:
                if proc_cwd.resolve() != case.resolve():
                    break
            except OSError:
                break
            time.sleep(1)
    (case / "WARM_ABORTED").write_text(reason + "\n")
    stamp = datetime.now(timezone.utc).strftime("%Y%m%dT%H%M%SZ")
    archive = case / f"warm_attempt_{stamp}"
    archive.mkdir()
    for log in case.glob("log*"):
        shutil.move(str(log), archive / log.name)
    if (case / "postProcessing").exists():
        shutil.copytree(case / "postProcessing", archive / "postProcessing")
    if (case / "0").exists():
        shutil.rmtree(case / "0")
    shutil.copytree(case / "0.cold", case / "0")
    (case / "COLD_FALLBACK").write_text(reason + "\n")
    if relaunch:
        subprocess.Popen(relaunch, cwd=case, shell=True, start_new_session=True,
                         stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    return archive
