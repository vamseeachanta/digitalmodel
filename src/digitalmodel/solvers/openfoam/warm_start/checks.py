"""Checkpoint rules R1--R6 and automatic cold fallback."""
from __future__ import annotations

import math
import re
import shutil
import subprocess
import time
from dataclasses import dataclass
from datetime import datetime, timezone
from decimal import Decimal
from pathlib import Path

import numpy as np

from digitalmodel.infrastructure.analysis_criteria import (
    Criterion,
    CriterionResult,
    Quantity,
)

from ..force_cycle_average import analyse, load_force

# Relative errors of the checkpoint rules, evaluated with the shared operator
# (#7055, register docs/standards/analysis-criteria-operator-coverage.yml).
# Limits, comparators and the 1e-12 zero-reference guard are carried unchanged
# from the code before #7055. Force components come from force.dat of the
# OpenFOAM forces function object (N); the Phase-1 volume fraction is
# dimensionless.
_ZERO_GUARD_SOURCE = (
    "warm-start module guard against a zero reference, 1e-12 in the reference "
    "unit (module constant; not from a standard)"
)


def _relative_criterion(comparator: str, limit: str, unit: str, source: str) -> Criterion:
    return Criterion(
        "relative_error", comparator, unit, Quantity(limit, "1"),
        f"{source} (module constant; not from a standard)",
        reference_floor=Quantity("1e-12", unit), floor_source=_ZERO_GUARD_SOURCE,
    )


POWER_DRIFT = _relative_criterion(
    "<", "0.01", "N",
    "warm-start power gate: drift of the total force between the last two windows")
MASS_DRIFT = _relative_criterion(
    "<=", "0.005", "1",
    "warm-start abort rule: drift of the Phase-1 volume fraction from its first value")
VISCOUS_ERROR = _relative_criterion(
    "<=", "0.03", "N",
    "warm-start abort rule R2: viscous force against the settled cold reference")
ASYMPTOTE_AGREEMENT = _relative_criterion(
    "<", "0.02", "N",
    "warm-start abort rule: Aitken and fitted asymptotes against the first cycle mean")


def _relative_check(criterion: Criterion, value, reference) -> CriterionResult | None:
    """Evaluate ``criterion`` on two floats; None when either is not finite."""
    value, reference = float(value), float(reference)
    if not (math.isfinite(value) and math.isfinite(reference)):
        return None
    unit = criterion.response_unit
    return criterion.evaluate(Quantity(Decimal(value), unit), Quantity(Decimal(reference), unit))


def _passes(criterion: Criterion, value, reference) -> bool:
    result = _relative_check(criterion, value, reference)
    return result is not None and result.status == "PASS"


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


def power_gate(total: np.ndarray, pressure: np.ndarray, window=400) -> bool:
    if len(total) < 2 * window:
        return False
    a, b = total[-2*window:-window].mean(), total[-window:].mean()
    wobble = pressure[-window:].max() - pressure[-window:].min()
    return _passes(POWER_DRIFT, a, b) and wobble < .02 * max(abs(b), 1e-12)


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
    path = force_file(case)
    _, t, total, pressure, viscous = load_force(path)
    current = int(t[-1])
    details = []
    amplitude = float(reference["first_cycle_amplitude_pressure"])
    excursion = float(pressure.max() - pressure.min())
    details.append(f"R1 pressure excursion={excursion:g}, limit={.5*amplitude:g}")
    if current >= checkpoint and excursion >= .5 * amplitude:
        return CheckResult("ABORT", "pressure_excursion", current, tuple(details))
    log_text = "\n".join(p.read_text(errors="ignore") for p in case.glob("log*"))
    if "FOAM FATAL" in log_text:
        return CheckResult("ABORT", "fatal", current, tuple(details))
    bounds = [float(v) for v in re.findall(r"bounding alpha\.water[^\n]*?([-+]\d+(?:\.\d+)?(?:[eE][-+]?\d+)?)", log_text)]
    if bounds and any(v < -.001 or v > 1.001 for v in bounds):
        return CheckResult("ABORT", "bounding", current, tuple(details))
    volumes = [float(v) for v in re.findall(r"Phase-1 volume fraction\s*=\s*([-+0-9.eE]+)", log_text)]
    if len(volumes) > 1 and not _passes(MASS_DRIFT, volumes[-1], volumes[0]):
        return CheckResult("ABORT", "mass_drift", current, tuple(details))
    visc_ref = reference.get("settled_viscous")
    if isinstance(visc_ref, dict):
        speed = str(reference.get("target_speed", "")); visc_ref = visc_ref.get(speed)
    if visc_ref is not None and current >= checkpoint:
        error = _relative_check(VISCOUS_ERROR, viscous[-100:].mean(), visc_ref)
        details.append("R2 viscous error=not finite" if error is None
                       else f"R2 viscous error={float(error.metric):.4%}")
        if error is None or error.status != "PASS":
            return CheckResult("ABORT", "viscous_off", current, tuple(details))
    if power_gate(total, pressure):
        if current <= .75 * n_cold:
            return CheckResult("OK", None, current, tuple(details))
    if current >= n_cold:
        return CheckResult("ABORT", "cap", current, tuple(details))
    if current >= n_abort:
        try:
            fit = analyse(path, start=max(0, checkpoint))
            cycle = fit.get("cycles", [{}])[0].get("total")
            valid = cycle is not None and all(k in fit for k in ("aitken_total", "fit_total"))
            valid &= all(_passes(ASYMPTOTE_AGREEMENT, fit[k], cycle)
                         for k in ("aitken_total", "fit_total"))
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
