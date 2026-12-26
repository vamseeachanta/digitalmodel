# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Optional MoorDyn adapter: fairlead tension history of one mooring line (#5778).

MoorDyn 2.7.2 (BSD-3-Clause, https://github.com/FloatingArrayDesign/MoorDyn,
PyPI ``moordyn``) is a lumped-mass dynamic line model. It is not a required
dependency; it is imported only inside the run functions, and a missing
package raises ``ImportError`` from those calls. Promoted from the pilot
``scripts/oss_pilots/moordyn_catenary_pilot.py``.

Input: a :class:`MooringLineProperties` line (length m, EA kN, weight in
water kg/m), its geometry (anchor on the seabed, fairlead ``rise_m`` above
it at ``horizontal_span_m``), the hydrodynamic diameter and the drag and
added-mass coefficients with their stated basis. No coefficient has a
default: they govern the dynamic tension and must come from the caller.

Output: a fairlead tension history (kN) for a prescribed fairlead motion,
for the rainflow and T-N route of ``mooring_fatigue``.

Guards:

- :func:`static_residual_check`: MoorDyn static fairlead H and T against the
  repository elastic catenary (``marine_ops.marine_analysis.catenary``)
  with the bed at the anchor elevation;
- :func:`segment_convergence_check`: static and, when a motion is given,
  peak dynamic tension at 20, 40 and 80 segments.

Units at the interface: m, s, kN. MoorDyn runs in N; the conversion is here.
MoorDyn mass per length is the dry mass that gives the stated submerged
weight with the hydrodynamic diameter: m = w / g + rho * pi * d^2 / 4.
"""

from __future__ import annotations

import contextlib
import math
import os
import sys
import tempfile
from dataclasses import dataclass
from pathlib import Path
from typing import Sequence

from .models import MooringLineProperties

__all__ = [
    "G", "MOORDYN_VERSION", "HydroCoefficients", "MoorDynLine", "static_fairlead_load",
    "fairlead_tension_history", "static_residual_check", "segment_convergence_check",
]

G = 9.80665  # m/s^2, standard gravity
MOORDYN_VERSION = "2.7.2"


def _finite_positive(name: str, value: float, *, allow_zero: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    if value < 0 or (value == 0 and not allow_zero):
        raise ValueError(f"{name} must be {'>= 0' if allow_zero else '> 0'}, got {value}")
    return float(value)


@dataclass(frozen=True)
class HydroCoefficients:
    """Morison coefficients of the line, referenced to the hydrodynamic diameter."""

    cd_normal: float
    ca_normal: float
    cd_axial: float
    ca_axial: float
    basis: str  # document, edition and clause, or test basis

    def __post_init__(self) -> None:
        for name in ("cd_normal", "ca_normal", "cd_axial", "ca_axial"):
            _finite_positive(name, getattr(self, name), allow_zero=True)
        if not str(self.basis).strip():
            raise ValueError("basis must state the source of the coefficients")


@dataclass(frozen=True)
class MoorDynLine:
    """One line from an anchor on the seabed to a fairlead."""

    properties: MooringLineProperties
    horizontal_span_m: float
    rise_m: float
    water_depth_m: float
    hydrodynamic_diameter_m: float
    hydro: HydroCoefficients
    water_density_kg_m3: float

    def __post_init__(self) -> None:
        for name in ("horizontal_span_m", "rise_m", "water_depth_m", "hydrodynamic_diameter_m",
                     "water_density_kg_m3"):
            _finite_positive(name, getattr(self, name))
        p = self.properties
        for name in ("length", "ea", "weight_water"):
            _finite_positive(f"properties.{name}", getattr(p, name))
        if self.rise_m > self.water_depth_m:
            raise ValueError("rise_m must not exceed water_depth_m (anchor on the seabed)")
        if math.hypot(self.horizontal_span_m, self.rise_m) >= p.length:
            raise ValueError("anchor-fairlead chord must be shorter than the unstretched line")

    @property
    def submerged_weight_n_m(self) -> float:
        return self.properties.weight_water * G

    @property
    def mass_per_length_kg_m(self) -> float:
        return (self.submerged_weight_n_m / G
                + self.water_density_kg_m3 * math.pi * self.hydrodynamic_diameter_m**2 / 4.0)

    @property
    def fairlead_m(self) -> list[float]:
        return [self.horizontal_span_m, 0.0, -self.water_depth_m + self.rise_m]


def _input_file(line: MoorDynLine, segments: int, dt: float) -> str:
    h = line.hydro
    return f"""--------------------- MoorDyn Input File ------------------------------------
digitalmodel moordyn_adapter: {line.properties.name}
---------------------- LINE TYPES -----------------------------------
TypeName   Diam    Mass/m     EA        BA/-zeta  EI   Cd    Ca    CdAx  CaAx
(name)     (m)     (kg/m)     (N)       (N-s/-)   (-)  (-)   (-)   (-)   (-)
line       {line.hydrodynamic_diameter_m!r}   {line.mass_per_length_kg_m!r}  {line.properties.ea * 1e3!r}  -1.0  0.0  {h.cd_normal!r}  {h.ca_normal!r}  {h.cd_axial!r}  {h.ca_axial!r}
---------------------- POINTS --------------------------------
ID  Attachment  X       Y     Z      M      V      CdA   CA
(#)   (-)       (m)     (m)   (m)    (kg)   (m^3)  (m^2) (-)
1     Fixed     0.0     0.0   {-line.water_depth_m!r}   0      0      0     0
2     Coupled   {line.fairlead_m[0]!r}  0.0   {line.fairlead_m[2]!r}   0      0      0     0
---------------------- LINES --------------------------------------
ID   LineType  AttachA  AttachB  UnstrLen  NumSegs  Outputs
(#)  (name)    (#)      (#)      (m)       (-)      (-)
1    line      1        2        {line.properties.length!r}  {segments}  -
---------------------- OPTIONS -----------------------------------------
0        writeLog
{dt!r}     dtM
3.0e6    kbot
3.0e5    cbot
{line.water_depth_m!r}   WtrDpth
{line.water_density_kg_m3!r}    rho
{G!r}      g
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
    except OSError:  # pragma: no cover - no real descriptor
        yield
        return
    with open(os.devnull, "w", encoding="utf-8") as null:
        os.dup2(null.fileno(), 1)
        try:
            yield
        finally:
            os.dup2(saved, 1)
            os.close(saved)


def _check_segments(segments: int) -> int:
    if isinstance(segments, bool) or not isinstance(segments, int) or segments < 2:
        raise ValueError(f"segments must be an integer >= 2, got {segments!r}")
    return segments


def _run(line: MoorDynLine, segments: int, dt: float, hold_s: float,
         motion: tuple[Sequence[float], Sequence[float], Sequence[float]] | None) -> dict:
    import moordyn  # optional, BSD-3-Clause

    x0 = line.fairlead_m
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "line.txt"
        path.write_text(_input_file(line, segments, dt), encoding="utf-8")
        with _quiet_stdout():
            system = moordyn.Create(str(path))
            try:
                moordyn.SetVerbosity(system, moordyn.LEVEL_ERR)
                if moordyn.Init(system, x0, [0.0, 0.0, 0.0]) != 0:
                    raise RuntimeError("MoorDyn initial condition failed")
                # The first steps after Init can return incomplete internal
                # tensions (pilot, MoorDyn 2.7.2); hold the fairlead fixed and
                # average the second half of the hold.
                t, fx, fz, count, n_hold = 0.0, 0.0, 0.0, 0, 40
                for k in range(n_hold):
                    force = moordyn.Step(system, x0, [0.0, 0.0, 0.0], t, hold_s / n_hold)
                    t += hold_s / n_hold
                    if k >= n_hold // 2:
                        fx, fz, count = fx + force[0], fz + force[2], count + 1
                out = {"H_kn": abs(fx / count) / 1e3, "V_kn": abs(fz / count) / 1e3,
                       "T_kn": math.hypot(fx / count, fz / count) / 1e3}
                # Static node positions (x from the anchor, z above the anchor), m.
                handle = moordyn.GetLine(system, 1)
                out["node_xz_m"] = [
                    (p[0], p[2] + line.water_depth_m)
                    for p in (moordyn.GetLineNodePos(handle, i)
                              for i in range(moordyn.GetLineN(handle) + 1))
                ]
                if motion is not None:
                    times, surge, heave = motion
                    tension = [out["T_kn"]]
                    for i in range(1, len(times)):
                        step = times[i] - times[i - 1]
                        x = [x0[0] + surge[i], 0.0, x0[2] + heave[i]]
                        j, k = i - 1, min(i + 1, len(times) - 1)  # central, backward at the end
                        span = times[k] - times[j]
                        v = [(surge[k] - surge[j]) / span, 0.0, (heave[k] - heave[j]) / span]
                        f = moordyn.Step(system, x, v, t, step)
                        t += step
                        tension.append(math.hypot(f[0], f[2]) / 1e3)
                    out["tension_kn"] = tension
            finally:
                moordyn.Close(system)
    out["segments"] = segments
    out["moordyn_version"] = _moordyn_version()
    return out


def _moordyn_version() -> str:
    from importlib.metadata import PackageNotFoundError, version

    try:
        return version("moordyn")
    except PackageNotFoundError:  # pragma: no cover - module without metadata
        return "unknown"


def static_fairlead_load(line: MoorDynLine, *, segments: int = 40, dt: float = 2.0e-4,
                         hold_s: float = 2.0) -> dict:
    """MoorDyn static fairlead load: ``H_kn``, ``V_kn``, ``T_kn``.

    ``node_xz_m`` holds the node positions after the hold: horizontal
    distance from the anchor and height above the anchor (seabed), m.
    """
    return _run(line, _check_segments(segments), _finite_positive("dt", dt),
                _finite_positive("hold_s", hold_s), None)


def fairlead_tension_history(line: MoorDynLine, time_s: Sequence[float], surge_m: Sequence[float],
                             heave_m: Sequence[float] | None = None, *, segments: int = 40,
                             dt: float = 2.0e-4, hold_s: float = 2.0) -> dict:
    """Fairlead tension (kN) at ``time_s`` for a prescribed fairlead motion.

    ``surge_m`` (along the anchor-fairlead direction, positive away from the
    anchor) and ``heave_m`` (positive up) are offsets from the static
    fairlead and must start at zero. The fairlead velocity is the central
    difference of the given positions (backward at the last point), so the
    time step must resolve the motion. ``tension_kn[0]`` is the static
    tension. A motion that starts with a non-zero velocity gives a start-up
    transient: exclude the first cycles (or ramp the motion in) before
    counting cycles for fatigue.
    """
    times = [float(v) for v in time_s]
    surge = [float(v) for v in surge_m]
    heave = [0.0] * len(times) if heave_m is None else [float(v) for v in heave_m]
    if len(times) < 2 or len(surge) != len(times) or len(heave) != len(times):
        raise ValueError("time_s, surge_m and heave_m need the same length, at least 2")
    if not all(math.isfinite(v) for v in times + surge + heave):
        raise ValueError("motion history must be finite")
    if any(b <= a for a, b in zip(times, times[1:])):
        raise ValueError("time_s must increase strictly")
    if surge[0] != 0.0 or heave[0] != 0.0:
        raise ValueError("motion must start at the static fairlead (zero offset)")
    out = _run(line, _check_segments(segments), _finite_positive("dt", dt),
               _finite_positive("hold_s", hold_s), (times, surge, heave))
    out["time_s"] = times
    return out


def _repository_catenary(line: MoorDynLine) -> dict:
    from digitalmodel.marine_ops.marine_analysis.catenary.solver import CatenaryInput, CatenarySolver

    res = CatenarySolver(tolerance=1e-10).solve(CatenaryInput(
        length=line.properties.length, horizontal_span=line.horizontal_span_m,
        vertical_span=line.rise_m, weight_per_length=line.submerged_weight_n_m,
        ea_stiffness=line.properties.ea * 1e3, water_depth=line.rise_m,
    ))
    if not res.converged:
        raise RuntimeError("repository catenary did not converge")
    return {"H_kn": res.horizontal_tension / 1e3, "T_kn": res.total_tension_fairlead / 1e3}


def static_residual_check(line: MoorDynLine, *, segments: int = 40, tolerance: float = 0.01) -> dict:
    """MoorDyn static H and T against the repository catenary; ``passed`` within ``tolerance``."""
    tol = _finite_positive("tolerance", tolerance)
    ours = _repository_catenary(line)
    md = static_fairlead_load(line, segments=segments)
    residual = {k: md[k] / ours[k] - 1.0 for k in ("H_kn", "T_kn")}
    return {"repository": ours, "moordyn": md, "relative_residual": residual,
            "tolerance": tol, "passed": max(abs(v) for v in residual.values()) <= tol}


def segment_convergence_check(line: MoorDynLine, *, segments: Sequence[int] = (20, 40, 80),
                              tolerance: float = 0.005,
                              motion: tuple[Sequence[float], Sequence[float]] | None = None) -> dict:
    """Static T (and peak dynamic T when ``motion`` = (time_s, surge_m)) per segment count.

    ``passed`` when the last two counts differ by at most ``tolerance`` (relative).
    """
    tol = _finite_positive("tolerance", tolerance)
    counts = [_check_segments(n) for n in segments]
    if len(counts) < 2 or any(b <= a for a, b in zip(counts, counts[1:])):
        raise ValueError("segments must hold at least two increasing counts")
    rows = []
    for n in counts:
        if motion is None:
            rows.append({"segments": n, "T_kn": static_fairlead_load(line, segments=n)["T_kn"]})
        else:
            hist = fairlead_tension_history(line, motion[0], motion[1], segments=n)
            rows.append({"segments": n, "T_kn": hist["T_kn"], "T_max_kn": max(hist["tension_kn"])})
    key = "T_max_kn" if motion is not None else "T_kn"
    change = abs(rows[-1][key] / rows[-2][key] - 1.0)
    return {"rows": rows, "quantity": key, "last_change": change, "tolerance": tol,
            "passed": change <= tol}
