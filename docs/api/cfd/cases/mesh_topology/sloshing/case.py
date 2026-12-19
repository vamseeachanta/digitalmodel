"""Free-decay first-mode sloshing in a 2-D rectangular tank (interFoam, VOF).

The case is the repository's validated free-decay benchmark
(``digitalmodel.solvers.openfoam.validation.sloshing_2d``; results in
``docs/api/structural/sloshing-cfd-benchmark.json``): breadth L = 1.0 m,
height 0.6 m, still-water depth h = 0.3 m (h/L = 0.3), a first-mode cosine
perturbation of amplitude 0.02 m, slip walls, fixed time step 0.002 s,
16 s of physical time. The same dictionaries, schemes and solver settings are
used; only the mesh changes.

Reference: linear potential theory for a rectangular tank,
omega_1^2 = (pi g / L) tanh(pi h / L), giving f_1 = 0.7581 Hz. Slip walls
and water viscosity give a physical decay rate of about 2 nu k^2 = 2e-5 1/s
(damping ratio below 1e-5), so the measured damping ratio is numerical
dissipation and is reported as a second accuracy measure.

Mesh sizing: core size h, refined to h/2 in the free-surface band
0.22 m < y < 0.38 m (still level 0.30 m, wall excursion +-0.02 m).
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

from digitalmodel.solvers.openfoam.validation import sloshing_2d as s2d  # noqa: E402
from digitalmodel.solvers.openfoam.validation.sloshing_2d_analysis import (  # noqa: E402
    measure_natural_frequency,
    parse_interface_height,
)

BREADTH = 1.0
TANK_HEIGHT = 0.6
FILL_LEVEL = 0.5
BAND = (0.22, 0.38)
PROBE_X = 0.01
DEPTH = s2d._CASE_DEPTH

PATCHES = {
    "left": ("leftWall", "wall"),
    "right": ("rightWall", "wall"),
    "bottom": ("lowerWall", "wall"),
    "top": ("atmosphere", "patch"),
}


def config() -> s2d.SloshingFreeDecayConfig:
    # 200 columns only sets the resolution of the setFields cosine profile;
    # the solution mesh comes from meshgen.
    return s2d.SloshingFreeDecayConfig(breadth=BREADTH, tank_height=TANK_HEIGHT,
                                       fill_level=FILL_LEVEL, cells_per_breadth=200)


def reference() -> dict:
    c = config()
    return {
        "source": "linear potential theory, rectangular tank: omega^2 = (pi g/L) tanh(pi h/L)",
        "f1_hz": c.analytical_frequency(),
        "fill_depth_m": c.fill_depth,
        "damping_ratio": 0.0,
    }


def spec(h: float) -> meshgen.Spec:
    return meshgen.Spec(width=BREADTH, height=TANK_HEIGHT, h=h,
                        refine=[(0.0, BAND[0], BREADTH, BAND[1])],
                        patches=dict(PATCHES), depth=DEPTH)


def write_case(case: Path) -> None:
    """Fields and dictionaries; the mesh must already be in constant/polyMesh."""
    c = config()
    case = Path(case)
    for sub in ("system", "constant", "0"):
        (case / sub).mkdir(parents=True, exist_ok=True)
    fmt = "{:.6g}".format
    control = (
        s2d._CONTROLDICT
        .replace("@ENDTIME@", fmt(c.end_time))
        .replace("@DELTAT@", fmt(c.delta_t))
        .replace("@WRITECONTROL@", "adjustableRunTime")
        .replace("@WRITEINTERVAL@", fmt(c.end_time))
        .replace("@ADJUST@", "no")
        .replace("@MAXCO@", "1")
        .replace("@PROBEX@", fmt(PROBE_X))
        .replace("@PROBEZ@", fmt(0.5 * DEPTH))
        .replace("@SAMPLEEVERY@", "5")
        .replace("@EXTRAFUNCTIONS@", "")
    )

    def fld(text: str) -> str:
        return text.replace("defaultFaces", "frontAndBack")

    sysd, constd, zerod = case / "system", case / "constant", case / "0"
    (sysd / "controlDict").write_text(s2d._hdr("dictionary", "controlDict") + control)
    (sysd / "fvSchemes").write_text(s2d._hdr("dictionary", "fvSchemes") + s2d._FVSCHEMES)
    (sysd / "fvSolution").write_text(s2d._hdr("dictionary", "fvSolution") + s2d._FVSOLUTION)
    (sysd / "setFieldsDict").write_text(
        s2d._hdr("dictionary", "setFieldsDict") + s2d.cosine_mode_setfields_body(c))
    (constd / "transportProperties").write_text(
        s2d._hdr("dictionary", "transportProperties") + s2d._TRANSPORT)
    (constd / "g").write_text(s2d._hdr("uniformDimensionedVectorField", "g") + s2d._GRAVITY_DICT)
    (constd / "turbulenceProperties").write_text(
        s2d._hdr("dictionary", "turbulenceProperties") + s2d._TURBULENCE)
    (zerod / "alpha.water.orig").write_text(
        s2d._hdr("volScalarField", "alpha.water") + fld(s2d._FIELD_ALPHA))
    (zerod / "alpha.water").write_text(
        s2d._hdr("volScalarField", "alpha.water") + fld(s2d._FIELD_ALPHA))
    (zerod / "p_rgh").write_text(s2d._hdr("volScalarField", "p_rgh") + fld(s2d._FIELD_P_RGH))
    (zerod / "U").write_text(s2d._hdr("volVectorField", "U") + fld(s2d._FIELD_U_SLIP))


def damping(t: np.ndarray, eta: np.ndarray, f1: float) -> dict:
    """Decay rate from a straight-line fit of ln(peak amplitude) against time.

    Peaks are the extremes of the mean-removed signal in each half period."""
    y = eta - np.mean(eta)
    half = 0.5 / f1
    peaks_t, peaks_a = [], []
    t0 = t[0]
    while t0 + half <= t[-1]:
        sel = (t >= t0) & (t < t0 + half)
        if sel.sum() > 2:
            k = np.argmax(np.abs(y[sel]))
            peaks_t.append(t[sel][k])
            peaks_a.append(abs(y[sel][k]))
        t0 += half
    peaks_t, peaks_a = np.array(peaks_t), np.array(peaks_a)
    ok = peaks_a > 0
    slope, _ = np.polyfit(peaks_t[ok], np.log(peaks_a[ok]), 1)
    sigma = -slope
    return {"decay_rate_per_s": float(sigma),
            "damping_ratio": float(sigma / (2 * math.pi * f1)),
            "first_peak_m": float(peaks_a[0]), "last_peak_m": float(peaks_a[-1])}


def zero_crossing_frequency(t: np.ndarray, eta: np.ndarray) -> float:
    """Mean frequency from linearly interpolated up-crossings of the mean level."""
    y = eta - np.mean(eta)
    idx = np.flatnonzero((y[:-1] < 0) & (y[1:] >= 0))
    tc = t[idx] - y[idx] * (t[idx + 1] - t[idx]) / (y[idx + 1] - y[idx])
    if len(tc) < 3:
        return float("nan")
    return float((len(tc) - 1) / (tc[-1] - tc[0]))


def analyze(case: Path) -> dict:
    case = Path(case)
    ref = reference()
    times, elev = parse_interface_height(case, expected_height=ref["fill_depth_m"])
    t, eta = np.asarray(times), np.asarray(elev)
    fft = measure_natural_frequency(times, elev)
    f_zc = zero_crossing_frequency(t, eta)
    d = damping(t, eta, ref["f1_hz"])
    log = case / "log.interFoam"
    text = log.read_text(errors="replace")
    p_iters = [int(x) for x in re.findall(r"Solving for p_rgh.*No Iterations (\d+)", text)]
    steps = len(re.findall(r"^Time = ", text, re.M))
    out = {
        "completed": "End" in text.split("\n")[-5:] or text.rstrip().endswith("End"),
        "time_steps": steps,
        "p_rgh_iters_per_step": (sum(p_iters) / steps) if steps else None,
        "wall_time_s": foam.clock_time(log),
        "f1_fft_hz": fft["refined_frequency"],
        "f1_zc_hz": f_zc,
        "f1_err_pct": 100.0 * (f_zc - ref["f1_hz"]) / ref["f1_hz"],
        **d,
    }
    out["_signal"] = {"t": t[::4].tolist(), "eta": eta[::4].tolist()}
    return out
