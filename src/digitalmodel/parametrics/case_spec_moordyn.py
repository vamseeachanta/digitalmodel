# ABOUTME: MoorDyn v2 input writer for a solver-neutral mooring case spec, and its static solve (#7287).
# ABOUTME: Every value comes from the case; unknown, missing or unsupported keys are refused.
"""Solver-neutral case spec to a MoorDyn v2 input file.

A second solver writer next to ``case_spec_orcaflex``, from the same neutral
case spec (``case_spec.CASE_SPEC_SCHEMA``). MoorDyn 2.7.2 (BSD-3-Clause,
https://github.com/FloatingArrayDesign/MoorDyn, PyPI ``moordyn``) is the
optional lumped-mass line model already used by
``subsea.mooring_analysis.moordyn_adapter``; it is imported only in
:func:`static_fairlead_loads`.

Covered: ``structure.type: mooring`` with ``analysis.solver: moordyn``. Each
line runs from a fixed ``anchor`` to a ``fairlead`` that is a MoorDyn coupled
point at a global position (m, z up, still water level at z = 0). Its
``segments`` run from the anchor to the fairlead; consecutive segments are
joined by a free point with no mass or volume, placed by cumulative length
along a level run from the anchor followed by a straight incline to the fairlead (MoorDyn moves it during the initial
condition solve). Neutral keys name their unit, as in the OrcaFlex bridge.

Segment keys (all required unless marked optional):

- ``length_m``, ``number_of_segments`` (MoorDyn ``NumSegs``, integer >= 1);
- ``hydrodynamic_diameter_m`` (volume-equivalent: buoyancy and drag use it);
- ``mass_per_length_kg_m`` (mass in air per unit length);
- ``axial_stiffness_kn`` (EA, written in N);
- ``drag_coefficient``, ``added_mass_coefficient``, ``axial_drag_coefficient``,
  ``axial_added_mass_coefficient``;
- exactly one of ``axial_damping_ratio`` (fraction of critical, written as
  the negative ``BA/-zeta`` value) and ``axial_damping_n_s`` (N s);
- ``bending_stiffness_n_m2`` (optional; written as 0.0 when absent, MoorDyn's
  no-bending line);
- ``property_basis`` (where the values come from);
- ``name`` (optional).

Environment: ``water_depth_m`` and ``water_density_kg_m3`` are required.
``current`` is optional: a steady current with ``surface_speed_m_s``
(m/s), ``heading_deg`` (the direction the current flows towards, anticlockwise
from global x seen from above, as OrcaFlex ``RefCurrentDirection`` takes it
from the OrcaFlex bridge) and ``profile`` as ``[[depth_m, factor], ...]``
(depth below the surface, positive down; factor times the surface speed). All
three are required. The profile starts at depth 0 with factor 1, its depths
increase, and its last depth reaches the seabed, so MoorDyn never holds the
end value beyond the table. It is written as MoorDyn ``Currents = 1`` with a
``current_profile.txt`` beside the input file (MoorDyn-C water kinematics
documentation, "Currents = 1 (Steady Currents Grid)", MoorDyn v2.7.2:
rows ``z ux uy uz``, linear in z between rows). ``wave`` is optional: one
regular (Airy) wave with ``theory: airy``, ``height_m`` (crest to trough, m),
``period_s`` (s) and ``heading_deg`` (the direction the waves travel towards,
anticlockwise from global x, the convention the OrcaFlex bridge passes to
``WaveDirection``). All four are required. It is written as MoorDyn
``WaveKin = 7`` (summing component waves) with a ``wave_frequencies.txt``
beside the input file (MoorDyn-C water kinematics documentation, "WaveKin = 7",
MoorDyn v2.7.2: rows ``omega re(a) im(a) beta`` in rad/s, m, m, rad; the first
row is at 0 rad/s). The one component has amplitude ``height_m / 2`` and zero
phase, so MoorDyn's surface is ``zeta = a sin(omega t - k (x cos(beta) +
y sin(beta)))`` with Wheeler stretching of the kinematics to the instantaneous
surface (MoorDyn source ``source/Waves/SpectrumKin.cpp``, v2.7.2). A JONSWAP
sea has ``theory: jonswap``, ``hs_m`` (m), ``tp_s`` (s), ``gamma`` (1 to 7,
the range over which the energy normalisation of ``digitalmodel._jonswap`` is
qualified), ``heading_deg``, the band ``omega_min_rad_s`` and
``omega_max_rad_s`` (rad/s), ``components`` (an integer >= 1) and ``seed`` (an
integer >= 0); all are required, so no band, resolution or phase set is
hidden. The JONSWAP shape is that of the SIMA public documentation (SIMO /
Modelling / Environment / Waves / JONSWAP Spectra, section 1: beta = 5/4,
sigma = 0.07 / 0.09), scaled so the full spectrum holds Hs^2/16. The band is
cut into ``components`` equal bands; each component sits at its band midpoint
with amplitude equal to the square root of twice its integrated band energy and a phase drawn uniformly on
[0, 2 pi) by ``numpy.random.default_rng(seed)``, written as ``re = a cos(phase)``
and ``im = a sin(phase)`` (MoorDyn reads the phase as ``atan2(im, re)``,
``SpectrumKin.cpp`` v2.7.2). Energy outside the band is not represented; the
waves are long-crested. Wind is refused: this writer does not produce it, so a
case carrying it would otherwise run without it and without saying so. Soil:
``seabed_stiffness_pa_m`` (``kbot``) and ``seabed_damping_pa_s_m`` (``cbot``)
are optional; when absent MoorDyn's own defaults apply.
``seabed_friction_coefficient`` (``FrictionCoefficient``) is required (0 for
a frictionless bed). Analysis:
``time_step_s`` (``dtM``) is required; the initial-condition settings
``ic_time_step_s`` (``dtIC``), ``ic_max_time_s`` (``TmaxIC``), ``ic_threshold``
(``threshIC``) and ``ic_drag_scale`` (``CdScaleIC``) are optional, with
MoorDyn's defaults when absent. Line pretension (a winch in OrcaFlex)
has no MoorDyn input and is refused: the geometry sets the tension.

Gravity is the standard value ``G`` (9.80665 m/s^2). No other value is
defaulted here.
"""

from __future__ import annotations

import contextlib
import math
import os
import sys
import tempfile
from pathlib import Path
from typing import Any

from digitalmodel.parametrics.case_spec import CaseSpecError, validate_case_spec

__all__ = ["G", "to_moordyn_input", "to_moordyn_current_profile", "write_moordyn_input",
           "fairlead_positions", "static_fairlead_loads", "CURRENT_PROFILE_FILE",
           "to_moordyn_wave_frequencies", "wave_kinematics", "WAVE_FREQUENCIES_FILE"]

G = 9.80665  # m/s^2, standard gravity

_SEGMENT_REQUIRED = (
    "length_m", "number_of_segments", "hydrodynamic_diameter_m", "mass_per_length_kg_m",
    "axial_stiffness_kn", "drag_coefficient", "added_mass_coefficient",
    "axial_drag_coefficient", "axial_added_mass_coefficient", "property_basis",
)
_SEGMENT_OPTIONAL = ("name", "bending_stiffness_n_m2", "axial_damping_ratio",
                     "axial_damping_n_s")
_LINE_KEYS = {"name", "anchor", "fairlead", "segments"}
_END_KEYS = {"position_m"}
_ENV_KEYS = {"water_depth_m", "water_density_kg_m3"}
_CURRENT_KEYS = ("surface_speed_m_s", "heading_deg", "profile")
_WAVE_KEYS = ("theory", "height_m", "period_s", "heading_deg")
_SEA_KEYS = ("theory", "hs_m", "tp_s", "gamma", "heading_deg", "omega_min_rad_s",
             "omega_max_rad_s", "components", "seed")
# digitalmodel._jonswap.normalising_factor is qualified on this range (issue #2543).
_GAMMA_RANGE = (1.0, 7.0)
# MoorDyn 2.7.2 reads the wave components (WaveKin = 7) from this file beside the input file.
WAVE_FREQUENCIES_FILE = "wave_frequencies.txt"
# MoorDyn 2.7.2 reads the steady current profile from this file beside the input file.
CURRENT_PROFILE_FILE = "current_profile.txt"
_SOIL_KEYS = {"seabed_stiffness_pa_m": "kbot", "seabed_damping_pa_s_m": "cbot",
              "seabed_friction_coefficient": "FrictionCoefficient"}
_ANALYSIS_KEYS = {"solver", "time_step_s"}
# Optional initial-condition (static) solve settings -> MoorDyn option names.
_IC_OPTIONS = {"ic_time_step_s": "dtIC", "ic_max_time_s": "TmaxIC", "ic_threshold": "threshIC",
               "ic_drag_scale": "CdScaleIC"}


def _number(value: Any, where: str, *, positive: bool = False, allow_zero: bool = True) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise CaseSpecError(f"{where}: needs a finite number, got {value!r}")
    if value < 0 or (value == 0 and (positive or not allow_zero)):
        raise CaseSpecError(f"{where}: must be {'> 0' if positive else '>= 0'}, got {value}")
    return float(value)


def _only(obj: Any, allowed: set[str], where: str) -> dict[str, Any]:
    if not isinstance(obj, dict):
        raise CaseSpecError(f"{where}: needs a mapping")
    extra = sorted(set(obj) - allowed)
    if extra:
        raise CaseSpecError(f"{where}.{extra[0]}: not read by the MoorDyn writer")
    return obj


def _position(end: Any, where: str) -> list[float]:
    end = _only(end, _END_KEYS, where)
    pos = end.get("position_m")
    if not isinstance(pos, list) or len(pos) != 3:
        raise CaseSpecError(f"{where}.position_m: needs [x, y, z] in m")
    return [_finite(p, f"{where}.position_m") for p in pos]


def _finite(value: Any, where: str) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise CaseSpecError(f"{where}: needs finite numbers, got {value!r}")
    return float(value)


def _segment(seg: Any, where: str) -> dict[str, Any]:
    seg = _only(seg, set(_SEGMENT_REQUIRED) | set(_SEGMENT_OPTIONAL), where)
    missing = [k for k in _SEGMENT_REQUIRED if k not in seg]
    if missing:
        raise CaseSpecError(f"{where}.{missing[0]}: required by the MoorDyn writer")
    damping = [k for k in ("axial_damping_ratio", "axial_damping_n_s") if k in seg]
    if len(damping) != 1:
        raise CaseSpecError(f"{where}: give exactly one of axial_damping_ratio and "
                            "axial_damping_n_s")
    n = seg["number_of_segments"]
    if isinstance(n, bool) or not isinstance(n, int) or n < 1:
        raise CaseSpecError(f"{where}.number_of_segments: needs an integer >= 1, got {n!r}")
    basis = seg["property_basis"]
    if not isinstance(basis, str) or not basis.strip():
        raise CaseSpecError(f"{where}.property_basis: state where the values come from")
    out = {"number_of_segments": n, "property_basis": basis.strip()}
    for key in ("length_m", "hydrodynamic_diameter_m", "mass_per_length_kg_m",
                "axial_stiffness_kn"):
        out[key] = _number(seg[key], f"{where}.{key}", positive=True)
    for key in ("drag_coefficient", "added_mass_coefficient", "axial_drag_coefficient",
                "axial_added_mass_coefficient"):
        out[key] = _number(seg[key], f"{where}.{key}")
    out["bending_stiffness_n_m2"] = _number(seg.get("bending_stiffness_n_m2", 0.0),
                                            f"{where}.bending_stiffness_n_m2")
    key = damping[0]
    value = _number(seg[key], f"{where}.{key}", positive=True)
    out["ba"] = -value if key == "axial_damping_ratio" else value
    return out


def _current(current: Any, depth: float) -> dict[str, Any]:
    """Steady current: surface speed, heading and a profile that reaches the seabed."""
    where = "environment.current"
    current = _only(current, set(_CURRENT_KEYS), where)
    for key in _CURRENT_KEYS:
        if key not in current:
            raise CaseSpecError(f"{where}.{key}: required by the MoorDyn writer")
    speed = _number(current["surface_speed_m_s"], f"{where}.surface_speed_m_s")
    heading = _finite(current["heading_deg"], f"{where}.heading_deg")
    profile = current["profile"]
    if not isinstance(profile, list) or len(profile) < 2:
        raise CaseSpecError(f"{where}.profile: needs at least two [depth_m, factor] rows")
    rows = []
    for i, row in enumerate(profile):
        if not isinstance(row, (list, tuple)) or len(row) != 2:
            raise CaseSpecError(f"{where}.profile.{i}: needs [depth_m, factor]")
        rows.append((_number(row[0], f"{where}.profile.{i}.depth_m"),
                     _number(row[1], f"{where}.profile.{i}.factor")))
    if rows[0] != (0.0, 1.0):
        raise CaseSpecError(f"{where}.profile: the first row must be depth 0 with factor 1 "
                            f"(the surface speed), got {list(rows[0])}")
    if any(b[0] <= a[0] for a, b in zip(rows, rows[1:])):
        raise CaseSpecError(f"{where}.profile: depths must be increasing")
    if rows[-1][0] < depth:
        raise CaseSpecError(f"{where}.profile: last depth {rows[-1][0]} m does not reach the "
                            f"seabed at {depth} m; MoorDyn would hold the end value below it")
    return {"speed": speed, "heading": heading, "profile": rows}


def _integer(value: Any, where: str, minimum: int) -> int:
    if isinstance(value, bool) or not isinstance(value, int) or value < minimum:
        raise CaseSpecError(f"{where}: needs an integer >= {minimum}, got {value!r}")
    return value


def _jonswap_components(sea: dict[str, Any]) -> list[tuple[float, float, float, float]]:
    """Equal-band components ``(omega, re(a), im(a), beta)`` of a JONSWAP sea."""
    import numpy as np

    from digitalmodel._jonswap import normalising_factor

    wp = 2.0 * math.pi / sea["tp"]
    gamma, n = sea["gamma"], sea["components"]
    dw = (sea["omega_max"] - sea["omega_min"]) / n
    omega = sea["omega_min"] + (np.arange(n) + 0.5) * dw
    from scipy.integrate import quad

    def shape(x):
        sigma = 0.07 if x <= 1.0 else 0.09
        enhancement = gamma ** math.exp(-0.5 * ((x - 1.0) / sigma) ** 2)
        return 5.0 * x**-5 * math.exp(-1.25 / x**4) * enhancement

    # Integrate in omega/wp, splitting the peak where sigma changes.
    edges = np.linspace(sea["omega_min"], sea["omega_max"], n + 1) / wp
    scale = sea["hs"] ** 2 / 16.0 * normalising_factor(gamma)
    energy = [scale * quad(shape, lo, hi, points=[1.0], epsabs=0.0)[0]
              for lo, hi in zip(edges, edges[1:])]
    amplitude = np.sqrt(2.0 * np.array(energy))
    phase = np.random.default_rng(sea["seed"]).uniform(0.0, 2.0 * math.pi, n)
    beta = math.radians(sea["heading"])
    return [(float(w), float(a * math.cos(p)), float(a * math.sin(p)), beta)
            for w, a, p in zip(omega, amplitude, phase)]


def _wave(wave: Any) -> dict[str, Any]:
    """One regular (Airy) wave or a JONSWAP sea, as MoorDyn wave components."""
    where = "environment.wave"
    theory = wave.get("theory") if isinstance(wave, dict) else None
    sea = isinstance(theory, str) and theory.strip().casefold() == "jonswap"
    keys = _SEA_KEYS if sea else _WAVE_KEYS
    wave = _only(wave, set(keys), where)
    for key in keys:
        if key not in wave:
            raise CaseSpecError(f"{where}.{key}: required by the MoorDyn writer")
    if sea:
        parsed = {"hs": _number(wave["hs_m"], f"{where}.hs_m", positive=True),
                  "tp": _number(wave["tp_s"], f"{where}.tp_s", positive=True),
                  "gamma": _finite(wave["gamma"], f"{where}.gamma"),
                  "heading": _finite(wave["heading_deg"], f"{where}.heading_deg"),
                  "omega_min": _number(wave["omega_min_rad_s"], f"{where}.omega_min_rad_s",
                                       positive=True),
                  "omega_max": _number(wave["omega_max_rad_s"], f"{where}.omega_max_rad_s",
                                       positive=True),
                  "components": _integer(wave["components"], f"{where}.components", 1),
                  "seed": _integer(wave["seed"], f"{where}.seed", 0)}
        lo, hi = _GAMMA_RANGE
        if not lo <= parsed["gamma"] <= hi:
            raise CaseSpecError(f"{where}.gamma: the JONSWAP normalisation is qualified for "
                                f"{lo} <= gamma <= {hi}, got {parsed['gamma']}")
        if parsed["omega_max"] <= parsed["omega_min"]:
            raise CaseSpecError(f"{where}.omega_max_rad_s: must exceed omega_min_rad_s")
        return {"components": _jonswap_components(parsed)}
    if not isinstance(theory, str) or theory.strip().casefold() != "airy":
        raise CaseSpecError(f"{where}.theory: the MoorDyn writer covers one regular 'airy' "
                            f"wave or a 'jonswap' sea, got {theory!r}")
    height = _number(wave["height_m"], f"{where}.height_m", positive=True)
    period = _number(wave["period_s"], f"{where}.period_s", positive=True)
    heading = _finite(wave["heading_deg"], f"{where}.heading_deg")
    return {"components": [(2.0 * math.pi / period, height / 2.0, 0.0, math.radians(heading))]}


def _parse(case: dict[str, Any]) -> dict[str, Any]:
    validate_case_spec(case)
    solver = case["analysis"].get("solver")
    if solver != "moordyn":
        raise CaseSpecError(f"analysis.solver must be 'moordyn' for this writer, got {solver!r}")
    if case["structure"].get("type") != "mooring":
        raise CaseSpecError(f"structure.type {case['structure'].get('type')!r} has no MoorDyn "
                            "writer yet; covered: mooring")
    if case["line_types"]:
        raise CaseSpecError("line_types: the MoorDyn writer reads segment properties from "
                            "structure.lines; line_types must be empty")
    _only(case["structure"], {"type", "lines"}, "structure")
    env = _only(case["environment"], _ENV_KEYS | {"current", "wave"}, "environment")
    for key in _ENV_KEYS:
        if key not in env:
            raise CaseSpecError(f"environment.{key}: required by the MoorDyn writer")
    depth = _number(env["water_depth_m"], "environment.water_depth_m", positive=True)
    rho = _number(env["water_density_kg_m3"], "environment.water_density_kg_m3", positive=True)
    current = _current(env["current"], depth) if "current" in env else None
    wave = _wave(env["wave"]) if "wave" in env else None
    soil = _only(case["soil"], set(_SOIL_KEYS), "soil")
    if "seabed_friction_coefficient" not in soil:
        raise CaseSpecError("soil.seabed_friction_coefficient: required by the MoorDyn writer "
                            "(0 for a frictionless bed)")
    seabed = {_SOIL_KEYS[k]: _number(v, f"soil.{k}", positive=k != "seabed_friction_coefficient")
              for k, v in soil.items()}
    analysis = _only(case["analysis"], _ANALYSIS_KEYS | set(_IC_OPTIONS), "analysis")
    if "time_step_s" not in analysis:
        raise CaseSpecError("analysis.time_step_s: required by the MoorDyn writer (dtM)")
    dt = _number(analysis["time_step_s"], "analysis.time_step_s", positive=True)
    ic = {_IC_OPTIONS[k]: _number(v, f"analysis.{k}", positive=True)
          for k, v in analysis.items() if k in _IC_OPTIONS}
    lines = case["structure"].get("lines")
    if not isinstance(lines, list) or not lines:
        raise CaseSpecError("structure.lines: needs at least one line")
    parsed = []
    for i, line in enumerate(lines):
        where = f"structure.lines.{i}"
        line = _only(line, _LINE_KEYS, where)
        for key in ("name", "anchor", "fairlead", "segments"):
            if key not in line:
                raise CaseSpecError(f"{where}.{key}: required by the MoorDyn writer")
        name = line["name"]
        if not isinstance(name, str) or not name or any(c.isspace() for c in name):
            raise CaseSpecError(f"{where}.name: needs a name without spaces")
        anchor = _position(line["anchor"], f"{where}.anchor")
        fairlead = _position(line["fairlead"], f"{where}.fairlead")
        for end, pos in (("anchor", anchor), ("fairlead", fairlead)):
            if pos[2] < -depth or pos[2] > 0.0:
                raise CaseSpecError(f"{where}.{end}.position_m: z {pos[2]} is outside the water "
                                    f"column (seabed at {-depth}, surface at 0)")
        segs = line["segments"]
        if not isinstance(segs, list) or not segs:
            raise CaseSpecError(f"{where}.segments: needs at least one segment")
        segments = [_segment(s, f"{where}.segments.{j}") for j, s in enumerate(segs)]
        total = sum(s["length_m"] for s in segments)
        if math.dist(anchor, fairlead) >= total:
            raise CaseSpecError(f"{where}: anchor-fairlead chord must be shorter than the "
                                "unstretched line")
        parsed.append({"name": name, "anchor": anchor, "fairlead": fairlead,
                       "segments": segments})
    names = [p["name"] for p in parsed]
    if len(set(names)) != len(names):
        raise CaseSpecError("structure.lines: line names must be unique")
    return {"case_id": case["case_id"], "statement": case["basis"]["statement"],
            "depth": depth, "rho": rho, "current": current, "wave": wave, "seabed": seabed, "ic": ic, "dt": dt, "lines": parsed}


def _initial_join(anchor: list[float], fairlead: list[float], total: float,
                  arc: float) -> list[float]:
    """Initial position of a join at arc length ``arc`` from the anchor.

    The guess path runs level from the anchor towards the fairlead for a run
    ``b`` and then straight to the fairlead, with ``b + hypot(X - b, Z) = L``
    (X, Z: horizontal and vertical anchor-fairlead distances, L: unstretched
    length). A join placed on the straight chord instead can leave MoorDyn
    2.7.2's initial-condition solve in a false state (a 76 mm chain split at
    300 m of 800 m gave half the fairlead tension, with 7 m/s^2 remaining).
    """
    dx, dy = fairlead[0] - anchor[0], fairlead[1] - anchor[1]
    span, rise = math.hypot(dx, dy), fairlead[2] - anchor[2]
    ux, uy = (dx / span, dy / span) if span > 0 else (0.0, 0.0)
    if total >= span + abs(rise):
        run = span
    else:  # b + sqrt((X - b)^2 + Z^2) = L  ->  b = (L^2 - X^2 - Z^2) / (2 (L - X))
        run = (total**2 - span**2 - rise**2) / (2.0 * (total - span))
    if arc <= run:
        return [anchor[0] + ux * arc, anchor[1] + uy * arc, anchor[2]]
    rest = math.hypot(span - run, rise)
    f = min((arc - run) / rest, 1.0) if rest > 0 else 1.0
    return [anchor[0] + ux * (run + f * (span - run)), anchor[1] + uy * (run + f * (span - run)),
            anchor[2] + f * rise]


def _points_and_lines(parsed: dict[str, Any]):
    """Point rows (id, kind, xyz), line rows (type, a, b, length, n) and line types.

    Each line gives its anchor, the free joins and then its fairlead, so the
    coupled points (and MoorDyn's coupled degrees of freedom) are in line order.
    """
    points, lines, line_types = [], [], []
    for line in parsed["lines"]:
        segments = line["segments"]
        total = sum(s["length_m"] for s in segments)
        points.append((len(points) + 1, "Fixed", line["anchor"]))
        a, cumulative = len(points), 0.0
        for j, seg in enumerate(segments):
            cumulative += seg["length_m"]
            if j == len(segments) - 1:
                points.append((len(points) + 1, "Coupled", line["fairlead"]))
            else:
                points.append((len(points) + 1, "Free",
                               _initial_join(line["anchor"], line["fairlead"], total,
                                             cumulative)))
            b = len(points)
            type_name = f"{line['name']}_{j + 1}"
            line_types.append((type_name, seg))
            lines.append((type_name, a, b, seg["length_m"], seg["number_of_segments"]))
            a = b
    return points, lines, line_types


def to_moordyn_input(case: dict[str, Any]) -> str:
    """MoorDyn v2 input file text for one neutral mooring case."""
    parsed = _parse(case)
    points, lines, line_types = _points_and_lines(parsed)
    out = [
        "--------------------- MoorDyn Input File ------------------------------------",
        f"digitalmodel case_spec_moordyn: {parsed['case_id']} ({parsed['statement']})",
        "---------------------- LINE TYPES -----------------------------------",
        "TypeName   Diam    Mass/m     EA        BA/-zeta  EI   Cd    Ca    CdAx  CaAx",
        "(name)     (m)     (kg/m)     (N)       (N-s/-)   (N-m^2)  (-)   (-)   (-)   (-)",
    ]
    for name, s in line_types:
        out.append(" ".join([name] + [repr(v) for v in (
            s["hydrodynamic_diameter_m"], s["mass_per_length_kg_m"],
            s["axial_stiffness_kn"] * 1e3, s["ba"], s["bending_stiffness_n_m2"],
            s["drag_coefficient"], s["added_mass_coefficient"], s["axial_drag_coefficient"],
            s["axial_added_mass_coefficient"])]))
    out += [
        "---------------------- POINTS --------------------------------",
        "ID  Attachment  X       Y     Z      M      V      CdA   CA",
        "(#)   (-)       (m)     (m)   (m)    (kg)   (m^3)  (m^2) (-)",
    ]
    for pid, kind, xyz in points:
        out.append(f"{pid}     {kind}   {xyz[0]!r} {xyz[1]!r} {xyz[2]!r}   0   0   0   0")
    out += [
        "---------------------- LINES --------------------------------------",
        "ID   LineType  AttachA  AttachB  UnstrLen  NumSegs  Outputs",
        "(#)  (name)    (#)      (#)      (m)       (-)      (-)",
    ]
    for lid, (type_name, a, b, length, n) in enumerate(lines, start=1):
        out.append(f"{lid}    {type_name}   {a}   {b}   {length!r}   {n}   -")
    out += [
        "---------------------- OPTIONS -----------------------------------------",
        "0        writeLog",
        f"{parsed['dt']!r}     dtM",
        f"{parsed['depth']!r}   WtrDpth",
        f"{parsed['rho']!r}    rho",
        f"{G!r}      g",
    ]
    if parsed["wave"] is not None:
        out.append("7    WaveKin")
    if parsed["current"] is not None:
        out.append("1    Currents")
    out += [f"{value!r}    {key}" for key, value in parsed["seabed"].items()]
    out += [f"{value!r}    {key}" for key, value in parsed["ic"].items()]
    out += [
        "-------------------------- OUTPUTS --------------------------------",
        "END",
        "------------------------- need this line --------------------------------------",
        "",
    ]
    return "\n".join(out)


def to_moordyn_current_profile(case: dict[str, Any]) -> str | None:
    """``current_profile.txt`` text for the case's steady current, or None in still water.

    Rows are ``z ux uy uz`` in ascending z (m, z up; m/s), with z = -depth,
    ux = U f cos(heading), uy = U f sin(heading) and uz = 0. MoorDyn ignores
    the first three lines.
    """
    current = _parse(case)["current"]
    if current is None:
        return None
    u, h = current["speed"], math.radians(current["heading"])
    out = [
        "--------------------- MoorDyn steady currents File ----------------------------------",
        f"digitalmodel case_spec_moordyn: {case['case_id']}",
        "z (m), ux (m/s), uy (m/s), uz (m/s)",
    ]
    for depth, factor in reversed(current["profile"]):
        out.append(f"{-depth!r} {u * factor * math.cos(h)!r} {u * factor * math.sin(h)!r} 0.0")
    return "\n".join(out) + "\n"


def to_moordyn_wave_frequencies(case: dict[str, Any]) -> str | None:
    """``wave_frequencies.txt`` text for the case's wave or sea, or None without one.

    Rows are ``omega re(a) im(a) beta`` (rad/s, m, m, rad): the 0 rad/s row
    MoorDyn requires first, then one row per component. A regular wave has
    omega = 2 pi / period with amplitude height / 2, zero phase and
    beta = heading; a JONSWAP sea has the equal-band components described in
    the module docstring.
    """
    wave = _parse(case)["wave"]
    if wave is None:
        return None
    rows = ["0.0 0.0 0.0 0.0"]
    rows += [f"{w!r} {re!r} {im!r} {b!r}" for w, re, im, b in wave["components"]]
    return "\n".join(rows) + "\n"


def _publish_companion(target: Path, content: str) -> None:
    """Create ``target`` holding ``content``, or check the one another writer made.

    The text is written to a staged file first and then hard-linked to the
    companion name, which fails if the name exists, so no writer sees a
    partly written companion. A companion that appeared after the conflict
    checks of :func:`write_moordyn_input` is read again and must match
    (#8944 review round 3, point 2).
    """
    fd, staged_name = tempfile.mkstemp(prefix="." + target.name + ".", dir=target.parent)
    staged = Path(staged_name)
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as stream:
            stream.write(content)
        try:
            os.link(staged, target)
            return
        except FileExistsError:
            pass
        except OSError:
            # No hard links on this file system: create exclusively instead.
            try:
                with target.open("x", encoding="utf-8") as stream:
                    stream.write(content)
                return
            except FileExistsError:
                pass
        if target.read_text(encoding="utf-8") != content:
            raise CaseSpecError(f"conflicting {target.name}, use a separate case directory")
    finally:
        staged.unlink(missing_ok=True)


def write_moordyn_input(case: dict[str, Any], path: str | Path) -> Path:
    """Write :func:`to_moordyn_input` to ``path``.

    A case with a current also gets ``current_profile.txt``, and a case with a
    wave ``wave_frequencies.txt``, in the same folder, where MoorDyn looks for
    them. A companion that already exists, or that another writer creates
    during this call, must hold the same text; otherwise ``CaseSpecError``
    is raised and the deck is not written.

    Accepted inputs: ``case`` is a case spec that :func:`to_moordyn_input`
    accepts (its numeric fields are checked there); ``path`` is a str or
    path-like naming a file whose folder exists.
    """
    path = Path(path)
    deck = to_moordyn_input(case)
    companions = {
        path.parent / CURRENT_PROFILE_FILE: to_moordyn_current_profile(case),
        path.parent / WAVE_FREQUENCIES_FILE: to_moordyn_wave_frequencies(case),
    }
    for target, content in companions.items():
        if path.resolve() == target.resolve():
            raise CaseSpecError(f"reserved MoorDyn filename {target.name}")
        # A hard link has its own name but the companion's file identity.
        if path.exists() and target.exists() and path.samefile(target):
            raise CaseSpecError(f"{path.name} is the same file as {target.name}")
        if content is not None and target.exists() and target.read_text(encoding="utf-8") != content:
            raise CaseSpecError(f"conflicting {target.name}, use a separate case directory")
    for target, content in companions.items():
        if content is not None:
            _publish_companion(target, content)
    path.write_text(deck, encoding="utf-8")
    return path


def fairlead_positions(case: dict[str, Any]) -> list[list[float]]:
    """Coupled fairlead positions (m) in line order, as MoorDyn Init and Step take them."""
    return [line["fairlead"] for line in _parse(case)["lines"]]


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


def static_fairlead_loads(case: dict[str, Any], *,
                          hold_s: float | None = None) -> dict[str, Any]:
    """MoorDyn static fairlead load of each line: ``H_kn``, ``V_kn``, ``T_kn``.

    ``F_kn`` is the force of the line on the fairlead, ``[x, y, z]`` in kN.

    An imbalance above ``STATIC_RESIDUAL_LIMIT`` of the line tension (see
    :func:`_static_residual`) raises ``RuntimeError``: MoorDyn's
    initial-condition solve did not reach a static state.

    The fairleads are held at their positions for ``hold_s`` after the
    initial condition solve and the second half of the hold is averaged, as
    in ``moordyn_adapter`` (the first steps after Init can return incomplete
    internal tensions in MoorDyn 2.7.2). Needs the optional ``moordyn``
    package (``mooring-dynamics`` extra).

    ``hold_s`` defaults to ``HOLD_S`` in still water and ``CURRENT_HOLD_S``
    with a current. MoorDyn 2.7.2 reads the current profile after its
    initial-condition solve (its log: "Water kinematics for runtime"), so the
    initial condition is the still-water shape and the line settles in the
    current during the hold. With a current the mean fairlead force of the
    last quarter of the hold must agree with that of the third quarter within
    ``STATIC_RESIDUAL_LIMIT`` of the largest line tension; otherwise
    ``RuntimeError`` is raised (the line has not settled).
    """
    parsed = _parse(case)
    if parsed["wave"] is not None:
        raise CaseSpecError("environment.wave: a wave case has no static state; the static "
                            "fairlead load is for still water or a steady current")
    import moordyn  # optional, BSD-3-Clause

    if hold_s is None:
        hold_s = HOLD_S if parsed["current"] is None else CURRENT_HOLD_S
    hold = _finite(hold_s, "hold_s")
    if hold <= 0:
        raise CaseSpecError(f"hold_s: must be > 0, got {hold_s}")
    x0 = [v for pos in fairlead_positions(case) for v in pos]
    v0 = [0.0] * len(x0)
    n_hold = 40
    third = [0.0] * len(x0)
    with tempfile.TemporaryDirectory() as tmp:
        path = write_moordyn_input(case, Path(tmp) / "case.txt")
        with _quiet_stdout():
            system = moordyn.Create(str(path))
            try:
                moordyn.SetVerbosity(system, moordyn.LEVEL_ERR)
                if moordyn.Init(system, x0, v0) != 0:
                    raise RuntimeError("MoorDyn initial condition failed")
                total = [0.0] * len(x0)
                count, t = 0, 0.0
                for k in range(n_hold):
                    force = moordyn.Step(system, x0, v0, t, hold / n_hold)
                    t += hold / n_hold
                    if k >= n_hold // 2:
                        total = [a + b for a, b in zip(total, force)]
                        count += 1
                    if n_hold // 2 <= k < 3 * n_hold // 4:
                        third = [a + b for a, b in zip(third, force)]
                residual = _static_residual(
                    moordyn, system, parsed["seabed"]["FrictionCoefficient"] == 0.0
                    and parsed["current"] is None)
            finally:
                moordyn.Close(system)
    if residual > STATIC_RESIDUAL_LIMIT:
        raise RuntimeError(f"MoorDyn static solve did not converge: imbalance is "
                           f"{residual:.3g} of the line tension (limit {STATIC_RESIDUAL_LIMIT})")
    if parsed["current"] is not None:
        n3 = 3 * n_hold // 4 - n_hold // 2
        n4 = count - n3
        last = [a - b for a, b in zip(total, third)]
        scale = max(math.sqrt(sum((total[3 * i + k] / count) ** 2 for k in range(3)))
                    for i in range(len(x0) // 3))
        drift = max(abs(a / n4 - b / n3) for a, b in zip(last, third))
        settle = drift / scale if scale > 0 else 0.0
        if settle > STATIC_RESIDUAL_LIMIT:
            raise RuntimeError(f"MoorDyn line has not settled in the current after {hold} s: "
                               f"the mean fairlead force changed by {settle:.3g} of the line "
                               f"tension between the last two quarters of the hold "
                               f"(limit {STATIC_RESIDUAL_LIMIT})")
        residual = max(residual, settle)
    names = [line["name"] for line in case["structure"]["lines"]]
    results = []
    for i, name in enumerate(names):
        fx, fy, fz = (total[3 * i + k] / count for k in range(3))
        results.append({"line": name, "H_kn": math.hypot(fx, fy) / 1e3, "V_kn": abs(fz) / 1e3,
                        "T_kn": math.sqrt(fx * fx + fy * fy + fz * fz) / 1e3,
                        "F_kn": [fx / 1e3, fy / 1e3, fz / 1e3]})
    from importlib.metadata import PackageNotFoundError, version

    try:
        md_version = version("moordyn")
    except PackageNotFoundError:  # pragma: no cover - module without metadata
        md_version = "unknown"
    return {"case_id": case["case_id"], "lines": results, "static_residual": residual,
            "moordyn_version": md_version}


def wave_kinematics(case: dict[str, Any], points_m: list[list[float]] | list[tuple],
                    times_s: list[float]) -> dict[str, Any]:
    """MoorDyn's water kinematics of the case's wave at given points and times.

    Each row holds ``point_m``, ``time_s``, the surface elevation ``zeta_m``
    above the point, the velocity ``u_m_s`` and the acceleration ``ud_m_s2``
    (global x, y, z) that MoorDyn applies to a line node there. The fairleads
    are held at their positions; times must be ascending and >= 0. This reads
    the kinematics MoorDyn uses; it gives no line response. Needs the optional
    ``moordyn`` package.
    """
    if _parse(case)["wave"] is None:
        raise CaseSpecError("environment.wave: the case has no wave")
    import moordyn  # optional, BSD-3-Clause

    points = [_position({"position_m": list(p)}, f"points_m.{i}") for i, p in enumerate(points_m)]
    times = [_number(t, f"times_s.{i}") for i, t in enumerate(times_s)]
    if not points or not times or any(b < a for a, b in zip(times, times[1:])):
        raise CaseSpecError("points_m and times_s: need points and ascending times")
    x0 = [v for pos in fairlead_positions(case) for v in pos]
    v0 = [0.0] * len(x0)
    rows = []
    with tempfile.TemporaryDirectory() as tmp:
        path = write_moordyn_input(case, Path(tmp) / "case.txt")
        with _quiet_stdout():
            system = moordyn.Create(str(path))
            try:
                moordyn.SetVerbosity(system, moordyn.LEVEL_ERR)
                if moordyn.Init(system, x0, v0) != 0:
                    raise RuntimeError("MoorDyn initial condition failed")
                waves = moordyn.GetWaves(system)
                t = 0.0
                for target in times:
                    if target > t:
                        moordyn.Step(system, x0, v0, t, target - t)
                        t = target
                    for p in points:
                        u, ud, zeta, _pdyn = moordyn.GetWavesKin(waves, *p)
                        rows.append({"point_m": p, "time_s": t, "zeta_m": float(zeta),
                                     "u_m_s": [float(v) for v in u],
                                     "ud_m_s2": [float(v) for v in ud]})
            finally:
                moordyn.Close(system)
    from importlib.metadata import PackageNotFoundError, version

    try:
        md_version = version("moordyn")
    except PackageNotFoundError:  # pragma: no cover - module without metadata
        md_version = "unknown"
    return {"case_id": case["case_id"], "rows": rows, "moordyn_version": md_version}


# Hold after the initial-condition solve (s): still water, and with a steady current.
HOLD_S = 2.0
CURRENT_HOLD_S = 20.0

# Largest accepted static imbalance (net join force, or change of horizontal tension along
# a line on a frictionless bed) as a fraction of the line tension.
STATIC_RESIDUAL_LIMIT = 1.0e-3


def _static_residual(moordyn: Any, system: Any, frictionless: bool) -> float:
    """Largest static imbalance, as a fraction of the local line tension.

    Two checks: the net force on each free join, and, on a frictionless bed
    with no current, the change of horizontal tension along each MoorDyn line
    from its first to its last node (the horizontal tension of a static line
    in still water is constant when the bed takes no friction).
    """
    worst = 0.0
    for pid in range(1, moordyn.GetNumberPoints(system) + 1):
        point = moordyn.GetPoint(system, pid)
        if moordyn.GetPointType(point) != 0:  # 0: free point (MoorDyn 2 point types)
            continue
        net = math.sqrt(sum(f * f for f in moordyn.GetPointForce(point)))
        handle, end = moordyn.GetPointAttached(point, 0)[:2]
        node = 0 if end == 0 else moordyn.GetLineN(handle)
        tension = math.sqrt(sum(f * f for f in moordyn.GetLineNodeTen(handle, node)))
        worst = max(worst, net / tension if tension > 0 else math.inf)
    if frictionless:
        for lid in range(1, moordyn.GetNumberLines(system) + 1):
            handle = moordyn.GetLine(system, lid)
            h = [math.hypot(*moordyn.GetLineNodeTen(handle, i)[:2])
                 for i in (0, moordyn.GetLineN(handle))]
            worst = max(worst, abs(h[1] - h[0]) / max(h) if max(h) > 0 else 0.0)
    return worst
