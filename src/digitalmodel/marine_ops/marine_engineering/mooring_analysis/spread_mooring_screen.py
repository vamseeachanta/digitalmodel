"""Spread-mooring feasibility screen: offset and line tensions, intact and one line lost.

Quasi-static. A steady horizontal load with a heading acts on a floating
platform held by n mooring lines, each made of segments (for example chain,
polyester, chain). Anchors are placed so that every line carries its stated
pretension at zero offset. For the intact system and for every single line
removed, the platform's horizontal offset is solved from the balance of the load
and the line forces; each line's tensions, smallest safety factor and the
system's 2x2 horizontal stiffness are reported. The worst line to lose is found
by computing every case, not assumed.

Each line uses the elastic multi-segment catenary of
:mod:`digitalmodel.marine_ops.marine_analysis.catenary.multi_segment`. The
platform translates in surge and sway only (no yaw, heave, pitch or roll); the
line forces on the platform are the horizontal tensions at the fairleads.

Two pattern checks (#7849 F1) are reported, not refused: the resultant of the
pretension forces at zero offset (a spread that does not balance there has no
zero-load reference, so "pretension" does not describe its rest state), and, per
case, the lines whose fairlead is at or beyond its anchor along the layout
azimuth. Either adds a warning. The values are still returned.

Only the quasi-static offset after a line is lost is reported. The transient
overshoot after a line breaks is not included; it needs a time-domain analysis.

Units: m, N, degrees. Headings are measured anticlockwise from +x, and a load
heading is the direction the load pushes the platform.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Any

import numpy as np
from scipy.optimize import root

from digitalmodel.common.workflow_inputs import refuse_unknown_keys
from digitalmodel.marine_ops.marine_analysis.catenary import multi_segment as ms

FORMULA = (
    "load + sum of fairlead horizontal tensions = 0 in surge and sway; "
    "line tensions from the elastic multi-segment catenary; "
    "stiffness K = -d(line force)/d(offset) by central differences"
)
LIMITS = (
    "quasi-static offset only; transient overshoot after a line break is not included; "
    "surge and sway only (no yaw); no dynamic or wave-frequency motion; "
    + ms.LIMITS
)
REQUIRED = ("water_depth", "lines", "load")
LINE_REQUIRED = ("name", "fairlead", "segments", "pretension")
SEGMENT_REQUIRED = ("name", "length", "weight_per_length", "ea", "mbl")
LOAD_REQUIRED = ("magnitude", "heading_deg")
HULL_POINT_REQUIRED = ("name", "point")


def _require(mapping: Any, keys: tuple[str, ...], where: str) -> None:
    if not isinstance(mapping, dict):
        raise ValueError(f"{where} must be a mapping")
    missing = [k for k in keys if mapping.get(k) is None]
    if missing:
        raise ValueError(f"{where}: missing input {', '.join(missing)}")


def _number(value: Any, name: str, positive: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    if positive and value <= 0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return float(value)


@dataclass
class Line:
    name: str
    fairlead: np.ndarray  # (x, y, z) in the platform frame; z below the surface is negative
    segments: list[ms.LineSegment]
    pretension: float
    azimuth: float  # radians, direction from fairlead toward anchor
    anchor: np.ndarray | None = None  # (x, y) on the seabed

    def rise(self, water_depth: float) -> float:
        return water_depth + self.fairlead[2]


def _parse(inputs: dict[str, Any]) -> tuple[float, list[Line], np.ndarray, float, list[dict]]:
    _require(inputs, REQUIRED, "inputs")
    # #5484: a misspelled key (azimuth for azimuth_deg) is refused, not ignored.
    refuse_unknown_keys("inputs", inputs, REQUIRED + ("hull_points",))
    depth = _number(inputs["water_depth"], "water_depth", positive=True)
    lines_in = inputs["lines"]
    if not isinstance(lines_in, list) or len(lines_in) < 3:
        raise ValueError("lines: at least three lines are required for a spread mooring")
    lines = []
    for i, raw in enumerate(lines_in):
        _require(raw, LINE_REQUIRED, f"lines[{i}]")
        refuse_unknown_keys(f"lines[{i}]", raw, LINE_REQUIRED + ("azimuth_deg",))
        name = str(raw["name"])
        fl = raw["fairlead"]
        if not (isinstance(fl, (list, tuple)) and len(fl) == 3):
            raise ValueError(f"lines[{i}] ({name}): fairlead must be [x, y, z]")
        fairlead = np.array([_number(v, f"lines[{i}].fairlead") for v in fl])
        if not (-depth < fairlead[2] <= 0.0):
            raise ValueError(f"lines[{i}] ({name}): fairlead z must be between -water_depth and 0")
        segs = raw["segments"]
        if not isinstance(segs, list) or not segs:
            raise ValueError(f"lines[{i}] ({name}): segments must be a non-empty list")
        segments = []
        for j, sraw in enumerate(segs):
            _require(sraw, SEGMENT_REQUIRED, f"lines[{i}].segments[{j}]")
            refuse_unknown_keys(f"lines[{i}].segments[{j}]", sraw, SEGMENT_REQUIRED)
            segments.append(
                ms.LineSegment(
                    str(sraw["name"]),
                    _number(sraw["length"], "length", True),
                    _number(sraw["weight_per_length"], "weight_per_length", True),
                    _number(sraw["ea"], "ea", True),
                    _number(sraw["mbl"], "mbl", True),
                )
            )
        if raw.get("azimuth_deg") is not None:
            azimuth = math.radians(_number(raw["azimuth_deg"], f"lines[{i}].azimuth_deg"))
        elif math.hypot(fairlead[0], fairlead[1]) > 0:
            azimuth = math.atan2(fairlead[1], fairlead[0])
        else:
            raise ValueError(f"lines[{i}] ({name}): missing input azimuth_deg (fairlead is on the centre)")
        lines.append(
            Line(name, fairlead, segments, _number(raw["pretension"], f"lines[{i}].pretension", True), azimuth)
        )
    names = [line.name for line in lines]
    if len(set(names)) != len(names):
        raise ValueError("lines: names must be unique")
    _require(inputs["load"], LOAD_REQUIRED, "load")
    refuse_unknown_keys("load", inputs["load"], LOAD_REQUIRED)
    magnitude = _number(inputs["load"]["magnitude"], "load.magnitude")
    if magnitude < 0:
        raise ValueError("load.magnitude must not be negative")
    heading = math.radians(_number(inputs["load"]["heading_deg"], "load.heading_deg"))
    load = magnitude * np.array([math.cos(heading), math.sin(heading)])
    hull_points = inputs.get("hull_points", [])
    if not isinstance(hull_points, list):
        raise ValueError("hull_points must be a list")
    point_names = set()
    for k, hp in enumerate(hull_points):
        _require(hp, HULL_POINT_REQUIRED, f"hull_points[{k}]")
        refuse_unknown_keys(f"hull_points[{k}]", hp, HULL_POINT_REQUIRED)
        if not isinstance(hp["name"], str) or hp["name"] in point_names:
            raise ValueError("hull_points: names must be unique strings")
        point_names.add(hp["name"])
        if not (isinstance(hp["point"], (list, tuple)) and len(hp["point"]) == 3):
            raise ValueError(f"hull_points[{k}]: point must be [x, y, z]")
        for value in hp["point"]:
            _number(value, f"hull_points[{k}].point")
    return depth, lines, load, heading, hull_points


def _place_anchors(lines: list[Line], depth: float) -> None:
    for line in lines:
        span = ms.span_for_fairlead_tension(line.segments, line.rise(depth), line.pretension)
        direction = np.array([math.cos(line.azimuth), math.sin(line.azimuth)])
        line.anchor = line.fairlead[:2] + span * direction


def _line_state(line: Line, offset: np.ndarray, depth: float, profile: int = 0):
    fair = line.fairlead[:2] + offset
    vec = line.anchor - fair
    span = float(np.hypot(*vec))
    res = ms.solve_line(line.segments, span, line.rise(depth), profile_points=profile, allow_slack=True)
    force = res.horizontal_tension * vec / span  # on the platform, toward the anchor
    return res, force


def _line_force(lines: list[Line], offset: np.ndarray, depth: float) -> np.ndarray:
    return sum((_line_state(line, offset, depth)[1] for line in lines), np.zeros(2))


def _stiffness(lines: list[Line], offset: np.ndarray, depth: float, step: float = 0.05,
               *, refine: bool = True) -> np.ndarray:
    k = np.zeros((2, 2))
    for j in range(2):
        d = np.zeros(2)
        h = step
        for refinement in range(10 if refine else 1):
            d[j] = h
            column = (_line_force(lines, offset - d, depth) - _line_force(lines, offset + d, depth)) / (2 * h)
            converged = refinement and np.linalg.norm(column - k[:, j]) <= 1e-5 * np.linalg.norm(column)
            k[:, j] = column
            if converged:
                break
            h /= 2
    return k


def _equilibrium(lines: list[Line], load: np.ndarray, depth: float) -> np.ndarray:
    """Damped Newton from zero offset, then a polish with ``scipy.optimize.root``.

    Each Newton step is limited to a tenth of the shortest anchor radius and
    halved until every line can be solved and the residual falls, so a linear
    first guess far outside the lines' reach is never evaluated (#5474 review).
    """
    scale = max(float(np.hypot(*load)), max(line.pretension for line in lines))
    reach = min(float(np.hypot(*(line.anchor - line.fairlead[:2]))) for line in lines)

    def residual(q: np.ndarray) -> np.ndarray:
        return (_line_force(lines, q, depth) + load) / scale

    q = np.zeros(2)
    r = residual(q)
    for _ in range(200):
        if np.max(np.abs(r)) < 1e-10:
            break
        try:
            # Keep the damped Newton predictor coarse. Refine at equilibrium.
            step = np.linalg.solve(_stiffness(lines, q, depth, refine=False), r * scale)
        except np.linalg.LinAlgError:
            step = r * scale / max(line.pretension for line in lines) * reach * 0.01
        length = float(np.hypot(*step))
        if length > 0.1 * reach:
            step *= 0.1 * reach / length
        for _ in range(40):
            try:
                trial = residual(q + step)
            except ValueError:
                step *= 0.5
                continue
            if np.max(np.abs(trial)) < np.max(np.abs(r)):
                break
            step *= 0.5
        else:
            raise ValueError("no static equilibrium found: the line-loss case has no restoring force")
        q, r = q + step, trial
    sol = root(residual, q, method="hybr", options={"xtol": 1e-12})
    if sol.success and np.max(np.abs(residual(sol.x))) <= np.max(np.abs(r)):
        q, r = sol.x, residual(sol.x)
    if np.max(np.abs(r)) > 1e-8:
        raise ValueError("no static equilibrium found")
    return q


def _clearance(line: Line, res: ms.MultiSegmentResult, offset: np.ndarray, depth: float, point) -> dict:
    """Signed clearance of the line below a hull point, in the line's vertical plane."""
    p = np.array(point, dtype=float)
    fair = line.fairlead[:2] + offset
    vec = line.anchor - fair
    span = float(np.hypot(*vec))
    unit = vec / span
    rel = p[:2] + offset - fair
    along = float(rel @ unit)  # from the fairlead toward the anchor
    across = float(rel @ np.array([-unit[1], unit[0]]))
    if res.slack:
        return {"status": "not_evaluated", "reason": "line is slack; its shape on the bed is not modelled"}
    if not (0.0 <= along <= span):
        return {"status": "not_evaluated", "reason": "hull point is outside the line's horizontal span"}
    x_from_anchor = span - along
    z_line = float(np.interp(x_from_anchor, res.profile_x, res.profile_z)) - depth  # elevation
    return {
        "status": "evaluated",
        "signed_clearance_m": float(p[2] - z_line),
        "out_of_plane_offset_m": across,
        "line_elevation_m": z_line,
    }


BALANCE_TOLERANCE = 1e-6  # zero-offset resultant over the sum of horizontal pretensions


def _pattern_check(lines: list[Line], depth: float) -> dict:
    """Resultant of the horizontal pretension forces at zero offset."""
    forces = [_line_state(line, np.zeros(2), depth)[1] for line in lines]
    resultant = sum(forces, np.zeros(2))
    total = sum(float(np.hypot(*f)) for f in forces)
    residual = float(np.hypot(*resultant))
    return {
        "zero_load_residual_N": residual,
        "zero_load_residual_ratio": residual / total,
        "tolerance_ratio": BALANCE_TOLERANCE,
        "balanced": residual <= BALANCE_TOLERANCE * total,
    }


def _past_anchor(lines: list[Line], offset: np.ndarray) -> list[str]:
    """Lines whose displaced fairlead is at or beyond its anchor along the layout azimuth."""
    past = []
    for line in lines:
        direction = np.array([math.cos(line.azimuth), math.sin(line.azimuth)])
        if float((line.anchor - (line.fairlead[:2] + offset)) @ direction) <= 0.0:
            past.append(line.name)
    return past


def _case(lines: list[Line], load: np.ndarray, depth: float, removed: str | None, hull_points: list[dict]):
    active = [line for line in lines if line.name != removed]
    offset = _equilibrium(active, load, depth)
    k = _stiffness(active, offset, depth)
    line_rows = []
    for line in active:
        res, force = _line_state(line, offset, depth, profile=200)
        row = {
            "line": line.name,
            "fairlead_tension_N": res.fairlead_tension,
            "horizontal_tension_N": res.horizontal_tension,
            "anchor_tension_N": res.anchor_tension,
            "anchor_vertical_force_N": res.anchor_vertical_force,
            "grounded_length_m": res.grounded_length,
            "slack": res.slack,
            "min_safety_factor": res.min_safety_factor,
            "governing_segment": res.governing_segment,
            "segments": [
                {
                    "segment": s.name,
                    "tension_top_N": s.tension_top,
                    "tension_bottom_N": s.tension_bottom,
                    "safety_factor": s.safety_factor,
                }
                for s in res.segments
            ],
        }
        if hull_points:
            row["clearance"] = {
                hp["name"]: _clearance(line, res, offset, depth, hp["point"]) for hp in hull_points
            }
        line_rows.append(row)
    governing = min(line_rows, key=lambda r: r["min_safety_factor"])
    return {
        "case": "intact" if removed is None else f"{removed} removed",
        "removed_line": removed,
        "offset_m": float(np.hypot(*offset)),
        "offset_x_m": float(offset[0]),
        "offset_y_m": float(offset[1]),
        "lines_past_anchor": _past_anchor(active, offset),
        "stiffness_N_per_m": k.tolist(),
        "lines": line_rows,
        "min_safety_factor": governing["min_safety_factor"],
        "governing_line": governing["line"],
    }


def screen(inputs: dict[str, Any]) -> dict[str, Any]:
    """Run the intact case and every single-line-removed case.

    ``inputs`` keys: ``water_depth`` [m]; ``lines``: list of ``name``,
    ``fairlead`` [x, y, z] (platform frame, z negative below the surface),
    ``segments`` (from the anchor: ``name``, ``length`` m, ``weight_per_length``
    N/m submerged, ``ea`` N, ``mbl`` N), ``pretension`` N (fairlead tension at
    zero offset) and optional ``azimuth_deg`` (default: from the centre through
    the fairlead); ``load``: ``magnitude`` N and ``heading_deg``; optional
    ``hull_points``: list of ``name`` and ``point`` [x, y, z].
    """
    depth, lines, load, heading, hull_points = _parse(inputs)
    _place_anchors(lines, depth)
    pattern = _pattern_check(lines, depth)
    intact = _case(lines, load, depth, None, hull_points)
    removed = [_case(lines, load, depth, line.name, hull_points) for line in lines]
    worst = min(removed, key=lambda c: c["min_safety_factor"])
    largest = max(removed, key=lambda c: c["offset_m"])
    unit = np.array([math.cos(heading), math.sin(heading)])
    k_intact = np.array(intact["stiffness_N_per_m"])
    warnings = []
    if not pattern["balanced"]:
        warnings.append(
            "pretension pattern does not balance at zero offset: resultant "
            f"{pattern['zero_load_residual_N']:.3f} N "
            f"({pattern['zero_load_residual_ratio']:.3e} of the summed horizontal pretension); "
            "the platform is not at rest at zero offset under zero load"
        )
    for case in [intact, *removed]:
        if case["lines_past_anchor"]:
            warnings.append(
                f"{case['case']}: fairlead at or beyond its anchor along the layout azimuth "
                f"for {', '.join(case['lines_past_anchor'])}"
            )
    return {
        "method": {
            "formula": FORMULA,
            "line_formula": ms.FORMULA,
            "source": ms.SOURCE,
            "limits": LIMITS,
            "transient_overshoot": "not included: quasi-static offset only",
            "clearance_sign": (
                "hull point elevation minus line elevation at the point's horizontal "
                "station in the line's vertical plane; negative means contact"
            ),
        },
        "pattern_check": pattern,
        "warnings": warnings,
        "anchors": {line.name: [float(v) for v in line.anchor] for line in lines},
        "intact": intact,
        "intact_stiffness_along_load_N_per_m": float(unit @ k_intact @ unit),
        "line_removed": removed,
        "worst_line_to_lose": worst["removed_line"],
        "worst_case_min_safety_factor": worst["min_safety_factor"],
        "largest_offset_line_lost": largest["removed_line"],
        "largest_offset_m": largest["offset_m"],
    }
