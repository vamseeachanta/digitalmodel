"""Write the generic operations-envelope results as one JSON file.

Usage: python scripts/drilling_riser/build_operations_envelope_data.py [output.json]
The output is deterministic for a given input file.
"""

from __future__ import annotations

import json
import math
import sys
from pathlib import Path

import numpy as np

from digitalmodel.drilling_riser import operations_generic as generic
from digitalmodel.drilling_riser.operations_envelope import shedding_frequency_hz
from digitalmodel.drilling_riser.operations_events import (
    Weather,
    environmental_force_n,
    simulate_drift,
    watch_circles,
)

ROOT = Path(__file__).resolve().parents[2]
DEFAULT_OUTPUT = ROOT / "docs/domains/risers/operations-envelope/generic-gulf-of-mexico.json"
PROFILES = ("background", "loop_current")
CURRENTS = [round(v, 3) for v in np.arange(0.0, 2.2501, 0.125)]
GRID_CURRENTS = [0.0, 0.25, 0.5, 0.75, 1.0, 1.25, 1.5, 1.75, 2.0]
GRID_OFFSETS_PCT = [round(v, 2) for v in np.arange(-8.0, 8.01, 1.0)]
SWEEP_PCT = np.linspace(-12.0, 14.0, 261)
KNOT = 0.514444


def r(value, digits=3):
    if value is None or (isinstance(value, float) and not math.isfinite(value)):
        return None
    return round(float(value), digits)


def window_row(window, depth):
    if window is None or not window.exists:
        return {"low_pct": None, "high_pct": None,
                "limit": None if window is None else window.low_limit}
    return {"low_pct": r(window.low_m / depth * 100, 2), "high_pct": r(window.high_m / depth * 100, 2),
            "low_limit": window.low_limit, "high_limit": window.high_limit}


def envelopes(cfg, depth, criteria):
    out = {}
    for profile in PROFILES:
        model = generic.generic_model(cfg, depth, profile)
        sweep = SWEEP_PCT / 100 * depth
        out[profile] = {
            "windows": {n: [window_row(model.offset_window(u, c, sweep), depth) for u in CURRENTS]
                        for n, c in criteria.items()},
            "grid": grid(model, depth),
        }
    return out


def grid(model, depth):
    keys = ("lower_angle_deg", "upper_angle_deg", "stroke_out_m", "conductor_moment_mnm", "stress_ratio")
    table = {k: [] for k in keys}
    for u in GRID_CURRENTS:
        states = [model.response(p / 100 * depth, u) for p in GRID_OFFSETS_PCT]
        table["lower_angle_deg"].append([r(s.lower_angle_deg) for s in states])
        table["upper_angle_deg"].append([r(s.upper_angle_deg) for s in states])
        table["stroke_out_m"].append([r(s.stroke_out_m) for s in states])
        table["conductor_moment_mnm"].append([r(s.conductor_moment_nm / 1e6) for s in states])
        table["stress_ratio"].append([r(s.stress_ratio) for s in states])
    return table


def tension_sweep(cfg, depth, criteria, speed=0.5):
    """Drilling window against top tension (ABS 2017 Section 7, Figure 1 style)."""
    string = generic.generic_string(cfg, depth)
    minimum = generic.generic_minimum_tension(cfg, string).vertical_minimum_n
    rows = []
    for factor in np.arange(0.9, 1.6001, 0.1):
        model = generic.generic_model(cfg, depth, "background", top_tension_n=factor * minimum)
        row = window_row(model.offset_window(speed, criteria["drilling"], SWEEP_PCT / 100 * depth), depth)
        rows.append({"tension_mn": r(factor * minimum / 1e6, 2), "over_minimum": r(factor, 2), **row})
    return {"surface_current_m_s": speed, "minimum_vertical_mn": r(minimum / 1e6, 2), "rows": rows}


def tension_summary(cfg, depth):
    string = generic.generic_string(cfg, depth)
    budget = generic.generic_minimum_tension(cfg, string)
    model = generic.generic_model(cfg, depth, "background")
    return {
        "slip_ring_minimum_mn": r(budget.slip_ring_minimum_n / 1e6, 2),
        "vertical_minimum_mn": r(budget.vertical_minimum_n / 1e6, 2),
        "setting_minimum_mn": r(budget.setting_minimum_n / 1e6, 2),
        "operating_vertical_mn": r(model.top_tension_n / 1e6, 2),
        "lower_flex_joint_tension_mn": r(model.effective_tension_n[0] / 1e6, 2),
        "first_transverse_period_s": r(model.natural_period_s(1), 0),
        "riser_length_m": r(string.length_m, 0),
    }


def hang_off(cfg, depth):
    riser = generic.generic_hung_riser(cfg, depth)
    periods = [round(v, 1) for v in np.arange(5.0, 16.01, 0.5)]
    limits = [riser.heave_limit_m(p, cfg["hang_off"]["top_rating_n"]) for p in periods]
    return {"axial_period_s": r(riser.natural_period_s(), 2),
            "static_top_tension_mn": r(riser.static_top_tension_n / 1e6, 2),
            "periods_s": periods, "heave_limit_m": [r(v, 2) for v, _ in limits],
            "limit": [name for _, name in limits]}


def station_loss(cfg, depth, criteria):
    times = cfg["station_loss"]
    out = {}
    for name, row in times["scenarios"].items():
        vessel = generic.generic_vessel(cfg, row["heading"])
        weather = generic.scenario_weather(row)
        track = simulate_drift(
            vessel, weather, duration_s=1500.0,
            fault_thrust_n=row.get("fault_thrust_n", 0.0),
            fault_duration_s=row.get("fault_duration_s", math.inf),
        )
        model = generic.generic_model(cfg, depth, row["profile"])
        window = model.offset_window(row["current_m_s"], criteria["survival"], SWEEP_PCT / 100 * depth)
        limit = window.high_m
        circles = watch_circles(track, limit, disconnect_sequence_s=times["disconnect_sequence_s"],
                                preparation_s=times["preparation_s"])
        stop = min(1500.0, (circles.disconnect_time_s or 1500.0) * 1.15)
        sample = np.arange(0.0, stop + 5.0, 5.0)
        out[name] = {
            "label": row["label"], "heading": row["heading"],
            "wind_m_s": row["wind_m_s"], "current_m_s": row["current_m_s"], "hs_m": row["hs_m"],
            "fault_thrust_mn": r(row.get("fault_thrust_n", 0.0) / 1e6, 2),
            "environmental_force_mn": r(environmental_force_n(vessel, weather) / 1e6, 2),
            "limit": window.high_limit, "status": circles.status,
            "disconnect_offset_m": r(limit, 1), "disconnect_time_s": r(circles.disconnect_time_s, 1),
            "red_offset_m": r(circles.red_offset_m, 1), "red_time_s": r(circles.red_time_s, 1),
            "yellow_offset_m": r(circles.yellow_offset_m, 1), "yellow_time_s": r(circles.yellow_time_s, 1),
            "track_step_s": 5.0, "track_offset_m": [r(track.offset_at(t), 1) for t in sample],
        }
    return out


def public_event_check(cfg):
    weather = Weather(23 * KNOT, 1.6 * KNOT, 1.0)
    out = {"source": "BSEE Standards Workshop, 8 May 2015, emergency disconnect case study, example 2",
           "reported": "thrusters lost 06:56, 81 ft at 06:58, 136 ft at 06:59; 1.6 kt current, 23 kt wind",
           "assumed": "generic hull, Hs 1.0 m"}
    for heading in ("beam_on", "bow_on"):
        track = simulate_drift(generic.generic_vessel(cfg, heading), weather)
        out[heading] = {"to_81_ft_s": r(track.time_to(81 * 0.3048), 0),
                        "to_136_ft_s": r(track.time_to(136 * 0.3048), 0)}
    return out


def build():
    cfg = generic.load_generic()
    criteria = generic.generic_criteria(cfg)
    conductor = generic.generic_conductor(cfg)
    joint = cfg["joint"]
    return {
        "status": "illustrative",
        "note": "Generic screening results. Not for use on a rig or a well.",
        "source": "digitalmodel drilling_riser.operations_envelope, operations_events, operations_generic.yml",
        "inputs": cfg,
        "conductor_yield_moment_mnm": r(conductor.yield_moment_nm / 1e6, 2),
        "currents_m_s": CURRENTS, "grid_currents_m_s": GRID_CURRENTS, "grid_offsets_pct": GRID_OFFSETS_PCT,
        "depths": {
            str(int(d)): {
                "tension": tension_summary(cfg, d), "envelopes": envelopes(cfg, d, criteria),
                "tension_window": tension_sweep(cfg, d, criteria), "hang_off": hang_off(cfg, d),
                "station_loss": station_loss(cfg, d, criteria),
            } for d in cfg["water_depths_m"]
        },
        "shedding": {
            "speed_m_s": 1.5,
            "foam_hz": r(shedding_frequency_hz(1.5, joint["foam_drag_diameter_m"]), 2),
            "bare_hz": r(shedding_frequency_hz(1.5, joint["bare_drag_diameter_m"]), 2),
        },
        "public_event_check": public_event_check(cfg),
    }


def main(argv):
    path = Path(argv[1]) if len(argv) > 1 else DEFAULT_OUTPUT
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(build(), separators=(",", ":"), allow_nan=False) + "\n", encoding="utf-8")
    print(path)


if __name__ == "__main__":
    main(sys.argv)
