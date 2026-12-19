# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Jumper VIV screening from externally computed natural frequencies.

Modal frequencies come from a stored, solver-free export (JSON, or the
summary CSV route of ``modal_benchmark``). No solver is imported or run.

Engineering assumption (for review, not a standard rule)
--------------------------------------------------------
Two load cases are assessed with the free-span facade and their damages
are added, with no further combination rule:

* out-of-plane current: in-line (IL) response uses the lowest out-of-plane
  mode, cross-flow (CF) response uses the lowest in-plane mode;
* in-plane current (horizontal component in the jumper plane, acting on the
  vertical legs): IL uses the lowest in-plane mode, CF the lowest
  out-of-plane mode.

Stress per unit amplitude still uses the straight-span formula, which is
an approximation for a jumper. The frequencies are fixed inputs; they do
not vary with current or added mass between bins.
"""
from __future__ import annotations

import importlib.util
import math
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Sequence

from . import FreespanVIVFatigue
from .models import PipeSpanInput

__all__ = [
    "load_modal_export",
    "lowest_by_direction",
    "decompose_current",
    "jumper_assessment",
    "JumperAssessment",
]

_BENCH_PATH = Path(__file__).resolve().parents[3] / "solvers" / "orcaflex" / "modal_benchmark.py"


def _bench():
    """Load modal_benchmark by file path (no parent package, no solver)."""
    spec = importlib.util.spec_from_file_location("_jumper_modal_benchmark", _BENCH_PATH)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def load_modal_export(path: str | Path) -> list[dict[str, Any]]:
    """Return the validated mode list from a stored JSON modal export.

    Each mode has ``mode``, ``frequency_hz`` [Hz] and ``direction``
    ("in-plane", "out-of-plane" or None). A summary CSV carries no
    direction; annotate it into JSON first.
    """
    return list(_bench().load_result(path)["modes"])


def lowest_by_direction(modes: Sequence[dict[str, Any]]) -> dict[str, float]:
    """Lowest frequency [Hz] per direction: {"in-plane": ..., "out-of-plane": ...}.

    Raises ValueError if any mode has no direction, or a direction is absent.
    """
    out: dict[str, float] = {}
    for m in modes:
        d = m.get("direction")
        if d not in ("in-plane", "out-of-plane"):
            raise ValueError("every mode needs direction in-plane or out-of-plane")
        f = m.get("frequency_hz")
        if isinstance(f, bool) or not isinstance(f, (int, float)) or not math.isfinite(f) or f <= 0:
            raise ValueError("frequency_hz must be finite and positive")
        out[d] = min(f, out.get(d, math.inf))
    for d in ("in-plane", "out-of-plane"):
        if d not in out:
            raise ValueError(f"no {d} mode in the export")
    return out


def decompose_current(
    speed_ms: float, current_dir_deg: float, plane_normal_azimuth_deg: float
) -> tuple[float, float]:
    """Split a horizontal current into (U_out_of_plane, U_in_plane) [m/s].

    Angles are in degrees on one horizontal reference. current_dir_deg is
    the direction the current flows towards. plane_normal_azimuth_deg is the
    horizontal direction at right angles to the jumper plane, so a current
    aligned with it is purely out-of-plane. With d = dir - azimuth:
    U_out = speed*cos(d), U_in = speed*sin(d). Both keep their sign and
    hypot(U_out, U_in) = speed; use the magnitude for VIV.
    """
    for v in (speed_ms, current_dir_deg, plane_normal_azimuth_deg):
        if isinstance(v, bool) or not isinstance(v, (int, float)) or not math.isfinite(v):
            raise ValueError("speed and angles must be finite numbers")
    if speed_ms < 0:
        raise ValueError("speed_ms must be non-negative")
    a = math.radians(current_dir_deg - plane_normal_azimuth_deg)
    return speed_ms * math.cos(a), speed_ms * math.sin(a)


@dataclass(frozen=True)
class JumperAssessment:
    """Damage [1/yr] for the two load cases and their sum."""
    damage_out_of_plane_current: float
    damage_in_plane_current: float
    damage_total: float


def jumper_assessment(
    inp: PipeSpanInput,
    modes: Sequence[dict[str, Any]],
    current_bins: Sequence[tuple[float, float, float]],
    plane_normal_azimuth_deg: float,
    submerged_weight_N_m: float = 850.0,
) -> JumperAssessment:
    """Probability-weighted VIV damage for a jumper from external modes.

    current_bins: (speed_ms, direction_deg, probability) triples that cover the
    full year, so the probabilities must sum to 1. Each is
    decomposed with :func:`decompose_current`; the magnitude of each signed
    component drives VIV. A zero component gives zero damage.

    Current only: a wave velocity or sea state in ``inp`` is rejected, because
    it has no direction here and would add in full to both load cases.
    """
    waves = inp.wave_velocity_ms
    if waves or (waves is None and (inp.Hs_m is not None or inp.Tp_s is not None)):
        raise ValueError("jumper_assessment covers current only; remove the wave inputs")
    if not current_bins:
        raise ValueError("current_bins must not be empty")
    fn = lowest_by_direction(modes)
    oop_bins, ip_bins = [], []
    for speed, direction, prob in current_bins:
        if isinstance(prob, bool) or not math.isfinite(prob) or prob < 0:
            raise ValueError("probability must be finite and non-negative")
        u_out, u_in = decompose_current(speed, direction, plane_normal_azimuth_deg)
        oop_bins.append((abs(u_out), prob))
        ip_bins.append((abs(u_in), prob))

    def run(bins, fn_il, fn_cf):
        fac = FreespanVIVFatigue(
            inp, submerged_weight_N_m, natural_frequencies=(fn_il, fn_cf)
        )
        return fac.assess_multi_current(bins).damage_per_year

    d_out = run(oop_bins, fn["out-of-plane"], fn["in-plane"])
    d_in = run(ip_bins, fn["in-plane"], fn["out-of-plane"])
    return JumperAssessment(d_out, d_in, d_out + d_in)
