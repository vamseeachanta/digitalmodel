"""Wave stress-range histogram plus narrow-band VIV cycles, per wall (#7831).

A riser fatigue assessment has a wave stress-range histogram from
time-domain runs and, per current profile and plane (in-line, cross-flow),
a VIV result: occurrence ``P``, stress RMS ``s`` [MPa] and response
frequency ``f`` [Hz]. This module spreads the VIV ranges of each profile
over the wave histogram's bins and returns one combined histogram per wall.

* ``s`` is the RMS of the **stress**, not of the stress range. The nominal
  RMS is ``sigma = s / SCF_v`` (``SCF_v`` already in the VIV run), times
  ``ID/OD`` on the inner wall (bending only).
* Stress ranges are Rayleigh distributed: ``Q(S) = exp(-S**2 / (8 sigma**2))``.
  Cycles over the design life ``N = T_d * 3.1536e7 * f * P``.
* Damage on a two-slope S-N curve ``(log a1, m1, log a2, m2)`` with the exact
  knee ``S0 = 10**((log a2 - log N0)/m2)``, ``log N0 = (m2 log a1 - m1 log a2)/(m2 - m1)``,
  and range scale ``q = 4 sigma SCF TC``, ``z = 2 (S0/q)**2``::

      D = KN sum N [ (q/sqrt2)**m1 G(1+m1/2) Qu(1+m1/2, z) / 10**log a1
                   + (q/sqrt2)**m2 G(1+m2/2) Pl(1+m2/2, z) / 10**log a2 ]

  with ``Qu``/``Pl`` the regularised upper/lower incomplete gamma functions.
* **One plane is used, not the sum of both:** the plane with the larger VIV
  damage on the wall; on a tie the in-line plane is taken.
* Bins: the wave edges, extended above the top edge with the width of the
  last wave bin up to ``n_bins`` bins in all. Wave cycles are scaled to the
  design life, ``n * T_d / T_h``.

The legacy workbook's inner-wall block read the outer-wall RMS and cycle
rows; that defect is not reproduced (``ID/OD`` and the inner-wall plane are
used). Wave damage is not computed here.

References (edition and clause numbers not established; the standards were
not opened for this port): DNV-RP-C203, closed-form damage for Rayleigh
ranges on a two-slope curve (simplified fatigue analysis appendix) and the
S-N tables; DNV-RP-F204, combining wave and VIV fatigue.
"""

from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass

import numpy as np
from scipy import special

__all__ = ["VivHistogram", "rayleigh_bin_cycles", "rayleigh_two_slope_damage", "combine_wave_viv"]

SECONDS_PER_YEAR = 3.1536e7  # 365 days, as in the source workbook


@dataclass(frozen=True)
class VivHistogram:
    """Result of :func:`combine_wave_viv`. Counts are cycles over the design life."""

    edges: np.ndarray  # MPa, n_bins + 1
    wave_counts: np.ndarray
    viv_counts: np.ndarray  # chosen plane only
    combined_counts: np.ndarray
    damage_inline: float
    damage_crossflow: float
    plane: str  # "in-line" or "cross-flow"
    wall: str


def _finite(name, value) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return value


def _positive(name, value) -> float:
    value = _finite(name, value)
    if value <= 0:
        raise ValueError(f"{name} must be positive")
    return value


def _factors(scf, thickness_factor, damage_factor):
    return (_positive("scf", scf), _positive("thickness_factor", thickness_factor),
            _positive("damage_factor", damage_factor))


def _edges(edges) -> np.ndarray:
    if np.ma.is_masked(edges):
        raise ValueError("edges must not contain masked values")
    e = np.asarray(edges, dtype=float)
    if e.ndim != 1 or e.size < 2 or not np.all(np.isfinite(e)) or e[0] < 0 or np.any(np.diff(e) <= 0):
        raise ValueError("edges must be finite, >= 0 and strictly ascending, with at least two values")
    return e


def rayleigh_bin_cycles(n_cycles: float, stress_rms: float, edges) -> np.ndarray:
    """Cycles in each bin ``[a, b]`` of stress range [MPa]: ``N (Q(a) - Q(b))``.

    ``stress_rms`` is the RMS of the stress [MPa]; the range exceedance is
    ``Q(S) = exp(-S**2 / (8 stress_rms**2))``.
    """
    n = _finite("n_cycles", n_cycles)
    sigma = _finite("stress_rms", stress_rms)
    if n < 0 or sigma < 0:
        raise ValueError("n_cycles and stress_rms must be >= 0")
    e = _edges(edges)
    if n == 0 or sigma == 0:
        out = np.zeros(e.size - 1)
        if sigma == 0 and e[0] == 0:
            out[0] = n
        return out
    q = np.exp(-(e**2) / (8.0 * sigma**2))
    return n * (q[:-1] - q[1:])


def rayleigh_two_slope_damage(n_cycles, stress_rms, curve, scf=1.0, thickness_factor=1.0,
                              damage_factor=1.0) -> float:
    """Miner damage of ``n_cycles`` Rayleigh ranges on a two-slope S-N curve.

    ``curve`` is ``(log a1, m1, log a2, m2)`` in MPa; the knee is where the two
    branches meet. ``stress_rms`` is the nominal stress RMS [MPa]; the range
    scale is ``4 stress_rms scf thickness_factor``.
    """
    n = _finite("n_cycles", n_cycles)
    sigma = _finite("stress_rms", stress_rms)
    scf, thickness_factor, damage_factor = _factors(scf, thickness_factor, damage_factor)
    log_a1, m1, log_a2, m2 = (_finite("curve", v) for v in curve)
    if n < 0 or sigma < 0 or m1 <= 0 or m2 <= 0 or m1 == m2:
        raise ValueError("n_cycles and stress_rms must be >= 0; curve slopes > 0 and different")
    if n == 0 or sigma == 0:
        return 0.0
    log_n0 = (m2 * log_a1 - m1 * log_a2) / (m2 - m1)
    s_knee = 10.0 ** ((log_a2 - log_n0) / m2)
    q = 4.0 * sigma * scf * thickness_factor
    z = 2.0 * (s_knee / q) ** 2
    g1, g2 = 1.0 + m1 / 2.0, 1.0 + m2 / 2.0
    s0 = q / math.sqrt(2.0)
    upper = s0**m1 * special.gamma(g1) * special.gammaincc(g1, z) / 10.0**log_a1
    lower = s0**m2 * special.gamma(g2) * special.gammainc(g2, z) / 10.0**log_a2
    return float(damage_factor * n * (upper + lower))


def _profiles(name, profiles):
    rows = []
    for row in profiles:
        p, s, f = (_finite(name, v) for v in row)
        if p < 0 or s < 0 or f < 0:
            raise ValueError(f"{name}: occurrence, stress RMS and frequency must be >= 0")
        rows.append((p, s, f))
    if sum(p for p, _, _ in rows) > 1.0 + 1e-12:
        raise ValueError(f"{name}: occurrence must sum to at most 1")
    return rows


def combine_wave_viv(
    wave_edges, wave_counts, wave_duration, design_life,
    profiles_inline: Sequence[Sequence[float]], profiles_crossflow: Sequence[Sequence[float]],
    curve, *, scf_viv_run=1.0, wall="outer", id_over_od=1.0, n_bins=120,
    scf=1.0, thickness_factor=1.0, damage_factor=1.0,
) -> VivHistogram:
    """Combined wave + VIV stress-range histogram of one wall.

    ``wave_edges`` [MPa] and ``wave_counts`` (cycles per ``wave_duration`` [yr])
    describe the wave histogram; ``design_life`` [yr]. Profiles are
    ``(P, s, f)`` rows: occurrence, outer-wall stress RMS [MPa] with
    ``scf_viv_run`` included, response frequency [Hz]. ``wall`` is ``"outer"``
    or ``"inner"``; the inner wall scales the RMS by ``id_over_od``. ``scf``,
    ``thickness_factor`` and ``damage_factor`` apply to the damage only.
    """
    if wall not in ("outer", "inner"):
        raise ValueError(f"wall must be 'outer' or 'inner', got {wall!r}")
    scf, thickness_factor, damage_factor = _factors(scf, thickness_factor, damage_factor)
    e = _edges(wave_edges)
    if np.ma.is_masked(wave_counts):
        raise ValueError("wave_counts must not contain masked values")
    counts = np.asarray(wave_counts, dtype=float)
    if counts.shape != (e.size - 1,) or not np.all(np.isfinite(counts)) or np.any(counts < 0):
        raise ValueError("wave_counts must be finite, >= 0 and one per wave bin")
    t_h, t_d = _finite("wave_duration", wave_duration), _finite("design_life", design_life)
    scf_v, ratio = _finite("scf_viv_run", scf_viv_run), _finite("id_over_od", id_over_od)
    if t_h <= 0 or t_d <= 0 or scf_v <= 0 or not 0 < ratio <= 1:
        raise ValueError("wave_duration, design_life, scf_viv_run > 0 and 0 < id_over_od <= 1 required")
    n_bins = int(n_bins)
    if n_bins < counts.size:
        raise ValueError("n_bins must be at least the number of wave bins")
    width = e[-1] - e[-2]
    extra = e[-1] + width * np.arange(1, n_bins - counts.size + 1)
    edges = np.concatenate([e, extra])
    wave = np.zeros(n_bins)
    wave[: counts.size] = counts * t_d / t_h

    factor = (ratio if wall == "inner" else 1.0) / scf_v
    planes = {}
    for plane, profiles in (("in-line", profiles_inline), ("cross-flow", profiles_crossflow)):
        cycles = np.zeros(n_bins)
        damage = 0.0
        for p, s, f in _profiles(f"profiles_{plane}", profiles):
            n_j = t_d * SECONDS_PER_YEAR * f * p
            sigma = s * factor
            cycles += rayleigh_bin_cycles(n_j, sigma, edges)
            damage += rayleigh_two_slope_damage(n_j, sigma, curve, scf, thickness_factor, damage_factor)
        planes[plane] = (cycles, damage)
    plane = "cross-flow" if planes["cross-flow"][1] > planes["in-line"][1] else "in-line"
    viv = planes[plane][0]
    return VivHistogram(edges, wave, viv, wave + viv, planes["in-line"][1],
                        planes["cross-flow"][1], plane, wall)
