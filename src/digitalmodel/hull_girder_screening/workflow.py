"""Durable workflow: hull-girder longitudinal strength screening.

Wires :mod:`digitalmodel.naval_architecture.hull_girder_screening` into a
registry workflow: still-water shear-force / bending-moment integration from a
loading condition (lightship distribution + tank/point weights), utilisation
against user-supplied allowable SF/BM curves interpolated at frame positions,
and an optional hull-girder section-modulus check (scantlings or a
class-approved SM value).

SCREENING TIER ONLY: ranks and gates loading conditions. Class-compliance
conclusions still require the approved loading instrument or a class-endorsed
calculation; allowable curves and approved SM values are project inputs from
the approved loading manual.

Config schema (YAML basename ``hull_girder_screening``)::

    basename: hull_girder_screening
    hull_girder_screening:
      length_m: 100.0
      n_stations: 401                 # optional (default 401)
      water_density_t_m3: 1.025       # optional
      weights:
        lightship:                    # DistributedWeight blocks
          - {name: hull, weight_t: 2000.0, x_start_m: 0.0, x_end_m: 100.0}
        tanks:                        # more DistributedWeight blocks
          - {name: WBT1, weight_t: 500.0, x_start_m: 10.0, x_end_m: 25.0,
             lcg_m: 17.0}             # lcg_m optional (default mid-extent)
        point_weights:                # declare all three groups; [] = no load
          - {name: crane, weight_t: 50.0, x_m: 60.0, extent_m: 4.0}
      buoyancy:
        method: box                   # box | hydrostatics_table | direct
        # hydrostatics_table:
        #   stations:
        #     - {x_m: 0.0, drafts_m: [0.0, 8.0], areas_m2: [0.0, 120.0]}
        # direct:
        #   x_m: [...]
        #   buoyancy_per_m_t: [...]
        closure_correction: true      # optional (default true)
        closure_tolerance: 0.005      # optional; raw end-residual gate
      allowables:                     # optional; magnitudes, interpolated
        shear_force:                  # still-water (harbour) allowables
          x_m: [0.0, 25.0, 50.0, 75.0, 100.0]
          positive_t: [800.0, 3000.0, 3000.0, 3000.0, 800.0]
          negative_t: [800.0, 3000.0, 3000.0, 3000.0, 800.0]
          # or symmetric: true, when one limit applies to both signs
        bending_moment:
          x_m: [0.0, 50.0, 100.0]
          hogging_t_m: [20000.0, 80000.0, 20000.0]
          sagging_t_m: [20000.0, 70000.0, 20000.0]
        total_shear_force:            # seagoing (sw + wave) allowables;
          x_m: [0.0, 50.0, 100.0]     # requires the wave_loads block
          positive_t: [2000.0, 5000.0, 2000.0]
          negative_t: [2000.0, 5000.0, 2000.0]
        total_bending_moment:
          x_m: [0.0, 50.0, 100.0]
          hogging_t_m: [40000.0, 160000.0, 40000.0]
          sagging_t_m: [40000.0, 150000.0, 40000.0]
      wave_loads:                     # optional; IACS UR S11 rule wave BM/SF
        beam_m: 20.0                  # envelopes (screening; loading manual
        block_coefficient: 0.9        # governs). Cb floored at 0.6 per S11.
        # length_m: 100.0             # rule length L (default: hull length)
      frames:                         # optional reporting positions
        - {name: "Fr 20", x_m: 25.0}
      utilization_limit: 1.0          # optional
      section_modulus:                # optional
        yield_mpa: 235.0              # or allowable via IACS 175/k
        approved_sm: {deck_m3: 5.5, keel_m3: 6.1, source: "loading manual"}
        # or scantlings:
        #   depth_m: 8.0              # required: deck height above the keel
        #   elements:
        #     - {name: deck, breadth_m: 20.0, thickness_m: 0.02, z_m: 7.99}
        #     - {name: side_p, height_m: 8.0, thickness_m: 0.012, z_m: 4.0}
        #     - {name: bottom, breadth_m: 20.0, thickness_m: 0.022, z_m: 0.011}
        # wave: {beam_m: 20.0, block_coefficient: 0.9}  # optional S11 combo
      output_dir: results

Outputs: a station table CSV (x, weight/m, buoyancy/m, SF, BM — plus the S11
wave and total envelopes when ``wave_loads`` is set), a still-water frame
utilisation CSV, a total (sw + wave) utilisation CSV when ``wave_loads`` is
set, and a one-row summary CSV — all report_pack-ready — plus the same
content in the returned config under ``hull_girder_screening``.

Utilisation modes: the plain ``shear_force`` / ``bending_moment`` allowables
are the still-water (harbour) limits and gate the still-water SF/BM alone;
the ``total_*`` allowables are the seagoing permissible values from the
approved loading manual and gate ``|still-water + S11 wave|`` per sign.

``screening_status`` is ``pass``, ``fail`` or ``not_evaluated``, with the
grounds in ``status_reasons``. The assessment includes load edges, hydrostatic
stations, direct buoyancy knots, wave breakpoints, frames and allowable knots
between output stations. Trimmed tables retain quadratic buoyancy between
section and draft crossings. Integration of linear loads accounts exactly for the
bending moment of a linearly varying load, its first moment for LCG and trim,
and each interior shear or moment extremum, with and without the S11 wave.
The station table retains the requested spacing and averages the two weight
densities at a step. ``frames`` selects the rows to report and adds sample points. A failed
check always gives ``fail``. Otherwise the result is ``not_evaluated`` when a
needed input is missing: an undeclared load group, a still-water SF or BM
allowable, a total allowable when ``wave_loads`` is set, an allowable curve
that stops short of the hull ends, the keel section modulus, or a rule length
outside 90-500 m. The section-modulus check is optional; ``demand_scope`` says
whether the screened demand includes waves.

Sign convention: x from the aft end; BM > 0 = hogging, BM < 0 = sagging.
Units: t, t/m, t·m (kN·m in the summary via g = 9.81).
"""

from __future__ import annotations

import csv
from dataclasses import asdict
from functools import partial
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.naval_architecture.hull_girder_screening import (
    DEFAULT_CLOSURE_TOLERANCE,
    G_M_S2,
    RHO_SEAWATER_T_M3,
    AllowableCurve,
    DistributedWeight,
    HydroStation,
    PointWeight,
    SectionElement,
    WaveLoads,
    _buoyancy_curve,
    assessment_grid,
    buoyancy_box,
    buoyancy_direct,
    buoyancy_hydrostatics_table,
    rule_wave_loads,
    section_modulus_screen,
    section_properties,
    stationary_points,
    still_water_sf_bm,
    total_utilization_at_frames,
    utilization_at_frames,
)
from digitalmodel.naval_architecture.hull_girder_strength import (
    S11_EDITION,
    _s11_scalar,
    wave_length_applicable,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite_values, non_negative_values

REPO_ROOT = Path(__file__).resolve().parents[3]

GOVERNANCE_NOTE = (
    "Screening tier only: ranks/gates loading conditions. Class-compliance "
    "conclusions require the approved loading instrument or a class-endorsed "
    "calculation."
)


def router(cfg: dict) -> dict:
    """Screen a loading configuration using the mappings in the module schema.

    Hull length and any supplied rule length, beam and block coefficient
    must be positive finite reals. The station count must be integral and
    at least 11. Distributed loads require finite nonnegative weights
    and finite positions satisfying 0 <= start < end <= hull length.
    Omit the rule length to use the hull span. Buoyancy
    inputs follow the domains in ``_buoyancy``.
    """
    if not isinstance(cfg, dict) or not isinstance(cfg.get("hull_girder_screening"), dict):
        raise ValueError("hull_girder_screening mapping is required")
    settings = cfg["hull_girder_screening"]
    length = _positive_float(settings, "length_m")
    count = _s11_scalar("n_stations", settings.get("n_stations", 401))
    if not count.is_integer() or count < 11:
        raise ValueError("hull_girder_screening n_stations must be an integer >= 11")
    n_stations = int(count)
    report_x = np.linspace(0.0, length, n_stations)
    distributed, points, open_items = _weights(settings)
    buoyancy_cfg = settings.get("buoyancy")
    if not isinstance(buoyancy_cfg, dict):
        raise ValueError("hull_girder_screening buoyancy mapping is required")
    correction = buoyancy_cfg.get("closure_correction", True)
    if not isinstance(correction, bool):
        raise ValueError("closure_correction must be true or false")

    allowable_sf = _allowable(settings, "shear_force", "positive_t", "negative_t")
    allowable_bm = _allowable(settings, "bending_moment", "hogging_t_m", "sagging_t_m")
    allowable_sf_total = _allowable(
        settings, "total_shear_force", "positive_t", "negative_t"
    )
    allowable_bm_total = _allowable(
        settings, "total_bending_moment", "hogging_t_m", "sagging_t_m"
    )
    frames = _frames(settings, allowable_sf, allowable_bm, length)

    # Stations at every input breakpoint, so demand is not interpolated there.
    knots = [xf for _, xf in frames]
    for curve in (allowable_sf, allowable_bm, allowable_sf_total, allowable_bm_total):
        if curve is not None:
            knots.extend(curve.x_m)
    try:
        grid = partial(_integration_grid, report_x, distributed, points)
        buoyancy_knots, solve_buoyancy, hydro_curve = _buoyancy(settings, grid)
    except np.ma.MaskError as exc:
        raise ValueError("buoyancy curves cannot contain masked entries") from exc
    knots.extend(buoyancy_knots)
    wave_cfg = settings.get("wave_loads")
    wave_inputs = None
    if wave_cfg is not None:
        if not isinstance(wave_cfg, dict):
            raise ValueError("hull_girder_screening wave_loads must be a mapping")
        wave_inputs = {
            "beam_m": _positive_float(wave_cfg, "beam_m", "wave_loads.beam_m"),
            "block_coefficient": _positive_float(
                wave_cfg, "block_coefficient", "wave_loads.block_coefficient"
            ),
        }
        if "length_m" in wave_cfg:
            wave_inputs["length_m"] = _positive_float(wave_cfg, "length_m", "wave_loads.length_m")
        # rule_wave_loads normalises position by the hull span, even when
        # the rule length used for the load amplitudes differs.
        knots.extend(length * f for f in (0.2, 0.3, 0.4, 0.6, 0.65, 0.7, 0.85))
    closure_tolerance = _s11_scalar(
        "closure_tolerance",
        buoyancy_cfg.get("closure_tolerance", DEFAULT_CLOSURE_TOLERANCE),
    )

    def solve(extra):
        x, w_per_m = grid(knots + extra)
        b_per_m, equilibrium = solve_buoyancy(x, w_per_m)
        solved = still_water_sf_bm(
            x, w_per_m, b_per_m,
            closure_correction=correction,
            closure_tolerance=closure_tolerance,
            equilibrium=equilibrium,
            piecewise_linear=True,
            buoyancy_quadratic=hydro_curve(x[:-1], 2) / 2 if hydro_curve is not None else ...,
        )
        if wave_inputs is None:
            return solved, None
        return solved, rule_wave_loads(np.asarray(solved.x_m), **wave_inputs)

    result, wave = solve([])
    if wave is not None:
        # Still water plus a wave curve linear between stations has its own
        # interior extrema. Add them as stations and solve once more.
        extra = _total_stationary_points(result, wave, hydro_curve)
        if extra:
            result, wave = solve(extra)
    limit = _s11_scalar("utilization_limit", settings.get("utilization_limit", 1.0))
    utilization = utilization_at_frames(
        result, frames, allowable_sf, allowable_bm, utilization_limit=limit
    )
    # The status is set on the whole hull; ``frames`` only selects table rows.
    envelope = utilization_at_frames(
        result, assessment_grid(result, allowable_sf, allowable_bm),
        allowable_sf, allowable_bm, utilization_limit=limit,
    )

    if wave is None and (allowable_sf_total or allowable_bm_total):
        raise ValueError(
            "hull_girder_screening total allowables require the wave_loads "
            "block (IACS UR S11 wave BM/SF inputs)"
        )
    total_utilization = (
        total_utilization_at_frames(
            result, wave, frames, allowable_sf_total, allowable_bm_total,
            utilization_limit=limit,
        )
        if wave is not None
        else []
    )
    total_envelope = (
        total_utilization_at_frames(
            result, wave,
            assessment_grid(result, allowable_sf_total, allowable_bm_total),
            allowable_sf_total, allowable_bm_total, utilization_limit=limit,
        )
        if wave is not None
        else []
    )

    sm_screens, sm_properties, sm_open = _section_modulus(settings, result, wave)

    required = {"shear_force": allowable_sf, "bending_moment": allowable_bm}
    if wave is not None:
        required["total_shear_force"] = allowable_sf_total
        required["total_bending_moment"] = allowable_bm_total
        if not wave.length_applicable:
            open_items.append(f"wave_loads: {wave.applicability_note}")
    open_items += [*_allowable_gaps(required, length), *sm_open]

    governing = {
        "shear_utilization": _peak(envelope, "shear_utilization"),
        "bending_utilization": _peak(envelope, "bending_utilization"),
        "total_shear_utilization": _peak(total_envelope, "shear_utilization"),
        "total_bending_utilization": _peak(total_envelope, "bending_utilization"),
    }
    status, reasons = _screening_status(
        result, governing, sm_screens, open_items, limit
    )
    summary = _summary(result, governing, wave, sm_screens, status, reasons, limit)

    stations_rows = [
        {
            "x_m": xi, "weight_per_m_t": wi, "buoyancy_per_m_t": bi,
            "shear_force_t": si, "bending_moment_t_m": mi,
        }
        for xi, wi, bi, si, mi in zip(
            result.x_m, result.weight_per_m_t, result.buoyancy_per_m_t,
            result.shear_force_t, result.bending_moment_t_m,
        )
    ]
    if wave is not None:
        for row, wv_hog, wv_sag, wv_sf_pos, wv_sf_neg in zip(
            stations_rows, wave.hogging_t_m, wave.sagging_t_m,
            wave.shear_positive_t, wave.shear_negative_t,
        ):
            row.update(
                {
                    "wave_hogging_t_m": wv_hog,
                    "wave_sagging_t_m": wv_sag,
                    "wave_shear_positive_t": wv_sf_pos,
                    "wave_shear_negative_t": wv_sf_neg,
                    "total_hogging_t_m": row["bending_moment_t_m"] + wv_hog,
                    "total_sagging_t_m": row["bending_moment_t_m"] + wv_sag,
                    "total_shear_positive_t": row["shear_force_t"] + wv_sf_pos,
                    "total_shear_negative_t": row["shear_force_t"] + wv_sf_neg,
                }
            )
    # Keep the requested coordinates and integrated loads. A linspace station
    # can land one floating-point step to either side of a load edge.
    x = np.asarray(result.x_m)
    stations_rows = [stations_rows[i] for i in np.searchsorted(x, report_x)]
    for i in np.flatnonzero(x[:-1] == x[1:]):
        j = round(x[i] / report_x[1])
        if abs(report_x[j] - x[i]) <= np.spacing(x[i]):
            left, right = result.weight_per_m_t[i:i + 2]
            stations_rows[j]["weight_per_m_t"] = (left + right) / 2
    utilization_rows = [asdict(row) for row in utilization]
    total_utilization_rows = [asdict(row) for row in total_utilization]

    stations_csv = _output_path(cfg, settings, "hull_girder_stations.csv")
    utilization_csv = _output_path(cfg, settings, "hull_girder_utilization.csv")
    summary_csv = _output_path(cfg, settings, "hull_girder_summary.csv")
    _write_csv(stations_csv, stations_rows)
    _write_csv(utilization_csv, utilization_rows)
    _write_csv(summary_csv, [summary])
    total_utilization_csv = None
    if total_utilization_rows:
        total_utilization_csv = _output_path(
            cfg, settings, "hull_girder_total_utilization.csv"
        )
        _write_csv(total_utilization_csv, total_utilization_rows)

    cfg["hull_girder_screening"] = {
        "length_m": length,
        "n_stations": n_stations,
        "equilibrium": result.equilibrium,
        **summary,
        "status_reasons": reasons,
        "stations": stations_rows,
        "utilization": utilization_rows,
        "total_utilization": total_utilization_rows,
        "wave_loads": None if wave is None else {
            "length_m": wave.length_m,
            "beam_m": wave.beam_m,
            "block_coefficient": wave.block_coefficient,
            "rule_block_coefficient": wave.rule_block_coefficient,
            "wave_coefficient": wave.wave_coefficient,
            "applicability_note": wave.applicability_note,
            "code_reference": f"{S11_EDITION} S11.2.2.1-S11.2.2.2",
        },
        "section_modulus": [
            {**asdict(screen), "check": asdict(screen.check)}
            for screen in sm_screens
        ],
        "section_properties": sm_properties,
        "stations_csv": _display_path(stations_csv),
        "utilization_csv": _display_path(utilization_csv),
        "total_utilization_csv": (
            None if total_utilization_csv is None
            else _display_path(total_utilization_csv)
        ),
        "summary_csv": _display_path(summary_csv),
        "governance": GOVERNANCE_NOTE,
    }
    cfg["screening_status"] = status
    return cfg


# --------------------------------------------------------------------------- #
# Input parsing
# --------------------------------------------------------------------------- #
_LOAD_GROUPS = ("lightship", "tanks", "point_weights")


def _weights(
    settings: dict,
) -> tuple[list[DistributedWeight], list[PointWeight], list[str]]:
    """Parsed loads, plus a reason for each load group that was not declared."""
    raw = settings.get("weights")
    if not isinstance(raw, dict):
        raise ValueError("hull_girder_screening weights mapping is required")
    unknown = sorted(set(raw) - set(_LOAD_GROUPS))
    if unknown:
        raise ValueError(
            f"hull_girder_screening weights has unknown groups {unknown}; use "
            f"{', '.join(_LOAD_GROUPS)}"
        )
    for group in _LOAD_GROUPS:
        if raw.get(group) is not None and not isinstance(raw[group], list):
            raise ValueError(f"weights.{group} must be a list")
    undeclared = [
        f"weights.{group} is not declared; give its loads, or [] for none"
        for group in _LOAD_GROUPS
        if raw.get(group) is None
    ]
    distributed: list[DistributedWeight] = []
    for group in ("lightship", "tanks"):
        for item in raw.get(group) or []:
            distributed.append(
                DistributedWeight(
                    name=str(item["name"]),
                    weight_t=_s11_scalar("weight_t", item["weight_t"]),
                    x_start_m=_s11_scalar("x_start_m", item["x_start_m"]),
                    x_end_m=_s11_scalar("x_end_m", item["x_end_m"]),
                    lcg_m=None if item.get("lcg_m") is None else _s11_scalar("lcg_m", item["lcg_m"]),
                )
            )
    points = [
        PointWeight(
            name=str(item["name"]),
            weight_t=_s11_scalar("weight_t", item["weight_t"]),
            x_m=_s11_scalar("x_m", item["x_m"]),
            extent_m=None if item.get("extent_m") is None else _s11_scalar("extent_m", item["extent_m"]),
        )
        for item in raw.get("point_weights") or []
    ]
    if not distributed and not points:
        raise ValueError("hull_girder_screening weights are empty")
    return distributed, points, undeclared


def _integration_grid(report_x, distributed, points, knots):
    """Retain both faces of each load step, as in still_water_from_strips."""
    length = float(report_x[-1])
    blocks = list(distributed)
    for point in points:
        half = (point.extent_m or report_x[1]) / 2
        start, end = max(0.0, point.x_m - half), min(length, point.x_m + half)
        if end <= start:
            raise ValueError(f"point weight {point.name!r} lies outside the hull")
        blocks.append(DistributedWeight(point.name, point.weight_t, start, end))

    edges = set()
    for block in blocks:
        if block.x_start_m < 0 or block.x_end_m > length:
            raise ValueError(f"{block.name!r} extends beyond the hull [0, {length}]")
        edges.update((block.x_start_m, block.x_end_m))
    steps = [v for v in edges if 0 < v < length]
    grid = np.union1d(report_x, steps + [v for v in knots if 0 < v < length])
    x = np.sort(np.concatenate((grid, steps)))
    weight = np.zeros_like(x)
    for block in blocks:
        # Start at the right face and end at the left face of the block.
        lo = np.searchsorted(x, block.x_start_m, side="right") - 1
        hi = np.searchsorted(x, block.x_end_m) + 1
        weight[lo:hi] += [max(0.0, block.density_at(xi)) for xi in x[lo:hi]]
    return x, weight


def _buoyancy(settings: dict, grid):
    """Prepare knots, sampler and optional quadratic from the buoyancy mapping.

    The workflow grid supplies nondecreasing positions and nonnegative
    weight densities, checked by buoyancy_hydrostatics_table.

    Box buoyancy needs no knots. Hydrostatics needs distinct finite positions,
    ascending finite drafts, matching nonnegative areas and positive density.
    Direct curves need ascending finite positions and nonnegative loads.
    Both kinds of curves require at least two points and full hull coverage.
    """
    raw = settings["buoyancy"]
    method = str(raw.get("method", "")).lower()
    if method == "box":
        return (), partial(buoyancy_box, piecewise_linear=True), None
    if method == "hydrostatics_table":
        stations_raw = raw.get("stations")
        if not isinstance(stations_raw, list) or len(stations_raw) < 2:
            raise ValueError(
                "hull_girder_screening buoyancy.stations needs >= 2 stations"
            )
        stations = []
        for row in stations_raw:
            if not isinstance(row, dict):
                raise ValueError("each hydrostatic station must be a mapping")
            x_m = _s11_scalar("x_m", row.get("x_m"))
            stations.append(HydroStation(x_m, row.get("drafts_m"), row.get("areas_m2")))
        stations.sort(key=lambda s: s.x_m)
        rho = (
            _positive_float(settings, "water_density_t_m3")
            if "water_density_t_m3" in settings
            else RHO_SEAWATER_T_M3
        )
        # Freeze the equilibrium before adding frames or wave extrema.
        x, weight = grid([])
        _, eq = buoyancy_hydrostatics_table(x, weight, stations, rho, piecewise_linear=True)
        curve = _buoyancy_curve(stations, x, eq["draft_aft_m"], eq["draft_fwd_m"], rho)
        return curve.x, lambda x, _: (np.maximum(curve(x), 0.0), eq), curve
    if method == "direct":
        x_b = finite_values("x_m", raw.get("x_m"))
        loads = non_negative_values("buoyancy_per_m_t", raw.get("buoyancy_per_m_t"))
        if x_b.ndim != 1 or loads.ndim != 1:
            raise ValueError("x_m and buoyancy_per_m_t must be one-dimensional")
        return x_b, lambda x, _: buoyancy_direct(x, x_b, loads), None
    raise ValueError(
        "hull_girder_screening buoyancy.method must be box, "
        "hydrostatics_table or direct"
    )


def _allowable(
    settings: dict, key: str, positive_key: str, negative_key: str
) -> AllowableCurve | None:
    raw = (settings.get("allowables") or {}).get(key)
    if raw is None:
        return None
    if not isinstance(raw, dict):
        raise ValueError(f"hull_girder_screening allowables.{key} must be a mapping")
    symmetric = raw.get("symmetric", False)
    if type(symmetric) is not bool:
        raise ValueError(
            f"hull_girder_screening allowables.{key}.symmetric must be true or false"
        )
    sides = {
        name: tuple(_s11_scalar("positive" if name == positive_key else "negative", v)
                    for v in raw[name])
        for name in (positive_key, negative_key)
        if raw.get(name) is not None
    }
    if symmetric and len(sides) == 2:
        raise ValueError(
            f"hull_girder_screening allowables.{key}: symmetric applies only when "
            f"one of {positive_key} and {negative_key} is given"
        )
    missing = [name for name in (positive_key, negative_key) if name not in sides]
    if missing and not (symmetric and sides):
        raise ValueError(
            f"hull_girder_screening allowables.{key}.{missing[0]} is required; set "
            "symmetric: true if the source gives one limit for both signs"
        )
    given = next(iter(sides.values()))
    return AllowableCurve(
        x_m=tuple(_s11_scalar("x_m", v) for v in raw.get("x_m") or []),
        positive=sides.get(positive_key, given),
        negative=sides.get(negative_key, given),
    )


def _allowable_gaps(
    required: dict[str, AllowableCurve | None], length: float
) -> list[str]:
    """Reasons the required allowables do not cover the hull."""
    reasons = []
    for key, curve in required.items():
        if curve is None:
            reasons.append(f"allowables.{key} is not supplied")
        elif curve.x_m[0] > 1e-9 or curve.x_m[-1] < length - 1e-9:
            reasons.append(
                f"allowables.{key} covers {curve.x_m[0]:g} to {curve.x_m[-1]:g} m "
                f"of the hull, 0 to {length:g} m"
            )
    return reasons


def _frames(
    settings: dict,
    allowable_sf: AllowableCurve | None,
    allowable_bm: AllowableCurve | None,
    length: float,
) -> list[tuple[str, float]]:
    raw = settings.get("frames")
    if raw:
        return [(str(item["name"]), _s11_scalar("x_m", item["x_m"])) for item in raw]
    # Default: the union of the allowable-curve knots, else 21 even stations.
    knots: set[float] = set()
    for curve in (allowable_sf, allowable_bm):
        if curve:
            knots.update(curve.x_m)
    positions = sorted(knots) if knots else list(np.linspace(0.0, length, 21))
    return [(f"x={xi:g} m", float(xi)) for xi in positions]


def _total_stationary_points(result, wave: WaveLoads, curve) -> list[float]:
    """Use aligned finite still-water and wave results and the solved table, if any."""
    x = finite_values("stations x", result.x_m)
    q = finite_values("weight", result.weight_per_m_t) - finite_values("buoyancy", result.buoyancy_per_m_t)
    sf = finite_values("shear", result.shear_force_t)
    h = np.diff(x)

    def slope(values):
        dv = np.diff(finite_values("wave loads", values))
        return np.divide(dv, h, out=np.zeros_like(dv), where=h > 0)

    found = set()
    for shear, moment in (
        (wave.shear_positive_t, wave.hogging_t_m),
        (wave.shear_negative_t, wave.sagging_t_m),
    ):
        found.update(stationary_points(
            x, q, sf, slope(shear), slope(moment),
            quadratic=-curve(x[:-1], 2) / 2 if curve is not None else ...,
        ))
    return sorted(found)


def _section_modulus(
    settings: dict, result, wave: WaveLoads | None = None
) -> tuple[list, dict, list[str]]:
    """Section screens and properties, plus reasons the check is incomplete."""
    raw = settings.get("section_modulus")
    if raw is None:
        return [], {}, []
    if not isinstance(raw, dict):
        raise ValueError("hull_girder_screening section_modulus must be a mapping")
    yield_mpa = _positive_float(raw, "yield_mpa", "section_modulus.yield_mpa")
    approved = raw.get("approved_sm")
    scantlings = raw.get("scantlings")
    if (approved is None) == (scantlings is None):
        raise ValueError(
            "hull_girder_screening section_modulus needs exactly one of "
            "approved_sm or scantlings"
        )
    properties: dict = {}
    if approved is not None:
        sm_deck = _positive_float(approved, "deck_m3", "approved_sm.deck_m3")
        sm_keel = (
            None
            if approved.get("keel_m3") is None
            else _positive_float(approved, "keel_m3", "approved_sm.keel_m3")
        )
        source = f"approved: {approved.get('source', 'unspecified')}"
    else:
        depth = scantlings.get("depth_m")
        if depth is not None:
            depth = _s11_scalar("depth_m", depth)
        elements = [_element(item, depth) for item in scantlings.get("elements") or []]
        properties = section_properties(elements, depth_m=depth)
        sm_deck = properties["sm_deck_m3"]
        sm_keel = properties["sm_keel_m3"]
        source = "scantlings"
    # The SM screen's own wave block wins; otherwise reuse the S11 inputs
    # from the top-level wave_loads block so they are supplied only once.
    wave_cfg = raw.get("wave")
    if wave_cfg is not None and not wave_cfg:
        raise ValueError(
            "hull_girder_screening section_modulus.wave must not be empty; omit "
            "it to reuse wave_loads"
        )
    if wave_cfg is None and wave is not None:
        wave_cfg = {
            "length_m": wave.length_m,
            "beam_m": wave.beam_m,
            "block_coefficient": wave.block_coefficient,
        }
    screens = section_modulus_screen(
        result, sm_deck, sm_keel, yield_mpa, source, wave=wave_cfg
    )
    open_items = []
    if sm_keel is None:
        open_items.append(
            "section_modulus.approved_sm.keel_m3 is not supplied; only the deck "
            "was checked"
        )
    if raw.get("wave") is not None:  # a reused wave_loads is reported by the router
        rule_length = float(wave_cfg.get("length_m", result.x_m[-1]))
        if not wave_length_applicable(rule_length):
            open_items.append(
                f"section_modulus wave moment: L = {rule_length:g} m is outside "
                "the IACS UR S11 range (90-500 m)"
            )
    return screens, properties, open_items


def _element(item: dict, depth: float | None) -> SectionElement:
    name = str(item.get("name", "element"))
    z_m = _s11_scalar("z_m", item["z_m"])
    supplied = [
        key for key in ("area_m2", "breadth_m", "height_m")
        if item.get(key) is not None
    ]
    if len(supplied) > 1 or (
        supplied == ["area_m2"] and item.get("thickness_m") is not None
    ):
        raise ValueError(
            f"section element {name!r} must use one geometry: area_m2, "
            "breadth_m x thickness_m or height_m x thickness_m"
        )
    half_height = 0.0
    if supplied in (["height_m"], ["breadth_m"]):
        thickness = _positive_float(item, "thickness_m")
        dimension = _positive_float(item, supplied[0])
        if supplied == ["height_m"]:
            half_height = dimension / 2
        elif z_m not in (0.0, depth):
            # Deck and bottom plates may be centred on the moulded lines.
            half_height = thickness / 2
    if depth is not None and (z_m - half_height < -1e-9 or z_m + half_height > depth + 1e-9):
        raise ValueError(f"section element {name!r} extends outside keel to depth_m")
    if item.get("area_m2") is not None:
        return SectionElement(
            name=name, z_m=z_m, area_m2=_s11_scalar("area_m2", item["area_m2"]),
            i_self_m4=_s11_scalar("i_self_m4", item.get("i_self_m4", 0.0)),
        )
    if supplied == ["breadth_m"]:
        return SectionElement.horizontal(name, dimension, thickness, z_m)
    if supplied == ["height_m"]:
        return SectionElement.vertical(name, dimension, thickness, z_m)
    raise ValueError(
        f"section element {name!r} needs area_m2, breadth_m or height_m"
    )


# --------------------------------------------------------------------------- #
# Status / summary
# --------------------------------------------------------------------------- #
def _peak(rows, field: str) -> tuple[float, float] | None:
    """Largest utilisation over ``rows`` and its position, ``(value, x_m)``."""
    values = [(getattr(row, field), row.x_m) for row in rows]
    return max((v for v in values if v[0] is not None), default=None)


def _screening_status(
    result, governing, sm_screens, open_items, limit
) -> tuple[str, list[str]]:
    """Overall status and its reasons: fail, then not_evaluated, then pass."""
    failures = []
    if not result.closure_ok:
        failures.append(
            "weight and buoyancy do not balance within closure_tolerance"
        )
    for name, peak in governing.items():
        if peak is not None and not within_limit(peak[0], limit):
            label = name.replace("_", " ")
            failures.append(
                f"{label} {peak[0]:.3f} at x = {peak[1]:g} m exceeds {limit:g}"
            )
    failures += [
        f"section modulus: {s.location} stress in {s.condition} exceeds the "
        f"permissible stress (utilization {s.check.utilization:.3f})"
        for s in sm_screens
        if not s.check.passes
    ]
    if failures:
        return "fail", failures + open_items
    return ("not_evaluated", list(open_items)) if open_items else ("pass", [])


def _summary(
    result, governing, wave, sm_screens, status, reasons, limit
) -> dict[str, Any]:
    peaks: dict[str, float | None] = {}
    for name, peak in governing.items():
        peaks[f"max_{name}"], peaks[f"x_max_{name}_m"] = peak or (None, None)
    sm_utils = [s.check.utilization for s in sm_screens]
    wave_summary: dict[str, Any] = {}
    if wave is not None:
        wave_summary = {
            "wave_coefficient": wave.wave_coefficient,
            "rule_block_coefficient": wave.rule_block_coefficient,
            "wave_hogging_amidships_t_m": max(wave.hogging_t_m),
            "wave_sagging_amidships_t_m": min(wave.sagging_t_m),
            "wave_applicability_note": wave.applicability_note,
        }
    return {
        "method": "still_water_sf_bm_screening",
        "displacement_t": result.displacement_t,
        "lcg_m": result.lcg_m,
        "max_shear_t": result.max_shear_t,
        "x_max_shear_m": result.x_max_shear_m,
        "max_shear_kn": result.max_shear_t * G_M_S2,
        "max_hogging_t_m": result.max_hogging_t_m,
        "x_max_hogging_m": result.x_max_hogging_m,
        "max_hogging_kn_m": result.max_hogging_t_m * G_M_S2,
        "max_sagging_t_m": result.max_sagging_t_m,
        "x_max_sagging_m": result.x_max_sagging_m,
        "max_sagging_kn_m": result.max_sagging_t_m * G_M_S2,
        "closure_shear_fraction": result.closure_shear_fraction,
        "closure_moment_fraction": result.closure_moment_fraction,
        "closure_ok": result.closure_ok,
        **wave_summary,
        **peaks,
        "max_section_modulus_utilization": max(sm_utils) if sm_utils else None,
        "utilization_limit": limit,
        "demand_scope": (
            "still water"
            if wave is None and all(s.wave_kn_m == 0.0 for s in sm_screens)
            else "still water and S11 wave"
        ),
        "status_reasons": "; ".join(reasons),
        "screening_status": status,
    }


# --------------------------------------------------------------------------- #
# Shared plumbing (sibling-module pattern)
# --------------------------------------------------------------------------- #
def _positive_float(source: dict, name: str, label: str | None = None) -> float:
    label = label or name
    value = source.get(name)
    if value is None:
        raise ValueError(f"hull_girder_screening {label} is required")
    value = _s11_scalar(label, value)
    if value <= 0.0:
        raise ValueError(f"hull_girder_screening {label} must be finite and positive")
    return value


def _output_path(cfg: dict, settings: dict, suffix: str) -> Path:
    output_dir = Path(settings.get("output_dir", "results"))
    if not output_dir.is_absolute():
        output_dir = _config_dir(cfg) / output_dir
    return output_dir / f"{_input_stem(cfg)}_{suffix}"


def _config_dir(cfg: dict) -> Path:
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def _input_stem(cfg: dict) -> str:
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).stem
    return str(cfg.get("basename", "hull_girder_screening"))


def _write_csv(path: Path, rows: list[dict[str, Any]]) -> None:
    if not rows:
        raise ValueError("hull_girder_screening cannot write empty results")
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0].keys()))
        writer.writeheader()
        writer.writerows(rows)


def _display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(REPO_ROOT.resolve()))
    except ValueError:
        return str(resolved)
