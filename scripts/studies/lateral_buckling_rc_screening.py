"""Hobbs screening against the residual-curvature (RC) solver, row by row (#5841).

For every row of ``docs/domains/pipelines/lateral-buckling-rc/rc_length_table.csv``
(the RC solver table of PR #5844), this script evaluates the closed-form
screening digitalmodel already computes for the same pipe, seabed and loads:

* the fully restrained effective force ``S_eff`` (tension positive in the RC
  module, reported here as compression);
* the Hobbs (1984) critical force and utilisation ``S_eff / P0_crit`` of every
  mode (:func:`screen_modes`);
* the Hobbs post-buckle state at ``P0 = S_eff`` (long branch of
  :func:`equilibria_at_temperature`), converted to the RC module's compressive
  wall strain ``M r_o / EI - N_wall / EA`` with
  ``N_wall = -P + p_i A_i - p_e A_o`` and the same index ``strain / (f_y / E)``.
  Below a mode's critical force (utilisation < 1) Hobbs predicts no buckle; the
  mode then takes the straight-pipe state ``P = S_eff``, ``M = 0`` (axial strain
  only), so its index stays finite and ``hobbs_<mode>_below_rc`` is a real
  comparison: True when the RC section buckles past the straight-pipe strain.

It writes ``screening_benchmark.csv`` beside the RC table and prints the
per-case Hobbs table of ``screening-benchmark.md``.  A Hobbs index below the RC solver index marks the screening as
non-conservative for that row (column ``hobbs_<mode>_below_rc``).

Usage::

    python scripts/studies/lateral_buckling_rc_screening.py [--out DIR]
"""
from __future__ import annotations

import argparse
import csv
import math
import numbers
from dataclasses import replace
from pathlib import Path

from digitalmodel.subsea.pipeline.global_buckling import (
    HobbsMode,
    PipeSection,
    SoilResistance,
    equilibria_at_temperature,
    screen_modes,
)
from digitalmodel.subsea.pipeline.global_buckling.residual_curvature import (
    TABLE_CASES,
    OperatingLoads,
    RCPipe,
    fully_restrained_force,
)

DEFAULT_DIR = Path("docs/domains/pipelines/lateral-buckling-rc")
MODES = (HobbsMode.MODE_1, HobbsMode.MODE_2, HobbsMode.MODE_3,
         HobbsMode.MODE_4, HobbsMode.INFINITE)
# Loads of the committed RC table (scripts/studies/lateral_buckling_rc_table.py).
TABLE_LOADS = OperatingLoads(as_laid_internal_pressure_pa=0.0,
                             external_pressure_pa=1e6)


def hobbs_pipe(pipe: RCPipe) -> PipeSection:
    """The RC pipe as a Hobbs section (same A_s, I, r_o, W and alpha)."""
    return PipeSection(
        e_modulus_pa=pipe.e_modulus_pa,
        area_m2=pipe.area_m2,
        inertia_m4=pipe.inertia_m4,
        outer_radius_m=pipe.od_m / 2.0,
        submerged_weight_N_m=pipe.submerged_weight_N_m,
        thermal_expansion_per_K=pipe.expansion_per_K,
    )


def hobbs_screening(pipe: RCPipe, loads: OperatingLoads, mu_l: float,
                    mu_a: float) -> dict:
    """Closed-form screening of one case in the RC module's strain convention."""
    s_eff = -fully_restrained_force(pipe, loads)  # compression positive
    hp = hobbs_pipe(pipe)
    soil = SoilResistance(axial_friction=mu_a, lateral_friction=mu_l)
    eps_y = pipe.smys_pa / pipe.e_modulus_pa
    p_i = loads.internal_pressure_at(1.0)
    p_e = loads.external_pressure_pa
    a_o = math.pi / 4.0 * pipe.od_m**2
    out: dict = {"s_eff_N": s_eff}
    screens = {s.mode: s for s in screen_modes(hp, soil, s_eff)}
    out["governing_mode"] = min(
        screens.values(), key=lambda s: s.critical_state.far_field_force_N
    ).mode.value
    d_t_equiv = s_eff / (hp.EA * hp.thermal_expansion_per_K)
    for mode in MODES:
        tag = mode.value
        out[f"hobbs_{tag}_p0_crit_N"] = screens[mode].critical_state.far_field_force_N
        out[f"hobbs_{tag}_utilisation"] = screens[mode].utilisation
        states = equilibria_at_temperature(hp, soil, d_t_equiv, mode)
        if states:  # long (post-snap) branch, or the turning point itself
            state = states[-1]
            force, moment = state.buckle_force_N, state.max_moment_Nm
            length, amplitude = state.buckle_length_m, state.amplitude_m
        else:  # below this mode's critical force: the pipe stays straight
            force, moment, length, amplitude = s_eff, 0.0, 0.0, 0.0
        n_wall = -force + p_i * pipe.internal_area_m2 - p_e * a_o
        strain = moment * (pipe.od_m / 2.0) / pipe.ei_Nm2 - n_wall / pipe.ea_N
        out[f"hobbs_{tag}_buckled"] = bool(states)
        out[f"hobbs_{tag}_length_m"] = length
        out[f"hobbs_{tag}_amplitude_m"] = amplitude
        out[f"hobbs_{tag}_strain"] = strain
        out[f"hobbs_{tag}_index"] = strain / eps_y
    return out


RC_COLUMNS = ("case", "lateral_friction", "axial_friction", "temperature_rise_K",
              "rc_length_m", "converged", "peak_index", "peak_location")


def _finite(r: dict, key: str) -> float:
    value = _number(r, key)
    if not math.isfinite(value):
        raise ValueError(f"RC row {r['case']!r}: {key} is not finite ({r[key]!r})")
    return value


def _number(r: dict, key: str) -> float:
    try:
        return float(r[key])
    except (TypeError, ValueError):  # None from a short CSV row, '' or text
        raise ValueError(
            f"RC row {r['case']!r}: {key} is not a number ({r[key]!r})") from None


def compare(rc_rows: list[dict], pipe: RCPipe | None = None,
            loads: OperatingLoads = TABLE_LOADS) -> list[dict]:
    """One output row per RC table row: RC index beside every Hobbs index.

    Accepted input: rows with every ``RC_COLUMNS`` key; numbers as text or
    real scalars (float, int, NumPy types); ``converged`` as ``True``/``False``.
    Any S_eff >= 0 is valid; a mode below its critical force uses the
    straight-pipe index (see the module docstring).  A missing RC column, a
    value that is not a number, or a non-finite input of a converged row
    raises ``ValueError``: a NaN index would otherwise make every ``below_rc`` flag
    silently False.
    """
    pipe = pipe or RCPipe()
    cache: dict = {}
    rows = []
    for r in rc_rows:
        missing = [c for c in RC_COLUMNS if c not in r]
        if missing:
            raise ValueError(f"RC row is missing columns {missing}")
        key = (_finite(r, "lateral_friction"), _finite(r, "axial_friction"),
               _finite(r, "temperature_rise_K"))
        if key not in cache:
            cache[key] = hobbs_screening(
                pipe, replace(loads, temperature_rise_K=key[2]), key[0], key[1]
            )
        h = cache[key]
        converged = str(r["converged"]) == "True"
        # A non-converged row may carry NaN; it is never counted as a bound.
        rc_index = _finite(r, "peak_index") if converged else _number(r, "peak_index")
        row = {
            "case": r["case"],
            "rc_length_m": _finite(r, "rc_length_m"),
            "rc_converged": converged,
            "rc_peak_index": rc_index,
            "rc_peak_location": r["peak_location"],
            "s_eff_N": h["s_eff_N"],
            "governing_mode": h["governing_mode"],
        }
        for mode in MODES:
            tag = mode.value
            row[f"hobbs_{tag}_utilisation"] = h[f"hobbs_{tag}_utilisation"]
            row[f"hobbs_{tag}_index"] = h[f"hobbs_{tag}_index"]
            row[f"hobbs_{tag}_below_rc"] = h[f"hobbs_{tag}_index"] < rc_index
        rows.append(row)
    return rows


def _format_value(v) -> str:
    if isinstance(v, (bool, str)) or v is None:
        return str(v)
    if isinstance(v, numbers.Integral):  # int, numpy.int32, ...
        return str(int(v))
    if isinstance(v, numbers.Real):  # float, numpy.float32, ...
        return f"{float(v):.6g}"
    return str(v)  # numpy.bool_ prints True / False


def format_row(row: dict) -> dict:
    """A compare() row as written to the CSV: reals at six significant digits."""
    return {k: _format_value(v) for k, v in row.items()}


def read_rc_table(path: Path) -> list[dict]:
    with path.open(newline="", encoding="utf-8") as fh:
        return list(csv.DictReader(fh))


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--out", type=Path, default=DEFAULT_DIR)
    args = ap.parse_args(argv)
    rows = compare(read_rc_table(args.out / "rc_length_table.csv"))
    if not rows:
        raise SystemExit("rc_length_table.csv has no data rows")
    with (args.out / "screening_benchmark.csv").open("w", newline="", encoding="utf-8") as fh:
        w = csv.DictWriter(fh, fieldnames=list(rows[0]))
        w.writeheader()
        for r in rows:
            w.writerow(format_row(r))
    pipe = RCPipe()
    md = [
        "| Case | S_eff [kN] | Governing mode | Utilisation (mode 3) "
        "| Hobbs index, modes 1 / 2 / 3 / 4 / periodic |",
        "|---|---|---|---|---|",
    ]
    for name, mu_l, mu_a, d_t in TABLE_CASES:
        h = hobbs_screening(pipe, replace(TABLE_LOADS, temperature_rise_K=d_t),
                            mu_l, mu_a)
        md.append(
            f"| {name} | {h['s_eff_N'] / 1e3:.1f} | {h['governing_mode']} "
            f"| {h['hobbs_3_utilisation']:.3f} | "
            + " / ".join(f"{h[f'hobbs_{m.value}_index']:.3f}" for m in MODES)
            + " |"
        )
    print("\n".join(md))
    below = [r for r in rows if r["rc_converged"] and r["hobbs_3_below_rc"]]
    print(f"{len(rows)} rows; governing-mode (3) Hobbs index below the RC "
          f"solver in {len(below)} converged rows")
    for m in MODES:
        n = sum(r[f"hobbs_{m.value}_below_rc"] for r in rows if r["rc_converged"])
        print(f"  mode {m.value}: below RC in {n} rows")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
