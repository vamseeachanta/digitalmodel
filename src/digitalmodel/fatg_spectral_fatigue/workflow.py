"""Durable workflow: legacy FATG closed-form spectral fatigue.

Wires the ported legacy FATG method (``digitalmodel.fatigue.fatg``) into a
registry workflow: stress RAO x Bretschneider (Tz-parameterised, evaluated on
the RAO's own frequency grid) x wave scatter table x directional spreading x
one-slope S-N -> Miner damage per year.

This complements ``rao_spectral_fatigue`` (which builds a stress PSD on a
generated spectral grid and applies Dirlik/narrow-band closed forms): the FATG
chain instead reproduces the legacy Fortran program's arithmetic exactly --
significant-response trapezoid, three-block Rayleigh discretisation and the
fixed 0/45/90-degree spreading matrix -- so results are traceable to the
validated legacy tool.

The screen requires the spectral peak inside the supplied band for each
exposed state. A refined integration with shape-preserving cubic (PCHIP)
RAO interpolation checks grid sensitivity: it starts at 16 subdivisions per
interval and doubles up to 1024 until the summed absolute change of the
sea-state damage contributions between two successive grids is within 0.1%
of the annual damage. Summing absolute per-state changes stops errors of
opposite sign in different sea states from cancelling in the total. The
supplied ordinates are kept exactly. A legacy pass is withheld ("not
established") if the refinement does not converge, if the legacy annual
damage differs from the converged one by more than 1%, or if the converged
life falls below the requirement. Neither grid establishes
response outside the supplied band.

Accepted inputs: every number must be real and finite (booleans, NumPy
booleans, None, NaN, infinity, complex, datetime/timedelta and text are
refused by ``digitalmodel.common.validate``); design life, DFF factor, Hs,
Tz and a custom S-N intercept and slope positive; spreading weights and RAO
ordinates non-negative; RAO frequencies strictly increasing and covering the
spectral peak of every exposed sea state.

Config schema (YAML basename ``fatg_spectral_fatigue``)::

    basename: fatg_spectral_fatigue
    fatg_spectral_fatigue:
      design_life_years: 20.0
      dff: 1.0
      sn_curve: F                # legacy E/F/T (psi), or {log10_a: ..., slope: 3.0}
      member_type: general       # general | chord | diagonal
      rao:
        omega_rad_per_s: [ ... ] # strictly increasing (legacy decks used 18 points)
        stress_per_wave_height: [ ... ]  # stress RAO ordinate, per unit wave height
      sea_states:
        - hs: 3.0
          tz: 5.0
          occurrence_fraction: 0.55
          spreading: {p0: 0.6, p45: 0.3, p90: 0.1}   # omit for uniform mode
      output_dir: results

Units: consistent with the S-N intercept (the legacy E/F/T constants are psi;
Hs in the RAO's wave-height unit; Tz in seconds).
"""

from __future__ import annotations

import csv
import math
from pathlib import Path
from typing import Any

import numpy as np
from scipy.interpolate import PchipInterpolator

from digitalmodel.common import validate as _v
from digitalmodel.fatigue.design_fatigue_factor import required_calculated_life
from digitalmodel.fatigue.fatg import (
    FATG_SN_CURVES,
    FatgSeaState,
    fatg_annual_damage,
    validate_occurrence,
    validate_occurrences,
    validate_spreading,
)
from digitalmodel.common.limits import within_limit

REPO_ROOT = Path(__file__).resolve().parents[3]


def router(cfg: dict) -> dict:
    settings = cfg.get("fatg_spectral_fatigue") or {}
    design_life_years = _positive_float(settings, "design_life_years")
    dff = _positive_float(settings, "dff")
    required_years = required_calculated_life(design_life_years, dff)
    sn_curve, log10_a, slope = _sn_curve(settings)
    member_type = str(settings.get("member_type", "general")).strip().lower()
    omega, stress_rao = _rao(settings)
    sea_states = _sea_states(settings)

    for index, state in enumerate(sea_states):
        # Maximum of w^-5 exp(-700 / (Tz w)^4).
        peak = (4 * 700 / 5)**0.25 / state.tz
        if state.occurrence and not (omega and omega[0] <= peak <= omega[-1]):
            raise ValueError(f"sea_states[{index}] spectral peak {peak:g} rad/s outside RAO band")

    def integrate(frequencies, response):
        return fatg_annual_damage(
            frequencies, response, sea_states, sn_curve=sn_curve,
            log10_a=log10_a, slope=slope, member_type=member_type,
        )

    result = integrate(omega, stress_rao)
    refined, refined_converged = _converged_refinement(integrate, omega, stress_rao)
    grid_agrees = abs(result.annual_damage / refined.annual_damage - 1) <= GRID_TOLERANCE
    fatigue_life_years = result.fatigue_life_years
    margin = fatigue_life_years / required_years
    screening_status = "pass" if within_limit(1.0, margin) else "fail"
    if screening_status == "pass" and (
        not refined_converged or not grid_agrees or not within_limit(required_years, refined.fatigue_life_years)
    ):
        screening_status = "not established"

    rows = [
        {
            "sea_state_index": index,
            "hs": item.hs,
            "tz": item.tz,
            "tp": item.tp,
            "occurrence_fraction": item.occurrence,
            "significant_stress_range": item.significant_stress_range,
            "damage_per_year": item.damage_per_year,
        }
        for index, item in enumerate(result.sea_states)
    ]
    summary = {
        "method": "fatg_closed_form_narrow_band",
        "member_type": member_type,
        "sn_log10_a": log10_a if log10_a is not None else FATG_SN_CURVES[sn_curve],
        "sn_slope": slope,
        "annual_damage": result.annual_damage,
        "occurrence_fraction_total": math.fsum(state.occurrence for state in sea_states),
        "fatigue_life_years": fatigue_life_years,
        "life_used_percent_1yr": result.life_used_percent_1yr,
        "life_used_percent_10yr": result.life_used_percent_10yr,
        "required_life_years": required_years,
        "margin": margin,
        "refined_life_years": refined.fatigue_life_years,
        "refined_subdivisions": refined_converged or None,
        "grid_agrees_within_1pct": grid_agrees,
        "screening_status": screening_status,
        "passes": screening_status == "pass",
    }

    csv_path = _output_path(cfg, settings, "fatg_spectral_fatigue.csv")
    summary_path = _output_path(cfg, settings, "fatg_spectral_fatigue_summary.csv")
    _write_csv(csv_path, rows)
    _write_csv(summary_path, [summary])

    cfg["fatg_spectral_fatigue"] = {
        "design_life_years": design_life_years,
        "dff": dff,
        **summary,
        "sea_states": rows,
        "results_csv": _display_path(csv_path),
        "summary_csv": _display_path(summary_path),
    }
    cfg["screening_status"] = screening_status
    return cfg


GRID_TOLERANCE = 0.01  # coarse against converged refined annual damage
CONVERGENCE_TOLERANCE = 0.001  # successive halvings of the refined step
MIN_SUBDIVISIONS = 16
MAX_SUBDIVISIONS = 1024


def _refined_response(
    omega: list[float], stress_rao: list[float], subdivisions: int
) -> tuple[list[float], list[float]]:
    """Grid with ``subdivisions`` steps per RAO interval and its PCHIP response.

    The supplied ordinates are kept exactly at the supplied frequencies. PCHIP
    is monotone on each interval, so every interpolated ordinate is clipped to
    the interval's supplied end values; this only removes rounding (for
    example ``-4.5e-14`` beside a supplied zero).
    """
    x = np.asarray(omega, dtype=float)
    y = np.asarray(stress_rao, dtype=float)
    grid = np.linspace(x[:-1], x[1:], subdivisions, endpoint=False, axis=1)
    values = PchipInterpolator(x, y)(grid)
    values = np.clip(values, np.minimum(y[:-1], y[1:])[:, None],
                     np.maximum(y[:-1], y[1:])[:, None])
    grid[:, 0] = x[:-1]
    values[:, 0] = y[:-1]
    return (np.concatenate((grid.ravel(), x[-1:])).tolist(),
            np.concatenate((values.ravel(), y[-1:])).tolist())


def _contribution_change(trial, reference) -> float:
    """Summed absolute change of sea-state damages, relative to ``reference``.

    ``sum_i |d_i(trial) - d_i(reference)| / D(reference)``. A total-only
    comparison lets errors of opposite sign in two sea states cancel; this
    measure bounds every state's change and is never below the relative
    change of the total. Both results come from the same sea-state list, so
    the contributions pair by index; ``D(reference)`` is positive because
    ``fatg_annual_damage`` refuses a zero total.
    """
    change = math.fsum(
        abs(a.damage_per_year - b.damage_per_year)
        for a, b in zip(trial.sea_states, reference.sea_states, strict=True)
    )
    return change / reference.annual_damage


def _converged_refinement(integrate, omega, stress_rao):
    """Refined integration halved until every sea-state damage settles.

    Starts at 16 subdivisions per RAO interval and doubles up to 1024. Returns
    the finest result and the subdivision count at which two successive
    results agreed within 0.1% by :func:`_contribution_change`, or 0 when
    they never did.
    """
    subdivisions = MIN_SUBDIVISIONS
    previous = integrate(*_refined_response(omega, stress_rao, subdivisions))
    while subdivisions < MAX_SUBDIVISIONS:
        subdivisions *= 2
        current = integrate(*_refined_response(omega, stress_rao, subdivisions))
        if _contribution_change(previous, current) <= CONVERGENCE_TOLERANCE:
            return current, subdivisions
        previous = current
    return previous, 0


def _sn_curve(settings: dict[str, Any]) -> tuple[str | None, float | None, float]:
    sn = settings.get("sn_curve", "F")
    if isinstance(sn, dict):
        log10_a = _positive_float(sn, "log10_a", "sn_curve.log10_a")
        slope = _positive_float(sn, "slope", "sn_curve.slope") if "slope" in sn else 3.0
        return None, log10_a, slope
    name = str(sn).strip().upper()
    if name not in FATG_SN_CURVES:
        raise ValueError(
            "fatg_spectral_fatigue sn_curve must be one of "
            f"{sorted(FATG_SN_CURVES)} or a {{log10_a, slope}} mapping; got {sn!r}"
        )
    return name, None, 3.0


def _rao(settings: dict[str, Any]) -> tuple[list[float], list[float]]:
    rao = settings.get("rao")
    if not isinstance(rao, dict):
        raise ValueError("fatg_spectral_fatigue rao mapping is required")
    omega = rao.get("omega_rad_per_s")
    stress = rao.get("stress_per_wave_height")
    if not isinstance(omega, list) or not isinstance(stress, list):
        raise ValueError(
            "fatg_spectral_fatigue rao needs list omega_rad_per_s and "
            "stress_per_wave_height"
        )
    arrays = []
    for name, values in (("omega_rad_per_s", omega), ("stress_per_wave_height", stress)):
        converted = []
        for index, value in enumerate(values):
            label = f"fatg_spectral_fatigue rao.{name}"
            try:
                number = _v.finite(label, value)
            except (TypeError, ValueError, OverflowError) as exc:
                raise ValueError(f"{label} values must be finite; invalid at index [{index}]") from exc
            converted.append(number)
        arrays.append(converted)
    return arrays[0], arrays[1]


def _sea_states(settings: dict[str, Any]) -> list[FatgSeaState]:
    raw = settings.get("sea_states")
    if not isinstance(raw, list) or not raw:
        raise ValueError("fatg_spectral_fatigue sea_states must be a non-empty list")
    states: list[FatgSeaState] = []
    occurrences: list[float] = []
    for index, item in enumerate(raw):
        if not isinstance(item, dict):
            raise ValueError(f"sea_states[{index}] must be a mapping")
        label = f"sea_states[{index}]"
        hs = _positive_float(item, "hs", f"{label}.hs")
        tz = _positive_float(item, "tz", f"{label}.tz")
        occurrence = _occurrence_fraction(item, label, len(raw))
        occurrences.append(occurrence)
        spreading = None
        if item.get("spreading") is not None:
            spread = item["spreading"]
            if not isinstance(spread, dict):
                raise ValueError(f"{label}.spreading must be a mapping (p0/p45/p90)")
            spreading = (
                _non_negative_float(spread, "p0", f"{label}.spreading.p0"),
                _non_negative_float(spread, "p45", f"{label}.spreading.p45"),
                _non_negative_float(spread, "p90", f"{label}.spreading.p90"),
            )
            validate_spreading(spreading, f"fatg_spectral_fatigue {label}.spreading")
        states.append(
            FatgSeaState(hs=hs, tz=tz, occurrence=occurrence, spreading=spreading)
        )
    validate_occurrences(occurrences, "occurrence_fraction")
    return states


def _occurrence_fraction(item: dict[str, Any], label: str, n_states: int) -> float:
    """Fraction of the year in one sea state under the FATG exposure cap.

    An omitted fraction means a full year and is allowed only for a single
    sea state; a multi-state table needs every fraction stated.
    """
    name = f"fatg_spectral_fatigue {label}.occurrence_fraction"
    if "occurrence_fraction" not in item:
        if n_states == 1:
            return 1.0
        raise ValueError(f"{name} is required when there is more than one sea state")
    return validate_occurrence(item["occurrence_fraction"], name)


def _positive_float(
    source: dict[str, Any], name: str, label: str | None = None
) -> float:
    label = label or name
    value = source.get(name)
    if value is None:
        raise ValueError(f"fatg_spectral_fatigue {label} is required")
    try:
        return _v.positive(f"fatg_spectral_fatigue {label}", value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _non_negative_float(source: dict[str, Any], name: str, label: str) -> float:
    value = source.get(name)
    if value is None:
        raise ValueError(f"fatg_spectral_fatigue {label} is required")
    try:
        return _v.non_negative(f"fatg_spectral_fatigue {label}", value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _output_path(cfg: dict, settings: dict[str, Any], suffix: str) -> Path:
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
    return str(cfg.get("basename", "fatg_spectral_fatigue"))


def _write_csv(path: Path, rows: list[dict[str, Any]]) -> None:
    if not rows:
        raise ValueError("fatg_spectral_fatigue cannot write empty results")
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
