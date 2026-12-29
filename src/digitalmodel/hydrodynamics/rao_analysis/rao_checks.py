"""Checks of OrcaFlex displacement RAOs read from a vessel type (#36).

ABOUTME: Unit, table-definition, location, long-wave amplitude and long-wave phase checks
ABOUTME: of OrcaFlex vessel-type displacement RAOs; replaces the five RAOAnalysis stubs.

The five checks take one OrcaFlex vessel type as read from a data file (a ``VesselTypes``
entry) with the model length unit added as ``LengthUnits`` (m or ft, from General).
They refuse what they cannot read instead of passing it:

- ``check_units``: the six RAO convention keys and the six positive-direction keys of
  the vessel type are present and hold values this module converts (rotation units,
  wave unit, period or frequency axis, phase units, phase lead or lag, phase relative
  to the crest; each motion positive in the default or the opposite direction).
- ``check_definitions``: the displacement RAO table of one draught has the period or
  frequency column and the twelve amplitude and phase columns, every row has thirteen
  numbers, no amplitude is negative, and no direction or period is repeated.
- ``check_locations``: the RAO origin and the phase origin are three numbers each
  (``~`` in the phase origin is reported as not given).
- ``check_amplitudes``: in long waves a free-floating body follows the water surface.
  Surge, sway, heave, roll and pitch amplitudes are compared with the closed-form
  long-wave limits of ``hydrodynamics.diffraction.long_wave_limits`` (``expected_rao``
  and ``judge``) at every period whose wavelength exceeds the stated multiple of the
  body length. Yaw is not compared: that module gives only an approximate slender-body
  comparator for it.
- ``check_phases``: the phase of the same five motions against the long-wave phase of
  the surface motion, where the heading component of the motion is at least
  ``minimum_heading_factor``.

Directions are the direction of wave travel from the vessel +x axis (OrcaFlex). Rows are
converted to surge forward, sway to port, heave up, roll starboard down and pitch bow
down (right-handed about x and y); a motion whose vessel type gives the opposite
positive direction has 180 deg added to its phase. A long-wave
surface ``eta = a cos(w t)`` at the phase origin gives, as phase lag after the crest:
heave 0 deg; surge and sway 90 deg when the heading component is positive and 270 deg
when it is negative; roll (``+d eta/dy``) the same as sway; pitch (``-d eta/dx``) 270 deg
when cos(heading) is positive and 90 deg when negative. A phase origin away from the
RAO origin adds ``k (r_rao - r_phase) . e`` to the lag. Orcina's A05 semisubmersible
example (``docs/domains/orcaflex/library/model_library/a05_catenary_with_semisub``)
shows these phases at its longest periods.

A comparison inside the tolerance is ``not_implausible``; it is not a validation of the
RAOs. The tolerances, the body length and the wavelength screen are the caller's: no
default limit is assumed.
"""
from __future__ import annotations

import math
from typing import Any

from digitalmodel.common import validate
from digitalmodel.hydrodynamics.diffraction.long_wave_limits import (
    expected_rao,
    judge,
    wavenumber,
)

__all__ = [
    "DOFS",
    "check_amplitudes",
    "check_definitions",
    "check_locations",
    "check_phases",
    "check_units",
    "expected_phase_lag",
]

DOFS = ("surge", "sway", "heave", "roll", "pitch", "yaw")
_CHECKED = ("surge", "sway", "heave", "roll", "pitch")
_ROTATIONS = ("roll", "pitch", "yaw")

# Convention keys of an OrcaFlex vessel type and the values this module converts.
_CONVENTIONS = {
    "RAOResponseUnits": ("degrees", "radians"),
    "RAOWaveUnit": ("amplitude",),
    "WavesReferredToBy": ("period (s)", "frequency (rad/s)", "frequency (Hz)"),
    "RAOPhaseUnitsConvention": ("degrees", "radians"),
    "RAOPhaseConvention": ("lags", "leads"),
    "RAOPhaseRelativeToConvention": ("crest",),
}
# Positive-direction keys: motion, the direction this module uses, the opposite one.
_DIRECTIONS = {
    "SurgePositive": ("surge", "forward", "aft"),
    "SwayPositive": ("sway", "port", "starboard"),
    "HeavePositive": ("heave", "up", "down"),
    "RollPositiveStarboard": ("roll", "down", "up"),
    "PitchPositiveBow": ("pitch", "down", "up"),
    "YawPositiveBow": ("yaw", "port", "starboard"),
}
_ALL_CONVENTIONS = {
    **_CONVENTIONS,
    **{key: (used, opposite) for key, (_dof, used, opposite) in _DIRECTIONS.items()},
}
_X_COLUMNS = ("RAOPeriodOrFrequency", "RAOPeriodOrFreq")
_VALUE_COLUMNS = tuple(
    f"RAO{dof.capitalize()}{part}" for dof in DOFS for part in ("Amp", "Phase")
)


def _metres_per_unit(vessel_type: dict) -> float:
    units = vessel_type.get("LengthUnits")
    if units == "m":
        return 1.0
    if units == "ft":
        return 0.3048  # international foot
    raise ValueError("supply model LengthUnits (m or ft) on the vessel type")


def check_units(vessel_type: dict) -> dict:
    """Return the RAO conventions of ``vessel_type``; refuse missing or unconverted ones."""
    if not isinstance(vessel_type, dict):
        raise TypeError("vessel_type must be one OrcaFlex VesselTypes entry (a mapping)")
    _metres_per_unit(vessel_type)
    missing = [key for key in _ALL_CONVENTIONS if vessel_type.get(key) is None]
    unsupported = [
        f"{key}={vessel_type[key]!r} (converted: {', '.join(allowed)})"
        for key, allowed in _ALL_CONVENTIONS.items()
        if key not in missing and str(vessel_type[key]).strip() not in allowed
    ]
    problems = []
    if missing:
        problems.append(f"missing convention keys: {', '.join(missing)}")
    if unsupported:
        problems.append(f"values this check does not convert: {'; '.join(unsupported)}")
    if problems:
        raise ValueError(
            f"vessel type {vessel_type.get('Name')!r}: " + "; ".join(problems)
        )
    return {key: str(vessel_type[key]).strip() for key in _ALL_CONVENTIONS}


def _draught(vessel_type: dict, draught: str | None) -> dict:
    draughts = vessel_type.get("Draughts") or []
    names = [d.get("Name") for d in draughts]
    if draught is None:
        if len(draughts) != 1:
            raise ValueError(
                f"vessel type {vessel_type.get('Name')!r} has draughts {names}; name one"
            )
        return draughts[0]
    if draught not in names:
        raise ValueError(f"draught {draught!r} not in vessel type draughts {names}")
    if names.count(draught) != 1:
        raise ValueError(f"ambiguous draught name {draught!r}")
    return draughts[names.index(draught)]


def _number(value: Any) -> float:
    if isinstance(value, str) and value.strip().lower() == "infinity":
        return math.inf
    try:
        result = validate.real("RAO value", value)
    except TypeError as exc:
        raise ValueError(f"not a number: {value!r}") from exc
    if math.isnan(result):
        raise ValueError("not a number: nan")
    return result


def _period_s(x: float, axis: str) -> float:
    if axis == "period (s)":
        return x
    if x == 0.0:
        return math.inf
    if axis == "frequency (rad/s)":
        return 2.0 * math.pi / x
    return 1.0 / x  # frequency (Hz)


def check_definitions(vessel_type: dict, draught: str | None = None) -> dict:
    """Read and check the displacement RAO table of one draught.

    Supply one vessel mapping and optionally a unique draught name. Headings
    are finite real degrees, distinct modulo 360 to an absolute 1e-12 deg.
    Rows require a nonnegative axis value (infinity allowed for period),
    finite nonnegative amplitudes and finite real phases.

    Returns ``{"draught", "conventions", "rows"}``. Each row holds ``direction_deg``,
    ``period_s`` (``inf`` for an infinite period), and per motion ``<dof>_amp`` (m/m for
    translations, rad/m for rotations) and ``<dof>_lag_deg`` (phase lag after the crest,
    degrees). Every problem found is listed in one ``ValueError``.
    """
    conventions = check_units(vessel_type)
    if draught is not None and (not isinstance(draught, str) or not draught.strip()):
        raise ValueError("draught must be a nonempty name")
    selected = _draught(vessel_type, draught)
    raos = (selected.get("DisplacementRAOs") or {}).get("RAOs") or []
    name = selected.get("Name")
    if not raos:
        raise ValueError(f"draught {name!r} has no displacement RAOs")

    problems: list[str] = []
    rows: list[dict] = []
    directions_seen: set[float] = set()
    axis = conventions["WavesReferredToBy"]
    to_rad = math.pi / 180.0 if conventions["RAOResponseUnits"] == "degrees" else 1.0
    to_rad_per_m = to_rad / _metres_per_unit(vessel_type)
    phase_to_deg = 1.0 if conventions["RAOPhaseUnitsConvention"] == "degrees" else 180.0 / math.pi
    lag_sign = 1.0 if conventions["RAOPhaseConvention"] == "lags" else -1.0
    reversed_lag = {
        dof: 180.0 if conventions[key] == opposite else 0.0
        for key, (dof, _used, opposite) in _DIRECTIONS.items()
    }

    for entry in raos:
        direction = entry.get("RAODirection")
        header = [key for key in entry if key != "RAODirection"]
        if direction is None or len(header) != 1:
            problems.append(f"entry {entry!r:.80} has no RAODirection or no single data header")
            continue
        try:
            direction = _number(direction)
            if not math.isfinite(direction):
                raise ValueError("must be finite")
            direction %= 360.0
        except ValueError as error:
            problems.append(f"RAODirection {error}")
            continue
        if any(abs(math.remainder(direction - other, 360.0)) <= 1e-12
               for other in directions_seen):
            problems.append(f"direction {direction:g} deg is given twice")
        directions_seen.add(direction)
        columns = tuple(part.strip() for part in header[0].split(","))
        if len(columns) != 13 or columns[0] not in _X_COLUMNS or columns[1:] != _VALUE_COLUMNS:
            problems.append(
                f"direction {direction:g} deg: columns {list(columns)} are not the period or "
                f"frequency column followed by {list(_VALUE_COLUMNS)}"
            )
            continue
        if not entry[header[0]]:
            problems.append(f"direction {direction:g} deg has no rows")
        periods_seen: set[float] = set()
        for index, raw in enumerate(entry[header[0]] or []):
            where = f"direction {direction:g} deg, row {index + 1}"
            if not isinstance(raw, (list, tuple)) or len(raw) != 13:
                problems.append(f"{where}: expected 13 values, got {raw!r}")
                continue
            try:
                values = [_number(v) for v in raw]
            except ValueError as error:
                problems.append(f"{where}: {error}")
                continue
            x = values[0]
            if x < 0.0 or (math.isinf(x) and axis != "period (s)"):
                problems.append(f"{where}: {axis} {x!r} is not a non-negative finite value")
                continue
            period = _period_s(x, axis)
            if period in periods_seen:
                problems.append(f"{where}: period {period:g} s is given twice")
            periods_seen.add(period)
            row = {"direction_deg": direction, "period_s": period}
            for i, dof in enumerate(DOFS):
                amp, phase = values[1 + 2 * i], values[2 + 2 * i]
                if amp < 0.0 or math.isinf(amp) or math.isinf(phase):
                    problems.append(f"{where}: {dof} amplitude {amp!r} or phase {phase!r} invalid")
                row[f"{dof}_amp"] = amp * (to_rad_per_m if dof in _ROTATIONS else 1.0)
                row[f"{dof}_lag_deg"] = (lag_sign * phase * phase_to_deg + reversed_lag[dof]) % 360.0
            rows.append(row)
    if problems:
        raise ValueError(f"draught {name!r} displacement RAOs: " + "; ".join(problems))
    if not rows:
        raise ValueError(f"draught {name!r} displacement RAOs hold no rows")
    return {"draught": name, "conventions": conventions, "rows": rows}


def check_locations(vessel_type: dict, draught: str | None = None) -> dict:
    """RAO origin and phase origin of one draught's displacement RAOs, in metres.

    The RAO origin must be three finite numbers. A phase-origin component given as ``~``
    is returned as ``None`` and ``phase_origin_given`` is False for it.
    """
    selected = _draught(vessel_type, draught)
    scale = _metres_per_unit(vessel_type)
    disp = selected.get("DisplacementRAOs") or {}
    name = selected.get("Name")
    origin = disp.get("RAOOrigin")
    if not isinstance(origin, (list, tuple)) or len(origin) != 3:
        raise ValueError(f"draught {name!r}: RAOOrigin {origin!r} is not three numbers")
    try:
        rao_origin = [_number(v) * scale for v in origin]
    except ValueError as error:
        raise ValueError(f"draught {name!r}: RAOOrigin {error}") from None
    if not all(math.isfinite(v) for v in rao_origin):
        raise ValueError(f"draught {name!r}: RAOOrigin {origin!r} is not finite")
    phase = disp.get("PhaseOrigin", [None, None, None])
    if not isinstance(phase, (list, tuple)) or len(phase) != 3:
        raise ValueError(f"draught {name!r}: PhaseOrigin {phase!r} is not three entries")
    phase_origin: list[float | None] = []
    for value in phase:
        if value is None:
            phase_origin.append(None)
            continue
        try:
            number = _number(value) * scale
        except ValueError as error:
            raise ValueError(f"draught {name!r}: PhaseOrigin {error}") from None
        if not math.isfinite(number):
            raise ValueError(f"draught {name!r}: PhaseOrigin {phase!r} is not finite")
        phase_origin.append(number)
    return {
        "draught": name,
        "rao_origin_m": rao_origin,
        "phase_origin_m": phase_origin,
        "phase_origin_given": [v is not None for v in phase_origin],
    }


def _components(heading_deg: float) -> tuple[float, float]:
    beta = math.radians(heading_deg)
    cosine, sine = math.cos(beta), math.sin(beta)
    return (0.0 if abs(cosine) < 1e-12 else cosine, 0.0 if abs(sine) < 1e-12 else sine)


def _heading_factor(dof: str, heading_deg: float) -> float:
    cosine, sine = _components(heading_deg)
    return {"surge": cosine, "sway": sine, "heave": 1.0, "roll": sine, "pitch": -cosine}[dof]


def expected_phase_lag(dof: str, heading_deg: float) -> float | None:
    """Long-wave phase lag (deg, after the crest at the phase origin) of ``dof``.

    ``None`` where the heading component of the motion is zero (no phase defined).
    """
    if dof not in _CHECKED:
        raise ValueError(f"no long-wave phase for {dof!r}; checked motions: {_CHECKED}")
    factor = _heading_factor(dof, heading_deg)
    if factor == 0.0:
        return None
    if dof == "heave":
        return 0.0
    return 90.0 if factor > 0.0 else 270.0


def _positive(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be a finite positive number, got {value!r}")
    return float(value)


def _depth(water_depth_m: float) -> float:
    if isinstance(water_depth_m, bool) or not isinstance(water_depth_m, (int, float)) \
            or math.isnan(water_depth_m) or water_depth_m <= 0:
        raise ValueError(f"water_depth_m must be positive or math.inf, got {water_depth_m!r}")
    return float(water_depth_m)


def _long_wave_rows(table: dict, body_length_m: float, depth: float, ratio: float):
    """Yield ``(row, omega, k)`` for finite periods whose wavelength exceeds ``ratio`` x length."""
    for row in table["rows"]:
        period = row["period_s"]
        if not (math.isfinite(period) and period > 0.0):
            continue
        omega = 2.0 * math.pi / period
        # the same wavenumber (standard gravity) as long_wave_limits.judge screens with
        k = wavenumber(omega, depth)
        if 2.0 * math.pi / k > ratio * body_length_m:
            yield row, omega, k


def _summary(results: list[dict], table: dict, screened: int) -> dict:
    failed = [r for r in results if r["verdict"] == "implausible"]
    if not results:
        verdict = "not_applicable"
    else:
        verdict = "implausible" if failed else "not_implausible"
    return {
        "draught": table["draught"],
        "verdict": verdict,
        "compared": len(results),
        "implausible": len(failed),
        "long_wave_periods": screened,
        "results": results,
        "failures": failed,
    }


def check_amplitudes(
    vessel_type: dict,
    *,
    body_length_m: float,
    tolerance: float,
    water_depth_m: float = math.inf,
    draught: str | None = None,
    minimum_wavelength_ratio: float = 10.0,
) -> dict:
    """Compare long-wave amplitudes with the free-floating long-wave limits.

    ``tolerance`` is the relative tolerance of ``long_wave_limits.judge``. Every comparison
    has an absolute floor of ``tolerance/4`` times the full-heading
    limit of the same motion at that period. Only periods with wavelength above
    ``minimum_wavelength_ratio`` x ``body_length_m`` are compared, with standard gravity
    as in ``long_wave_limits``; infinite and zero periods are not. ``water_depth_m`` is
    the depth the RAOs were computed for.
    """
    body_length_m = _positive("body_length_m", body_length_m)
    depth = _depth(water_depth_m)
    if isinstance(tolerance, bool) or not isinstance(tolerance, (int, float)) \
            or not math.isfinite(tolerance) or tolerance <= 0:
        raise ValueError(f"tolerance must be a finite positive fraction, got {tolerance!r}")
    ratio = _positive("minimum_wavelength_ratio", minimum_wavelength_ratio)
    table = check_definitions(vessel_type, draught)
    results: list[dict] = []
    periods: set[float] = set()
    for row, omega, k in _long_wave_rows(table, body_length_m, depth, ratio):
        periods.add(row["period_s"])
        heading = row["direction_deg"]
        for dof in _CHECKED:
            expected = expected_rao(dof, omega, heading, depth)
            reference = expected_rao(dof, omega, 0.0 if dof in ("surge", "pitch") else 90.0,
                                     depth)
            check = judge(row[f"{dof}_amp"], expected, tolerance, body_length=body_length_m,
                          omega=omega, depth=depth, minimum_wavelength_ratio=ratio,
                          reference_amplitude=reference)
            if check.verdict == "not_applicable":
                continue  # screened out by judge; never counted as a comparison
            results.append({
                "dof": dof,
                "direction_deg": heading,
                "period_s": row["period_s"],
                "observed": row[f"{dof}_amp"],
                "expected": expected,
                "unit": "rad/m" if dof in _ROTATIONS else "m/m",
                "verdict": check.verdict,
                "basis": check.basis,
            })
    return _summary(results, table, len(periods))


def check_phases(
    vessel_type: dict,
    *,
    body_length_m: float,
    phase_tolerance_deg: float,
    water_depth_m: float = math.inf,
    draught: str | None = None,
    minimum_wavelength_ratio: float = 10.0,
    minimum_heading_factor: float = 0.5,
) -> dict:
    """Compare long-wave phases with the phase of the surface motion.

    A motion is compared at a heading only where its heading component (cos or sin of
    the heading; 1 for heave) is at least ``minimum_heading_factor`` in magnitude; this
    is the check's own selection, so that the phase of a near-zero response is not
    judged. A phase origin away from the RAO origin shifts the expected lag by
    ``k (r_rao - r_phase) . e``; components given as ``~`` are taken as no offset and
    the result says so in ``phase_origin_offset_assumed``.
    """
    body_length_m = _positive("body_length_m", body_length_m)
    depth = _depth(water_depth_m)
    tol = _positive("phase_tolerance_deg", phase_tolerance_deg)
    ratio = _positive("minimum_wavelength_ratio", minimum_wavelength_ratio)
    # a boolean is not a factor: True was read as 1 (review finding F1, #7863)
    if isinstance(minimum_heading_factor, bool) or not (
            isinstance(minimum_heading_factor, (int, float)) and 0 < minimum_heading_factor <= 1):
        raise ValueError(f"minimum_heading_factor must be in (0, 1], got {minimum_heading_factor!r}")
    table = check_definitions(vessel_type, draught)
    places = check_locations(vessel_type, draught)
    rao_x, rao_y = places["rao_origin_m"][:2]
    px, py = places["phase_origin_m"][:2]
    offset_assumed = px is None or py is None
    dx = 0.0 if px is None else rao_x - px
    dy = 0.0 if py is None else rao_y - py

    results: list[dict] = []
    periods: set[float] = set()
    for row, _omega, k in _long_wave_rows(table, body_length_m, depth, ratio):
        periods.add(row["period_s"])
        heading = row["direction_deg"]
        cosine, sine = _components(heading)
        shift = math.degrees(k * (dx * cosine + dy * sine))
        for dof in _CHECKED:
            factor = abs(_heading_factor(dof, heading))
            if factor < minimum_heading_factor and not math.isclose(
                factor, minimum_heading_factor, rel_tol=1e-14
            ):
                continue
            expected = (expected_phase_lag(dof, heading) + shift) % 360.0
            observed = row[f"{dof}_lag_deg"]
            error = (observed - expected + 180.0) % 360.0 - 180.0
            results.append({
                "dof": dof,
                "direction_deg": heading,
                "period_s": row["period_s"],
                "observed_lag_deg": observed,
                "expected_lag_deg": expected,
                "error_deg": error,
                "verdict": "not_implausible" if abs(error) <= tol else "implausible",
            })
    summary = _summary(results, table, len(periods))
    summary["phase_origin_offset_assumed"] = offset_assumed
    return summary
