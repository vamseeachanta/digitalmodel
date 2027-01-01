# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Compare recorded cylinder coefficients with the held case 2.1 reference.

No solver is needed: the inputs are arrays that a solver produced earlier. The case is
a floating circular cylinder of radius 1 m and draft 0.5 m in water of infinite depth.

The reference is OrcaWave output for a WAMIT validation geometry. It is not a WAMIT
solution. The limits are this repository's own screening tolerances. They do not come
from a standard, and passing them does not show compliance with one.
"""
from __future__ import annotations

from hashlib import sha256
from pathlib import Path
from typing import Any, Callable

import numpy as np
import yaml

CRITERIA_VERSION = "cylinder-2.1-screening-1"
REFERENCE_SOURCE = "OrcaWave (.owd)"
DOFS = ("Surge", "Sway", "Heave", "Roll", "Pitch", "Yaw")
UNITS = {"omega": "rad/s", "added_mass": "kg", "damping": "N.s/m"}
# Stated in docs/domains/orcawave/L00_validation_wamit/2.1/spec.yml.
CASE = {
    "radius_m": 1.0, "draft_m": 0.5, "water_depth_m": "infinite",
    "water_density_kg_m3": 1000.0, "origin": "axis at still water level",
}
POINT_OMEGA = 0.5
CHANNELS = {  # name: (matrix, row and column)
    "A11": ("added_mass", 0), "A33": ("added_mass", 2), "B33": ("damping", 2),
}


class NotEvaluated(ValueError):
    """The evidence is too weak to judge a criterion."""


def load_cylinder_reference(path: Path, source: str = REFERENCE_SOURCE) -> dict[str, Any]:
    """Read the reference coefficients of one named solver entry in SI units.

    The file holds added mass in tonnes and damping in kN.s/m. That is the convention
    of this repository for it; the file itself states no matrix units.

    Args:
        path: The case 2.1 ``hydro_data.yml``.
        source: Exact solver key. It is never replaced with another entry.

    Returns:
        Arrays ``omegas``, ``added_mass``, ``damping``, ``surge_rao`` and ``heave_rao``,
        with the source, file digest, units, degrees of freedom and case description.

    Raises:
        ValueError: The entry is missing, or the arrays or the case are not as expected.
    """
    content = Path(path).read_bytes()
    data = yaml.safe_load(content)
    if source not in data["solvers"]:
        raise ValueError(f"reference source {source!r} is not in the file")
    entry = data["solvers"][source]
    # -1.0 is the infinite-depth mark of files written before "infinite" was used.
    if (data["metadata"]["vessel_name"] != "Test01_cylinder"
            or entry["water_depth"] not in (-1.0, "infinite")):
        raise ValueError("the file does not hold the infinite-depth cylinder case")
    reference = {
        "omegas": np.array(
            (data["grid"] or entry["grid"])["frequencies_rad_s"], dtype=float),
        "added_mass": np.array(entry["added_mass"], dtype=float) * 1000.0,
        "damping": np.array(entry["damping"], dtype=float) * 1000.0,
        "surge_rao": np.array(entry["raos"]["surge"]["magnitude"], dtype=float),
        "heave_rao": np.array(entry["raos"]["heave"]["magnitude"], dtype=float),
        "source": source, "source_sha256": sha256(content).hexdigest(),
        "units": dict(UNITS), "dofs": list(DOFS), "case": dict(CASE),
    }
    _check_arrays(reference)
    return reference


def _check_arrays(data: dict[str, Any]) -> None:
    """Require a rising positive frequency grid and finite matrices that match it."""
    for name in ("omegas", "added_mass", "damping"):
        if np.ma.is_masked(data[name]):
            raise NotEvaluated(f"{name} contains masked measurements")
    omegas = np.asarray(data["omegas"], dtype=float)
    if (omegas.ndim != 1 or not omegas.size or not np.all(np.isfinite(omegas))
            or omegas[0] <= 0 or np.any(np.diff(omegas) <= 0)):
        raise NotEvaluated("frequencies must be finite, positive and strictly increasing")
    for name in ("added_mass", "damping"):
        matrix = np.asarray(data[name], dtype=float)
        if matrix.shape != (omegas.size, 6, 6):
            raise NotEvaluated(f"{name} must hold one 6 x 6 matrix for each frequency")
    for channel, (name, i) in CHANNELS.items():
        if not np.all(np.isfinite(np.asarray(data[name], dtype=float)[:, i, i])):
            raise NotEvaluated(f"{channel} holds values that are not finite")


def _check_inputs(computed: dict[str, Any], reference: dict[str, Any]) -> None:
    """Require the same units, order of motions and case on both sides."""
    for name in ("units", "dofs", "case"):
        if computed.get(name) is None:
            raise NotEvaluated(f"{name} of the computed data is not stated")
        same = (list(computed[name]) == list(reference[name]) if name == "dofs"
                else computed[name] == reference[name])
        if not same:
            raise NotEvaluated(f"{name} of the computed data differs from the reference")
    _check_arrays(computed)
    _check_arrays(reference)
    grid, held = np.asarray(computed["omegas"], dtype=float), reference["omegas"]
    if grid[0] < held[0] or grid[-1] > held[-1]:
        raise NotEvaluated("a computed frequency lies outside the reference range")


def _channel(data: dict[str, Any], channel: str) -> np.ndarray:
    """Return one diagonal coefficient for all frequencies."""
    name, i = CHANNELS[channel]
    return np.asarray(data[name], dtype=float)[:, i, i]


def _correlation(computed: dict[str, Any], reference: dict[str, Any], channel: str) -> float:
    """Return the correlation at the computed frequencies."""
    ours = _channel(computed, channel)
    held = np.interp(computed["omegas"], reference["omegas"], _channel(reference, channel))
    if ours.size < 3:
        raise NotEvaluated("a correlation needs three or more frequencies")
    for curve in (ours, held):
        if np.ptp(curve) <= 1e-12 * np.max(np.abs(curve)):
            raise NotEvaluated("a constant curve has no correlation")
    return float(np.corrcoef(ours, held)[0, 1])


def _point_error(computed: dict[str, Any], reference: dict[str, Any], channel: str) -> float:
    """Return the relative error at the comparison frequency, which both grids must hold."""
    values = []
    for data in (computed, reference):
        at = np.flatnonzero(np.isclose(data["omegas"], POINT_OMEGA, rtol=1e-9, atol=0.0))
        if at.size != 1:
            raise NotEvaluated(f"both grids must hold {POINT_OMEGA} rad/s")
        values.append(_channel(data, channel)[at[0]])
    if values[1] == 0.0:
        raise NotEvaluated("the reference value is zero")
    return float(abs(values[0] - values[1]) / abs(values[1]))


# Name, channel, function, operator, limit.
CRITERIA: tuple[tuple[str, str, Callable[..., float], str, float], ...] = (
    ("Surge added mass, correlation", "A11", _correlation, ">", 0.95),
    ("Heave added mass, correlation", "A33", _correlation, ">", 0.95),
    ("Heave damping, correlation", "B33", _correlation, ">", 0.90),
    ("Heave added mass, relative error at 0.5 rad/s", "A33", _point_error, "<", 0.20),
)


def compare_cylinder_coefficients(
    computed: dict[str, Any], reference: dict[str, Any]
) -> dict[str, Any]:
    """Judge computed coefficients against the reference with the four criteria.

    Args:
        computed: ``omegas``, ``added_mass`` and ``damping`` in SI units, the matching
            ``units``, ``dofs`` and ``case`` statements, a ``source`` name, and ``kind``,
            which says whether the arrays are ``native`` solver output or ``synthetic``.
        reference: Result of ``load_cylinder_reference``.

    Returns:
        A record that can be written as JSON, with each metric, its limit, PASS, FAIL or
        NOT_EVALUATED with a reason, and the curves. ``status`` is PASS only if all four
        metrics pass, and FAIL if any fails.
    """
    blocked = None
    try:
        _check_inputs(computed, reference)
    except NotEvaluated as exc:
        blocked = str(exc)
    metrics = []
    for name, channel, function, operator, limit in CRITERIA:
        value, status, reason = None, "NOT_EVALUATED", blocked
        if blocked is None:
            try:
                value = function(computed, reference, channel)
                passed = value > limit if operator == ">" else value < limit
                status = "PASS" if passed else "FAIL"
            except NotEvaluated as exc:
                reason = str(exc)
        metrics.append({"name": name, "channel": channel, "value": value,
                        "operator": operator, "limit": limit,
                        "status": status, "reason": reason})
    found = {metric["status"] for metric in metrics}
    overall = next((s for s in ("FAIL", "NOT_EVALUATED") if s in found), "PASS")
    curves = {} if blocked else {channel: {
        "unit": UNITS[CHANNELS[channel][0]],
        "computed": _channel(computed, channel).tolist(),
        "reference": _channel(reference, channel).tolist()} for channel in CHANNELS}
    return {
        "criteria_version": CRITERIA_VERSION,
        "criteria_basis": "repository screening tolerances, not from a standard",
        "status": overall,
        "metrics": metrics,
        "case": dict(reference["case"]),
        "computed": {"source": computed.get("source", "not stated"),
                     "kind": computed.get("kind", "not stated"),
                     "omegas": [] if blocked else np.asarray(computed["omegas"]).tolist()},
        "reference": {"source": reference["source"],
                      "source_sha256": reference["source_sha256"],
                      "omegas": reference["omegas"].tolist()},
        "curves": curves,
    }
