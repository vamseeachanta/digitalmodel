"""Offline comparison of successive diffraction variants, ordered coarse to fine.

Order comes from the caller. Panel counts are absent from DiffractionResults.
The relative measure is descriptive. Only supplied criteria define a verdict.
Compare one grid at a time, without interpolation or implicit unit conversion.
"""

from __future__ import annotations

from dataclasses import dataclass
from math import isfinite
from numbers import Real

import numpy as np

MEASURE_DEFINITION = "relative max change between successive variants"
QUANTITIES = ("added_mass", "damping", "excitation", "rao", "hydrostatics")
DOFS = ("surge", "sway", "heave", "roll", "pitch", "yaw")
HYDRO = ("mass", "displacement_volume", "waterplane_area")
UNEVALUATED = "NOT_EVALUATED"


def relative_max_change(previous, current):
    """max |current - previous| / max |current| over one component."""
    if np.ma.is_masked(previous) or np.ma.is_masked(current):
        raise ValueError("masked comparison data")
    previous = np.asarray(previous, dtype=complex)
    current = np.asarray(current, dtype=complex)
    if previous.shape != current.shape or not current.size:
        raise ValueError("comparison requires equal nonempty shapes")
    if not np.isfinite(previous).all() or not np.isfinite(current).all():
        raise ValueError("non-finite comparison data")
    scale = np.max(np.abs(current))
    if scale == 0:
        return None
    change = float(np.max(np.abs(current - previous)) / scale)
    if not isfinite(change):
        raise ValueError("non-finite relative change")
    return change


def _positive(value, name="criteria"):
    if (
        isinstance(value, bool)
        or not isinstance(value, Real)
        or not isfinite(value)
        or value <= 0
    ):
        raise ValueError(f"{name} must be positive finite numbers")
    return float(value)


def _limits(criteria):
    if criteria is None:
        return dict.fromkeys(QUANTITIES), None
    if not hasattr(criteria, "tolerances") or not hasattr(criteria, "outlier_rule"):
        raise TypeError("expected tolerances and outlier_rule")
    tolerances = dict.fromkeys(QUANTITIES)
    for key, value in criteria.tolerances.items():
        if key not in tolerances:
            raise ValueError(f"unknown quantity {key}")
        tolerances[key] = _positive(value)
    rule = criteria.outlier_rule
    return tolerances, _positive(rule.max_growth_ratio) if rule is not None else None


def _axis(axis, unit):
    if np.ma.is_masked(axis.values):
        raise ValueError("masked axis")
    values = np.asarray(axis.values)
    if (
        axis.unit != unit
        or values.ndim != 1
        or not values.size
        or not np.isfinite(values).all()
        or len(set(values)) != len(values)
    ):
        raise ValueError(f"invalid axis in {unit}")
    return values


def _series(result, excitation, frequencies, headings):
    """Return component arrays, unit signatures and unavailable quantities."""
    values, units, missing = {}, {}, {}
    for name in ("added_mass", "damping"):
        group = getattr(result, name)
        if (
            group.vessel_name != result.vessel_name
            or group.water_depth != result.water_depth
        ):
            raise ValueError(f"{name} vessel or depth mismatch")
        if not np.array_equal(
            _axis(group.frequencies, "rad/s"), frequencies
        ) or not np.array_equal([m.frequency for m in group.matrices], frequencies):
            raise ValueError(f"{name} matrix frequencies disagree")
        if any(
            m.matrix_type != name or m.units != group.matrices[0].units
            for m in group.matrices
        ):
            raise ValueError(f"inconsistent {name} matrix type or units")
        if any(np.ma.is_masked(m.matrix.diagonal()) for m in group.matrices):
            raise ValueError(f"masked {name} data")
        units[name] = group.matrices[0].units
        if any(m.source == "placeholder" for m in group.matrices):
            missing[name] = "placeholder matrix"
        elif any(m.source != "solver" for m in group.matrices):
            missing[name] = "unverified matrix source"
        for i, dof in enumerate(DOFS):
            values[name, dof] = np.array([m.matrix[i, i] for m in group.matrices])

    for name, group in (("rao", result.raos), ("excitation", excitation)):
        if group is None:
            missing[name] = (
                "excitation data absent from DiffractionResults and supplement"
            )
            continue
        if (
            group.vessel_name != result.vessel_name
            or group.water_depth != result.water_depth
        ):
            raise ValueError(f"{name} vessel or depth mismatch")
        if result.phase_convention not in ("orcina_lag", "iso_lead"):
            missing[name] = "unknown phase convention"
        for i, dof in enumerate(DOFS):
            c = getattr(group, dof)
            if (
                c.dof.name.lower() != dof
                or not np.array_equal(_axis(c.frequencies, "rad/s"), frequencies)
                or not np.array_equal(_axis(c.headings, "deg"), headings)
            ):
                raise ValueError(f"{name} {dof} grid or DOF mismatch")
            if name == "excitation" and c.unit != ("N/m" if i < 3 else "N.m/m"):
                raise ValueError(f"invalid excitation unit for {dof}")
            units[name, dof] = c.unit
            if np.ma.is_masked(c.magnitude) or np.ma.is_masked(c.phase):
                raise ValueError(f"masked {name} {dof} sample")
            shape = (len(frequencies), len(headings))
            if (
                c.magnitude.shape != shape
                or c.phase.shape != shape
                or np.any(c.magnitude < 0)
            ):
                raise ValueError(f"invalid {name} {dof} magnitude or phase shape")
            values[name, dof] = c.magnitude * np.exp(1j * np.deg2rad(c.phase % 360))

    if result.hydrostatics is None:
        missing["hydrostatics"] = "hydrostatic data absent"
    elif result.hydrostatics.vessel_name != result.vessel_name:
        raise ValueError("hydrostatics vessel mismatch")
    else:
        for key in ("mass", "displacement_volume"):
            _positive(getattr(result.hydrostatics, key), key)
        for key in HYDRO:
            values["hydrostatics", key] = getattr(result.hydrostatics, key)
    if any(not np.isfinite(v).all() for v in values.values()):
        raise ValueError("non-finite result")
    return values, units, missing


@dataclass(frozen=True)
class ConvergenceReport:
    labels: list[str]
    tolerances: dict
    max_growth_ratio: float | None
    rows: list[dict]
    verdicts: dict
    shared_coordinates: list[float] | None = None

    def to_rows(self):
        return [dict(row) for row in self.rows]

    def to_dict(self):
        return {
            "measure_definition": MEASURE_DEFINITION,
            "formula": "max(abs(current - previous)) / max(abs(current))",
            "variants": self.labels,
            "shared_coordinates": self.shared_coordinates,
            "criteria": {
                "tolerances": self.tolerances,
                "outlier_rule": (
                    {"max_growth_ratio": self.max_growth_ratio}
                    if self.max_growth_ratio is not None
                    else None
                ),
            },
            "last_pair_verdicts": self.verdicts,
            "rows": self.to_rows(),
        }


def _outlier(previous, measure, ratio):
    if ratio is None:
        return UNEVALUATED, "no outlier rule"
    if previous is None or measure is None:
        return UNEVALUATED, "need two defined successive changes"
    if previous == 0:
        return UNEVALUATED, "previous change is zero"
    return ("FLAGGED" if measure > ratio * previous else "NOT_FLAGGED"), ""


def compare_mesh_variants(variants, criteria=None, *, excitations=None):
    """Compare (label, DiffractionResults) pairs and optional label-keyed force RAOs."""
    tolerances, ratio = _limits(criteria)
    return _compare(variants, tolerances, ratio, excitations, None)


def _labels(variants):
    labels = [label for label, _ in variants]
    if (
        not labels
        or any(not isinstance(v, str) or not v.strip() for v in labels)
        or len({v.strip() for v in labels}) != len(labels)
    ):
        raise ValueError("supply nonempty unique variant labels")
    return labels


def compare_grid_variants(variants, criteria, *, excitations, axis):
    """Evaluate sensitivity on coordinates present in every grid, without interpolation."""
    if axis not in ("frequency", "heading"):
        raise ValueError("unknown grid axis")
    tolerances, ratio = _limits(criteria)
    return _compare(variants, tolerances, ratio, excitations, axis)


def _compare(variants, tolerances, ratio, excitations, grid_axis):
    labels = _labels(variants)
    first = variants[0][1]
    freq = _axis(first.raos.surge.frequencies, "rad/s")
    heads = _axis(first.raos.surge.headings, "deg")
    if np.any(freq <= 0):
        raise ValueError("frequencies must be positive")
    # Unavailable quantities are kept per variant, so evidence missing in one
    # variant only blocks the pairs that include it.
    series, units, missing = [], {}, []
    if grid_axis:
        common = set(freq if grid_axis == "frequency" else heads)
        for _, result in variants:
            surge = result.raos.surge
            common.intersection_update(
                surge.frequencies.values
                if grid_axis == "frequency"
                else surge.headings.values
            )
        if not common:
            raise ValueError(f"no common {grid_axis} coordinates")
    for label, result in variants:
        for attr in ("unit_system", "phase_convention", "vessel_name", "water_depth"):
            if getattr(result, attr) != getattr(first, attr):
                raise ValueError(f"{label} has different {attr}")
        if grid_axis == "frequency":
            freq = _axis(result.raos.surge.frequencies, "rad/s")
            if np.any(freq <= 0):
                raise ValueError("frequencies must be positive")
        elif grid_axis == "heading":
            heads = _axis(result.raos.surge.headings, "deg")
        values, declared, unavailable = _series(
            result, (excitations or {}).get(label), freq, heads
        )
        if grid_axis:
            coordinates = list(freq if grid_axis == "frequency" else heads)
            indices = [coordinates.index(x) for x in sorted(common)]
            for key, value in values.items():
                if grid_axis == "frequency" and key[0] != "hydrostatics":
                    values[key] = value[indices]
                elif grid_axis == "heading" and key[0] in ("rao", "excitation"):
                    values[key] = value[:, indices]
        for key, unit in declared.items():
            if units.setdefault(key, unit) != unit:
                raise ValueError(f"inconsistent units for {key}")
        missing.append(unavailable)
        series.append(values)

    rows, verdicts = [], {}
    for quantity, tolerance in tolerances.items():
        final = set()
        for component in HYDRO if quantity == "hydrostatics" else DOFS:
            key = quantity, component
            previous = None
            for i in range(1, max(2, len(series))):
                measure = None
                reason = ""
                if len(series) >= 2:
                    reason = "; ".join(
                        f"{labels[j]}: {missing[j][quantity]}"
                        for j in (i - 1, i)
                        if quantity in missing[j]
                    )
                if len(series) < 2:
                    reason = "need at least two variants"
                elif not reason:
                    measure = relative_max_change(series[i - 1][key], series[i][key])
                    if measure is None:
                        reason = "zero current denominator"
                    elif tolerance is None:
                        reason = "no tolerance supplied"
                verdict = UNEVALUATED
                if not reason:
                    verdict = "CONVERGED" if measure <= tolerance else "NOT_CONVERGED"
                flag, why = _outlier(previous, measure, ratio)
                rows.append(
                    {
                        "quantity": quantity,
                        "component": component,
                        "pair": labels[i - 1 : i + 1],
                        "measure_definition": MEASURE_DEFINITION,
                        "measure": measure,
                        "tolerance": tolerance
                        if tolerance is not None
                        else "not given",
                        "verdict": verdict,
                        "reason": reason,
                        "outlier": flag,
                        "outlier_reason": why,
                    }
                )
                previous = measure
            final.add(verdict)
        verdicts[quantity] = next(
            v for v in ("NOT_CONVERGED", UNEVALUATED, "CONVERGED") if v in final
        )
    return ConvergenceReport(
        labels, tolerances, ratio, rows, verdicts, sorted(common) if grid_axis else None
    )
