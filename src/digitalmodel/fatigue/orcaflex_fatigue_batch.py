# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Fatigue damage over a year of sea states, from simulated stress histories.

Each sea state has a stress history per location and the hours per year it occurs.
Damage is counted on the history by ``orcaflex_fatigue.fatigue_assessment`` and
scaled from the simulated duration to the annual hours. The damage of the sea states
is then summed for each location (Miner).

Histories come from a CSV file, which needs no licence, or from an OrcaFlex
simulation file, which needs OrcFxAPI on a licensed computer.

CSV layout: a ``time_s`` column, then one column per location with stress in MPa.

Limits: stress is the variable the caller names, without a stress concentration
factor or a mean-stress correction. A thickness correction is applied only when the
caller gives the thickness, the reference thickness and the exponent. The S-N curve
and the design fatigue factor are the caller's choices.
"""

from __future__ import annotations

import warnings
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, replace
from math import isfinite
from pathlib import Path

import numpy as np
import pandas as pd

from digitalmodel.common.limits import within_limit

from .damage import thickness_correction
from .rainflow import _checked_series
from .fatigue_reporting import FatigueCheckLocation, FatigueReport, generate_report
from .orcaflex_fatigue import CurveBasis, SNCurve, StressHistory, fatigue_assessment

HOURS_PER_YEAR = 365.25 * 24.0
STRESS_UNIT = "MPa"
# OrcaFlex reports stress in kPa when the model uses the SI unit system.
KPA_PER_MPA = 1000.0


@dataclass(frozen=True)
class StressPoint:
    """One OrcaFlex line result: the line, arc length in m and stress variable."""

    name: str
    line: str
    arc_length_m: float
    variable: str


@dataclass(frozen=True)
class StressRecord:
    """Stress histories in MPa that cover the same simulated duration."""

    duration_s: float
    histories: Mapping[str, StressHistory]


@dataclass(frozen=True)
class SeaState:
    """A simulated sea state and the hours per year in which it occurs."""

    name: str
    annual_hours: float
    record: StressRecord


@dataclass(frozen=True)
class ThicknessBasis:
    """Factor (t / t_ref)**k on stress, applied only when t is above t_ref."""

    thickness_mm: float
    reference_mm: float
    exponent: float


def _record(time_s: np.ndarray, columns: Mapping[str, np.ndarray], source: str) -> StressRecord:
    """Check a common time base and wrap the columns as MPa histories."""
    if not columns:
        raise ValueError(f"{source}: no stress locations")
    time_s = np.asarray(time_s, dtype=float)
    if time_s.ndim != 1 or time_s.size < 2 or not np.isfinite(time_s).all():
        raise ValueError(f"{source}: time must hold at least two finite values")
    if not (np.diff(time_s) > 0).all():
        raise ValueError(f"{source}: time must increase at every sample")
    histories = {}
    for name, values in columns.items():
        values = np.asarray(values, dtype=float)
        if values.shape != time_s.shape or not np.isfinite(values).all():
            raise ValueError(f"{source}: {name} must hold one finite stress per time")
        histories[name] = StressHistory(values, STRESS_UNIT)
    return StressRecord(float(time_s[-1] - time_s[0]), histories)


def load_stress_histories_csv(path: str | Path) -> StressRecord:
    """Read a ``time_s`` column and one MPa stress column per location."""
    path = Path(path)
    with path.open(encoding="utf-8-sig") as stream:
        # Read the header separately: pandas would rename a repeated column.
        names = [name.strip() for name in stream.readline().strip().split(",")]
    if names[0] != "time_s":
        raise ValueError(f"{path.name}: the first column must be time_s")
    if "" in names or len(set(names)) != len(names):
        raise ValueError(f"{path.name}: column names must be unique and not blank")
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("error", pd.errors.ParserWarning)
            frame = pd.read_csv(path, names=names, skiprows=1, dtype=float,
                                index_col=False, encoding="utf-8-sig")
    except pd.errors.ParserWarning as exc:
        raise ValueError(f"{path.name}: row width differs from header") from exc
    except ValueError as exc:
        raise ValueError(f"{path.name}: every cell must be a number") from exc
    return _record(frame["time_s"].to_numpy(),
                   {name: frame[name].to_numpy() for name in names[1:]}, path.name)


def extract_stress_histories(sim_path: str | Path, points: Sequence[StressPoint]) -> StressRecord:
    """Read stress histories from an OrcaFlex simulation file.

    The history covers simulation time zero to the end, so the build-up stage is
    left out. The model must use SI units; its kPa stresses are converted to MPa.

    Raises:
        ImportError: OrcFxAPI is not installed on this computer.
        ValueError: Repeated point names or a model in other units.
    """
    names = [point.name for point in points]
    if not names or len(set(names)) != len(names):
        raise ValueError("stress points must have unique names")
    try:
        import OrcFxAPI as ofx
    except ImportError as exc:
        raise ImportError(
            "OrcFxAPI is needed to read a simulation file. Without it, export the "
            "histories to CSV and use load_stress_histories_csv."
        ) from exc
    model = ofx.Model(str(sim_path))
    if model.general.UnitsSystem != "SI":
        raise ValueError("the OrcaFlex model must use the SI unit system")
    period = ofx.SpecifiedPeriod(0.0, float(model.simulationStopTime))
    time_s = model.general.TimeHistory("Time", period)
    columns = {
        point.name: np.asarray(model[point.line].TimeHistory(
            point.variable, period, ofx.oeArcLength(point.arc_length_m)), dtype=float)
        / KPA_PER_MPA
        for point in points
    }
    return _record(time_s, columns, Path(sim_path).name)


def _check_sea_states(sea_states: Sequence[SeaState]) -> tuple[list[str], float]:
    """Return the common locations and total hours; reject an inconsistent set."""
    if not sea_states:
        raise ValueError("at least one sea state is required")
    if len({state.name for state in sea_states}) != len(sea_states):
        raise ValueError("sea state names must be unique")
    locations = sorted(sea_states[0].record.histories)
    for state in sea_states:
        hours = state.annual_hours
        if isinstance(hours, bool) or not isfinite(hours) or hours <= 0:
            raise ValueError(f"{state.name}: annual hours must be positive and finite")
        if sorted(state.record.histories) != locations:
            raise ValueError(f"{state.name}: every sea state needs the same locations")
    total = sum(state.annual_hours for state in sea_states)
    if total > HOURS_PER_YEAR * (1 + 1e-9):
        raise ValueError(f"annual hours sum to {total:g}, more than one year")
    return locations, total


def batch_fatigue(
    sea_states: Sequence[SeaState],
    sn_curve: SNCurve,
    *,
    curve_description: str,
    design_life_years: float,
    design_fatigue_factor: float,
    thickness: ThicknessBasis | None = None,
) -> pd.DataFrame:
    """Return one row per location with the damage summed over the sea states.

    Utilisation is annual damage * design life * design fatigue factor, and the
    check passes at 1 or below. ``life_years`` is 1 / annual damage, without the
    factor, and is infinite when there is no damage.

    Hours of the year that no sea state covers add no damage. They are given in
    ``result.attrs["unassigned_hours"]``, because leaving out a sea state that
    causes damage makes the result unsafe.
    """
    for name, value, least in (("design_life_years", design_life_years, 0.0),
                               ("design_fatigue_factor", design_fatigue_factor, 1.0)):
        if isinstance(value, bool) or not isfinite(value) or value <= 0 or value < least:
            raise ValueError(f"{name} must be finite and {'at least 1' if least else 'positive'}")
    locations, hours = _check_sea_states(sea_states)
    factor = 1.0
    if thickness is not None:
        factor = float(thickness_correction(
            np.array([1.0]), thickness.thickness_mm, thickness.reference_mm,
            thickness.exponent)[0])
    basis = CurveBasis(curve_description, STRESS_UNIT)

    annual: dict[str, dict[str, float]] = {name: {} for name in locations}
    largest = dict.fromkeys(locations, 0.0)
    for state in sea_states:
        histories = {
            name: replace(history, samples=_checked_series(history.samples) * factor)
            for name, history in state.record.histories.items()
        }
        # Scaling a simulated duration to the annual hours gives damage per year.
        result = fatigue_assessment(
            histories, sn_curve, state.annual_hours,
            exposure_duration=state.record.duration_s / 3600.0, time_unit="h",
            curve_basis=basis)
        for name, location in result.locations.items():
            annual[name][state.name] = location.design_life_damage
            largest[name] = max([largest[name], *(c.stress_range for c in location.cycles)])

    rows = []
    for name in locations:
        damage = sum(annual[name].values())
        utilisation = damage * design_life_years * design_fatigue_factor
        rows.append({
            "location": name,
            "annual_damage": damage,
            "design_life_damage": damage * design_life_years,
            "life_years": 1.0 / damage if damage > 0 else float("inf"),
            "utilisation": utilisation,
            "passed": within_limit(utilisation, 1.0),
            "governing_sea_state": max(annual[name], key=annual[name].get) if damage > 0 else None,
            "max_stress_range_mpa": largest[name],
        })
    frame = pd.DataFrame(rows)
    frame.attrs.update(
        curve_description=curve_description, design_life_years=design_life_years,
        design_fatigue_factor=design_fatigue_factor, thickness_factor=factor,
        unassigned_hours=max(0.0, HOURS_PER_YEAR - hours))
    return frame


def batch_report(result: pd.DataFrame, *, standard: str, **header: str) -> FatigueReport:
    """Map a ``batch_fatigue`` result to the standard fatigue report.

    ``standard`` names the caller's S-N source and edition. ``header`` takes the
    project, structure, analyst and date fields of ``generate_report``.
    """
    basis = result.attrs
    locations = [FatigueCheckLocation(
        location_id=row.location, sn_curve=basis["curve_description"],
        cumulative_damage=row.design_life_damage, design_life_years=basis["design_life_years"],
        calculated_life_years=row.life_years, dff=basis["design_fatigue_factor"],
        utilisation=row.utilisation, stress_range_max=row.max_stress_range_mpa,
        pass_fail="PASS" if row.passed else "FAIL",
        notes=(f"Governing sea state: {row.governing_sea_state or 'none'}. "
               f"Hours of the year without a sea state: {basis['unassigned_hours']:.0f}."),
    ) for row in result.itertuples(index=False)]
    return generate_report(locations, standard=standard, **header)
