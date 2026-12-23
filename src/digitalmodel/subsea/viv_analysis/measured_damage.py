"""
ABOUTME: Fatigue damage per hour from a measured or reconstructed strain history
(issue #5831, step 3): stress = E * SCF * strain, rainflow, S-N, Miner sum;
and its comparison with the screening prediction for the same current (step 3b).

Input is strain [-] at one or more positions along the riser over one record,
for example :attr:`ModalReconstruction.strain` from
:mod:`digitalmodel.subsea.viv_analysis.modal_reconstruction`. Each row is
counted with :func:`digitalmodel.fatigue.rainflow.rainflow_count` (ASTM E1049,
residual reversals as half cycles) and summed with the in-air DNV-RP-C203
(2011) Table 2-1 curves of :class:`VIVFatigueCalculator` (two slopes, no
endurance cutoff). The damage of the record is divided by its duration and
scaled to one hour.

Limits: the record is taken as representative of the sea state; cycles that
span two records are not counted; no thickness or mean-stress correction.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.fatigue.rainflow import rainflow_count

from .fatigue import VIVFatigueCalculator
from .modal_reconstruction import _positive_scalar, _real_array

HOURS_PER_YEAR = 8766.0  # 365.25 days


@dataclass(frozen=True)
class MeasuredDamage:
    """Result of :func:`strain_damage_rate`.

    Attributes:
        damage_per_hour: Miner damage per hour [1/h], one value per position.
        fatigue_life_years: ``1 / (damage_per_hour * 8766)`` [years]; ``inf``
            where no cycle was counted.
        governing_index: Row with the largest damage per hour.
        duration_s: Length of the record [s].
        sn_curve: S-N curve used.
        scf: Stress concentration factor applied to the nominal stress.
    """

    damage_per_hour: np.ndarray
    fatigue_life_years: np.ndarray
    governing_index: int
    duration_s: float
    sn_curve: str
    scf: float


def strain_damage_rate(
    strain,
    time_s,
    youngs_modulus_mpa,
    sn_curve: str = "DNV-D",
    scf=1.0,
) -> MeasuredDamage:
    """Damage per hour at each position from a strain history.

    Args:
        strain: Strain [-], shape ``(n_times,)`` or ``(n_positions, n_times)``.
            Every value must be finite; a missing sample or channel (NaN) is
            refused, not skipped.
        time_s: Sample times [s], 1-D, strictly increasing, ``n_times`` long.
        youngs_modulus_mpa: Young's modulus [MPa].
        sn_curve: In-air DNV-RP-C203 curve name, for example ``"DNV-D"``.
        scf: Stress concentration factor on ``E * strain`` (1.0 = none).

    Returns:
        :class:`MeasuredDamage`.
    """
    calc = VIVFatigueCalculator()
    if sn_curve not in calc.SN_CURVES:
        raise ValueError(f"Unknown S-N curve: {sn_curve!r}; use one of {sorted(calc.SN_CURVES)}")
    e_mpa = _positive_scalar("youngs_modulus_mpa", youngs_modulus_mpa)
    k = _positive_scalar("scf", scf)

    eps = _real_array("strain", strain).astype(float)
    if eps.ndim == 1:
        eps = eps[np.newaxis, :]
    if eps.ndim != 2 or eps.shape[0] == 0 or eps.shape[1] < 2:
        raise ValueError(f"strain must have shape (n_times,) or (n_positions, n_times) with n_times >= 2, got {eps.shape}")
    if not np.all(np.isfinite(eps)):
        raise ValueError("strain must be finite (no NaN or missing channels)")

    t = np.atleast_1d(_real_array("time_s", time_s)).astype(float)
    if t.ndim != 1 or t.size != eps.shape[1]:
        raise ValueError(f"time_s must be 1-D with the same length as the strain record ({eps.shape[1]}), got {t.shape}")
    if not np.all(np.isfinite(t)):
        raise ValueError("time_s must be finite")
    if np.any(np.diff(t) <= 0.0):
        raise ValueError("time_s must be strictly increasing")
    duration = float(t[-1] - t[0])

    rate = np.zeros(eps.shape[0])
    for i, row in enumerate(eps):
        counts = rainflow_count(row * e_mpa * k)
        damage = sum(
            n / calc.calculate_allowable_cycles(float(s), sn_curve)
            for s, n in zip(counts["stress_range"], counts["cycles"])
            if s > 0.0
        )
        rate[i] = damage / duration * 3600.0
    with np.errstate(divide="ignore"):
        life = np.where(rate > 0.0, 1.0 / (rate * HOURS_PER_YEAR), np.inf)
    return MeasuredDamage(
        damage_per_hour=rate,
        fatigue_life_years=life,
        governing_index=int(np.argmax(rate)),
        duration_s=duration,
        sn_curve=sn_curve,
        scf=k,
    )


@dataclass(frozen=True)
class DamageComparison:
    """Result of :func:`compare_with_prediction` (#5831, step 3b).

    Attributes:
        row: Measured position compared.
        measured_damage_per_hour: Measured damage per hour at ``row`` [1/h].
        predicted_damage_per_hour: Predicted damage per hour [1/h].
        predicted_stress_range_mpa: Predicted range, SCF included [MPa].
        ratio: Measured over predicted. 1.0 when both are zero, ``inf`` when
            only the prediction is zero, 0.0 when only the measurement is.
        log10_ratio: ``log10(ratio)``, the spread in decades.
        sn_curve: S-N curve used on both sides.
    """

    row: int
    measured_damage_per_hour: float
    predicted_damage_per_hour: float
    predicted_stress_range_mpa: float
    ratio: float
    log10_ratio: float
    sn_curve: str


def _nonnegative_scalar(name: str, value) -> float:
    if isinstance(value, (bool, np.bool_)):
        raise ValueError(f"{name} must be a number, got {value!r}")
    arr = _real_array(name, value)
    if arr.ndim != 0:
        raise ValueError(f"{name} must be a single number, got shape {arr.shape}")
    v = float(arr)
    if not np.isfinite(v) or v < 0.0:
        raise ValueError(f"{name} must be finite and nonnegative, got {v!r}")
    return v


def compare_with_prediction(
    measured: MeasuredDamage,
    member,
    *,
    viv_amplitude_ratio,
    viv_frequency_hz,
    mode=1,
    row=None,
) -> DamageComparison:
    """Measured damage per hour against the screening prediction for the same current.

    The prediction takes the cross-flow A/D and frequency that the screening
    gives for the current of the measured record (for example
    ``estimate_response_amplitude`` and the locked-in natural frequency). Its
    stress range is the sine-mode range at the curvature antinode of
    :meth:`VIVFatigueCalculator.calculate_stress_range`, times the measured
    record's SCF, cycled at ``viv_frequency_hz`` for one hour on the measured
    record's S-N curve. No thickness correction is applied on either side.

    The measured ``row`` (default: the governing row) should lie near an
    antinode of ``mode``; elsewhere the prediction overstates the local range.
    """
    if not isinstance(measured, MeasuredDamage):
        raise TypeError("measured must be a MeasuredDamage from strain_damage_rate")
    a_d = _nonnegative_scalar("viv_amplitude_ratio", viv_amplitude_ratio)
    freq = _nonnegative_scalar("viv_frequency_hz", viv_frequency_hz)
    n_rows = measured.damage_per_hour.shape[0]
    if row is None:
        row = measured.governing_index
    if isinstance(row, (bool, np.bool_)) or not isinstance(row, (int, np.integer)) or not 0 <= row < n_rows:
        raise ValueError(f"row must be an integer from 0 to {n_rows - 1}, got {row!r}")
    row = int(row)

    calc = VIVFatigueCalculator()
    stress = calc.calculate_stress_range(
        member=member, viv_amplitude_ratio=a_d, location="crown", mode=mode,
    ) * measured.scf
    predicted = calc.calculate_damage(stress, freq, 3600.0, sn_curve=measured.sn_curve)
    observed = float(measured.damage_per_hour[row])
    if predicted > 0.0:
        ratio = observed / predicted
    else:
        ratio = 1.0 if observed == 0.0 else float("inf")
    with np.errstate(divide="ignore"):
        log_ratio = float(np.log10(ratio))
    return DamageComparison(
        row=row,
        measured_damage_per_hour=observed,
        predicted_damage_per_hour=float(predicted),
        predicted_stress_range_mpa=float(stress),
        ratio=float(ratio),
        log10_ratio=log_ratio,
        sn_curve=measured.sn_curve,
    )
