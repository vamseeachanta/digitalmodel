"""
ABOUTME: Fatigue damage per hour from a measured or reconstructed strain history
(issue #5831, step 3): stress = E * SCF * strain, rainflow, S-N, Miner sum.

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
