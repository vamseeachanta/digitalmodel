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

:func:`compare_with_prediction` (step 3b) sets the governing measured damage
beside the damage predicted for the same current from a
:class:`VIVScreeningResult`: locked-in (or marginal) response at the screened
natural frequency with a stated A/D, on the same S-N curve and SCF.

:func:`narrow_band_damage_rate` is the closed-form Rayleigh (narrow-band)
damage on the same two-slope curve. It checks the rainflow route on a
synthetic Gaussian record with a known spectrum.

Limits: the record is taken as representative of the sea state; cycles that
span two records are not counted; no thickness or mean-stress correction.
"""

from __future__ import annotations

from collections import abc
from dataclasses import dataclass
from fractions import Fraction
import math

import numpy as np

from digitalmodel.fatigue.rainflow import rainflow_count

from .fatigue import VIVFatigueCalculator
from .models import TubularMember, VIVScreeningResult
from .modal_reconstruction import _check_inspectable, _positive_scalar, _real_array

HOURS_PER_YEAR = 8766.0  # 365.25 days
# Relative tolerance under which a measured and a predicted rate count as equal:
# roundoff only (two routes to the same rate differ by about 1e-16 relative).
EQUAL_RATE_RTOL = 1e-12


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


def _exact_value(v: object) -> int | float | Fraction | None:
    """One real time value without rounding; ``None`` if it is not a plain real number.

    NumPy scalars are sorted by dtype kind, not by ``numbers.Integral``: a
    ``timedelta64`` is a NumPy signed integer, and ``int`` of it would return
    raw ticks (nanoseconds read as seconds). Time deltas, datetimes and
    anything else return ``None`` and are left to the array check, which
    refuses them. Only numeric 0-d arrays are unwrapped: ``[()]`` of an
    object array returns the Python object inside, and ``True`` is an ``int``.
    """
    if isinstance(v, np.ndarray):
        if v.ndim != 0 or v.dtype.kind not in "iuf":
            return None
        v = v[()]
    if isinstance(v, np.generic):
        kind = v.dtype.kind
        if kind in "iu":
            return int(v)
        if kind == "f":
            if not np.isfinite(v):
                raise ValueError("time_s must be finite")
            # float16/32/64 widen to a Python float exactly; a wider long double does not.
            return float(v) if v.dtype.itemsize <= 8 else Fraction(*v.as_integer_ratio())
        return None
    if isinstance(v, int) and not isinstance(v, bool):
        return v
    if isinstance(v, float):
        if not math.isfinite(v):
            raise ValueError("time_s must be finite")
        return v
    return None


def _exact_sequence(name: str, obj: object) -> list[int | float | Fraction] | None:
    """A sequence of real times, value by value; ``None`` for arrays and anything else.

    ``np.asarray`` gives a sequence one dtype: values on both sides of the
    int64 limit, or an integer past 2**53 beside a float, become float64 and
    round. Any accepted sequence (list, tuple, deque, UserList, ...) is read
    here instead; Python compares int, float and Fraction exactly. Booleans
    and masks are refused first.
    """
    if isinstance(obj, (np.ndarray, str, bytes)) or not isinstance(obj, abc.Sequence):
        return None
    _check_inspectable(name, obj)
    values = []
    for v in obj:
        x = _exact_value(v)
        if x is None:
            return None
        values.append(x)
    return values or None


def _record_duration(time_s: object, n_times: int) -> float:
    """Span of ``time_s`` [s]: 1-D, ``n_times`` long, strictly increasing, finite.

    Times are compared in their given type (Python values for a sequence, the
    array's own dtype for an array; never a cast) and only the span becomes a
    float: float64 rounds integers past 2**53 (a large epoch origin) and a
    wider long double, and Python ints avoid int64 overflow and unsigned
    wrap-around.
    """
    shape_error = "time_s must be 1-D with the same length as the strain record ({n}), got {shape}"
    exact = _exact_sequence("time_s", time_s)
    if exact is not None:
        if len(exact) != n_times:
            raise ValueError(shape_error.format(n=n_times, shape=(len(exact),)))
        increasing = all(b > a for a, b in zip(exact, exact[1:]))
        first, last = exact[0], exact[-1]
    else:
        t = np.atleast_1d(_real_array("time_s", time_s))
        if t.ndim != 1 or t.size != n_times:
            raise ValueError(shape_error.format(n=n_times, shape=t.shape))
        if t.dtype.kind == "f" and not np.all(np.isfinite(t)):
            raise ValueError("time_s must be finite")
        increasing = bool(np.all(t[1:] > t[:-1]))
        first, last = _exact_value(t[0]), _exact_value(t[-1])
    if not increasing:
        raise ValueError("time_s must be strictly increasing")
    if isinstance(first, int) and isinstance(last, int):
        span: object = last - first
    else:
        span = Fraction(last) - Fraction(first)  # exact; float() rounds once
    try:
        duration = float(span)
    except OverflowError:  # an integer span past 1.8e308 s
        duration = math.inf
    if not math.isfinite(duration):
        raise ValueError(f"time_s must span a finite duration, got {duration!r} s")
    return duration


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
            Arrays of any real dtype (long double included), and sequences
            (list, tuple, deque, ...) of real numbers of any size, give an
            exact span; only the span becomes a float. Time deltas and datetimes (``timedelta64``,
            ``datetime64``) are refused: give seconds as numbers.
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

    duration = _record_duration(time_s, eps.shape[1])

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


def narrow_band_damage_rate(
    stress_rms_mpa,
    zero_upcrossing_hz,
    sn_curve: str = "DNV-D",
) -> float:
    """Closed-form damage per hour of a narrow-band Gaussian stress process.

    Stress ranges are Rayleigh distributed, ``P(S > s) = exp(-(s / s0)**2)``
    with ``s0 = 2 sqrt(2) sigma``, at one cycle per zero up-crossing (Bendat
    1964). The range moment is split at the knee stress ``S1`` with the
    incomplete gamma functions, on the same two-slope curve and branch rule as
    :func:`strain_damage_rate` (``m1`` where ``N <= 1e7``, ``m2`` below ``S1``)::

        D/h = 3600 nu0 [ s0**m1 Gamma(1 + m1/2, z) / a1
                       + s0**m2 gamma(1 + m2/2, z) / a2 ],   z = (S1 / s0)**2

    with ``Gamma`` and ``gamma`` the upper and lower incomplete gamma
    functions. For a stationary Gaussian process this is the limit that the
    expected rainflow damage approaches as the bandwidth goes to zero; for a
    finite bandwidth the expected rainflow damage is lower. The bound holds for
    the expectation only: a single finite record can exceed it (one of the
    eight 3 h test records does, by 2.7 %).

    Args:
        stress_rms_mpa: Standard deviation of the stress process [MPa], SCF
            included. Zero gives zero damage.
        zero_upcrossing_hz: Mean zero up-crossing rate ``nu0`` [Hz].
        sn_curve: In-air DNV-RP-C203 curve name, as in :func:`strain_damage_rate`.

    Returns:
        Damage per hour [1/h].
    """
    from scipy import special

    calc = VIVFatigueCalculator()
    if sn_curve not in calc.SN_CURVES:
        raise ValueError(f"Unknown S-N curve: {sn_curve!r}; use one of {sorted(calc.SN_CURVES)}")
    sigma_arr = _real_array("stress_rms_mpa", stress_rms_mpa)
    if sigma_arr.ndim != 0:
        raise ValueError(f"stress_rms_mpa must be a single number, got shape {sigma_arr.shape}")
    sigma = float(sigma_arr)
    if not math.isfinite(sigma) or sigma < 0.0:
        raise ValueError(f"stress_rms_mpa must be finite and not negative, got {sigma!r}")
    nu0 = _positive_scalar("zero_upcrossing_hz", zero_upcrossing_hz)
    if sigma == 0.0:
        return 0.0
    c = calc.SN_CURVES[sn_curve]
    s0 = 2.0 * math.sqrt(2.0) * sigma
    s_knee = 10.0 ** ((c.log_a1 - math.log10(c.knee)) / c.m1)
    z = (s_knee / s0) ** 2
    g1 = 1.0 + c.m1 / 2.0
    g2 = 1.0 + c.m2 / 2.0
    upper = special.gammaincc(g1, z) * special.gamma(g1)  # ranges on the m1 branch
    lower = special.gammainc(g2, z) * special.gamma(g2)  # ranges below the knee
    per_cycle = s0**c.m1 * upper / 10.0**c.log_a1 + s0**c.m2 * lower / 10.0**c.log_a2
    return float(3600.0 * nu0 * per_cycle)


def spectral_rms_and_upcrossing(signal, sample_rate_hz) -> tuple[float, float]:
    """Standard deviation and mean zero up-crossing rate of a uniformly sampled record.

    ``sigma = sqrt(m0)`` and ``nu0 = sqrt(m2 / m0)`` [Hz] (Rice), with the
    moments ``m_k = sum f**k |X(f)|**2`` of the record's one-sided discrete
    spectrum after the mean is removed, without the DC bin. A record of
    identical samples is refused. Use them as inputs to
    :func:`narrow_band_damage_rate`.

    Args:
        signal: 1-D record (any unit), at least 4 finite samples.
        sample_rate_hz: Sampling rate [Hz].

    Returns:
        ``(sigma, nu0_hz)``; ``sigma`` is in the unit of ``signal``.
    """
    x = _real_array("signal", signal).astype(float)
    if x.ndim != 1 or x.size < 4:
        raise ValueError(f"signal must be 1-D with at least 4 samples, got shape {x.shape}")
    if not np.all(np.isfinite(x)):
        raise ValueError("signal must be finite")
    fs = _positive_scalar("sample_rate_hz", sample_rate_hz)
    # Test for a constant record before centring: the mean of identical
    # decimal samples can round (seven samples of 0.1 give 0.09999999999999999),
    # which leaves a residual of order 1e-17 that is not a response.
    if np.all(x == x[0]):
        raise ValueError("signal is constant; it has no zero up-crossings")
    x = x - x.mean()
    power = np.abs(np.fft.rfft(x)) ** 2
    f = np.fft.rfftfreq(x.size, d=1.0 / fs)
    weight = np.full(f.size, 2.0)
    weight[0] = 0.0  # DC is the mean, removed above; any residual is roundoff
    if x.size % 2 == 0:
        weight[-1] = 1.0  # Nyquist bin appears once
    m0 = float(np.sum(weight * power))
    if m0 == 0.0:
        raise ValueError("signal is constant; it has no zero up-crossings")
    m2 = float(np.sum(weight * f**2 * power))
    return float(np.std(x)), math.sqrt(m2 / m0)


_LOCK_IN_STATES = ("safe", "marginal", "lock-in")


@dataclass(frozen=True)
class DamageComparison:
    """Result of :func:`compare_with_prediction`.

    Attributes:
        measured_damage_per_hour: Governing (largest) measured value [1/h].
        predicted_damage_per_hour: Screening prediction [1/h]; 0 for "safe".
        ratio: measured / predicted; ``inf`` when only the measurement shows
            damage, ``nan`` when neither does.
        predicted_stress_range_mpa: Crown range of the predicted mode times SCF.
        frequency_hz: Screened natural frequency used as the response frequency.
        mode: Mode number from the screening result.
        lock_in_status: Screening status ("safe", "marginal" or "lock-in").
        current_velocity: Current speed of the screening [m/s], if recorded.
        verdict: Which side under-predicts, in words.
    """

    measured_damage_per_hour: float
    predicted_damage_per_hour: float
    ratio: float
    predicted_stress_range_mpa: float
    frequency_hz: float
    mode: int
    lock_in_status: str
    current_velocity: float | None
    verdict: str


def compare_with_prediction(
    measured: MeasuredDamage,
    screening: VIVScreeningResult,
    member: TubularMember,
    viv_amplitude_ratio,
) -> DamageComparison:
    """Measured damage per hour against the screening prediction, same current.

    The prediction takes the response at the screened natural frequency
    (lock-in) with the peak amplitude ``viv_amplitude_ratio`` (A/D, required:
    it comes from a response model or measurement the user cites). The stress
    range is :meth:`VIVFatigueCalculator.calculate_stress_range` at the crown
    of the screened mode, times the SCF of ``measured``, on the S-N curve of
    ``measured``; no thickness correction on either side. A "safe" screen
    predicts no damage; "marginal" is treated as lock-in.

    The measured side is the governing row of ``measured``; the predicted side
    is the curvature antinode, so the two are compared at their peaks.
    A ratio above 1 means the prediction under-predicts (unconservative);
    rates within a relative ``EQUAL_RATE_RTOL`` (roundoff) are reported equal.

    ``screening.details["mode"]`` is required and must be a positive integer
    (Python ``int`` or NumPy signed/unsigned integer; not Boolean, not a
    ``timedelta64`` duration): it is not assumed. Every measured rate must
    be finite and >= 0; the no-damage verdict (``nan`` ratio) needs both rates
    to be exactly zero.
    """
    if screening.lock_in_status not in _LOCK_IN_STATES:
        raise ValueError(
            f"lock_in_status must be one of {_LOCK_IN_STATES}, got {screening.lock_in_status!r}"
        )
    ad = _real_array("viv_amplitude_ratio", viv_amplitude_ratio)
    if ad.ndim != 0 or not np.isfinite(float(ad)) or float(ad) < 0.0:
        raise ValueError(f"viv_amplitude_ratio must be one finite number >= 0, got {viv_amplitude_ratio!r}")
    ad = float(ad)
    f_n = _positive_scalar("natural_frequency", screening.natural_frequency)
    if "mode" not in screening.details:
        raise ValueError("screening.details has no 'mode'; the screened mode is required, not assumed")
    raw_mode = screening.details["mode"]
    # Whitelist: a Python int (not bool) or a NumPy signed/unsigned integer.
    # NumPy 1.26 counts np.timedelta64 as Integral and np.integer, and int()
    # of a duration is its count in the stored unit (1 ns -> 1, 1000 ps -> 1000).
    is_int = (isinstance(raw_mode, int) and not isinstance(raw_mode, bool)) or (
        isinstance(raw_mode, np.integer) and np.dtype(type(raw_mode)).kind in "iu"
    )
    if not is_int or raw_mode < 1:
        raise ValueError(f"screening mode must be a positive integer, got {raw_mode!r}")
    mode = int(raw_mode)
    rates = _real_array("damage_per_hour", measured.damage_per_hour).astype(float)
    if rates.ndim != 1 or rates.size == 0:
        raise ValueError(f"damage_per_hour must be a non-empty 1-D array, got shape {rates.shape}")
    if not np.all(np.isfinite(rates)) or np.any(rates < 0.0):
        raise ValueError(f"damage_per_hour must be finite and >= 0, got {rates!r}")
    current = screening.details.get("current_velocity")

    calc = VIVFatigueCalculator()
    stress = _positive_scalar("scf", measured.scf) * calc.calculate_stress_range(
        member=member, viv_amplitude_ratio=ad, location="crown", mode=mode
    )
    if screening.lock_in_status == "safe" or stress == 0.0:
        predicted = 0.0
    else:
        predicted = f_n * 3600.0 / calc.calculate_allowable_cycles(stress, measured.sn_curve)
    meas = float(rates.max())  # governing row

    if predicted > 0.0:
        ratio = meas / predicted
    else:
        ratio = math.inf if meas > 0.0 else math.nan
    if math.isnan(ratio):
        verdict = "no damage measured or predicted"
    elif predicted > 0.0 and math.isclose(meas, predicted, rel_tol=EQUAL_RATE_RTOL):
        verdict = "prediction equals measured damage"
    elif ratio > 1.0:
        verdict = f"prediction under-predicts measured damage by {ratio:.3g}x (unconservative)"
    elif ratio < 1.0:
        verdict = f"prediction over-predicts measured damage by {1.0 / ratio:.3g}x" if ratio > 0 else (
            "prediction over-predicts: no damage measured"
        )
    else:
        verdict = "prediction equals measured damage"
    return DamageComparison(
        measured_damage_per_hour=meas,
        predicted_damage_per_hour=predicted,
        ratio=ratio,
        predicted_stress_range_mpa=stress,
        frequency_hz=f_n,
        mode=mode,
        lock_in_status=screening.lock_in_status,
        current_velocity=current,
        verdict=verdict,
    )
