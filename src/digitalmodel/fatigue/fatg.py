"""Closed-form narrow-band spectral fatigue (legacy FATG method).

Port of a legacy in-house Fortran spectral-fatigue program ("FATG",
1989-1991 era) used for plate structures and tubular jack-up legs. The
method is the classic closed-form chain:

    stress RAO x Bretschneider wave spectrum x wave scatter table
    x directional spreading x S-N curve -> Miner damage summation

Algorithm (faithful to the Fortran arithmetic):

1. **Significant stress response** per sea state (``SPECTO`` subroutine)::

       sigma_s = Hs * sqrt( 2 * trapz( RAO(w)^2 * 1400/(Tz^4 w^5)
                                       * exp(-700/(Tz^4 w^4)), w ) )

   The kernel is algebraically identical to a standard Bretschneider
   spectrum ``S(w) = (5/16) Hs^2 wp^4 / w^5 * exp(-1.25 (wp/w)^4)`` with
   peak frequency ``wp = 560**0.25 / Tz`` (i.e. ``Tp ~= 1.2916 Tz``), and
   ``sigma_s`` is then the *significant stress range* ``4*sqrt(m0)`` of
   the response.  (The source comments quote ``Tp = Tz/0.71`` and print
   ``Tp = 1.3 Tz``; the integration constants above are what the code
   actually computes.)

2. **Three-block Rayleigh discretisation**: the stress-range distribution
   in each sea state is collapsed to three constant-amplitude blocks at
   ``(1.271, 0.59, 0.28) * sigma_s``, each carrying one third of the
   cycles of its wave-heading group.

3. **Directional spreading**: cycles are distributed over three heading
   groups (0deg, +/-45deg, 90deg to the primary direction) through a fixed
   spreading matrix applied to the input weights ``(p0, p45, p90)``,
   fractions summing to 1 within 0.001::

       n0   ~ 0.475*p0 + 0.5*p45 + 0.025*p90
       n45  ~ 0.25 *p0 + 0.5*p45 + 0.25 *p90
       n90  ~ 0.025*p0 + 0.5*p45 + 0.475*p90

   The legacy matrix does not conserve cycles: with a unit sum the three
   heading groups together carry 0.75 x (all p0 or all p90) to 1.5 x (all
   p45) the base count. Per-heading stress reduction factors are applied (member-type
   presets below).  With ``spreading=None`` the program's uniform mode is
   reproduced: every heading group carries the full cycle count
   ``T * occurrence / (3 Tz)`` per block (deliberately conservative).

4. **S-N + Miner**: one-slope S-N curve ``log10(N) = log10_a - m*log10(S)``
   with legacy DNV constants (English units, stress in psi, m = 3):
   E = 18.499, F = 18.2845, T = 18.64786.  Damage per year is the Miner
   sum over sea states, blocks and headings.

Units: any consistent set. The legacy constants assume stress RAO in psi
per unit wave height (ft), Hs in ft, Tz in s. Supplying a metric S-N
intercept makes the whole chain metric.

Validated against a line-by-line transliteration of the legacy Fortran
(see ``tests/fatigue/test_fatg.py`` for the oracle and tolerances).
"""

from __future__ import annotations

import math
import numbers
import sys
import warnings
from dataclasses import dataclass, field
from typing import Optional, Sequence

__all__ = [
    "SECONDS_PER_YEAR",
    "FATG_SN_CURVES",
    "FATG_BLOCK_FACTORS",
    "FATG_SPREADING_MATRIX",
    "FATG_DIRECTION_FACTOR_PRESETS",
    "FatgSeaState",
    "FatgSeaStateResult",
    "FatgResult",
    "fatg_significant_stress_range",
    "fatg_heading_cycles",
    "fatg_sea_state_damage",
    "fatg_annual_damage",
]

# Seconds per (365-day) year, as hard-coded in the legacy program (TIME).
SECONDS_PER_YEAR = 31_536_000.0

# Legacy one-slope DNV S-N intercepts, log10(a), English units (psi), m = 3.
FATG_SN_CURVES = {
    "E": 18.499,
    "F": 18.2845,
    "T": 18.64786,
}

# Three-block discretisation of the Rayleigh stress-range distribution:
# block stress = factor * significant stress range, each block carries an
# equal share (1/3) of the heading-group cycle count.
FATG_BLOCK_FACTORS = (1.271, 0.59, 0.28)

# Fixed spreading matrix: rows = heading group (0, 45, 90 deg), columns =
# input weight (p0, p45, p90), fractions summing to 1 within 0.001.
FATG_SPREADING_MATRIX = (
    (0.475, 0.5, 0.025),
    (0.25, 0.5, 0.25),
    (0.025, 0.5, 0.475),
)

# Per-heading stress reduction factors (0deg, 45deg, 90deg groups).
#   general  : original program (cos 45deg at 45; cos 78.75deg at 90 --
#              "theoretically 0 but that would not be conservative")
#   chord    : later 3-chord-leg variant, chord members (unity at 0 and 45)
#   diagonal : later variant, diagonals/horizontals (no reduction)
FATG_DIRECTION_FACTOR_PRESETS = {
    "general": (1.0, math.cos(math.pi / 4.0), math.cos(math.pi * 7.0 / 16.0)),
    "chord": (1.0, 1.0, math.cos(math.pi * 7.0 / 16.0)),
    "diagonal": (1.0, 1.0, 1.0),
}


@dataclass(frozen=True)
class FatgSeaState:
    """One row of the wave scatter table.

    ``occurrence`` is the fraction of the year spent in this sea state.
    ``spreading = (p0, p45, p90)`` are the directional weights of the
    legacy input deck, fractions summing to 1 within 0.001; ``None``
    selects the program's uniform (no-spreading-input) mode.
    """

    hs: float
    tz: float
    occurrence: float
    spreading: Optional[tuple[float, float, float]] = None


@dataclass(frozen=True)
class FatgSeaStateResult:
    hs: float
    tz: float
    tp: float
    occurrence: float
    significant_stress_range: float
    damage_per_year: float


@dataclass(frozen=True)
class FatgResult:
    """Aggregate result. ``annual_damage`` is the Miner sum per year;
    the legacy report echoes are ``life_used_percent_*``."""

    annual_damage: float
    fatigue_life_years: float
    life_used_percent_1yr: float
    life_used_percent_10yr: float
    sea_states: list[FatgSeaStateResult] = field(default_factory=list)


def fatg_significant_stress_range(
    omega: Sequence[float],
    stress_rao: Sequence[float],
    hs: float,
    tz: float,
) -> float:
    """Significant stress range of the response in one sea state.

    Trapezoidal integration of ``RAO(w)^2 * S_B(w)`` on the RAO's own
    frequency grid (rad/s), exactly as the legacy ``SPECTO`` subroutine.
    The legacy deck always used 18 points; any length >= 2 is accepted.
    """
    _validate_rao(omega, stress_rao)
    if not math.isfinite(hs) or hs < 0.0:
        raise ValueError(f"hs must be finite and non-negative; got {hs!r}")
    if not math.isfinite(tz) or tz <= 0.0:
        raise ValueError(f"tz must be finite and positive; got {tz!r}")

    st4 = 1.0 / tz**4
    st2 = 1400.0 * st4
    st3 = 700.0 * st4

    def ordinate(i: int) -> float:
        w = omega[i]
        return stress_rao[i] ** 2 * w ** (-5) * st2 * math.exp(-st3 * w ** (-4))

    total = 0.0
    for i in range(len(omega) - 1):
        total += 0.5 * (ordinate(i) + ordinate(i + 1)) * (omega[i + 1] - omega[i])
    return math.sqrt(2.0 * total) * hs


def fatg_heading_cycles(
    tz: float,
    occurrence: float,
    spreading: Optional[tuple[float, float, float]] = None,
    seconds_per_year: float = SECONDS_PER_YEAR,
) -> tuple[float, float, float]:
    """Cycles per year *per stress block* in each heading group (0/45/90).

    With ``spreading`` given, the fixed spreading matrix distributes the
    sea state's cycles over the heading groups. With ``spreading=None``
    (legacy uniform mode) every heading group carries the same full count
    ``T*occurrence/(3*Tz)`` -- conservative by construction.
    """
    if not math.isfinite(tz) or tz <= 0.0:
        raise ValueError(f"tz must be finite and positive; got {tz!r}")
    _check_occurrence(occurrence)
    base = seconds_per_year * occurrence / tz / 3.0
    if spreading is None:
        return (base, base, base)
    p0, p45, p90 = spreading
    if not all(math.isfinite(p) for p in (p0, p45, p90)) or min(p0, p45, p90) < 0.0:
        raise ValueError(
            f"spreading weights must be finite and non-negative; got {spreading!r}"
        )
    validate_spreading(spreading)
    return tuple(
        base * (row[0] * p0 + row[1] * p45 + row[2] * p90)
        for row in FATG_SPREADING_MATRIX
    )  # type: ignore[return-value]


def fatg_sea_state_damage(
    significant_stress_range: float,
    tz: float,
    occurrence: float,
    log10_a: float,
    slope: float = 3.0,
    direction_factors: tuple[float, float, float] = FATG_DIRECTION_FACTOR_PRESETS[
        "general"
    ],
    spreading: Optional[tuple[float, float, float]] = None,
    seconds_per_year: float = SECONDS_PER_YEAR,
) -> float:
    """Miner damage per year contributed by one sea state.

    3 stress blocks x 3 heading groups; each block-heading combination has
    stress ``block_factor * direction_factor * sigma_s`` and the heading's
    per-block cycle count against ``N = 10**(log10_a - slope*log10(S))``.
    """
    if significant_stress_range <= 0.0:
        raise ValueError("significant_stress_range must be positive")
    cycles = fatg_heading_cycles(tz, occurrence, spreading, seconds_per_year)
    damage = 0.0
    for n_heading, factor in zip(cycles, direction_factors):
        for block in FATG_BLOCK_FACTORS:
            stress = significant_stress_range * block * factor
            n_fail = 10.0 ** (log10_a - slope * math.log10(stress))
            damage += n_heading / n_fail
    return damage


def fatg_annual_damage(
    omega: Sequence[float],
    stress_rao: Sequence[float],
    sea_states: Sequence[FatgSeaState],
    sn_curve: str | None = "F",
    log10_a: float | None = None,
    slope: float = 3.0,
    member_type: str = "general",
    seconds_per_year: float = SECONDS_PER_YEAR,
) -> FatgResult:
    """Full legacy FATG run: scatter table -> Miner damage per year.

    ``sn_curve`` selects a legacy constant (E/F/T, psi units); passing
    ``log10_a`` explicitly overrides it (any consistent unit system).
    ``member_type`` selects the direction-factor preset
    (general/chord/diagonal).
    """
    if log10_a is None:
        if sn_curve is None:
            raise ValueError("provide sn_curve or log10_a")
        key = str(sn_curve).strip().upper()
        if key not in FATG_SN_CURVES:
            raise ValueError(
                f"sn_curve must be one of {sorted(FATG_SN_CURVES)}; got {sn_curve!r}"
            )
        log10_a = FATG_SN_CURVES[key]
    if isinstance(log10_a, bool) or not math.isfinite(log10_a):
        raise ValueError(f"log10_a must be finite; got {log10_a!r}")
    if isinstance(slope, bool) or not math.isfinite(slope) or slope <= 0.0:
        raise ValueError(f"slope must be finite and positive; got {slope!r}")
    preset = str(member_type).strip().lower()
    if preset not in FATG_DIRECTION_FACTOR_PRESETS:
        raise ValueError(
            "member_type must be one of "
            f"{sorted(FATG_DIRECTION_FACTOR_PRESETS)}; got {member_type!r}"
        )
    direction_factors = FATG_DIRECTION_FACTOR_PRESETS[preset]
    if not sea_states:
        raise ValueError("sea_states must be non-empty")
    occurrence_total = validate_occurrences(
        [state.occurrence for state in sea_states], warn_partial=False
    )

    results: list[FatgSeaStateResult] = []
    total = 0.0
    for state in sea_states:
        sigma_s = fatg_significant_stress_range(omega, stress_rao, state.hs, state.tz)
        damage = fatg_sea_state_damage(
            sigma_s,
            state.tz,
            state.occurrence,
            log10_a,
            slope,
            direction_factors,
            state.spreading,
            seconds_per_year,
        )
        total += damage
        results.append(
            FatgSeaStateResult(
                hs=state.hs,
                tz=state.tz,
                tp=1.3 * state.tz,  # legacy report echo
                occurrence=state.occurrence,
                significant_stress_range=sigma_s,
                damage_per_year=damage,
            )
        )

    if total <= 0.0:
        raise ValueError("accumulated zero damage; check the RAO and scatter inputs")
    if is_partial_year(occurrence_total):
        warn_partial_year(occurrence_total, "occurrence", stacklevel=2)
    return FatgResult(
        annual_damage=total,
        fatigue_life_years=1.0 / total,
        life_used_percent_1yr=total * 100.0,
        life_used_percent_10yr=total * 1000.0,
        sea_states=results,
    )


_TOTAL_EPSILON = 1e-12  # binary rounding of decimal tables
SPREADING_SUM_TOLERANCE = 1e-3
"""Allowed deviation of p0 + p45 + p90 from one, the scatter path's tolerance."""


def validate_spreading(spreading: Sequence[float], label: str = "spreading") -> None:
    """Spreading weights are fractions summing to 1 within 0.001.

    Every heading-group count scales linearly with the weights, so a short
    sum understates damage (non-conservative). The legacy matrix itself does
    not conserve cycles (0.75 x to 1.5 x the base count for a unit sum); this
    check fixes the input scale only. A tiny epsilon keeps a decimal set that
    is exactly 0.001 from one inside the band despite binary rounding.
    """
    total = math.fsum(spreading)
    if abs(total - 1.0) > SPREADING_SUM_TOLERANCE + _TOTAL_EPSILON:
        raise ValueError(
            f"{label} p0 + p45 + p90 must sum to 1 within {SPREADING_SUM_TOLERANCE}; "
            f"sum is {total!r}"
        )


OCCURRENCE_TOTAL_TOLERANCE = 1e-3
"""Allowed excess of the occurrence total over one year, matching the
structural scatter path's probability-sum tolerance (#4420)."""

PARTIAL_YEAR_WARNING = 0.999
"""Occurrence totals below this (less a binary-rounding epsilon) cover a
partial year and raise ``PartialYearWarning``."""


class PartialYearWarning(UserWarning):
    """The scatter table covers less than a full year of exposure."""


def is_partial_year(total: float) -> bool:
    """True when an occurrence total is below ``PARTIAL_YEAR_WARNING``.

    A decimal table that sums to exactly 0.999 is not partial, despite
    binary rounding (0.3 + 0.699 = 0.9989999999999999).
    """
    return total < PARTIAL_YEAR_WARNING - _TOTAL_EPSILON


def warn_partial_year(total: float, label: str, stacklevel: int = 1) -> None:
    """Issue ``PartialYearWarning``; ``stacklevel`` as in ``warnings.warn``.

    ``stacklevel=1`` points at the line calling this function, ``2`` at the
    caller of that function. Larger levels stop at the outermost frame.

    Uses ``warnings.warn_explicit`` with a fresh registry, so the default
    filter shows the warning on every run rather than once per process.
    Filters such as ``ignore`` and ``error`` still apply.
    """
    frame = sys._getframe()
    for _ in range(stacklevel):
        if frame.f_back is None:
            break
        frame = frame.f_back

    module_globals = frame.f_globals
    # module_globals is passed only with a __spec__ that carries a loader and
    # a __loader__ that is absent or equal to it. CPython 3.12
    # importlib._bootstrap_external._bless_my_loader raises for __spec__ None
    # without a loader (exec frames), and issues its own DeprecationWarning for
    # __spec__ None with __loader__ set (a script run as __main__) or for
    # __loader__ != __spec__.loader; "-W error" would raise that in place of
    # this warning. linecache still finds file-backed source by filename, and a
    # zip-imported module's __loader__ is its __spec__.loader.
    spec = module_globals.get("__spec__")
    spec_loader = getattr(spec, "loader", None) if spec is not None else None
    loader = module_globals.get("__loader__")
    has_loader = spec_loader is not None and (
        loader is None or loader is spec_loader or loader == spec_loader
    )
    warnings.warn_explicit(
        f"{label} total {total!r} is below {PARTIAL_YEAR_WARNING}; the damage "
        "covers a partial year, not a full annual exposure",
        PartialYearWarning,
        frame.f_code.co_filename,
        frame.f_lineno,
        module=module_globals.get("__name__", "<unknown>"),
        registry=None,
        module_globals=module_globals if has_loader else None,
    )


def _check_occurrence(occurrence: float, label: str = "occurrence") -> None:
    if (
        isinstance(occurrence, bool)
        or not isinstance(occurrence, numbers.Real)  # numpy scalars included
        or not math.isfinite(occurrence)
        or not 0.0 <= occurrence <= 1.0
    ):
        raise ValueError(f"{label} must be a finite fraction in [0, 1]; got {occurrence!r}")


def validate_occurrences(
    occurrences: Sequence[float], label: str = "occurrence", warn_partial: bool = True
) -> float:
    """Exposure rules for a scatter table (#4349, same as #4420).

    Each fraction is a real number (numpy scalars included, bool excluded),
    finite and in [0, 1]. The total is
    positive and at most one year plus ``OCCURRENCE_TOTAL_TOLERANCE``. The
    tolerance is one-sided: it admits rounded tables slightly above one, and
    any total below one is accepted as a partial year. Fractions are not
    normalised. With ``warn_partial``, a total below ``PARTIAL_YEAR_WARNING``
    raises ``PartialYearWarning`` at the caller, because the result then
    covers less than a full year. A tiny epsilon keeps decimal tables that
    sum to exactly 1.001 or 0.999 on the intended side despite binary
    rounding. Returns the total.
    """
    for index, occurrence in enumerate(occurrences):
        _check_occurrence(occurrence, f"sea_states[{index}].{label}")
    total = math.fsum(occurrences)
    if total <= 0.0:
        raise ValueError(f"{label} total is zero; no exposure to assess")
    if total > 1.0 + OCCURRENCE_TOTAL_TOLERANCE + _TOTAL_EPSILON:
        raise ValueError(
            f"{label} total {total!r} exceeds one year "
            f"(tolerance {OCCURRENCE_TOTAL_TOLERANCE})"
        )
    if warn_partial and is_partial_year(total):
        warn_partial_year(total, label, stacklevel=2)
    return total


def _validate_rao(omega: Sequence[float], stress_rao: Sequence[float]) -> None:
    if len(omega) != len(stress_rao) or len(omega) < 2:
        raise ValueError("omega and stress_rao must be equal-length (>= 2)")
    for name, values in (("omega", omega), ("stress_rao", stress_rao)):
        bad = [i for i, v in enumerate(values) if not math.isfinite(v)]
        if bad:
            raise ValueError(f"{name} values must be finite; non-finite at index {bad}")
    if any(b <= a for a, b in zip(omega, omega[1:])):
        raise ValueError("omega must be strictly increasing")
    if omega[0] <= 0.0:
        raise ValueError("omega must be positive (rad/s)")
    if any(v < 0.0 for v in stress_rao):
        raise ValueError("stress_rao ordinates must be non-negative")
