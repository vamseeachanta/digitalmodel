"""Constant-amplitude fatigue margin of a machine part (screening).

Engine of the planned Deckhand MCP tool ``fatigue_margin_screen`` (issue #8062).

Relationship to the other fatigue engines
-----------------------------------------
The Deckhand ``sn_fatigue_life`` function and :mod:`digitalmodel.fatigue` work a
welded detail against a code S-N curve (DNV-RP-C203 and the BS classes) in stress
*range*. This module works an unwelded machine part against its own endurance
limit in stress *amplitude*, with the Marin modifying factors and a mean-stress
criterion, and reports a factor of safety on load. It does not replace them and
holds no code curve. Mean-stress corrections are the existing
:class:`digitalmodel.structural.fatigue.sn_curves.MeanStressCorrection`, so the
three criteria are defined in one place in the repository.

Method
------
For an alternating stress amplitude ``Sa`` and mean stress ``Sm`` at the notch:

- Fatigue stress-concentration effects and the Marin factors are applied to the
  caller's inputs: notch amplitude ``Sa_notch = kf Sa``, notch mean
  ``Sm_notch = kf_mean Sm`` (``kf_mean`` defaults to ``kf``), and corrected
  endurance limit ``Se = k_factors Se_base`` where ``k_factors`` is the product
  of the surface, size, load, temperature and reliability factors the caller
  supplies. Their values come from the caller's own Marin tables; none is held
  here.
- Factor of safety on load against each mean-stress criterion, the load line
  through the origin:
  Goodman ``n = 1 / (Sa_notch / Se + Sm_notch / Su)``;
  Soderberg, the same with the yield strength ``Sy`` in place of ``Su``;
  Gerber ``n`` solves ``n Sa_notch / Se + (n Sm_notch / Su)^2 = 1``, that is
  ``n = (Su / Sm_notch)^2 (Sa_notch / (2 Se)) (-1 + sqrt(1 + (2 Sm_notch Se /
  (Su Sa_notch))^2))`` for ``Sm_notch > 0``, and ``n = Se / Sa_notch`` at zero
  mean (Shigley, *Mechanical Engineering Design*, Table 6-7 form).
- Margin of safety ``MS = n - 1`` on the governing (smallest) factor.
- First-cycle yield check ``n_y = Sy / (Sa_notch + Sm_notch)`` (the Langer line),
  reported against the Goodman factor, the textbook pairing. The Langer factor is
  never below the Soderberg factor, because ``Se <= Sy``.
- Basquin life at the notch amplitude when the caller supplies the coefficient
  and exponent: ``N = 0.5 (Sa_eq / sigma_f)^(1 / b)``, with ``Sa_eq`` the
  Goodman-equivalent fully reversed amplitude and ``b`` negative. Reversals are
  ``2N``.

Criteria and factors are textbook definitions (Goodman, Gerber, Soderberg,
Basquin, and the Marin factor form of Shigley), not values from a standard. No
standard table or text is reproduced and no material property is held.

Not established by this module
------------------------------
Material properties, notch factors and every Marin factor are caller inputs with
the caller's own source. Also not covered: variable-amplitude loading and
Palmgren-Miner summation (issue #8062 item 2, not implemented here), multiaxial
stress, residual stress, crack growth, corrosion and temperature-dependent
properties beyond the single temperature factor, and any code qualification.
A compressive mean stress is reported without benefit: the criteria here are
applied for ``Sm >= 0`` only, and a negative mean is refused rather than
silently treated as zero.
"""

from __future__ import annotations

import math
import sys
from dataclasses import dataclass, field
from typing import Any, Mapping

from digitalmodel.structural.fatigue.sn_curves import MeanStressCorrection

__all__ = [
    "CRITERIA",
    "FatigueMarginResult",
    "marin_endurance_limit",
    "goodman_factor",
    "soderberg_factor",
    "gerber_factor",
    "basquin_life",
    "fatigue_margin_screen",
]

CRITERIA = ("goodman", "gerber", "soderberg")
_NORMAL_MIN = sys.float_info.min

REFERENCES = [
    "Goodman, Gerber and Soderberg mean-stress criteria and the Marin modifying-factor form: "
    "Shigley, Mechanical Engineering Design (textbook definitions; no table reproduced)",
    "Basquin relation N = 0.5 (Sa / sigma_f')^(1/b) in reversals",
    "Material strengths, notch factors and every Marin factor: caller supplied",
]


def _positive(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a finite positive number")
    try:
        finite = math.isfinite(value)
    except OverflowError:
        raise ValueError(f"{name} is too large for a float") from None
    if not finite or value <= 0:
        raise ValueError(f"{name} must be a finite positive number")
    return float(value)


def _nonnegative(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a finite nonnegative number")
    try:
        finite = math.isfinite(value)
    except OverflowError:
        raise ValueError(f"{name} is too large for a float") from None
    if not finite or value < 0:
        raise ValueError(f"{name} must be a finite nonnegative number")
    return float(value)


def _normal(name: str, value: float) -> float:
    if not math.isfinite(value):
        raise ValueError(f"{name} overflows a float")
    if value != 0.0 and abs(value) < _NORMAL_MIN:
        raise ValueError(f"{name} underflows a float")
    return value


@dataclass(frozen=True)
class FatigueMarginResult:
    """Screening result. Stresses in MPa, factors dimensionless, life in cycles."""

    notch_amplitude_mpa: float
    notch_mean_mpa: float
    corrected_endurance_limit_mpa: float
    marin_factor: float
    goodman_factor: float
    gerber_factor: float
    soderberg_factor: float
    governing_criterion: str
    governing_factor: float
    margin_of_safety: float
    yield_factor: float
    equivalent_amplitude_mpa: float
    basquin_cycles: float | None
    basquin_reversals: float | None
    infinite_life: bool
    references: tuple[str, ...] = field(default=tuple(REFERENCES))
    warnings: tuple[str, ...] = ()


def marin_endurance_limit(
    endurance_limit_mpa: float, factors: Mapping[str, float] | None = None
) -> tuple[float, float]:
    """Corrected endurance limit and the product of the caller's Marin factors."""
    base = _positive("endurance_limit_mpa", endurance_limit_mpa)
    product = 1.0
    for name, value in sorted((factors or {}).items()):
        product *= _positive(f"factor {name}", value)
    product = _normal("Marin factor product", product)
    return _normal("corrected endurance limit", base * product), product


def goodman_factor(amplitude: float, mean: float, endurance: float, ultimate: float) -> float:
    """Factor of safety on load against the modified Goodman line."""
    return _normal("Goodman factor", 1.0 / (amplitude / endurance + mean / ultimate))


def soderberg_factor(amplitude: float, mean: float, endurance: float, yield_mpa: float) -> float:
    """Factor of safety on load against the Soderberg line."""
    return _normal("Soderberg factor", 1.0 / (amplitude / endurance + mean / yield_mpa))


def gerber_factor(amplitude: float, mean: float, endurance: float, ultimate: float) -> float:
    """Factor of safety on load against the Gerber parabola."""
    if mean == 0.0:
        return _normal("Gerber factor", endurance / amplitude)
    ratio = ultimate / mean
    inner = 2.0 * mean * endurance / (ultimate * amplitude)
    return _normal(
        "Gerber factor",
        0.5 * ratio * ratio * (amplitude / endurance) * (-1.0 + math.sqrt(1.0 + inner * inner)),
    )


def basquin_life(amplitude: float, fatigue_strength_coefficient: float, exponent: float) -> float:
    """Cycles to failure from the Basquin relation; ``exponent`` is negative."""
    coefficient = _positive("fatigue_strength_coefficient_mpa", fatigue_strength_coefficient)
    if isinstance(exponent, bool) or not isinstance(exponent, (int, float)):
        raise ValueError("basquin_exponent must be a finite negative number")
    if not math.isfinite(exponent) or exponent >= 0:
        raise ValueError("basquin_exponent must be a finite negative number")
    return _normal("Basquin cycles", 0.5 * (amplitude / coefficient) ** (1.0 / exponent))


def fatigue_margin_screen(
    *,
    stress_amplitude_mpa: float,
    mean_stress_mpa: float,
    ultimate_strength_mpa: float,
    yield_strength_mpa: float,
    endurance_limit_mpa: float,
    kf: float = 1.0,
    kf_mean: float | None = None,
    marin_factors: Mapping[str, float] | None = None,
    fatigue_strength_coefficient_mpa: float | None = None,
    basquin_exponent: float | None = None,
) -> FatigueMarginResult:
    """Factors of safety, margin and life of an unwelded part at one stress state.

    ``kf`` is the fatigue stress-concentration factor applied to the amplitude and,
    unless ``kf_mean`` is given, to the mean. ``marin_factors`` is the caller's own
    surface, size, load, temperature and reliability factors, each above zero; their
    product corrects the endurance limit. Give both
    ``fatigue_strength_coefficient_mpa`` and ``basquin_exponent`` for a finite life,
    or neither.
    """
    amplitude = _positive("stress_amplitude_mpa", stress_amplitude_mpa)
    mean = _nonnegative("mean_stress_mpa", mean_stress_mpa)
    ultimate = _positive("ultimate_strength_mpa", ultimate_strength_mpa)
    yield_mpa = _positive("yield_strength_mpa", yield_strength_mpa)
    notch = _positive("kf", kf)
    notch_mean = _positive("kf_mean", notch if kf_mean is None else kf_mean)

    warnings: list[str] = []
    if yield_mpa > ultimate:
        raise ValueError("yield_strength_mpa must be at most ultimate_strength_mpa")

    endurance, product = marin_endurance_limit(endurance_limit_mpa, marin_factors)
    if endurance >= ultimate:
        raise ValueError(
            "corrected endurance limit is at or above the ultimate strength; check the "
            "endurance limit and the Marin factors"
        )

    sa = _normal("notch amplitude", notch * amplitude)
    sm = _normal("notch mean", notch_mean * mean)
    if sm >= ultimate:
        raise ValueError(
            "notch mean stress is at or above the ultimate strength: no mean-stress "
            "criterion applies"
        )
    if sm >= yield_mpa:
        warnings.append(
            "notch mean stress is at or above the yield strength; the Soderberg factor is "
            "reported but the part yields on the first cycle"
        )

    factors = {
        "goodman": goodman_factor(sa, sm, endurance, ultimate),
        "gerber": gerber_factor(sa, sm, endurance, ultimate),
        "soderberg": soderberg_factor(sa, sm, endurance, yield_mpa),
    }
    governing = min(CRITERIA, key=lambda name: factors[name])
    governing_factor = factors[governing]
    yield_factor = _normal("yield factor", yield_mpa / (sa + sm))
    # The Langer line is compared with Goodman, the textbook pairing. It is never below the
    # Soderberg factor: Se <= Sy, so Sa / Se + Sm / Sy >= (Sa + Sm) / Sy for every input.
    if yield_factor < factors["goodman"]:
        warnings.append(
            f"first-cycle yield governs over Goodman: the Langer yield factor "
            f"{yield_factor:.3f} is below the Goodman factor {factors['goodman']:.3f}"
        )

    equivalent = _normal(
        "equivalent amplitude", MeanStressCorrection.goodman(sa, sm, ultimate)
    )
    infinite = equivalent <= endurance
    cycles: float | None = None
    reversals: float | None = None
    if (fatigue_strength_coefficient_mpa is None) != (basquin_exponent is None):
        raise ValueError(
            "give both fatigue_strength_coefficient_mpa and basquin_exponent, or neither"
        )
    if fatigue_strength_coefficient_mpa is not None:
        cycles = basquin_life(equivalent, fatigue_strength_coefficient_mpa, basquin_exponent)
        reversals = _normal("Basquin reversals", 2.0 * cycles)
        if infinite:
            warnings.append(
                "the Goodman-equivalent amplitude is at or below the corrected endurance "
                "limit, so the Basquin life is an extrapolation beyond the knee and is not "
                "a life estimate"
            )
    else:
        warnings.append(
            "life not established: no Basquin coefficient and exponent were given, so only "
            "the infinite-life verdict against the corrected endurance limit is reported"
        )

    warnings.append(
        "screening value from the caller's material properties, notch factors and Marin "
        "factors: variable-amplitude loading and Palmgren-Miner summation, multiaxial stress, "
        "residual stress, crack growth and corrosion are not included, and no code qualifies "
        "a part by this result"
    )
    return FatigueMarginResult(
        notch_amplitude_mpa=sa,
        notch_mean_mpa=sm,
        corrected_endurance_limit_mpa=endurance,
        marin_factor=product,
        goodman_factor=factors["goodman"],
        gerber_factor=factors["gerber"],
        soderberg_factor=factors["soderberg"],
        governing_criterion=governing,
        governing_factor=governing_factor,
        margin_of_safety=governing_factor - 1.0,
        yield_factor=yield_factor,
        equivalent_amplitude_mpa=equivalent,
        basquin_cycles=cycles,
        basquin_reversals=reversals,
        infinite_life=infinite,
        warnings=tuple(warnings),
    )
