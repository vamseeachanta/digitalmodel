"""Energy balance of a vessel impact on a fixed installation.

#3840 item 4, energy step. The vessel's kinetic energy E_k (for example from
:func:`digitalmodel.technical_safety.screen_ship_impact`, which gives
E = 1/2 m (1 + C_a) v^2 in MJ as ``energy_mj``; multiply it by 10^6 for J)
has to go somewhere: into strain energy of the ship, of the struck member
(local denting, :func:`dent_energy_j`), of the boat landing or fender
(:func:`fender_response`) and of the frame (global deformation, from a
collapse analysis), or remain as kinetic energy of a compliant installation
after the impact. This module sums the caller's
absorbed energies and reports the remainder::

    residual = E_k - E_retained - sum(E_absorbed)

The status is ``balanced`` when abs(residual) <= rel_tol * E_k, with
equality judged by :func:`digitalmodel.common.limits.within_limit`,
``unabsorbed`` when energy is left unaccounted for (a mechanism is missing or
the response is not complete) and ``over_absorbed`` when the absorbed
energies exceed what the impact supplied (the inputs are inconsistent).

Basis: conservation of energy. No code clause for the sharing of strain energy
between ship and installation is cited here, and the default tolerance of
1 % is a bookkeeping choice, not a code value. The function judges whether the
caller's numbers add up; it does not decide how the energy is shared, and it
makes no structural acceptance.
"""

from __future__ import annotations

from dataclasses import dataclass, field
import math
from typing import Mapping

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

BASIS = (
    "Conservation of energy; the code clause for strain-energy sharing is not "
    "cited here. Tolerance is a bookkeeping choice, not a code value."
)


@dataclass(frozen=True)
class EnergyBalanceResult:
    kinetic_energy_j: float
    retained_kinetic_j: float
    absorbed_j: float
    residual_j: float
    residual_fraction: float
    status: str  # "balanced", "unabsorbed" or "over_absorbed"
    largest_mechanism: str | None  # None when every absorbed energy is zero
    shares: dict[str, float] = field(default_factory=dict)
    basis: str = BASIS


def impact_energy_balance(
    kinetic_energy_j: float,
    absorbed_j: Mapping[str, float],
    *,
    retained_kinetic_j: float = 0.0,
    rel_tol: float = 0.01,
) -> EnergyBalanceResult:
    """Sum the absorbed energies against the impact kinetic energy.

    Accepted domain (each number a real scalar: a Python or NumPy integer or
    float, Fraction, Decimal or 0-d numeric array; checked with
    :mod:`digitalmodel.common.validate`):

    kinetic_energy_j: E_k [J] supplied by the impact, finite and positive.
    absorbed_j: a non-empty mapping of mechanism name (a non-blank str) to
        strain energy [J], each finite and non-negative.
    retained_kinetic_j: kinetic energy [J] of a compliant installation after
        the impact, 0 for a fixed one; in [0, E_k].
    rel_tol: balance tolerance as a fraction of E_k, in (0, 1).

    Booleans, None, NaN, infinities, masked values, complex numbers, text,
    dates, times and durations (``np.timedelta64`` included) are refused:
    TypeError for a value that is not a real number, ValueError for one out
    of its domain.

    Shares are each mechanism's fraction of E_k. ``largest_mechanism`` is the
    first of the largest entries, or None when every entry is zero.
    """
    e_k = validate.positive("kinetic_energy_j", kinetic_energy_j)
    retained = validate.in_range("retained_kinetic_j", retained_kinetic_j, 0.0, e_k)
    tol = validate.in_range("rel_tol", rel_tol, 0.0, 1.0,
                            low_inclusive=False, high_inclusive=False)
    if not isinstance(absorbed_j, Mapping) or not absorbed_j:
        raise ValueError("absorbed_j must be a non-empty mapping of mechanism name to energy")
    energies: dict[str, float] = {}
    for name, value in absorbed_j.items():
        if not isinstance(name, str) or not name.strip():
            raise ValueError(f"mechanism names must be non-empty strings, got {name!r}")
        energies[name] = validate.non_negative(f"absorbed_j[{name!r}]", value)
    try:
        total = math.fsum(energies.values())
    except OverflowError:
        total = math.inf
    if not math.isfinite(total):
        raise ValueError("the absorbed energies overflow; inputs are too large")
    largest = max(energies, key=energies.__getitem__)
    residual = e_k - retained - total
    fraction = residual / e_k
    # Compare the residual with the tolerance in J, equality to 1e-9 relative:
    # a residual of exactly 1 % in decimal (1,990.6 J of 199,060 J) is
    # 0.01000000000000003 of E_k in binary floats.
    if within_limit(abs(residual), tol * e_k):
        status = "balanced"
    elif residual > 0.0:
        status = "unabsorbed"
    else:
        status = "over_absorbed"
    return EnergyBalanceResult(
        kinetic_energy_j=e_k,
        retained_kinetic_j=retained,
        absorbed_j=total,
        residual_j=residual,
        residual_fraction=fraction,
        status=status,
        largest_mechanism=largest if energies[largest] > 0.0 else None,
        shares={name: energy / e_k for name, energy in energies.items()},
    )
