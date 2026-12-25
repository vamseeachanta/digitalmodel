"""Energy balance of a vessel impact on a fixed installation.

#3840 item 4, energy step. The vessel's kinetic energy E_k (for example from
:func:`digitalmodel.technical_safety.screen_ship_impact`, which gives
E = 1/2 m (1 + C_a) v^2) has to go somewhere: into strain energy of the ship,
of the struck member (local denting, :func:`dent_energy_j`), of the boat
landing or fender (:func:`fender_response`) and of the frame (global
deformation, from a collapse analysis), or remain as kinetic energy of a
compliant installation after the impact. This module sums the caller's
absorbed energies and reports the remainder::

    residual = E_k - E_retained - sum(E_absorbed)

The status is ``balanced`` when abs(residual) <= rel_tol * E_k,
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

from digitalmodel.common import _screening


def _checked(check, name: str, value: object) -> float:
    """Apply a shared scalar check; an integer too large for a float is a ValueError."""
    try:
        return check(name, value)
    except OverflowError as error:
        raise ValueError(f"{name} must be finite; integer too large for a float") from error


def require_finite(name: str, value: object) -> float:
    return _checked(_screening.require_finite, name, value)


def require_positive(name: str, value: object) -> float:
    return _checked(_screening.require_positive, name, value)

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
    largest_mechanism: str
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

    kinetic_energy_j: E_k [J] supplied by the impact, finite and positive.
    absorbed_j: mechanism name to strain energy [J], at least one entry; each
        value finite and non-negative.
    retained_kinetic_j: kinetic energy [J] of a compliant installation after
        the impact, 0 for a fixed one; not above E_k.
    rel_tol: balance tolerance as a fraction of E_k, 0 < rel_tol < 1.

    Shares are each mechanism's fraction of E_k.
    """
    e_k = require_positive("kinetic_energy_j", kinetic_energy_j)
    retained = require_finite("retained_kinetic_j", retained_kinetic_j)
    if not 0.0 <= retained <= e_k:
        raise ValueError(f"retained_kinetic_j must be in [0, E_k], got {retained_kinetic_j!r}")
    tol = require_finite("rel_tol", rel_tol)
    if not 0.0 < tol < 1.0:
        raise ValueError(f"rel_tol must be in (0, 1), got {rel_tol!r}")
    if not isinstance(absorbed_j, Mapping) or not absorbed_j:
        raise ValueError("absorbed_j must be a non-empty mapping of mechanism name to energy")
    energies: dict[str, float] = {}
    for name, value in absorbed_j.items():
        if not isinstance(name, str) or not name.strip():
            raise ValueError(f"mechanism names must be non-empty strings, got {name!r}")
        energy = require_finite(f"absorbed_j[{name!r}]", value)
        if energy < 0.0:
            raise ValueError(f"absorbed_j[{name!r}] must be non-negative, got {value!r}")
        energies[name] = energy
    try:
        total = math.fsum(energies.values())
    except OverflowError:
        total = math.inf
    if not math.isfinite(total):
        raise ValueError("the absorbed energies overflow; inputs are too large")
    residual = e_k - retained - total
    fraction = residual / e_k
    if abs(fraction) <= tol:
        status = "balanced"
    elif fraction > 0.0:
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
        largest_mechanism=max(energies, key=energies.__getitem__),
        shares={name: energy / e_k for name, energy in energies.items()},
    )
