# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Output-driven single-zone CP screening: ledger, calculation and output checks.

This wraps ``design_spec`` in the three stages of the output-driven pipeline
pattern (digitalmodel#689, after the diffraction pilot #622):

1. Assumption ledger: ``CPDesignSpec`` has no defaults, so every design input
   is user supplied and is not recorded. The only value the calculation
   assumes is the design-year convention, ``_kernels.HOURS_PER_YEAR``
   (365 days times 24 hours, no leap days), and it is recorded.
2. Calculation input: the validated YAML spec, run by ``calculate_design``.
3. Sanity-checked output: ``sanity_check_design`` recomputes current demand,
   lifetime charge and net anode mass from the input basis and compares each
   with the reported value before the result is returned.
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from pathlib import Path

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection.design_spec import CPDesignSpec, calculate_design
from digitalmodel.common import validate
from digitalmodel.common.assumption_ledger import (
    AssumptionLedger,
    AssumptionSource,
    Confidence,
)

# Relative tolerance for comparing a reported value with its recomputation;
# both use the same double-precision operations, so only rounding differs.
REL_TOL = 1e-9


def design_assumptions() -> AssumptionLedger:
    """Return the ledger of values the single-zone calculation assumes."""
    ledger = AssumptionLedger()
    ledger.record(
        "hours_per_year",
        kernel.HOURS_PER_YEAR,
        AssumptionSource.ASSUMED_DEFAULT,
        "Design year of 365 days times 24 hours, without leap days.",
        Confidence.HIGH,
        impact=1,
    )
    return ledger


def _field(mapping: object, key: str, where: str) -> object:
    if not isinstance(mapping, Mapping):
        raise TypeError(f"{where} must be a mapping, got {type(mapping).__name__}")
    if key not in mapping:
        raise ValueError(f"{where} is missing {key}")
    return mapping[key]


def sanity_check_design(result: Mapping) -> list[dict]:
    """Recompute a ``calculate_design`` result and compare each output.

    Accepted domain: ``input_basis`` area, current density, design life and
    capacity are finite and positive; coating fraction is in [0, 1];
    utilisation is in (0, 1]; reported current, charge and mass are finite
    and non-negative. Python or NumPy real scalars only: booleans, NaN,
    None, masked values, complex, date or time values and text are refused.

    Returns:
        One mapping per check with ``check``, ``reported``, ``expected`` and
        ``passed`` (relative tolerance ``REL_TOL``).

    Raises:
        TypeError: A field is not a real scalar or a container is not a mapping.
        ValueError: A field is missing, not finite or out of its domain.
    """
    basis = _field(result, "input_basis", "result")
    area = validate.positive("area_m2", _field(basis, "area_m2", "input_basis"))
    density = validate.positive(
        "current_density_A_m2", _field(basis, "current_density_A_m2", "input_basis")
    )
    fraction = validate.in_range(
        "coating_fraction", _field(basis, "coating_fraction", "input_basis"), 0.0, 1.0
    )
    life = validate.positive(
        "design_life_years", _field(basis, "design_life_years", "input_basis")
    )
    capacity = validate.positive(
        "electrochemical_capacity_Ah_kg",
        _field(basis, "electrochemical_capacity_Ah_kg", "input_basis"),
    )
    utilisation = validate.in_range(
        "utilisation",
        _field(basis, "utilisation", "input_basis"),
        0.0,
        1.0,
        low_inclusive=False,
    )
    reported = {
        key: validate.non_negative(key, _field(result, key, "result"))
        for key in ("current_demand_A", "required_charge_Ah", "required_anode_mass_kg")
    }
    current = area * density * fraction
    charge = reported["current_demand_A"] * life * kernel.HOURS_PER_YEAR
    mass = reported["required_charge_Ah"] / (capacity * utilisation)
    checks = []
    for name, key, expected in (
        ("current = area x density x coating fraction", "current_demand_A", current),
        ("charge = current x life x hours per year", "required_charge_Ah", charge),
        ("mass = charge / (capacity x utilisation)", "required_anode_mass_kg", mass),
    ):
        checks.append(
            {
                "check": name,
                "reported": reported[key],
                "expected": expected,
                "passed": math.isclose(reported[key], expected, rel_tol=REL_TOL),
            }
        )
    return checks


def checked_design_from_yaml(path: str | Path) -> dict:
    """Run the YAML screening with its assumption ledger and output checks.

    Returns:
        The ``calculate_design`` mapping plus ``assumption_ledger`` (ledger
        ``to_dict``) and ``sanity_checks`` (all passed).

    Raises:
        OSError, yaml.YAMLError, pydantic.ValidationError: As ``CPDesignSpec.from_yaml``.
        ValueError: A result exceeds floating-point range or a check fails.
    """
    result = calculate_design(CPDesignSpec.from_yaml(str(path)))
    checks = sanity_check_design(result)
    failed = [check["check"] for check in checks if not check["passed"]]
    if failed:
        raise ValueError(f"CP output sanity check failed: {'; '.join(failed)}")
    return {
        **result,
        "assumption_ledger": design_assumptions().to_dict(),
        "sanity_checks": checks,
    }


__all__ = ["REL_TOL", "checked_design_from_yaml", "design_assumptions", "sanity_check_design"]
