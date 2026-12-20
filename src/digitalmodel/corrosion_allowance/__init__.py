"""Corrosion allowance and remaining life (issue #5003, corrosion phase).

Parallel to :mod:`digitalmodel.current_loads`:

* :mod:`.allowance`      allowance rules across codes (DNV-OS-F101, DNV-RP-B401,
  DNV-OS-J101, NORSOK M-001, API RP 1111, ASME B31.4 / B31.8) and the reference-case spread;
* :mod:`.remaining_life` API 570 rate and remaining life, API 579 FCA, built on
  :mod:`digitalmodel.asset_integrity.inspection_planning`;
* :mod:`.lookup`         CSV lookup, zone x service x design life;
* :mod:`.sources`        register of code values with document, clause and status.

Method, reference case and limits of use: ``docs/domains/corrosion/README.md``.
"""

from digitalmodel.corrosion_allowance.allowance import (
    REFERENCE_CASE,
    RULES,
    SERVICES,
    ZONES,
    AllowanceBasis,
    AllowanceRow,
    allowance_from_rate,
    allowance_table,
    b314_nominal_wall,
    b314_pressure_wall,
    bases_for,
    norsok_splash_allowance,
    reference_spread,
    spread_summary,
    spread_table_markdown,
)
from digitalmodel.corrosion_allowance.remaining_life import (
    RemainingLife,
    future_corrosion_allowance,
    rate_from_readings,
    remaining_life_api570,
)
from digitalmodel.corrosion_allowance.sources import CodeValue, MissingCodeValue, load_register

__all__ = [
    "REFERENCE_CASE", "RULES", "SERVICES", "ZONES", "AllowanceBasis", "AllowanceRow",
    "allowance_from_rate", "allowance_table", "b314_nominal_wall", "b314_pressure_wall", "bases_for", "norsok_splash_allowance",
    "reference_spread", "spread_summary", "spread_table_markdown", "RemainingLife",
    "future_corrosion_allowance", "rate_from_readings", "remaining_life_api570", "CodeValue",
    "MissingCodeValue", "load_register",
]
