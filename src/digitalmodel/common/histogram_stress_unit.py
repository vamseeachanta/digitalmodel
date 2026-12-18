"""Stress-unit contract for fatigue histograms that feed BS 7910 (#4349).

The combined fatigue sheet holds stress-range bin starts. BS 7910 flaw growth
forms delta_P_b = bin midpoint / 1000 in MPa, so it reads those bins as kPa.
A histogram block may declare ``stress_unit``: "Pa", "kPa" or "MPa". Only kPa
(or an undeclared unit, assumed kPa) may reach that division; no conversion
is done here.
"""

from collections.abc import Mapping

STRESS_UNITS = ("Pa", "kPa", "MPa")
BS7910_BIN_UNIT = "kPa"
_KPA_PER_MPA = 1000.0


def stress_unit_of(block, where):
    """Return the declared ``stress_unit`` of a histogram block, or None.

    ``where`` names the block in error messages, e.g. "histogram.wave".
    """
    if block is None:
        return None
    if not isinstance(block, Mapping):
        raise ValueError(f"{where} must be a mapping, got {block!r}")
    unit = block.get("stress_unit")
    if unit is not None and (not isinstance(unit, str) or unit not in STRESS_UNITS):
        raise ValueError(f"{where}.stress_unit must be one of {STRESS_UNITS}, got {unit!r}")
    return unit


def require_bs7910_bins(unit, where):
    """Raise unless ``unit`` is the kPa basis BS 7910 reads (None assumes kPa)."""
    if unit is not None and unit != BS7910_BIN_UNIT:
        raise ValueError(
            f"{where}: the combined sheet feeds BS 7910, which reads kPa bins; "
            f"declared {unit}")


def bin_unit_per_mpa(unit, where):
    """Divisor from histogram bin values to MPa for BS 7910 (kPa bins: 1000)."""
    require_bs7910_bins(unit, where)
    return _KPA_PER_MPA
