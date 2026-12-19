"""Units of an OrcaFlex model, read from the model and never assumed.

OrcaFlex general data hold the units of the model (``ForceUnits``,
``LengthUnits``, ``MassUnits``). A unit that cannot be read is reported as
``"unknown"`` instead of a default such as kN.
"""
from typing import Optional

UNKNOWN = "unknown"


def _read_unit(general: object, name: str) -> Optional[str]:
    try:
        value = getattr(general, name)
    except Exception:
        return None
    if isinstance(value, str) and value.strip():
        return value.strip()
    return None


def model_units(model: object, **overrides: Optional[str]) -> dict:
    """Return ``{"force", "length", "mass"}`` units for ``model``.

    Caller overrides (``force=``, ``length=``, ``mass=``) take precedence.
    Values that neither the caller nor the model gives are ``"unknown"``.
    """
    try:
        general = getattr(model, "general")
    except Exception:
        general = None
    units = {
        "force": _read_unit(general, "ForceUnits"),
        "length": _read_unit(general, "LengthUnits"),
        "mass": _read_unit(general, "MassUnits"),
    }
    for key, value in overrides.items():
        if value:
            units[key] = value
    return {k: (v or UNKNOWN) for k, v in units.items()}


def compound(numerator: str, denominator: str = None, times: str = None) -> str:
    """Combine units, giving ``"unknown"`` if any part is unknown."""
    parts = [numerator, denominator, times]
    if any(p == UNKNOWN for p in parts if p is not None):
        return UNKNOWN
    if times is not None:
        return f"{numerator}·{times}"
    if denominator is not None:
        return f"{numerator}/{denominator}"
    return numerator
