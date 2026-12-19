"""Units of an OrcaFlex model, read from the model and never assumed.

``UnitsSystem`` in the OrcaFlex general data is ``SI``, ``US`` or ``User``.
Choosing SI or US fixes the units (OrcaFlex help, "General data"): metres,
tonnes and kN for SI; feet, kips and kips for US. Only a ``User`` model names
its units one by one in ``LengthUnits``, ``MassUnits`` and ``ForceUnits``; an
exported SI or US model does not carry those names. A unit that cannot be read
is reported as ``"unknown"`` instead of a default such as kN.
"""
from typing import Optional

UNKNOWN = "unknown"

# Units fixed by the units system (OrcaFlex help, "General data").
FIXED_UNITS = {
    "SI": {"force": "kN", "length": "m", "mass": "te"},
    "US": {"force": "kips", "length": "ft", "mass": "kips"},
}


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
    system = (_read_unit(general, "UnitsSystem") or "").upper()
    if system in FIXED_UNITS:
        units = dict(FIXED_UNITS[system])
    else:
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
