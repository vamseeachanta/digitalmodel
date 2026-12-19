"""
Extractor for material and line-type properties from OrcaFlex models.
"""
from typing import Optional

# #5219: routed through the orcaflex_api gate instead of `import OrcFxAPI`, so
# importing this module never loads the binding before
# orcaflex_api.configure() can select the OrcaFlex version.
from digitalmodel.solvers.orcaflex.orcaflex_api import available as _orcfxapi_available
from digitalmodel.solvers.orcaflex.orcaflex_api import lazy_api as _orcfxapi_lazy_api

from ..models.materials import MaterialData, LineTypeData
from .model_units import UNKNOWN, compound, kilonewtons_per, metres_per, model_units

ofx = _orcfxapi_lazy_api() if _orcfxapi_available() else None


def extract_materials(line: 'ofx.OrcaFlexLineObject') -> MaterialData:
    """Extracts line-type (material) properties from an OrcaFlex line.

    Reads the line types associated with the line.  Properties that are not
    defined in the model (e.g. no inner diameter) are ``None`` (missing), not
    zero.  OrcaFlex gives mass per unit length, not a material density, in
    the model's units: it is stored as ``mass_per_length`` with
    ``mass_per_length_units`` read from the model.  Diameters, EA and EI are
    converted from the model's units to m, kN and kN·m²; they are ``None`` when
    the model's units are unknown.

    Args:
        line: An OrcaFlex line object.

    Returns:
        MaterialData with one LineTypeData entry per unique line type found.

    Raises:
        ImportError: If OrcFxAPI is not installed.
    """
    if ofx is None:
        raise ImportError("OrcFxAPI is required for extraction.")

    line_types = _collect_line_types(line)
    return MaterialData(line_types=line_types)


def extract_materials_for_lines(
    lines: list,
) -> MaterialData:
    """Extracts deduplicated line-type properties across multiple lines.

    Args:
        lines: Iterable of OrcaFlex line objects.

    Returns:
        MaterialData with unique LineTypeData entries (deduplicated by name).

    Raises:
        ImportError: If OrcFxAPI is not installed.
    """
    if ofx is None:
        raise ImportError("OrcFxAPI is required for extraction.")

    seen: dict = {}
    for line in lines:
        for lt_data in _collect_line_types(line):
            seen.setdefault(lt_data.name, lt_data)
    return MaterialData(line_types=list(seen.values()))


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

def _collect_line_types(line: object) -> list:
    """Return a list of LineTypeData from a single line's section data."""
    results = []

    # LineType attribute may be a single string (homogeneous line) or a list
    lt_names = _safe_attr(line, "LineType")
    if lt_names is None:
        return results
    if isinstance(lt_names, str):
        lt_names = [lt_names]

    model = _safe_attr(line, "model")
    units = model_units(model)
    for lt_name in sorted(set(lt_names)):  # deduplicate within this line
        lt_obj = _find_line_type(model, lt_name)
        results.append(_build_line_type_data(lt_name, lt_obj, units))
    return results


def _find_line_type(model: object, name: str):
    """Return the LineType OrcaFlex object, or None if not found."""
    if model is None or name is None:
        return None
    try:
        return model[name]
    except Exception:
        return None


def _build_line_type_data(
    name: str, lt_obj: object, units: Optional[dict] = None
) -> LineTypeData:
    """Build a LineTypeData from a line type OrcaFlex object (may be None).

    ``units`` is the result of :func:`model_units`; without it the units are
    unknown and the dimensional values are left out.
    """
    units = units or {"force": UNKNOWN, "length": UNKNOWN, "mass": UNKNOWN}
    metres = metres_per(units["length"])
    kilonewtons = kilonewtons_per(units["force"])
    ei_factor = None if metres is None or kilonewtons is None else kilonewtons * metres**2

    od = _scaled(_safe_float(lt_obj, "OD"), metres)
    id_ = _scaled(_safe_float(lt_obj, "ID"), metres)
    wt = (od - id_) / 2.0 if od is not None and id_ is not None else None
    mass_per_length = _safe_float(lt_obj, "MassPerUnitLength")
    mass_units = compound(units["mass"], denominator=units["length"])

    return LineTypeData(
        name=name,
        od=od,
        id=id_,
        wt=wt,
        density_kg_m3=None,  # OrcaFlex line types give mass per length, not density
        ea_kn=_scaled(_safe_float(lt_obj, "EA"), kilonewtons),
        ei_knm2=_scaled(_safe_float(lt_obj, "EIx"), ei_factor),
        mass_per_m_kg_m=mass_per_length if mass_units == "kg/m" else None,
        mass_per_length=mass_per_length,
        mass_per_length_units=mass_units if mass_per_length is not None else None,
    )


def _scaled(value: Optional[float], factor: Optional[float]) -> Optional[float]:
    """``value * factor``, or None when either is missing."""
    return None if value is None or factor is None else value * factor


def _safe_attr(obj: object, name: str):
    """Return ``getattr(obj, name)`` or ``None`` if absent."""
    try:
        return getattr(obj, name)
    except Exception:
        return None


def _safe_float(obj: object, name: str):
    """Return ``float(getattr(obj, name))`` or ``None`` if unavailable."""
    val = _safe_attr(obj, name)
    if val is None:
        return None
    try:
        return float(val)
    except (TypeError, ValueError):
        return None
