"""
Extractor for material and line-type properties from OrcaFlex models.
"""
try:
    import OrcFxAPI as ofx
except ImportError:
    ofx = None

from ..models.materials import MaterialData, LineTypeData
from .model_units import compound, model_units


def extract_materials(line: 'ofx.OrcaFlexLineObject') -> MaterialData:
    """Extracts line-type (material) properties from an OrcaFlex line.

    Reads the line types associated with the line.  Properties that are not
    defined in the model (e.g. no inner diameter) are ``None`` (missing), not
    zero.  OrcaFlex gives mass per unit length, not a material density, in
    the model's units: it is stored as ``mass_per_length`` with
    ``mass_per_length_units`` read from the model.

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
    mass_units = compound(units["mass"], denominator=units["length"])
    for lt_name in sorted(set(lt_names)):  # deduplicate within this line
        lt_obj = _find_line_type(model, lt_name)
        results.append(_build_line_type_data(lt_name, lt_obj, mass_units))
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
    name: str, lt_obj: object, mass_per_length_units: str = "unknown"
) -> LineTypeData:
    """Build a LineTypeData from a line type OrcaFlex object (may be None)."""
    od = _safe_float(lt_obj, "OD")
    id_ = _safe_float(lt_obj, "ID")
    wt = (od - id_) / 2.0 if od is not None and id_ is not None else None
    mass_per_length = _safe_float(lt_obj, "MassPerUnitLength")

    return LineTypeData(
        name=name,
        od=od,
        id=id_,
        wt=wt,
        density_kg_m3=None,  # OrcaFlex line types give mass per length, not density
        ea_kn=_safe_float(lt_obj, "EA"),
        ei_knm2=_safe_float(lt_obj, "EIx"),
        mass_per_m_kg_m=mass_per_length if mass_per_length_units == "kg/m" else None,
        mass_per_length=mass_per_length,
        mass_per_length_units=mass_per_length_units if mass_per_length is not None else None,
    )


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
