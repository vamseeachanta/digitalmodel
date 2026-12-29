# ABOUTME: Ship hydrostatic data registry — principal dimensions and curves
# ABOUTME: DDG-51, FFG-7, CVN-65, AOE-6 from EN400 and public sources
"""
Ship-specific hydrostatic data tables.

Provides principal dimensions, DDG-51 cross curves of stability and discrete
FFG-7 displacement readings from USNA EN400 and public vessel data.

References:
- USNA EN400 Chapters 3-4 (DDG-51 hydrostatics)
- Jane's Fighting Ships (principal dimensions)
- NavSource Naval History (public domain vessel data)
"""

import math
from typing import Any, Mapping, Optional

from digitalmodel.common import validate

# ── Ship Registry ─────────────────────────────────────────────────

_SHIPS: dict[str, dict] = {
    "DDG-51": {
        "name": "Arleigh Burke-class destroyer",
        "hull_number": "DDG-51",
        "loa_ft": 505.0,
        "lwl_ft": 466.0,
        "beam_ft": 59.0,
        "draft_ft": 20.5,
        "displacement_lt": 8600.0,
        "full_load_lt": 9200.0,
        "kg_ft": 23.84,
        "km_ft": 27.44,
        "gm_ft": 3.60,
        "cb": 0.51,
    },
    "FFG-7": {
        "name": "Oliver Hazard Perry-class frigate",
        "hull_number": "FFG-7",
        "loa_ft": 445.0,
        "lwl_ft": 408.0,
        "beam_ft": 45.0,
        "draft_ft": 24.5,
        "displacement_lt": 4100.0,
        "full_load_lt": 4200.0,
        "kg_ft": 19.5,
        "km_ft": 22.8,
        "gm_ft": 3.30,
        "cb": 0.48,
    },
    "CVN-65": {
        "name": "Enterprise-class aircraft carrier",
        "hull_number": "CVN-65",
        "loa_ft": 1088.0,
        "lwl_ft": 1040.0,
        "beam_ft": 133.0,
        "draft_ft": 39.0,
        "displacement_lt": 75700.0,
        "full_load_lt": 93400.0,
        "kg_ft": 32.0,
        "km_ft": 39.5,
        "gm_ft": 7.50,
        "cb": 0.59,
    },
    "AOE-6": {
        "name": "Supply-class fast combat support ship",
        "hull_number": "AOE-6",
        "loa_ft": 754.0,
        "lwl_ft": 714.0,
        "beam_ft": 107.0,
        "draft_ft": 39.0,
        "displacement_lt": 48800.0,
        "full_load_lt": 49500.0,
        "kg_ft": 28.0,
        "km_ft": 35.0,
        "gm_ft": 7.00,
        "cb": 0.62,
    },
}

# ── DDG-51 Cross Curves (EN400 AY2021 Example 4.1, p.153, 8600 LT) ──────────────────

_DDG51_CROSS_CURVES = {
    "displacement_lt": 8600.0,
    "heel_angles_deg": [0, 10, 20, 30, 40, 50, 60, 70, 80, 90],
    "kn_values_ft": [
        0.0, 5.08, 10.10, 15.02, 19.67, 22.96,
        24.97, 26.04, 26.28, 25.45,
    ],
}

_CROSS_CURVES: dict[str, dict] = {
    "DDG-51": _DDG51_CROSS_CURVES,
}

# No verified DDG-51 draft table is available.
_CURVES_OF_FORM: dict[str, dict] = {
    "FFG-7": {
        "drafts_ft": [16.0, 16.25],
        "displacement_lt": [3992, 4092],
        "interpolate": False,
        "source": "USNA EN400 Course Notes (Summer 2020), Exercise 3.5, p. 3-34",
    },
}


# ── Public API ────────────────────────────────────────────────────

def get_ship(hull_id: str) -> Optional[dict]:
    """Get principal dimensions for a ship class."""
    return _SHIPS.get(hull_id)


def list_ships() -> list[str]:
    """List all available ship hull IDs."""
    return sorted(_SHIPS.keys())


def get_cross_curves(hull_id: str) -> Optional[dict]:
    """Get cross curves of stability for a ship class."""
    return _CROSS_CURVES.get(hull_id)


def get_curves_of_form(hull_id: str) -> Optional[dict]:
    """Get curves of form (hydrostatic curves) for a ship class."""
    return _CURVES_OF_FORM.get(hull_id)


# ── Vessel Fleet Adapter ────────────────────────────────────────────
# Converts worldenergydata vessel_fleet records (metric, UPPER_SNAKE)
# into the principal-dimensions shape used by this registry (imperial).

_M_TO_FT: float = 1.0 / 0.3048
_TONNES_TO_LT: float = 1.0 / 1.01605  # metric tonnes → long tons


def _convert_metric(value: Any, factor: float) -> Optional[float]:
    """Multiply *value* by *factor* if it is a positive number."""
    numeric_value = _coerce_positive_value(value)
    if numeric_value is None:
        return None
    return numeric_value * factor


def normalize_fleet_record(record: Mapping[str, Any]) -> Optional[dict[str, Any]]:
    """Convert a worldenergydata vessel-fleet record to the ship registry shape.

    Accepts a dict with UPPER_SNAKE keys from the curated CSV or loader
    and returns a dict compatible with ``ship_dimensions.merge_template_into_registry``.

    The hull_id is set to VESSEL_NAME. If this collides with a hardcoded
    registry entry (e.g. "DDG-51"), ``register_fleet_vessels`` skips it
    by default (overwrite=False).

    Returns ``None`` if the record has no usable vessel name.
    """
    name = record.get("VESSEL_NAME")
    if not isinstance(name, str) or not name.strip():
        return None

    name = name.strip()

    entry: dict[str, Any] = {
        "hull_id": name,
        "name": name,
        "loa_ft": _convert_metric(record.get("LOA_M"), _M_TO_FT),
        "beam_ft": _convert_metric(record.get("BEAM_M"), _M_TO_FT),
        "draft_ft": _convert_metric(record.get("DRAFT_M"), _M_TO_FT),
        "displacement_lt": _convert_metric(
            record.get("DISPLACEMENT_TONNES"), _TONNES_TO_LT
        ),
    }

    # Preserve useful metadata for downstream consumers
    for src, dst in (
        ("VESSEL_CATEGORY", "vessel_category"),
        ("VESSEL_TYPE", "vessel_type"),
        ("VESSEL_SUBTYPE", "vessel_subtype"),
        ("YEAR_BUILT", "year_built"),
        ("DP_CLASS", "dp_class"),
        ("OWNER", "owner"),
    ):
        val = record.get(src)
        if val is not None:
            entry[dst] = val

    # Strip None-valued dimension fields so validate_vessel_entry
    # reports them as missing rather than as invalid numerics.
    # hull_id and name are always non-None strings at this point.
    entry = {k: v for k, v in entry.items() if v is not None}

    return entry


def register_fleet_vessels(
    records: list[Mapping[str, Any]],
    *,
    overwrite: bool = False,
) -> tuple[int, int]:
    """Normalize and register worldenergydata vessel-fleet records.

    Each record is converted via ``normalize_fleet_record`` and then
    validated and merged through ``ship_dimensions.merge_template_into_registry``.

    Returns ``(added_count, skipped_count)``.
    """
    from digitalmodel.naval_architecture.ship_dimensions import (
        merge_template_into_registry,
    )

    normalized: list[dict[str, Any]] = []
    pre_skipped = 0

    for rec in records:
        entry = normalize_fleet_record(rec)
        if entry is None:
            pre_skipped += 1
            continue
        normalized.append(entry)

    added, merge_skipped = merge_template_into_registry(
        normalized, overwrite=overwrite
    )
    return added, pre_skipped + merge_skipped



def normalize_drilling_rig_record(record):
    """Convert a worldenergydata drilling-rig record to the ship registry shape."""
    from digitalmodel.naval_architecture.hull_form import (
        estimate_rig_hull_dimensions,
        rig_type_to_hull_form,
    )

    name = record.get("RIG_NAME")
    if not isinstance(name, str) or not name.strip():
        return None
    name = name.strip()
    rig_type = record.get("RIG_TYPE")
    water_depth_ft = _coerce_positive_value(
        record.get("WATER_DEPTH_RATING_FT", record.get("MAX_WATER_DEPTH_FT"))
    )
    estimate = estimate_rig_hull_dimensions(rig_type, water_depth_ft=water_depth_ft)
    draft_m = _coerce_positive_value(record.get("DRAFT_M"))
    draft_confidence = "measured"
    if draft_m is None and estimate is not None and estimate.draft_m is not None:
        draft_m = estimate.draft_m
        draft_confidence = estimate.confidence

    entry = {
        "hull_id": name,
        "name": name,
        "vessel_category": "drilling",
        "loa_ft": _convert_metric(record.get("LOA_M"), _M_TO_FT),
        "beam_ft": _convert_metric(record.get("BEAM_M"), _M_TO_FT),
        "draft_ft": _convert_metric(draft_m, _M_TO_FT),
        "displacement_lt": _convert_metric(
            record.get("DISPLACEMENT_TONNES"), _TONNES_TO_LT
        ),
    }
    for src, dst in (
        ("RIG_TYPE", "vessel_type"),
        ("RIG_STATUS", "rig_status"),
        ("YEAR_BUILT", "year_built"),
        ("DP_CLASS", "dp_class"),
        ("OWNER", "owner"),
        ("OPERATOR", "operator"),
        ("WATER_DEPTH_RATING_FT", "water_depth_rating_ft"),
        ("MAX_WATER_DEPTH_FT", "max_water_depth_ft"),
    ):
        val = record.get(src)
        if val is not None:
            entry[dst] = val
    hull_form_type = rig_type_to_hull_form(rig_type)
    if hull_form_type is not None:
        entry["hull_form_type"] = hull_form_type
    if draft_m is not None:
        entry["dimension_confidence"] = draft_confidence
    entry = {k: v for k, v in entry.items() if v is not None}
    return entry


def register_drilling_rigs(
    records: list[Mapping[str, Any]],
    *,
    overwrite: bool = False,
) -> tuple[int, int]:
    """Normalize and register drilling-rig records into the ship registry."""
    from digitalmodel.naval_architecture.ship_dimensions import (
        merge_template_into_registry,
    )

    normalized: list[dict[str, Any]] = []
    pre_skipped = 0
    for rec in records:
        entry = normalize_drilling_rig_record(rec)
        if entry is None:
            pre_skipped += 1
            continue
        normalized.append(entry)

    added, merge_skipped = merge_template_into_registry(
        normalized, overwrite=overwrite
    )
    return added, pre_skipped + merge_skipped


_GAMMA_SW_LB_FT3 = 64.0
_LT_TO_LB = 2240.0
_DEFAULT_CB = 0.65
_DEFAULT_CW = 0.72


def estimate_vessel_hydrostatics(dims):
    """Estimate hydrostatic properties from principal dimensions.

    Supply a mapping of positive finite real lengths (loa_ft, beam_ft,
    draft_ft and optional kg_ft) and optional positive finite displacement_lt.
    An optional cb must be in (0, 1]. Displacement takes precedence over cb.
    Missing principal dimensions return None. Only omitted optional fields
    permit estimates. An explicit null or invalid value raises ValueError.

    The result records the basis of each estimated input (NB-09):
    ``cb_source`` is ``"displacement"``, ``"supplied"`` or ``"assumed"``,
    ``kg_source`` is ``"supplied"`` or ``"assumed"`` (KG = 0.6 * draft), and
    ``cw_source`` is ``"assumed"``. ``assumed_inputs`` lists the assumed
    quantities, so a GM computed from an assumed KG is identifiable.

    Raises:
        ValueError: Invalid measurements or a derived Cb outside (0, 1].
    """
    if not isinstance(dims, Mapping):
        raise ValueError("dims must be a mapping of vessel dimensions")
    try:
        values = {
            key: validate.positive(key, dims[key])
            for key in ("loa_ft", "beam_ft", "draft_ft", "displacement_lt", "kg_ft")
            if key in dims
        }
        supplied_cb = (
            validate.in_range("cb", dims["cb"], 0, 1, low_inclusive=False)
            if "cb" in dims else None
        )
    except TypeError as error:
        raise ValueError(str(error)) from error
    if not {"loa_ft", "beam_ft", "draft_ft"} <= values.keys():
        return None
    loa, beam, draft = values["loa_ft"], values["beam_ft"], values["draft_ft"]
    if "displacement_lt" in values:
        disp_lt = values["displacement_lt"]
        vol_ft3 = disp_lt * _LT_TO_LB / _GAMMA_SW_LB_FT3
        cb = vol_ft3 / (loa * beam * draft)
        if not (math.isfinite(cb) and 0.0 < cb <= 1.0):
            raise ValueError(
                f"block coefficient {cb:.4g} derived from displacement_lt="
                f"{disp_lt} and dimensions lies outside (0, 1]; the "
                "displacement and dimensions are inconsistent"
            )
        cb_source = "displacement"
    elif supplied_cb is not None:
        cb = supplied_cb
        vol_ft3 = cb * loa * beam * draft
        cb_source = "supplied"
    else:
        cb = _DEFAULT_CB
        vol_ft3 = cb * loa * beam * draft
        cb_source = "assumed"
    cw = _DEFAULT_CW
    awp = cw * loa * beam
    kb = 0.53 * draft
    iwp = cw * loa * beam ** 3 / 12.0
    bm = iwp / vol_ft3 if vol_ft3 > 0 else 0.0
    if "kg_ft" in values:
        kg = values["kg_ft"]
        kg_source = "supplied"
    else:
        kg = 0.6 * draft
        kg_source = "assumed"
    gm = kb + bm - kg
    assumed = ["cw"]
    if cb_source == "assumed":
        assumed.append("cb")
    if kg_source == "assumed":
        assumed.append("kg")
    return {
        "cb": cb, "kb_ft": kb, "bm_ft": bm,
        "kg_ft": kg, "gm_ft": gm, "waterplane_area_ft2": awp,
        "cb_source": cb_source, "kg_source": kg_source, "cw_source": "assumed",
        "assumed_inputs": assumed,
    }


def _coerce_positive_value(value: Any) -> Optional[float]:
    if isinstance(value, bool) or value is None:
        return None
    if isinstance(value, (int, float)) and math.isfinite(value) and float(value) > 0:
        return float(value)
    if isinstance(value, str):
        stripped = value.strip()
        if not stripped:
            return None
        try:
            parsed = float(stripped)
        except ValueError:
            return None
        return parsed if math.isfinite(parsed) and parsed > 0 else None
    return None
