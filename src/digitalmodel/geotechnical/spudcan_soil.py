# ABOUTME: Spudcan clay profiles resolved from the geotechnical database rows (#7321).
# ABOUTME: Gives a LayeredProfile for penetration_curve with row provenance; refuses gaps.
"""Spudcan clay profiles from the geotechnical database.

The profiles are the database-backed soils of ``data/mudmat_soil/data.json``,
resolved by :func:`digitalmodel.geotechnical.mudmat_soil.mudmat_soil` (row
source, locator, depth range and confidence grade). :func:`spudcan_clay_profile`
turns an undrained profile into one constant-strength clay layer from the
mudline to ``bottom_m``, the input of
:func:`digitalmodel.geotechnical.spudcan.penetration_curve`.

The layer may not extend below the depth range of its su row: below it su is
not established. Above the row's top the profile's own gap (for example
``su_above_2_m`` for the Onsøy Unit II clay) is returned with the result, since
the layered model needs one su from the mudline. Profiles given as su at the
mudline with a gradient and drained profiles are refused: the layered model
holds constant-strength clay layers and only a surface sand over clay.
"""

from __future__ import annotations

import math
import re
from typing import Any, Mapping

from .mudmat_soil import MudmatSoilError, MudmatSoilProfile, load_mudmat_soils, mudmat_soil
from .pipe_soil_inputs import NOT_ESTABLISHED
from .spudcan import LayeredProfile, SoilLayer

_RANGE = re.compile(r"^\s*(\d+(?:\.\d+)?)\s*-\s*(\d+(?:\.\d+)?)\s*m\s*$")


class SpudcanSoilError(ValueError):
    """Profile, layer depth or water unit weight the spudcan model cannot use."""


def _su_extent(depth_range: str) -> tuple[float, float]:
    match = _RANGE.match(depth_range)
    if not match:
        raise SpudcanSoilError(
            f"su depth range {depth_range!r} is {NOT_ESTABLISHED} as a depth interval")
    return float(match.group(1)), float(match.group(2))


def spudcan_clay_profile(
    soil_id: str,
    *,
    bottom_m: float,
    water_unit_weight_kn_m3: float,
    water_unit_weight_source: str,
    soils: Mapping[str, MudmatSoilProfile] | None = None,
) -> dict[str, Any]:
    """One-layer clay :class:`LayeredProfile` from a database-backed profile.

    Args:
        soil_id: Profile id in ``data/mudmat_soil/data.json``.
        bottom_m: Depth of the layer base below the mudline (m); not below the
            lower bound of the su row's depth range.
        water_unit_weight_kn_m3: Seawater unit weight (kN/m3) from the caller.
        water_unit_weight_source: Where the water unit weight comes from.
        soils: Profiles from ``load_mudmat_soils`` (loaded if omitted).

    Returns:
        ``profile`` (LayeredProfile), ``provenance`` per value, ``gaps`` of the
        profile and ``su_depth_range_m`` of the su row.

    Raises:
        SpudcanSoilError: unknown or non-evaluable profile, a drained profile,
            a bad ``bottom_m`` or one below the su row.
    """
    if (isinstance(bottom_m, bool) or not isinstance(bottom_m, (int, float))
            or not math.isfinite(bottom_m) or bottom_m <= 0):
        raise SpudcanSoilError("bottom_m must be a finite positive depth in m")
    soils = soils if soils is not None else load_mudmat_soils()
    if soil_id in soils and soils[soil_id].condition != "undrained":
        raise SpudcanSoilError(f"{soil_id} is {soils[soil_id].condition}; "
                               "the layered spudcan model needs undrained clay")
    try:
        soil = mudmat_soil(soil_id, water_unit_weight_kn_m3=water_unit_weight_kn_m3,
                           water_unit_weight_source=water_unit_weight_source, soils=soils)
    except MudmatSoilError as exc:
        raise SpudcanSoilError(str(exc)) from None
    if "su_gradient_kpa_per_m" in soil:
        gap = soil["gaps"].get("total_unit_weight_n_per_m3", NOT_ESTABLISHED)
        raise SpudcanSoilError(
            f"{soil_id} is not evaluable, {NOT_ESTABLISHED}: the layered model takes one "
            f"constant su and a unit weight per layer; total_unit_weight_n_per_m3: {gap}")
    su = soil["provenance"]["undrained_shear_strength_kpa"]
    top, bottom = _su_extent(su["depth_range"])
    if bottom_m > bottom:
        raise SpudcanSoilError(
            f"{soil_id}: su below {bottom:g} m is {NOT_ESTABLISHED} "
            f"(row {su['row_id']} covers {su['depth_range']})")
    layer = SoilLayer("clay", 0.0, float(bottom_m), soil["submerged_unit_weight_kn_m3"],
                      su_kpa=soil["undrained_shear_strength_kpa"])
    provenance = dict(soil["provenance"])
    provenance["su_kpa"] = provenance.pop("undrained_shear_strength_kpa")
    return {
        "profile": LayeredProfile((layer,)),
        "provenance": provenance,
        "gaps": soil["gaps"],
        "su_depth_range_m": (top, bottom),
    }
