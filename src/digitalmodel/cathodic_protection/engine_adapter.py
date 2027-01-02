# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Engine adapter for ``basename: cathodic_protection`` (issue #2210).

``run_cathodic_protection(cfg)`` is the single entry the YAML engine calls.
It dispatches on ``cfg["inputs"]["calculation_type"]``:

``ECDA``
    Four-survey correlation with user-confirmed criteria, ranked dig evidence
    and an interactive chainage chart. This route returns ``ASSESSMENT``;
    it does not assert a design PASS/FAIL or compliance with a standard.

``DNV_RP_B401_offshore``
    The new package: zones validated as
    :class:`~digitalmodel.cathodic_protection.marine_structure_cp.StructuralZone`,
    Table 10-1 / 10-2 / Sec. 6.3 densities from
    :func:`~digitalmodel.cathodic_protection.marine_structure_cp.zone_current_density`,
    Table 10-4 coating breakdown through :mod:`b401_tables` and the kernel,
    and the full B401 Sec. 7 loop ``N = max(N_mass, N_initial, N_final)`` with
    the Table 10-7 resistance from
    :func:`~digitalmodel.cathodic_protection.anode_sizing.calculate_anode_resistance`.
    ``inputs.components[]`` selects the multi-component riser extension, with
    component-local zones, life and environment, explicitly allocated physical
    anode families and stated electrical-continuity paths.
    With named families in a flat structure, each connected_current_allowances
    entry can name its anode_family. The name is required for multiple
    families. A sole family receives the full allowance at every design phase.
    ``inputs.riser_base_assessment`` selects phased riser-base assessment. It
    is mutually exclusive with the top-level ``inputs.components[]`` mode.
``DNV_RP_F103``
    :func:`~digitalmodel.cathodic_protection.dnv_rp_f103.design_bracelet_cp`
    mapped from the pipeline YAML schema, for the edition given in
    ``inputs.design_data.edition`` or, when absent, the DNV-RP-F103 default
    edition (``"2019"`` since 2026-09-27). An optional ``inputs.anode.max_spacing_m``
    sets a project limit on bracelet pitch (pipeline length / installed count).
    The installed pitch is also checked against twice the protected length.
``DNV_RP_F103_2010``
    Deprecated alias of ``DNV_RP_F103`` pinned to edition ``"2010"`` (owner
    decision 2026-09-27), so YAMLs written before the default moved to 2019
    reproduce their earlier results exactly. It emits a
    :class:`DeprecationWarning` naming ``DNV_RP_F103``; a
    ``design_data.edition`` other than 2010 raises :class:`ValueError`.
``ABS_gn_ships_2018`` / ``ABS_gn_ships_2018_legacy``
    The rebuilt December 2017 ship-hull route and its deprecated legacy alias.
    The public key retains its historical date misnomer. The rebuilt route uses
    cited tables and shared kernels. The owner decision 2026-10-01 accepts its
    arithmetic-mean coating deterioration, depleted long-flush resistance, and
    explicit project dynamic bare-steel current-density interpretations.
``ABS_gn_offshore_2018``
    The legacy offshore implementation, wrapped with integer counts and status.
``DNV_RP_B401_offshore_legacy`` / ``DNV_RP_F103_2010_legacy``
    The old code paths unchanged, with a :class:`DeprecationWarning`.

Every route writes ``cfg["results"]["status"]``::

    {"result": "PASS" | "FAIL", "governing_case": ..., "reason": ..., "checks": {...},
     "use_status": ...}

``use_status`` records the owner's approval level for the route (decision
2026-09-27, epic #2206; see ``docs/domains/cathodic_protection/_index.md``,
"Use status"): ``"client-use-with-eor-check"`` for ``DNV_RP_B401_offshore``
and ``DNV_RP_F103`` / ``DNV_RP_F103_2010`` / ``ABS_gn_ships_2018`` (client use subject to an
engineer-of-record check of every deliverable); ``"legacy-uncited-independent-check-required"`` for
ABS offshore and the ``*_legacy`` keys (legacy solver, uncited tables, not
for client use without an independent check).

A ``FAIL`` is logged as a warning through the engine's logger (loguru) and
never raises: the run completes so the report can show the failing design.
"""

from __future__ import annotations

import math
import operator
import warnings
from collections.abc import Collection, Iterator, Mapping
from datetime import date
from typing import Any, Final, NamedTuple, cast

from loguru import logger

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection._edition import (
    ASSUMED_LOCATOR,
    DEFAULT_EDITION,
    DEFAULT_F103_EDITION,
    Edition,
    F103Edition,
    normalize_edition,
    normalize_f103_edition,
    standard_for_edition,
)
from digitalmodel.cathodic_protection.abs_ships import design_abs_ships
from digitalmodel.cathodic_protection.anode_sizing import (
    AnodeType,
    AnodeUtilization,
    FinalAnodeGeometry,
    _long_flush,
    fresh_short_flush_area,
    calculate_anode_resistance,
    final_anode_geometry,
    governing_case,
    remaining_alloy_fraction,
    resolve_anode_utilization,
)
from digitalmodel.cathodic_protection.b401_tables import (
    AnodeEnvironment,
    AnodeMaterial,
    DesignPhase,
    PaintCategory,
    anode_capacity,
    citation_label,
    climate_from_temperature,
    coating_breakdown_constants,
    depth_band,
    design_driving_voltage,
    edition_provenance,
)
from digitalmodel.cathodic_protection.dnv_rp_f103 import (
    DEFAULT_METALLIC_VOLTAGE_DROP_V,
    STEEL_RESISTIVITY,
    BraceletDesignInput,
    BraceletDesignResult,
    design_bracelet_cp,
)
from digitalmodel.cathodic_protection.f103_tables import anode_capacity as _f103_anode_capacity
from digitalmodel.cathodic_protection.f103_tables import (
    Exposure,
    FieldJointCoating,
    FieldJointCoating2019,
    LinepipeCoating,
    bracelet_utilisation_factor,
    field_joint_coating_constants,
    field_joint_coating_row,
    fluid_temperature_band,
    resolve_field_joint_coating_2019,
)
from digitalmodel.cathodic_protection.marine_structure_cp import (
    DEFAULT_SEAWATER_RESISTIVITY_OHM_M,
    ExposureZone,
    StructuralZone,
    zone_current_density,
)
from digitalmodel.cathodic_protection.pipeline_anode_bank import (
    AnodeBankDesignInput,
    design_anode_bank_cp,
)
from digitalmodel.citations import CitedValue
from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

KEY_B401: Final = "DNV_RP_B401_offshore"
KEY_F103: Final = "DNV_RP_F103"
KEY_F103_ANODE_BANK: Final = "DNV_RP_F103_anode_bank"
KEY_ECDA: Final = "ECDA"
# Deprecated alias of KEY_F103 pinned to DNV-RP-F103 2010 (owner decision 2026-09-27).
KEY_F103_2010: Final = "DNV_RP_F103_2010"
F103_2010_PINNED_EDITION: Final[F103Edition] = "2010"
KEY_ABS_SHIPS: Final = "ABS_gn_ships_2018"
KEY_ABS_SHIPS_LEGACY: Final = "ABS_gn_ships_2018_legacy"
KEY_ABS_OFFSHORE: Final = "ABS_gn_offshore_2018"
KEY_B401_LEGACY: Final = "DNV_RP_B401_offshore_legacy"
KEY_F103_LEGACY: Final = "DNV_RP_F103_2010_legacy"

CALCULATION_TYPES: Final[tuple[str, ...]] = (
    KEY_ECDA,
    KEY_B401,
    KEY_F103,
    KEY_F103_ANODE_BANK,
    KEY_F103_2010,
    KEY_ABS_SHIPS,
    KEY_ABS_SHIPS_LEGACY,
    KEY_ABS_OFFSHORE,
    KEY_B401_LEGACY,
    KEY_F103_LEGACY,
)

# Accepted but deprecated keys (each emits a DeprecationWarning).
DEPRECATED_CALCULATION_TYPES: Final[tuple[str, ...]] = (
    KEY_F103_2010,
    KEY_ABS_SHIPS_LEGACY,
    KEY_B401_LEGACY,
    KEY_F103_LEGACY,
)

STATUS_PASS: Final = "PASS"
STATUS_FAIL: Final = "FAIL"

# Owner decisions 2026-09-27 (epic #2206) and 2026-10-01 (#2259): approval
# level per route, carried
# into every deliverable through ``results["status"]["use_status"]``.
USE_STATUS_CLIENT_EOR: Final = "client-use-with-eor-check"
USE_STATUS_LEGACY_UNCITED: Final = "legacy-uncited-independent-check-required"
USE_STATUS_ENGINEERING_VALIDATION: Final = "engineering-validation-required"
USE_STATUS_EXPERIMENTAL: Final = "experimental-known-understatement"
USE_STATUS_CITED_PENDING_REVIEW: Final = "cited-pending-review"
USE_STATUS_BY_KEY: Final[dict[str, str]] = {
    KEY_ECDA: USE_STATUS_ENGINEERING_VALIDATION,
    KEY_B401: USE_STATUS_CLIENT_EOR,
    KEY_F103: USE_STATUS_CLIENT_EOR,
    KEY_F103_ANODE_BANK: USE_STATUS_ENGINEERING_VALIDATION,
    KEY_F103_2010: USE_STATUS_CLIENT_EOR,
    KEY_ABS_SHIPS: USE_STATUS_CLIENT_EOR,
    KEY_ABS_SHIPS_LEGACY: USE_STATUS_LEGACY_UNCITED,
    KEY_ABS_OFFSHORE: USE_STATUS_LEGACY_UNCITED,
    KEY_B401_LEGACY: USE_STATUS_LEGACY_UNCITED,
    KEY_F103_LEGACY: USE_STATUS_LEGACY_UNCITED,
}

# YAML zone names -> exposure zone of the new package. "buried" is the
# legacy spelling of the mudline zone.
_ZONE_BY_NAME: Final[dict[str, ExposureZone]] = {
    "submerged": ExposureZone.SUBMERGED,
    "tidal": ExposureZone.TIDAL,
    "splash": ExposureZone.SPLASH,
    "atmospheric": ExposureZone.ATMOSPHERIC,
    "buried": ExposureZone.BURIED_MUDLINE,
    "buried_mudline": ExposureZone.BURIED_MUDLINE,
    "concrete_embedded": ExposureZone.CONCRETE_EMBEDDED,
}

_BARE_COATING: Final = "bare"
_DEFAULT_COATING: Final = "III"
DEFAULT_B401_SEAWATER_TEMPERATURE_C: Final = 10.0

_MATERIAL_BY_NAME: Final[dict[str, AnodeMaterial]] = {
    "aluminium": AnodeMaterial.ALUMINIUM,
    "aluminum": AnodeMaterial.ALUMINIUM,
    "al-based": AnodeMaterial.ALUMINIUM,
    "zinc": AnodeMaterial.ZINC,
    "zn-based": AnodeMaterial.ZINC,
}

_ANODE_TYPE_BY_NAME: Final[dict[str, AnodeType]] = {
    "stand_off": AnodeType.STAND_OFF,
    "flush_mounted": AnodeType.FLUSH_MOUNT,
    "flush_mount": AnodeType.FLUSH_MOUNT,
    "bracelet": AnodeType.BRACELET,
}

# Legacy F103 YAML coating names -> Table A.1 rows.
_LINEPIPE_COATING_BY_NAME: Final[dict[str, LinepipeCoating]] = {
    "fbe": LinepipeCoating.FBE,
    "single_layer_fbe": LinepipeCoating.FBE,
    "dual_layer_fbe": LinepipeCoating.FBE,
    "single_or_dual_layer_fbe": LinepipeCoating.FBE,
    "3lpe": LinepipeCoating.THREE_LAYER_FBE_PE,
    "3layer_fbe_pe": LinepipeCoating.THREE_LAYER_FBE_PE,
    "three_layer_fbe_pe": LinepipeCoating.THREE_LAYER_FBE_PE,
    "3lpp": LinepipeCoating.THREE_LAYER_FBE_PP,
    "3layer_fbe_pp": LinepipeCoating.THREE_LAYER_FBE_PP,
    "three_layer_fbe_pp": LinepipeCoating.THREE_LAYER_FBE_PP,
    "multi_layer_fbe_pp": LinepipeCoating.MULTI_LAYER_FBE_PP,
    "polychloroprene": LinepipeCoating.POLYCHLOROPRENE,
    "glass_fibre_reinforced_asphalt_enamel": LinepipeCoating.GFR_ASPHALT_ENAMEL,
    "glass_fibre_reinforced_coal_tar_enamel": LinepipeCoating.GFR_COAL_TAR_ENAMEL,
}

_EXPOSURE_BY_NAME: Final[dict[str, Exposure]] = {
    "buried": Exposure.BURIED,
    "non_buried": Exposure.NON_BURIED,
    "non-buried": Exposure.NON_BURIED,
    "exposed": Exposure.NON_BURIED,
}

_OHM_CM_PER_OHM_M: Final = 100.0


# ---------------------------------------------------------------------------
# Small input helpers
# ---------------------------------------------------------------------------


def _section(cfg: Mapping[str, Any], *path: str) -> Mapping[str, Any]:
    """Nested mapping at ``path`` (empty mapping when absent)."""
    node: Any = cfg
    for key in path:
        node = node.get(key, {})
        if not isinstance(node, Mapping):
            raise ValueError(f"{key} must be a mapping")
    return node


def _require(section: Mapping[str, Any], key: str, where: str) -> Any:
    if key not in section or section[key] is None:
        raise ValueError(f"inputs.{where}.{key} is required")
    return section[key]


def _positive(value: Any, name: str) -> float:
    """Require a finite positive real quantity, including NumPy real scalars.

    A wrong type (boolean, None, text, complex, timedelta) is reported as the
    ValueError every other project-input check raises.
    """
    try:
        return validate.positive(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _lookup(table: Mapping[str, Any], raw: Any, what: str) -> Any:
    key = str(raw).strip().lower()
    if key not in table:
        raise ValueError(f"unknown {what} {raw!r}; accepted: {sorted(table)}")
    return table[key]


def _cite(labels: list[str], *values: CitedValue) -> None:
    for cv in values:
        label = citation_label(cv.citation)
        if label not in labels:
            labels.append(label)


def _set_status(
    cfg: dict[str, Any],
    results: dict[str, Any],
    passed: bool,
    governing: str,
    reason: str,
    checks: Mapping[str, Any],
) -> None:
    """Write ``results["status"]`` and warn through the engine logger on FAIL."""
    calc = _section(cfg, "inputs").get("calculation_type")
    status = {
        "result": STATUS_PASS if passed else STATUS_FAIL,
        "governing_case": governing,
        "reason": reason,
        "checks": dict(checks),
        "use_status": USE_STATUS_BY_KEY.get(str(calc), USE_STATUS_LEGACY_UNCITED),
    }
    results["status"] = status
    if passed:
        logger.info(f"cathodic_protection [{calc}] status PASS ({governing}): {reason}")
    else:
        logger.warning(
            f"cathodic_protection [{calc}] status FAIL ({governing}): {reason}"
        )


# ---------------------------------------------------------------------------
# DNV-RP-B401 offshore structure (new package)
# ---------------------------------------------------------------------------


def _b401_zones(
    structure: Mapping[str, Any],
) -> list[tuple[str, str, str, StructuralZone]]:
    """Read zones with finite positive steel areas and nonnegative depths."""
    raw_zones = structure.get("zones") or []
    if not raw_zones:
        raise ValueError("inputs.structure.zones is required and must not be empty")
    zones: list[tuple[str, str, str, StructuralZone]] = []
    seen: set[str] = set()
    for z in raw_zones:
        zone_id = str(_require(z, "zone", "structure.zones[]"))
        if zone_id in seen:
            raise ValueError(
                f"duplicate zone id {zone_id!r}; use base_zone for segments"
            )
        seen.add(zone_id)
        base_zone = str(z.get("base_zone", zone_id))
        exposure = _lookup(_ZONE_BY_NAME, base_zone, "zone")
        category = str(z.get("coating_category", _DEFAULT_COATING))
        area_kwargs: dict[str, Any]
        if exposure is ExposureZone.CONCRETE_EMBEDDED:
            area_kwargs = {
                "surface_area_m2": z.get("area_m2"),
                "reinforcement_area_m2": validate.positive(
                    "reinforcement_area_m2", _require(z, "reinforcement_area_m2", f"structure.zones[{zone_id}]")
                )
            }
        else:
            area_kwargs = {
                "surface_area_m2": validate.positive(
                    "area_m2", _require(z, "area_m2", f"structure.zones[{zone_id}]")
                ),
                "reinforcement_area_m2": z.get("reinforcement_area_m2"),
            }
        zone = StructuralZone(
            zone_name=zone_id,
            exposure_zone=exposure,
            depth_m=validate.non_negative("depth_m", z.get("depth_m", 0.0)),
            anode_family=z.get("anode_family"),
            **area_kwargs,
        )
        zones.append((zone_id, base_zone, category, zone))
    return zones


def _b401_breakdown(
    category: str, zone: StructuralZone, design_life: float, edition: Edition
) -> tuple[dict[str, Any], list[CitedValue]]:
    band = depth_band(zone.depth_m)
    cited: list[CitedValue]
    if zone.exposure_zone is ExposureZone.CONCRETE_EMBEDDED:
        a, b = 1.0, 0.0
        category = "not_applicable"
        cited = []
    elif category.strip().lower() == _BARE_COATING:
        a, b = 1.0, 0.0
        cited = []
    else:
        try:
            paint = PaintCategory(category.strip().upper())
        except ValueError as exc:
            raise ValueError(
                f"unknown coating_category {category!r} for zone {zone.zone_name!r}; "
                f"accepted: I, II, III, bare"
            ) from exc
        a_cv, b_cv = coating_breakdown_constants(paint, band, edition)
        a, b = a_cv.value, b_cv.value
        cited = [a_cv, b_cv]
    return (
        {
            "coating_category": category,
            "a": a,
            "b_per_yr": b,
            "depth_band": band.value,
            "f_ci": kernel.coating_breakdown_linear(a, b, 0.0),
            "f_cm": kernel.coating_breakdown_mean(a, b, design_life),
            "f_cf": kernel.coating_breakdown_final(a, b, design_life),
        },
        cited,
    )


def _b401_densities(
    zone: StructuralZone, base_zone: str, temp_c: float, edition: Edition
) -> tuple[dict[str, Any], list[CitedValue]]:
    climate = climate_from_temperature(temp_c)
    band = depth_band(zone.depth_m)
    values: dict[DesignPhase, float] = {}
    cited: list[CitedValue] = []
    for phase in (DesignPhase.INITIAL, DesignPhase.MEAN, DesignPhase.FINAL):
        cv = zone_current_density(
            zone.exposure_zone, climate, zone.depth_m, phase, edition
        )
        if cv is None:
            values[phase] = 0.0
        else:
            values[phase] = cv.value
            cited.append(cv)
    out: dict[str, Any] = {
        "i_initial_A_m2": values[DesignPhase.INITIAL],
        "i_mean_A_m2": values[DesignPhase.MEAN],
        "i_final_A_m2": values[DesignPhase.FINAL],
        "base_zone": base_zone,
        "exposure_zone": zone.exposure_zone.value,
        "climate": climate.value if cited else "N/A",
        "depth_band": band.value,
        "seawater_temperature_C": temp_c,
    }
    if not cited:
        out["note"] = (
            "B401 CP design current densities apply to seawater-exposed and "
            "buried surfaces only; this zone draws no CP current"
        )
    return out, cited


def _public_input_source(raw: Any) -> dict[str, str]:
    """Require a public-source locator before published inputs are consumed."""
    if not isinstance(raw, Mapping):
        raise ValueError("published input source is required")
    result: dict[str, str] = {}
    for key in ("url", "title", "locator", "read_on"):
        value = raw.get(key)
        if not isinstance(value, str) or not value.strip():
            raise ValueError(f"published input source requires {key}")
        result[key] = value.strip()
    if not result["url"].startswith("https://"):
        raise ValueError("published input source requires a public HTTPS address")
    date.fromisoformat(result["read_on"])
    return result


def _published_densities(
    raw: Mapping[str, Any],
    densities: dict[str, Any],
    breakdown: dict[str, Any],
    draws_cp_current: bool = True,
) -> dict[str, str] | None:
    """Apply three finite nonnegative cited densities to bare zones."""
    values = raw.get("effective_current_density_A_m2")
    if values is None:
        return None
    source = _public_input_source(raw.get("density_source"))
    if not isinstance(values, Mapping) or set(values) != {"initial", "mean", "final"}:
        raise ValueError("published density requires initial, mean and final values")
    if raw.get("coating_category") != "bare":
        raise ValueError("published effective density requires unity coating breakdown")
    for phase in ("initial", "mean", "final"):
        number = validate.non_negative(f"published {phase} density", values[phase])
        if number > 0 and not draws_cp_current:
            raise ValueError(
                f"zone {raw.get('zone')!r} draws no CP current (B401 gives no design "
                f"density for its exposure); a positive published {phase} density "
                "cannot be applied there"
            )
        densities[f"i_{phase}_A_m2"] = number
    densities["citations"] = []
    densities["climate"] = "published basis"
    densities["depth_band"] = "published area category"
    densities["basis"] = "Published effective phase densities; unity coating breakdown."
    breakdown["citations"] = []
    return source


def _b401_zone_rows(
    structure: Mapping[str, Any],
    zones: list[tuple[str, str, str, StructuralZone]],
    design_life: float,
    temp_c: float,
    edition: Edition,
    citations: list[str],
    input_sources: list[dict[str, Any]],
) -> Iterator[tuple[StructuralZone, dict[str, Any], dict[str, Any], dict[str, Any]]]:
    """Evaluate each zone on its cited basis, before any display rounding."""
    for raw, (zone_id, base_zone, category, zone) in zip(
        structure["zones"], zones, strict=True
    ):
        fc, fc_cited = _b401_breakdown(category, zone, design_life, edition)
        dens, dens_cited = _b401_densities(zone, base_zone, temp_c, edition)
        published_source = _published_densities(
            raw,
            dens,
            fc,
            draws_cp_current=zone.exposure_zone
            not in (ExposureZone.SPLASH, ExposureZone.ATMOSPHERIC),
        )
        if published_source:
            input_sources.append({**published_source, "zone": zone_id})
            dens_cited = []
            fc_cited = []
        if raw.get("area_source") is not None:
            input_sources.append(
                {**_public_input_source(raw["area_source"]), "zone": zone_id, "quantity": "area"}
            )
        fc["citations"] = sorted(citation_label(cv.citation) for cv in fc_cited)
        dens["citations"] = sorted({citation_label(cv.citation) for cv in dens_cited})
        _cite(citations, *fc_cited, *dens_cited)
        row = {"area_m2": zone.design_area_m2}
        for phase, factor in (("initial", "f_ci"), ("mean", "f_cm"), ("final", "f_cf")):
            density = f"i_{phase}_A_m2"
            row[density] = dens[density]
            row[factor] = fc[factor]
            row[f"I_{phase}_A"] = kernel.current_demand(
                zone.design_area_m2, dens[density], fc[factor]
            )
        yield zone, fc, dens, row


def _connected_allowances(
    structure: Mapping[str, Any], family_names: Collection[str] = ()
) -> tuple[float, dict[str, float], list[dict[str, Any]]]:
    """Sum cited loads with positive integer counts and positive finite amperes per item."""
    raw = structure.get("connected_current_allowances", [])
    if not isinstance(raw, list):
        raise ValueError("connected current allowances must be a list")
    total = 0.0
    sources: list[dict[str, Any]] = []
    by_family: dict[str, float] = {}
    for item in raw:
        if not isinstance(item, Mapping):
            raise ValueError("connected current allowance must be a mapping")
        source = _public_input_source(item.get("source"))
        try:
            validate.positive("connected allowance count", item.get("count"))
            count = operator.index(item["count"])
        except TypeError as exc:
            raise ValueError("connected allowance count must be a positive integer") from exc
        current_each = item.get("current_A_each")
        if isinstance(current_each, bool):
            raise ValueError("connected current allowance current_A_each must be a number, not a boolean")
        current = _positive(current_each, "connected current allowance")
        basis = item.get("phase_basis")
        if not isinstance(basis, str) or not basis.strip():
            raise ValueError("connected allowance requires a phase basis")
        load = count * current
        total += load
        record = {**source, "count": count, "current_A_each": current, "phase_basis": basis}
        if "anode_family" in item:
            name = item["anode_family"]
            if not family_names:
                raise ValueError("connected allowance anode_family requires inputs.anode_families")
            if not isinstance(name, str) or name not in family_names:
                raise ValueError(f"unknown connected allowance anode_family {name!r}")
        elif len(family_names) == 1:
            name = next(iter(family_names))
        elif family_names:
            raise ValueError("connected allowance requires an explicit anode_family assignment")
        else:
            name = None
        if name is not None:
            record["anode_family"] = name
            by_family[name] = by_family.get(name, 0.0) + load
        sources.append(record)
    if not math.isfinite(total):
        raise ValueError("connected current allowance must be finite")
    return total, by_family, sources


class _ResistanceGeometry(NamedTuple):
    length_m: float
    radius_m: float
    width_m: float | None
    thickness_m: float | None
    exposed_area_m2: float | None

    def resistance(self, kind: AnodeType, rho: float) -> float:
        return calculate_anode_resistance(
            kind, self.length_m, self.radius_m, rho,
            self.width_m, self.thickness_m, self.exposed_area_m2,
        )


class _AnodeGeometry(NamedTuple):
    initial: _ResistanceGeometry
    final: FinalAnodeGeometry
    net_mass_kg: float
    radius_source: str
    kind: AnodeType
    utilization: AnodeUtilization
    stand_off_factor: float | None

    def resistances(self, rho: float) -> tuple[float, float]:
        factor = self.stand_off_factor or 1.0
        initial = self.initial.resistance(self.kind, rho) * factor
        final = self.final.resistance(self.kind, rho) * factor
        return initial, final


def _optional_anode_number(anode: Mapping[str, Any], key: str) -> float | None:
    value = anode.get(key)
    if value is None:
        return None
    if isinstance(value, bool):
        raise ValueError(f"inputs.anode.{key} must be a positive finite number")
    try:
        return _positive(value, f"inputs.anode.{key}")
    except (TypeError, ValueError, OverflowError) as exc:
        raise ValueError(f"inputs.anode.{key} must be a positive finite number, got {value!r}") from exc


def _b401_stand_off_factor(anode: Mapping[str, Any], kind: AnodeType, edition: Edition) -> float | None:
    factor = _optional_anode_number(anode, "stand_off_resistance_factor")
    clearance = _optional_anode_number(anode, "stand_off_clearance_m")
    if factor is None and clearance is None:
        return None
    if kind is not AnodeType.STAND_OFF or edition != "2005":
        raise ValueError("stand-off proximity correction requires a 2005 edition stand-off anode")
    if clearance is not None:
        expected = kernel.resistance_proximity_factor(clearance)
        if factor is not None and factor != expected:
            raise ValueError("stand_off_resistance_factor conflicts with stand_off_clearance_m")
        return expected
    if factor not in (1.0, kernel.PROXIMITY_FACTOR_CLOSE):
        raise ValueError("stand_off_resistance_factor is outside Table 10-7 note 1")
    return factor


def _b401_final_geometry(
    anode: Mapping[str, Any], kind: AnodeType, initial: _ResistanceGeometry, utilization: float,
    net_mass_kg: float, density_kg_m3: float,
) -> FinalAnodeGeometry:
    """End-of-life geometry, DNV-RP-B401 (2010) 7.9.3-7.9.6; supplied final dimensions win."""
    remaining_alloy_fraction(utilization)
    fields = {"final_length_m", "length_final", "final_radius_m", "final_width_m",
              "final_thickness_m", "final_exposed_area_m2"}
    for key in anode:
        if isinstance(key, str) and "final" in key.split("_") and key not in fields:
            raise ValueError(f"unsupported final anode geometry: inputs.anode.{key}")

    length = _optional_anode_number(anode, "final_length_m")
    worked_length = _optional_anode_number(anode, "length_final")
    if length is not None and worked_length is not None and length != worked_length:
        raise ValueError("inputs.anode.length_final conflicts with final_length_m")
    given_length = length or worked_length
    radius = _optional_anode_number(anode, "final_radius_m")
    width = _optional_anode_number(anode, "final_width_m")
    thickness = _optional_anode_number(anode, "final_thickness_m")
    area = _optional_anode_number(anode, "final_exposed_area_m2")
    inner_radius = _optional_anode_number(anode, "inner_radius_m")
    insert = anode.get("insert_volume_m3")
    if insert is None:
        insert_volume = 0.0
    elif isinstance(insert, bool) or not isinstance(insert, (int, float)) or not (
        math.isfinite(insert) and insert >= 0
    ):
        raise ValueError(
            f"inputs.anode.insert_volume_m3 must be a finite number >= 0, got {insert!r}"
        )
    else:
        insert_volume = float(insert)

    if kind is not AnodeType.FLUSH_MOUNT and (width is not None or thickness is not None):
        raise ValueError("final_width_m and final_thickness_m require a flush-mounted anode")
    if kind is AnodeType.STAND_OFF and area is not None:
        raise ValueError("final_exposed_area_m2 is unused for a stand-off anode")
    if kind is not AnodeType.BRACELET and inner_radius is not None:
        raise ValueError("inputs.anode.inner_radius_m applies to a bracelet anode only")
    if kind is AnodeType.BRACELET and area is not None and (given_length or radius):
        raise ValueError(
            "final_exposed_area_m2 supersedes final_length_m/length_final and final_radius_m "
            "for a bracelet"
        )
    if (kind is AnodeType.FLUSH_MOUNT and radius is not None
            and initial.width_m is not None and 2 * radius > initial.width_m):
        raise ValueError("final_radius_m implies a width exceeding fresh width_m")
    if width is not None and radius is not None:
        raise ValueError("final_width_m supersedes final_radius_m for a flush-mounted anode")

    # Compare like-for-like declared dimensions; an equivalent-cylinder estimate
    # is not a measured fresh dimension. Bracelet areas share the same area basis.
    for key, final_value, fresh_value in (
        ("final_length_m/length_final", given_length, initial.length_m),
        ("final_radius_m", radius, initial.radius_m if anode.get("radius_m") is not None else None),
        ("final_width_m", width, initial.width_m),
        ("final_thickness_m", thickness, initial.thickness_m),
        ("final_exposed_area_m2", area, initial.exposed_area_m2 if kind is AnodeType.BRACELET else None),
    ):
        if final_value is not None and fresh_value is not None and final_value > fresh_value:
            raise ValueError(f"{key} exceeds the declared fresh anode geometry")

    final = final_anode_geometry(
        kind, initial.length_m, initial.radius_m, net_mass_kg, utilization, density_kg_m3,
        width_m=initial.width_m, thickness_m=initial.thickness_m,
        inner_radius_m=inner_radius, insert_volume_m3=insert_volume,
        final_length_m=given_length, final_radius_m=radius, final_width_m=width,
        final_thickness_m=thickness, final_exposed_area_m2=area,
    )
    if kind is AnodeType.FLUSH_MOUNT and area is not None:
        final_width = final.width_m or 2 * final.radius_m
        if _long_flush(final.length_m, final_width, final.thickness_m or final_width):
            raise ValueError("final_exposed_area_m2 is unused for a long flush-mounted anode")
    return final


def _b401_anode_geometry(
    anode: Mapping[str, Any], utilization: float | None, edition: Edition = DEFAULT_EDITION
) -> _AnodeGeometry:
    """Resolve the fresh utilisation row and the geometry for each output check."""
    kind = _lookup(_ANODE_TYPE_BY_NAME, anode.get("type", "stand_off"), "anode type")
    L = _positive(_require(anode, "length_m", "anode"), "inputs.anode.length_m")
    m_a = _positive(
        _require(anode, "individual_anode_mass_kg", "anode"),
        "inputs.anode.individual_anode_mass_kg",
    )
    material = _lookup(_MATERIAL_BY_NAME, anode.get("material", "aluminium"), "anode material")
    # Cathwell, Zinc sacrificial anodes, physical properties (kg/m³).
    default_density = 7130.0 if material is AnodeMaterial.ZINC else kernel.ANODE_DENSITY_ALZNI
    density = _positive(anode.get("density_kg_m3", default_density), "density")
    radius_in = _optional_anode_number(anode, "radius_m")
    r_initial = (
        radius_in if radius_in is not None
        else kernel.equivalent_radius_from_mass(m_a, L, density)
    )
    initial = _ResistanceGeometry(
        L, r_initial,
        _optional_anode_number(anode, "width_m"),
        _optional_anode_number(anode, "thickness_m"),
        _optional_anode_number(anode, "exposed_area_m2"),
    )
    if (kind is AnodeType.FLUSH_MOUNT and initial.thickness_m is not None
            and initial.exposed_area_m2 is None):
        width = initial.width_m or 2 * r_initial
        if not _long_flush(L, width, initial.thickness_m):
            initial = initial._replace(exposed_area_m2=fresh_short_flush_area(L, width, initial.thickness_m))
    resolved = resolve_anode_utilization(
        utilization, edition, kind, L, r_initial, initial.width_m, initial.thickness_m
    )
    return _AnodeGeometry(
        initial=initial,
        final=_b401_final_geometry(anode, kind, initial, resolved.factor, m_a, density),
        net_mass_kg=m_a,
        radius_source="mass" if radius_in is None else "input",
        kind=kind,
        utilization=resolved,
        stand_off_factor=_b401_stand_off_factor(anode, kind, edition),
    )


def _run_b401(cfg: dict[str, Any]) -> dict[str, Any]:
    """Route B401 inputs and evaluate the single-family design.

    Life, resistivity, anode dimensions, mass and density are positive finite
    reals. Temperature is finite, utilisation is in (0, 1) and an installed
    count is a positive integer. An omitted count uses the mass requirement.
    """
    inputs = _section(cfg, "inputs")
    if (
        inputs.get("components") is not None
        and inputs.get("riser_base_assessment") is not None
    ):
        raise ValueError(
            "inputs.components and inputs.riser_base_assessment are mutually exclusive"
        )
    if inputs.get("riser_base_assessment") is not None:
        from digitalmodel.cathodic_protection.b401_structures_phases import (
            run_b401_structures_phases,
        )

        return cast(dict[str, Any], run_b401_structures_phases(cfg))
    design_data = _section(inputs, "design_data")
    environment = _section(inputs, "environment")
    anode = _section(inputs, "anode")
    structure = _section(inputs, "structure")

    if inputs.get("components") is not None:
        from digitalmodel.cathodic_protection.b401_component_route import (
            run_b401_components,
        )

        return run_b401_components(cfg)

    if inputs.get("anode_families") is not None:
        if inputs.get("anode"):
            raise ValueError(
                "mixed inputs.anode and inputs.anode_families are not allowed"
            )
        from digitalmodel.cathodic_protection.b401_family_route import run_b401_families

        return cast(dict[str, Any], run_b401_families(cfg))

    zones = _b401_zones(structure)
    assigned = [zone.zone_name for _, _, _, zone in zones if zone.anode_family]
    if assigned:
        raise ValueError(
            "zone anode_family assignments require inputs.anode_families; "
            f"assigned zones: {assigned}"
        )

    edition = normalize_edition(
        str(design_data.get("edition", DEFAULT_EDITION)), stacklevel=3
    )
    design_life = _positive(
        design_data.get("design_life", 25.0), "design_data.design_life"
    )
    temp_c = validate.finite(
        "inputs.environment.seawater_temperature_C",
        environment.get("seawater_temperature_C", DEFAULT_B401_SEAWATER_TEMPERATURE_C),
    )
    rho = _positive(
        environment.get(
            "seawater_resistivity_ohm_m", DEFAULT_SEAWATER_RESISTIVITY_OHM_M
        ),
        "inputs.environment.seawater_resistivity_ohm_m",
    )

    material_name = str(anode.get("material", "aluminium"))
    material = _lookup(_MATERIAL_BY_NAME, material_name, "anode material")
    type_name = str(anode.get("type", "stand_off"))

    citations: list[str] = []

    # Zones: areas, coating breakdown (Table 10-4), densities (10-1 / 10-2 / 6.3)
    areas: dict[str, float] = {}
    breakdown: dict[str, Any] = {}
    densities: dict[str, Any] = {}
    demand: dict[str, Any] = {}
    connected_current, _, input_sources = _connected_allowances(structure)
    total_initial = total_mean = total_final = connected_current
    for zone, fc, dens, row in _b401_zone_rows(
        structure, zones, design_life, temp_c, edition, citations, input_sources
    ):
        zone_id = zone.zone_name
        areas[zone_id] = zone.design_area_m2
        breakdown[zone_id] = fc
        densities[zone_id] = dens
        total_initial += row["I_initial_A"]
        total_mean += row["I_mean_A"]
        total_final += row["I_final_A"]
        for key in ("I_initial_A", "I_mean_A", "I_final_A"):
            row[key] = round(row[key], 4)
        if zone.exposure_zone is ExposureZone.CONCRETE_EMBEDDED:
            row["area_basis"] = zone.area_basis
        demand[zone_id] = row
    areas["total_m2"] = sum(areas.values())
    demand["total_initial_A"] = total_initial
    demand["total_mean_A"] = total_mean
    demand["total_final_A"] = total_final
    if total_mean <= 0.0:
        raise ValueError(
            "mean current demand is zero: no zone is seawater-exposed or buried "
            "with a non-zero area"
        )

    # Anode mass (Eq. 2) with Table 10-6 capacity and Table 10-8 utilisation
    capacity = anode_capacity(material, AnodeEnvironment.SEAWATER, edition)
    req_cited: list[CitedValue] = [capacity]
    u_in = anode.get("utilization_factor")
    if isinstance(u_in, bool):
        raise ValueError(
            "inputs.anode.utilization_factor must be a number, not a boolean"
        )
    if "utilization_factor" in anode:
        u_in = validate.in_range(
            "inputs.anode.utilization_factor", u_in, 0, 1, low_inclusive=False, high_inclusive=False
        )
    geometry = _b401_anode_geometry(anode, u_in, edition)
    u, u_source, u_cv = geometry.utilization
    if u_cv is not None:
        req_cited.append(u_cv)
    _cite(citations, *req_cited)
    m_a = geometry.net_mass_kg
    total_mass = kernel.anode_mass(total_mean, design_life, capacity.value, u)
    n_mass = kernel.anode_count(total_mass, m_a)

    # Current-output checks: fresh anode -> N_initial, depleted -> N_final
    delta_E = design_driving_voltage(material, edition)
    _cite(citations, delta_E)
    R_initial, R_final = geometry.resistances(rho)
    I_a_initial = kernel.anode_current_output(delta_E.value, R_initial)
    n_initial = kernel.anodes_for_current(total_initial, I_a_initial)
    I_a_final = kernel.anode_current_output(delta_E.value, R_final)
    n_final = kernel.anodes_for_current(total_final, I_a_final)
    recommended = max(1, n_mass, n_initial, n_final)
    governing = governing_case(n_mass, n_initial, n_final)

    # The count verified: the installed count when given, else the mass count
    if "count" not in anode:
        n_verified = n_mass
        count_source = "mass"
    else:
        count_in = _positive(anode["count"], "inputs.anode.count")
        if not count_in.is_integer():
            raise ValueError("inputs.anode.count must be a positive integer")
        n_verified = int(count_in)
        count_source = "input"
    initial_ok = within_limit(total_initial, n_verified * I_a_initial)
    final_ok = within_limit(total_final, n_verified * I_a_final)
    mass_ok = within_limit(total_mass, n_verified * m_a)
    adequate = initial_ok and final_ok and mass_ok

    anode_req = {
        "total_mass_kg": round(total_mass, 3),
        "anode_count": n_mass,
        "individual_mass_kg": m_a,
        "anode_material": material_name,
        "anode_type": type_name,
        "electrochemical_capacity_Ah_kg": capacity.value,
        "utilization_factor": u,
        "utilization_factor_source": u_source,
        "design_life_hours": round(design_life * kernel.HOURS_PER_YEAR, 1),
        "citations": sorted({citation_label(cv.citation) for cv in req_cited}),
    }
    verification = {
        "adequate": adequate,
        "governing_case": governing,
        "initial_meets_demand": initial_ok,
        "final_meets_demand": final_ok,
        "mass_meets_requirement": mass_ok,
        "driving_voltage_V": round(delta_E.value, 4),
        "anode_count": n_verified,
        "anode_count_source": count_source,
        "count_by_mass": n_mass,
        "count_by_initial_current": n_initial,
        "count_by_final_current": n_final,
        "recommended_anode_count": recommended,
        "anode_resistance_initial_ohm": round(R_initial, 6),
        "anode_current_output_initial_A": round(I_a_initial, 4),
        "total_anode_current_output_initial_A": round(n_verified * I_a_initial, 3),
        "anode_resistance_final_ohm": round(R_final, 6),
        "anode_current_output_final_A": round(I_a_final, 4),
        "total_anode_current_output_final_A": round(n_verified * I_a_final, 3),
        "equivalent_radius_initial_m": round(geometry.initial.radius_m, 6),
        "equivalent_radius_final_m": round(geometry.final.radius_m, 6),
        "final_geometry_basis": geometry.final.basis,
        "final_geometry_warning": geometry.final.warning,
        "radius_source": geometry.radius_source,  # Source of the fresh radius.
        "initial_current_demand_A": round(total_initial, 3),
        "mean_current_demand_A": round(total_mean, 3),
        "final_current_demand_A": round(total_final, 3),
        "citations": [citation_label(delta_E.citation)],
    }

    if geometry.stand_off_factor is not None:
        verification["stand_off_resistance_factor"] = geometry.stand_off_factor
        if anode.get("stand_off_clearance_m") is not None:
            verification["stand_off_clearance_m"] = float(anode["stand_off_clearance_m"])
        note = f"{standard_for_edition(edition)}, Table 10-7 note 1"
        verification["citations"].append(note)
        citations.append(note)

    results: dict[str, Any] = {
        "standard": standard_for_edition(edition),
        "edition": edition,
        "provenance": edition_provenance(edition),
        "design_life_years": design_life,
        "surface_areas_m2": areas,
        "coating_breakdown": breakdown,
        "current_densities_A_m2": densities,
        "current_demand_A": demand,
        "anode_resistance_ohm": round(R_initial, 6),
        "anode_requirements": anode_req,
        "current_output_verification": verification,
        "citations": sorted(citations),
    }
    if input_sources:
        results["input_sources"] = input_sources
    if any("current_A_each" in record for record in input_sources):
        results["connected_current_allowance_A"] = connected_current
    cfg["results"] = results

    if adequate:
        reason = (
            f"{n_verified} x {m_a:.12g} kg {type_name} anodes ({count_source}) meet the "
            f"mass requirement ({round(total_mass, 3):.12g} kg) and the initial "
            f"({total_initial:.1f} A) and final ({total_final:.1f} A) current demands"
        )
    else:
        failing = [
            name
            for name, ok in (
                ("mass", mass_ok),
                ("initial current output", initial_ok),
                ("final current output", final_ok),
            )
            if not ok
        ]
        output_clause = f"4.8 {ASSUMED_LOCATOR}" if edition == "2021" else "7.8"
        reason = (
            f"{n_verified} x {m_a:.12g} kg {type_name} anodes ({count_source}) fail the "
            f"{', '.join(failing)} check(s); the {governing} case governs: "
            f"N_mass={n_mass}, N_initial={n_initial}, N_final={n_final}; "
            f"install {recommended} anodes (B401 Sec. {output_clause})"
        )
    _set_status(
        cfg,
        results,
        adequate,
        governing,
        reason,
        {
            "mass": mass_ok,
            "initial_current_output": initial_ok,
            "final_current_output": final_ok,
        },
    )
    return cfg


# ---------------------------------------------------------------------------
# DNV-RP-F103 submarine pipeline (new package)
# ---------------------------------------------------------------------------


def _f103_field_joint_coating(
    fj_name: Any, infill: Any, edition: F103Edition
) -> FieldJointCoating | FieldJointCoating2019:
    """Resolve text identifiers for the selected edition.

    Omitted coating means uncoated steel. For 2010, Table A.2 has one
    uncoated row for several infills, so the input retains the infill.
    For 2019, the resolved coating member already identifies the infill.
    """
    name = "none" if fj_name is None else fj_name
    if not isinstance(name, str) or (infill is not None and not isinstance(infill, str)):
        raise ValueError("field_joint_coating and field_joint_infill must be text")
    if name.strip().lower() == "none":
        name = "none"
        if infill is None or infill == "none":
            return FieldJointCoating.NONE
    if edition == "2019":
        return resolve_field_joint_coating_2019(name, infill)
    try:
        return FieldJointCoating(name)
    except ValueError:
        valid = [m.value for m in FieldJointCoating]
        raise ValueError(
            f"Unknown field-joint coating {name!r} for DNV-RP-F103 (2010) Table A.2; "
            f"valid ids: {valid}"
        ) from None


def _number(value: Any, path: str) -> float:
    """Read a finite project input without interpreting a boolean as a number."""
    try:
        return validate.finite(path, value)
    except TypeError as exc:
        if isinstance(value, bool):
            raise ValueError(f"{path} must be a number, not a boolean") from exc
        raise ValueError(str(exc)) from exc


def _f103_input(
    cfg: dict[str, Any], pinned_edition: F103Edition | None = None
) -> tuple[BraceletDesignInput, F103Edition, dict[str, str]]:
    inputs = _section(cfg, "inputs")
    design_data = _section(inputs, "design_data")
    pipeline = _section(inputs, "pipeline")
    environment = _section(inputs, "environment")
    anode = _section(inputs, "anode")
    design = _section(inputs, "design")

    if pinned_edition is None:
        edition = normalize_f103_edition(
            str(design_data.get("edition", DEFAULT_F103_EDITION)), stacklevel=3
        )
    else:
        edition = pinned_edition
        requested = design_data.get("edition")
        if (
            requested is not None
            and normalize_f103_edition(str(requested)) != pinned_edition
        ):
            raise ValueError(
                f"calculation_type {KEY_F103_2010!r} pins DNV-RP-F103 edition "
                f"{pinned_edition!r} but inputs.design_data.edition is {requested!r}; "
                f"use calculation_type {KEY_F103!r} to run another edition"
            )
    coating_name = str(pipeline.get("coating_type", "FBE"))
    for key in ("coating_breakdown_a", "coating_breakdown_b"):
        if key in pipeline:
            raise ValueError(
                f"inputs.pipeline.{key} is unsupported by the F103 bracelet route, "
                "which sizes from the selected edition's linepipe coating table"
            )
    exposure_name = str(pipeline.get("burial_condition", "non_buried"))
    material_name = str(anode.get("material", "aluminium"))

    if "seawater_resistivity_ohm_m" in environment:
        rho = validate.positive(
            "seawater_resistivity_ohm_m", environment["seawater_resistivity_ohm_m"]
        )
    elif "seawater_resistivity_ohm_cm" in environment:
        rho = validate.positive(
            "seawater_resistivity_ohm_cm", environment["seawater_resistivity_ohm_cm"]
        ) / _OHM_CM_PER_OHM_M
    else:
        rho = DEFAULT_SEAWATER_RESISTIVITY_OHM_M

    for key in ("field_joint_coating", "field_joint_infill"):
        if key in pipeline and pipeline[key] is None:
            raise ValueError(f"inputs.pipeline.{key} must be text")
    infill = pipeline.get("field_joint_infill")
    fjc = _f103_field_joint_coating(pipeline.get("field_joint_coating"), infill, edition)
    kwargs: dict[str, Any] = {}
    if edition == "2010":
        kwargs["field_joint_infill"] = infill
    for key in ("surface_temperature_C", "anode_surface_temperature_C", "anode_surface_temperature_c"):
        if key in anode:
            temperature = _number(anode[key], f"inputs.anode.{key}")
            if kwargs.get("anode_surface_temperature_c", temperature) != temperature:
                raise ValueError("Conflicting inputs.anode surface temperature values")
            kwargs["anode_surface_temperature_c"] = temperature
    exposure = _lookup(_EXPOSURE_BY_NAME, exposure_name, "burial_condition")
    if "anode_surface_temperature_c" in kwargs:
        temperature_source = "input"
    elif exposure is Exposure.BURIED:
        # F103 2019 [6.4.4]: the fluid temperature is a conservative estimate of
        # a buried anode's surface temperature. For 2010 (ambient values only)
        # the table check then rejects fluid above 30 C instead of silently
        # sizing at ambient.
        kwargs["anode_surface_temperature_c"] = _number(
            _require(pipeline, "internal_fluid_temperature_C", "pipeline"),
            "inputs.pipeline.internal_fluid_temperature_C",
        )
        temperature_source = "fluid_temperature_default"
    else:
        temperature_source = "ambient_default"
    for key in (
        "concrete_weight_coating",
        "field_joint_area_fraction",
        "field_joint_count",
        "field_joint_length_m",
    ):
        if key in pipeline:
            value = _require(pipeline, key, "pipeline")
            if key != "concrete_weight_coating" and isinstance(value, bool):
                raise ValueError(f"{key} must be numeric")
            kwargs[key] = value
    for src, dst in (
        ("thickness_m", "bracelet_thickness_m"),
        ("exposed_area_m2", "bracelet_exposed_area_m2"),
    ):
        if src in anode:
            kwargs[dst] = _number(_require(anode, src, "anode"), src)

    inp = BraceletDesignInput(
        outer_diameter_m=_number(_require(pipeline, "outer_diameter_m", "pipeline"), "outer_diameter_m"),
        wall_thickness_m=_number(_require(pipeline, "wall_thickness_m", "pipeline"), "wall_thickness_m"),
        length_m=_number(_require(pipeline, "length_m", "pipeline"), "length_m"),
        linepipe_coating=_lookup(
            _LINEPIPE_COATING_BY_NAME, coating_name, "coating_type"
        ),
        field_joint_coating=fjc,
        exposure=exposure,
        fluid_temperature_c=_number(
            _require(pipeline, "internal_fluid_temperature_C", "pipeline"),
            "inputs.pipeline.internal_fluid_temperature_C",
        ),
        design_life_years=_positive(
            design_data.get("design_life", 25.0), "design_life"
        ),
        seawater_resistivity_ohm_m=rho,
        steel_resistivity_ohm_m=_number(
            pipeline.get("resistivity_ohm_m", STEEL_RESISTIVITY), "resistivity_ohm_m"
        ),
        anode_material=_lookup(_MATERIAL_BY_NAME, material_name, "anode material"),
        bracelet_net_mass_kg=_number(_require(anode, "individual_anode_mass_kg", "anode"), "individual_anode_mass_kg"),
        bracelet_length_m=_number(_require(anode, "length_m", "anode"), "length_m"),
        delta_E_me_V=_number(
            design.get("metallic_voltage_drop_V", DEFAULT_METALLIC_VOLTAGE_DROP_V), "metallic_voltage_drop_V"
        ),
        **kwargs,
    )
    names = {
        "coating_type": coating_name,
        "burial_condition": exposure_name,
        "material": material_name,
        "anode_surface_temperature_source": temperature_source,
    }
    return inp, edition, names


def _f103_results(
    inp: BraceletDesignInput,
    res: BraceletDesignResult,
    names: Mapping[str, str],
    u_source: str,
) -> dict[str, Any]:
    if inp.bare_field_joint:
        infill, a, b = "none", 1.0, 0.0
    else:
        _, fj_row = field_joint_coating_row(inp.field_joint_coating, res.edition_used)
        fj_a, fj_b = field_joint_coating_constants(inp.field_joint_coating, res.edition_used)
        infill, a, b = inp.field_joint_infill or fj_row.infill, fj_a.value, fj_b.value
    return {
        "standard": res.standard,
        "edition": res.edition_used,
        "provenance": res.provenance,
        "design_life_years": inp.design_life_years,
        "pipeline_geometry_m": {
            "outer_diameter_m": inp.outer_diameter_m,
            "wall_thickness_m": inp.wall_thickness_m,
            "length_m": inp.length_m,
            "outer_surface_area_m2": round(res.surface_area_m2, 3),
            "linepipe_area_m2": round(res.linepipe_area_m2, 3),
            "field_joint_area_m2": round(res.field_joint_area_m2, 3),
            "steel_resistivity_ohm_m": inp.steel_resistivity_ohm_m,
        },
        "coating_breakdown_factors": {
            "linepipe_coating": names["coating_type"],
            "concrete_weight_coating": inp.concrete_weight_coating,
            "field_joint_coating": inp.field_joint_coating.value,
            "field_joint_infill": infill,
            "field_joint_a": a,
            "field_joint_b_per_yr": b,
            "design_life_years": inp.design_life_years,
            "mean_factor": round(res.f_cm_linepipe, 6),
            "final_factor": round(res.f_cf_linepipe, 6),
            "mean_factor_field_joint": round(res.f_cm_field_joint, 6),
            "final_factor_field_joint": round(res.f_cf_field_joint, 6),
        },
        "current_densities_A_m2": {
            "mean_current_density_A_m2": res.mean_current_density_A_m2,
            "burial_condition": names["burial_condition"],
            "exposure": inp.exposure.value,
            "internal_fluid_temperature_C": inp.fluid_temperature_c,
            "temperature_band": fluid_temperature_band(
                inp.fluid_temperature_c, edition=res.edition_used
            ).value,
        },
        "current_demand_A": {
            "mean_current_demand_A": round(res.mean_current_demand_A, 4),
            "final_current_demand_A": round(res.final_current_demand_A, 4),
        },
        "anode_requirements": {
            "total_anode_mass_kg": round(res.total_net_mass_kg, 3),
            "anode_count": res.number_of_anodes,
            "anode_count_by_mass": res.number_of_anodes_mass,
            "anode_count_by_final_current": res.number_of_anodes_final,
            "individual_anode_mass_kg": inp.bracelet_net_mass_kg,
            "anode_material": names["material"],
            "anode_surface_temperature_C": inp.anode_surface_temperature_c,
            "anode_surface_temperature_source": names["anode_surface_temperature_source"],
            "anode_capacity_Ah_kg": res.anode_capacity_Ah_kg,
            "utilization_factor": res.utilisation_factor,
            "utilization_factor_source": u_source,
            "driving_voltage_V": res.driving_voltage_V,
            "bracelet_exposed_area_m2": round(res.bracelet_exposed_area_m2, 6),
            "anode_resistance_ohm": round(res.anode_resistance_ohm, 6),
            "anode_current_output_A": round(res.anode_current_output_A, 4),
        },
        "anode_spacing_m": {
            "spacing_m": round(res.anode_spacing_m, 3),
            "anode_count": res.number_of_anodes,
            "max_spacing_m": round(2.0 * res.protected_length_m, 3),
            "spacing_ok": res.spacing_ok,
        },
        "attenuation_analysis": {
            "protected_length_m": round(res.protected_length_m, 3),
            "protected_length_reference": res.protected_length_reference,
            "metallic_voltage_drop_V": inp.delta_E_me_V,
            "protection_adequate": res.spacing_ok and res.current_output_ok,
            "current_output_ok": res.current_output_ok,
        },
        "citations": list(res.citations),
    }


def _run_f103(
    cfg: dict[str, Any], pinned_edition: F103Edition | None = None
) -> dict[str, Any]:
    inp, edition, names = _f103_input(cfg, pinned_edition)
    anode = _section(cfg, "inputs", "anode")
    design = _section(cfg, "inputs", "design")
    margin_path = "inputs.design.design_margin"
    margin = _number(design.get("design_margin", 1.0), margin_path)
    if margin < 1.0:
        raise ValueError(f"{margin_path} must be at least 1.0, got {margin}")
    if names["anode_surface_temperature_source"] == "fluid_temperature_default":
        try:
            _f103_anode_capacity(
                inp.anode_material,
                inp.resolved_anode_environment,
                edition,
                anode_surface_temperature_c=inp.anode_surface_temperature_c,
            )
        except ValueError as exc:
            raise ValueError(
                "inputs.pipeline.internal_fluid_temperature_C "
                f"({inp.anode_surface_temperature_c!r} °C) is used as the buried anode "
                "surface temperature (F103 2019 [6.4.4]) because no "
                "inputs.anode.anode_surface_temperature_C is given: " + str(exc)
            ) from exc
    res = design_bracelet_cp(inp, edition=edition)
    # The project margin applies to the mean charge used for mass sizing.
    design_current = res.mean_current_demand_A * margin
    attenuation_limit = 2.0 * res.protected_length_m
    spacing_limit = attenuation_limit
    limit_description = f"2 x protected length ({attenuation_limit:.1f} m)"
    project_pitch = None
    n_pitch = 0
    if "max_spacing_m" in anode:
        path = "inputs.anode.max_spacing_m"
        project_pitch = _number(anode["max_spacing_m"], path)
        if project_pitch <= 0:
            raise ValueError(f"{path} must be positive, got {project_pitch}")
        count_ratio = inp.length_m / project_pitch
        if not math.isfinite(count_ratio):
            raise ValueError(f"{path} is too small for the pipeline length")
        n_pitch = max(1, math.ceil(count_ratio))
        # Floating division can round a ratio just above an integer down to it.
        if inp.length_m / n_pitch > project_pitch:
            n_pitch += 1
        spacing_limit = min(attenuation_limit, project_pitch)
        limit_description += f" and project maximum {project_pitch:g} m"

    u_in = anode.get("utilization_factor")
    u_source = citation_label(bracelet_utilisation_factor(edition).citation)
    u = res.utilisation_factor
    citations = res.citations
    if u_in is not None:
        u = _number(u_in, "inputs.anode.utilization_factor")
        if not 0.0 < u <= 1.0:
            raise ValueError(
                f"inputs.anode.utilization_factor must be in (0, 1], got {u}"
            )
        citations = [
            "inputs.anode.utilization_factor" if label == u_source else label
            for label in citations
        ]
        u_source = "input"
    if u_in is not None or margin != 1.0 or project_pitch is not None:
        total_mass = kernel.anode_mass(
            design_current,
            inp.design_life_years,
            res.anode_capacity_Ah_kg,
            u,
        )
        n_mass = kernel.anode_count(total_mass, inp.bracelet_net_mass_kg)
        n = max(1, n_mass, res.number_of_anodes_final)
        governing = "mass" if n_mass >= res.number_of_anodes_final else "final"
        if n_pitch > n:
            n = n_pitch
            governing = "spacing"
        spacing = inp.length_m / n
        if spacing < inp.bracelet_length_m:
            raise ValueError(f"{n} bracelets do not fit on length_m={inp.length_m:g} m")
        res = res.model_copy(
            update={
                "citations": citations,
                "utilisation_factor": u,
                "total_net_mass_kg": total_mass,
                "number_of_anodes_mass": n_mass,
                "number_of_anodes": n,
                "governing_case": governing,
                "anode_spacing_m": spacing,
                "spacing_ok": within_limit(spacing, spacing_limit),
                "current_output_ok": within_limit(
                    res.final_current_demand_A, n * res.anode_current_output_A
                ),
            }
        )
    results = _f103_results(inp, res, names, u_source)
    if project_pitch is not None:
        results["anode_requirements"]["anode_count_by_project_spacing"] = n_pitch
        results["anode_spacing_m"].update(
            project_max_spacing_m=project_pitch,
            effective_max_spacing_m=spacing_limit,
        )
    results["current_demand_A"].update(
        design_current_demand_A=round(design_current, 4),
        design_margin=margin,
        design_margin_source=margin_path if "design_margin" in design else "default",
    )
    cfg["results"] = results
    passed = res.spacing_ok and res.current_output_ok
    if passed:
        reason = (
            f"{res.number_of_anodes} x {inp.bracelet_net_mass_kg:g} kg bracelets at "
            f"{res.anode_spacing_m:.1f} m meet the mass ({res.total_net_mass_kg:.1f} kg) "
            f"and final current ({res.final_current_demand_A:.3f} A) requirements "
            f"within {limit_description}"
        )
    else:
        reason = (
            f"{res.number_of_anodes} x {inp.bracelet_net_mass_kg:g} kg bracelets: "
            f"spacing {res.anode_spacing_m:.1f} m vs {limit_description} "
            f"(ok={res.spacing_ok}); current output "
            f"ok={res.current_output_ok}"
        )
    _set_status(
        cfg,
        results,
        passed,
        res.governing_case,
        reason,
        {"spacing": res.spacing_ok, "final_current_output": res.current_output_ok},
    )
    return cfg


# ---------------------------------------------------------------------------
# Legacy routes (ABS ships / offshore kept; DNV legacy keys deprecated)
# ---------------------------------------------------------------------------


def _legacy_solver() -> Any:
    from digitalmodel.infrastructure.base_solvers.hydrodynamics.cathodic_protection import (
        CathodicProtection,
    )

    return CathodicProtection()


def _run_abs_ships(cfg: dict[str, Any]) -> dict[str, Any]:
    citation_root = cfg.get("citation_repo_root") or _section(cfg, "inputs").get(
        "citation_repo_root"
    )
    block = design_abs_ships(
        _section(cfg, "inputs"), citation_repo_root=citation_root
    )
    cfg["results"] = block
    cfg["cathodic_protection"] = block
    if block["status"]["result"] == STATUS_FAIL:
        logger.warning("ABS ships design FAIL: {}", block["status"]["reason"])
    return cfg


def _run_abs_ships_legacy(cfg: dict[str, Any]) -> dict[str, Any]:
    warnings.warn(
        f"calculation_type {KEY_ABS_SHIPS_LEGACY!r} is deprecated; use {KEY_ABS_SHIPS!r}",
        DeprecationWarning,
        stacklevel=3,
    )
    _legacy_solver().ABS_gn_ships_2018(cfg)
    block: dict[str, Any] = cfg["cathodic_protection"]
    req = block["anode_requirements"]
    raw = req.get("anode_count")
    if raw is not None:
        req["anode_count_raw"] = raw
        req["anode_count"] = int(math.ceil(float(raw)))
    perf = block.get("anode_performance", {})
    checks = perf.get("checks")
    cfg["results"] = block
    if not checks:
        _set_status(
            cfg,
            block,
            False,
            "mass",
            "legacy ABS ships current-output check was not run",
            {"current_output": None},
        )
        return cfg
    initial_ok = bool(checks.get("initial_meets_demand"))
    final_ok = bool(checks.get("final_meets_demand"))
    passed = initial_ok and final_ok
    governing = "mass" if passed else ("final" if not final_ok else "initial")
    _set_status(
        cfg,
        block,
        passed,
        governing,
        "deprecated legacy ABS ships mass-basis count and output checks",
        {"initial_current_output": initial_ok, "final_current_output": final_ok},
    )
    return cfg


def _run_abs_offshore(cfg: dict[str, Any]) -> dict[str, Any]:
    anode = _section(cfg, "inputs", "anode")
    design = _section(cfg, "inputs", "design_data")
    structure = _section(cfg, "inputs", "structure")
    _positive(design.get("design_life", 25.0), "design_life")
    _positive(_require(structure, "surface_area_m2", "structure"), "surface_area_m2")
    if _number(structure.get("water_depth_m", 50.0), "water_depth_m") < 0:
        raise ValueError("water_depth_m must be nonnegative")
    if _positive(anode.get("utilisation_factor", 0.8), "utilisation_factor") > 1:
        raise ValueError("utilisation_factor must be at most 1")
    _legacy_solver().ABS_gn_offshore_2018(cfg)
    results: dict[str, Any] = cfg["results"]
    net_mass = anode.get("individual_anode_mass_kg")
    if net_mass is None:
        net_mass = _section(anode, "physical_properties").get("net_weight")
    mass_kg = float(results["anode_mass_kg"])
    if net_mass is not None:
        m_a = _positive(net_mass, "inputs.anode net mass")
        count = kernel.anode_count(mass_kg, m_a)
        results["anode_requirements"] = {
            "total_mass_kg": round(mass_kg, 3),
            "individual_mass_kg": m_a,
            "anode_count": count,
        }
        reason = (
            f"{count} x {m_a:g} kg anodes provide the {mass_kg:.0f} kg mean-current mass "
            "requirement; ABS GN Offshore 2018 route has no current-output check"
        )
    else:
        reason = (
            f"{mass_kg:.0f} kg anode mass required (no individual anode mass given, "
            "no count); ABS GN Offshore 2018 route has no current-output check"
        )
    _set_status(
        cfg, results, True, "mass", reason, {"mass": True, "current_output": None}
    )
    return cfg


def _run_legacy(cfg: dict[str, Any], key: str) -> dict[str, Any]:
    replacement = KEY_B401 if key == KEY_B401_LEGACY else KEY_F103
    warnings.warn(
        f"calculation_type {key!r} runs the legacy solver and is deprecated; "
        f"use {replacement!r} (digitalmodel.cathodic_protection engine adapter, #2210)",
        DeprecationWarning,
        stacklevel=3,
    )
    solver = _legacy_solver()
    if key == KEY_B401_LEGACY:
        solver.DNV_RP_B401_offshore_platform(cfg)
    else:
        solver.DNV_RP_F103_2010(cfg)
    # The legacy solvers derive no PASS/FAIL verdict; the status block carries
    # only the use status so the deliverable still states it.
    results = cfg.setdefault("results", {})
    status = results.setdefault("status", {})
    status["use_status"] = USE_STATUS_BY_KEY[key]
    return cfg


def _run_f103_anode_bank(cfg: dict[str, Any]) -> dict[str, Any]:
    """Map the terminal-bank YAML schema to the typed F103 design API."""
    inputs = _section(cfg, "inputs")
    design_data = dict(_section(inputs, "design_data"))
    design_data["banks"] = inputs.get("banks")
    model = AnodeBankDesignInput.model_validate(design_data)
    results = design_anode_bank_cp(model).model_dump(mode="json")
    results["status"]["use_status"] = USE_STATUS_ENGINEERING_VALIDATION
    cfg["results"] = results
    if results["status"]["result"] == STATUS_FAIL:
        logger.warning("F103 terminal-bank design FAIL: {}", results["status"]["reason"])
    return cfg


# ---------------------------------------------------------------------------
# Entry
# ---------------------------------------------------------------------------


def run_cathodic_protection(cfg: dict[str, Any]) -> dict[str, Any]:
    """Run the cathodic-protection calculation selected by ``inputs.calculation_type``.

    Parameters
    ----------
    cfg : dict
        Engine configuration with ``inputs.calculation_type`` and the
        route's input sections.

    Returns
    -------
    dict
        The same ``cfg`` with ``cfg["results"]`` (and, for the ABS ships
        route, ``cfg["cathodic_protection"]``) populated, always carrying a
        ``status`` block with ``use_status``; the new and ABS routes add the
        PASS/FAIL verdict (``result``, ``governing_case``, ``reason``,
        ``checks``), the ``*_legacy`` keys carry ``use_status`` only.

    Raises
    ------
    ValueError
        Unknown ``calculation_type``, invalid inputs, or ``DNV_RP_F103_2010``
        with a ``design_data.edition`` other than 2010.
    """
    inputs = _section(cfg, "inputs")
    key = inputs.get("calculation_type")
    if key == KEY_ECDA:
        from digitalmodel.cathodic_protection.ecda_workflow import run_ecda

        return run_ecda(cfg)
    if key == KEY_B401:
        return _run_b401(cfg)
    if key == KEY_F103:
        return _run_f103(cfg)
    if key == KEY_F103_ANODE_BANK:
        return _run_f103_anode_bank(cfg)
    if key == KEY_F103_2010:
        warnings.warn(
            f"calculation_type {KEY_F103_2010!r} is deprecated; it pins DNV-RP-F103 "
            f"edition {F103_2010_PINNED_EDITION!r}. Use {KEY_F103!r} with "
            f"inputs.design_data.edition (default {DEFAULT_F103_EDITION!r}).",
            DeprecationWarning,
            stacklevel=2,
        )
        return _run_f103(cfg, F103_2010_PINNED_EDITION)
    if key == KEY_ABS_SHIPS:
        return _run_abs_ships(cfg)
    if key == KEY_ABS_SHIPS_LEGACY:
        return _run_abs_ships_legacy(cfg)
    if key == KEY_ABS_OFFSHORE:
        return _run_abs_offshore(cfg)
    if key in (KEY_B401_LEGACY, KEY_F103_LEGACY):
        return _run_legacy(cfg, str(key))
    current = [k for k in CALCULATION_TYPES if k not in DEPRECATED_CALCULATION_TYPES]
    raise ValueError(
        f"inputs.calculation_type {key!r} is not implemented; accepted keys: "
        f"{current}; deprecated keys (still accepted): {list(DEPRECATED_CALCULATION_TYPES)}"
    )


__all__ = [
    "CALCULATION_TYPES",
    "DEPRECATED_CALCULATION_TYPES",
    "KEY_ABS_OFFSHORE",
    "KEY_ABS_SHIPS",
    "KEY_ABS_SHIPS_LEGACY",
    "KEY_B401",
    "KEY_B401_LEGACY",
    "F103_2010_PINNED_EDITION",
    "KEY_F103",
    "KEY_F103_ANODE_BANK",
    "KEY_ECDA",
    "KEY_F103_2010",
    "KEY_F103_LEGACY",
    "STATUS_FAIL",
    "STATUS_PASS",
    "USE_STATUS_BY_KEY",
    "USE_STATUS_CLIENT_EOR",
    "USE_STATUS_CITED_PENDING_REVIEW",
    "USE_STATUS_ENGINEERING_VALIDATION",
    "USE_STATUS_EXPERIMENTAL",
    "USE_STATUS_LEGACY_UNCITED",
    "run_cathodic_protection",
]
