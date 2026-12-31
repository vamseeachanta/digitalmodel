"""Engine-adapter implementation for B401 designs with named anode families."""

from __future__ import annotations

from collections.abc import Mapping
from typing import Any

from digitalmodel.cathodic_protection._edition import (
    DEFAULT_EDITION,
    Edition,
    normalize_edition,
    standard_for_edition,
)
from digitalmodel.cathodic_protection.anode_sizing import AnodeType
from digitalmodel.cathodic_protection.b401_anode_families import (
    AnodeFamily,
    FamilyDemand,
    design_anode_family,
    overall_family_status,
)
from digitalmodel.cathodic_protection.b401_tables import (
    AnodeEnvironment,
    AnodeMaterial,
    edition_provenance,
)
from digitalmodel.common.limits import display_round
from digitalmodel.common.validate import positive

_MATERIAL = {
    "aluminium": AnodeMaterial.ALUMINIUM,
    "aluminum": AnodeMaterial.ALUMINIUM,
    "al-based": AnodeMaterial.ALUMINIUM,
    "zinc": AnodeMaterial.ZINC,
    "zn-based": AnodeMaterial.ZINC,
}
_ENVIRONMENT = {
    "seawater": AnodeEnvironment.SEAWATER,
    "sediment": AnodeEnvironment.SEDIMENT,
    "sediments": AnodeEnvironment.SEDIMENT,
    "buried": AnodeEnvironment.SEDIMENT,
}
_ANODE_TYPE = {
    "stand_off": AnodeType.STAND_OFF,
    "flush_mounted": AnodeType.FLUSH_MOUNT,
    "flush_mount": AnodeType.FLUSH_MOUNT,
    "bracelet": AnodeType.BRACELET,
}


def _token(table: Mapping[str, Any], value: Any, label: str) -> Any:
    token = str(value).strip().lower()
    if token not in table:
        raise ValueError(f"unknown {label} {value!r}; accepted: {sorted(table)}")
    return table[token]


def _family(raw: Mapping[str, Any], edition: Edition) -> AnodeFamily:
    from digitalmodel.cathodic_protection.engine_adapter import _b401_stand_off_factor

    type_name = str(raw.get("type", "stand_off"))
    anode_type = _token(_ANODE_TYPE, type_name, "anode family type")
    fields = {
        "name": raw.get("name"),
        "material": _token(_MATERIAL, raw.get("material", "aluminium"), "material"),
        "environment": _token(
            _ENVIRONMENT, raw.get("environment", "seawater"), "environment"
        ),
        "anode_type": anode_type,
        "resistance_factor": _b401_stand_off_factor(raw, anode_type, edition) or 1.0,
        "individual_mass_kg": raw.get("individual_anode_mass_kg"),
        "length_m": raw.get("length_m"),
        "electrolyte_resistivity_ohm_m": raw.get("electrolyte_resistivity_ohm_m"),
        "installed_count": raw.get("count"),
        "anode_surface_temperature_c": raw.get("anode_surface_temperature_C", 30.0),
    }
    aliases = {
        "utilization_factor": "utilization_factor",
        "density_kg_m3": "density_kg_m3",
        "radius_m": "radius_m",
        "width_m": "width_m",
        "thickness_m": "thickness_m",
        "exposed_area_m2": "exposed_area_m2",
        "final_length_m": "final_length_m",
        "final_width_m": "final_width_m",
        "final_thickness_m": "final_thickness_m",
        "final_exposed_area_m2": "final_exposed_area_m2",
    }
    fields.update(
        {dest: raw[src] for src, dest in aliases.items() if raw.get(src) is not None}
    )
    return AnodeFamily.model_validate(fields)


def _families(raw: Any, edition: Edition) -> dict[str, AnodeFamily]:
    if not isinstance(raw, list) or not raw:
        raise ValueError("inputs.anode_families must be a non-empty list")
    families = [_family(item, edition) for item in raw]
    names = [family.name for family in families]
    if len(names) != len(set(names)):
        raise ValueError("duplicate anode family name")
    return {family.name: family for family in families}


def _family_demands(
    demand: Mapping[str, Mapping[str, Any]],
    families: Mapping[str, Any],
    connected_by_family: Mapping[str, float],
) -> dict[str, FamilyDemand]:
    totals = {
        name: dict.fromkeys(("initial", "mean", "final"), connected_by_family.get(name, 0.0))
        for name in families
    }
    referenced = set(connected_by_family)
    for zone_name, row in demand.items():
        name = row["anode_family"]
        active = any(row[f"I_{case}_A"] > 0.0 for case in ("initial", "mean", "final"))
        if not active:
            if name is not None:
                raise ValueError(f"zero-demand zone {zone_name!r} cannot name an anode family")
            continue
        if name not in families:
            raise ValueError(f"missing anode family {name!r} for zone {zone_name!r}")
        referenced.add(name)
        for case in totals[name]:
            totals[name][case] += row[f"I_{case}_A"]
    unused = set(families) - referenced
    if unused:
        raise ValueError(f"unreferenced anode families: {sorted(unused)}")
    return {
        name: FamilyDemand.model_validate(values) for name, values in totals.items()
    }


def _result_payload(
    edition: Edition,
    design_life: float,
    areas: dict[str, float],
    breakdown: dict[str, Any],
    densities: dict[str, Any],
    demand: dict[str, Any],
    families: dict[str, dict[str, Any]],
    citations: list[str],
    status: dict[str, Any],
) -> dict[str, Any]:
    return {
        "standard": standard_for_edition(edition),
        "edition": edition,
        "provenance": edition_provenance(edition),
        "design_life_years": design_life,
        "surface_areas_m2": areas,
        "coating_breakdown": breakdown,
        "current_densities_A_m2": densities,
        "current_demand_A": demand,
        "anode_families": families,
        "anode_requirements": {
            "total_mass_kg": sum(row["required_mass_kg"] for row in families.values()),
            "recommended_anode_count": sum(
                row["recommended_anode_count"] for row in families.values()
            ),
        },
        "current_output_verification": {"families": families, **status},
        "citations": sorted(set(citations)),
        "status": status,
    }


def finish_b401_assessment(
    cfg: dict[str, Any], results: dict[str, Any]
) -> dict[str, Any]:
    """Record the governing family or phase verdict through the engine."""
    from digitalmodel.cathodic_protection.engine_adapter import _set_status

    status = results["status"]
    governing = status["governing_case"]
    family = status["governing_family"]
    if governing in status["checks"].get(family, {}):
        governing = f"{family}:{governing}"
    _set_status(
        cfg,
        results,
        status["result"] == "PASS",
        governing,
        status["reason"],
        status["checks"],
    )
    result_status = results["status"]
    if not isinstance(result_status, dict):
        raise TypeError(
            "results['status'] must be a dict, got " + type(result_status).__name__
        )
    result_status.update(
        governing_family=status["governing_family"],
        governing_case=status["governing_case"],
        governing_ratio=status["governing_ratio"],
    )
    cfg["results"] = results
    return cfg


def _ratio_text(ratio: float) -> str:
    """Adequacy ratio to 0.001; above unity it never reads "1.000" (#5438)."""
    places = 3
    shown = display_round(ratio, places, 1.0)
    while places < 12 and round(ratio, places) != shown:
        places += 1
    return f"{shown:.{places}f}"


def b401_family_results(inputs: Mapping[str, Any]) -> dict[str, Any]:
    """Calculate the family assessment for a standalone or phased design."""
    from digitalmodel.cathodic_protection.engine_adapter import (
        _b401_zone_rows,
        _b401_zones,
        _connected_allowances,
    )

    design_data = inputs.get("design_data", {})
    environment = inputs.get("environment", {})
    edition = normalize_edition(str(design_data.get("edition", DEFAULT_EDITION)))
    design_life = positive("design_life", design_data.get("design_life", 25.0))
    temp_c = float(environment.get("seawater_temperature_C", 10.0))
    families = _families(inputs.get("anode_families"), edition)
    structure = inputs.get("structure", {})
    zones = _b401_zones(structure)
    connected, connected_by_family, input_sources = _connected_allowances(structure, families)
    areas: dict[str, float] = {}
    breakdown: dict[str, Any] = {}
    densities: dict[str, Any] = {}
    demand: dict[str, Any] = {}
    citations: list[str] = []
    for zone, fc, dens, row in _b401_zone_rows(
        structure, zones, design_life, temp_c, edition, citations, input_sources
    ):
        name = zone.zone_name
        areas[name] = zone.design_area_m2
        breakdown[name] = fc
        densities[name] = dens
        demand[name] = {**row, "area_basis": zone.area_basis, "anode_family": zone.anode_family}
    assigned = _family_demands(demand, families, connected_by_family)
    family_results = {
        name: design_anode_family(family, assigned[name], design_life, edition)
        for name, family in families.items()
    }
    status = overall_family_status(family_results)
    status["use_status"] = "client-use-with-eor-check"
    status["reason"] = (
        f"{status['governing_family']}:{status['governing_case']} governs at "
        f"adequacy ratio {_ratio_text(status['governing_ratio'])}"
    )
    for row in family_results.values():
        citations.extend(row["citations"])
    for case in ("initial", "mean", "final"):
        demand[f"total_{case}_A"] = sum(getattr(load, case) for load in assigned.values())
    areas["total_m2"] = sum(areas.values())
    results = _result_payload(
        edition,
        design_life,
        areas,
        breakdown,
        densities,
        demand,
        family_results,
        citations,
        status,
    )
    if input_sources:
        results["input_sources"] = input_sources
    if any("current_A_each" in record for record in input_sources):
        results["connected_current_allowance_A"] = connected
    return results


def run_b401_families(cfg: dict[str, Any]) -> dict[str, Any]:
    """Run the B401 route with independently sized named anode families."""
    return finish_b401_assessment(cfg, b401_family_results(cfg["inputs"]))


__all__ = ["run_b401_families"]
