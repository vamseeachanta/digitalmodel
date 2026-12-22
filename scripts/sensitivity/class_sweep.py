"""Replay the class cases in docs/domains/sensitivity-map.yaml on Python 3.12.

Run from the repository root with src on PYTHONPATH. For the two cost tools
also include the worldenergydata core and cost source roots (see the map).
The default checks the recorded numbers. --write refreshes them and the date.
"""

import argparse
import math
import re
from datetime import date
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

import yaml

from digitalmodel.asset_integrity.dnv_rp_f101 import dnv_f101_single_defect
from digitalmodel.current_loads.codes import dnv_cd_steady
from digitalmodel.current_loads.loads import drag_per_metre, reynolds_number
from digitalmodel.geotechnical.pile_capacity import alpha_method_capacity
from digitalmodel.hydrodynamics.diffraction.long_wave_limits import wavenumber
from digitalmodel.hydrodynamics.sloshing import api650_convective_period
from digitalmodel.hydrostatics.fluid_column import seabed_pressure as pressure_at_depth
from digitalmodel.marine_operations.towing import TowEquipment, check_towing_gear
from digitalmodel.process_piping import b31_wall_thickness as b31
from digitalmodel.specialized.rigging.statics import calculate_two_leg_sling_forces
from digitalmodel.subsea.mooring_analysis.catenary import CatenaryAnalyzer
from digitalmodel.subsea.mooring_analysis.models import LineType, MooringLineProperties
from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import (
    submerged_weight_per_meter,
)
from digitalmodel.subsea.on_bottom_stability.simplified import hydrodynamic_loads
from digitalmodel.subsea.pipeline import pipeline_pressure as pipe
from digitalmodel.subsea.pipeline.api_rp_1111_installation import slay_bending_check
from digitalmodel.subsea.pipeline.pipeline_pressure_dnv import dnv_collapse_pressure
from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import (
    api_internal_pressure_check,
)
from digitalmodel.subsea.pipeline.thermal_expansion import free_thermal_expansion
from digitalmodel.tug.bollard_pull import WindPart, required_bollard_pull
from digitalmodel.tug.constants import GRAVITY_M_S2
from digitalmodel.tug.fendering import berthing_energy as fender_check
from digitalmodel.tug.towline import snapback_recoil_energy
from digitalmodel.wind_energy.costing import lcoe_fcr

MAP = Path(__file__).resolve().parents[2] / "docs/domains/sensitivity-map.yaml"
UNKNOWN = "not established"


def material(p):
    return pipe.PipeMaterial("example", p.smys_mpa, p.smts_mpa)


def pipe_burst(p):
    r = api_internal_pressure_check(
        p.net_internal_pressure_mpa,
        0,
        p.outside_diameter_m,
        p.wall_thickness_m,
        material(p),
        p.burst_design_factor,
        p.pressure_type,
    )
    return dict(burst_mpa=r["p_b"], utilisation=r["utilization"])


def pipe_pressure_containment_dnv(p):
    # The Python API reads these five factors from module constants. Limit the
    # multipliers to this single call and restore the originals on exit.
    c = p.code_values
    with patch.multiple(
        pipe,
        GAMMA_SC={p.safety_class: pipe.GAMMA_SC[p.safety_class] * c["gamma_sc"]},
        ALPHA_SPT_LOW=pipe.ALPHA_SPT_LOW * c["system_pressure_test_factor"],
        GAMMA_M=pipe.GAMMA_M * c["gamma_m"],
        GAMMA_INC=pipe.GAMMA_INC * c["gamma_inc"],
        ALPHA_U=pipe.ALPHA_U * c["alpha_u"],
    ):
        maop = pipe.dnv_maop(
            p.outside_diameter_m,
            p.wall_thickness_m,
            material(p),
            p.safety_class,
            t_fab_neg=p.fabrication_tolerance_pct,
            t_corr=p.corrosion_allowance_m,
            temp_derating=p.temperature_derating_mpa,
        )
    return dict(maop_mpa=maop, utilisation=p.design_pressure_mpa / maop)


def pipe_wall_thickness(p):
    def piping(block, constructor):
        fields = block.copy()
        return constructor(
            allowable_stress_pa=fields.pop("allowable_stress_mpa") * 1e6, **fields
        )

    case = b31.B31WallCase(
        pressure_pa=p.design_pressure_mpa * 1e6,
        outside_diameter_m=p.outside_diameter_mm / 1000,
        corrosion_allowance_m=p.corrosion_allowance_mm / 1000,
        mill_tolerance_fraction=p.mill_undertolerance_fraction,
        smys_pa=p.smys_mpa * 1e6,
        smts_pa=p.smts_mpa * 1e6,
        b31_1=piping(p.b31_1, b31.PowerPiping),
        b31_3=piping(p.b31_3, b31.ProcessPiping),
        b31_4=b31.LiquidPipeline(**p.b31_4),
        b31_8=b31.GasPipeline(**p.b31_8),
    )
    return {
        r.code.removeprefix("ASME ") + "_mm": r.nominal_thickness_m * 1000
        for r in b31.compare_b31_wall_thickness(case).results
    }


def pipe_collapse(p):
    geometry = p.outside_diameter_m, p.wall_thickness_m, p.smys_mpa
    capacity = pipe.api_collapse_pressure(
        *geometry, p.youngs_modulus_mpa, p.poisson_ratio
    )
    # The depth check uses default E and nu. Retain its fabrication factor
    # while using the perturbed resistance in the denominator.
    r = pipe.api_external_collapse_check(
        p.water_depth_m, *geometry, manufacturing=p.manufacturing
    )
    allowable = capacity * (r["p_allowable"] / r["p_c"])
    return dict(collapse_mpa=capacity, utilisation=r["p_water"] / allowable)


def ovality_collapse(p):
    # Only yield enters this root. Supply the minimum compatible tensile strength.
    mat = pipe.PipeMaterial("example", p.smys_mpa, p.smys_mpa)
    return dict(
        collapse_mpa=dnv_collapse_pressure(
            p.outside_diameter_m,
            p.wall_thickness_m,
            mat,
            p.ovality_fraction,
            p.youngs_modulus_mpa,
            p.poisson_ratio,
        )
    )


def propagating_buckle(p):
    limit = pipe.api_arrestor_limit(
        p.outside_diameter_m,
        p.wall_thickness_m,
        p.smys_mpa,
        p.seawater_density_kg_m3,
    )
    pressure = pipe.api_water_pressure(p.water_depth_m, p.seawater_density_kg_m3)
    resistance = pipe.api_propagating_buckle_pressure(
        p.outside_diameter_m, p.wall_thickness_m, p.smys_mpa
    )
    return dict(
        propagation_mpa=resistance,
        limit_mpa=limit["pressure"],
        head_over_limit=pressure / limit["pressure"],
    )


def pipe_bending_external_pressure(p):
    r = pipe.api_combined_loading_external_check(
        p.bending_strain_percent / 100,
        p.external_pressure_mpa,
        p.internal_pressure_mpa,
        p.outside_diameter_m,
        p.wall_thickness_m,
        p.smys_mpa,
        p.ovality_percent / 100,
        p.load_condition,
        p.manufacturing,
    )
    return dict(utilisation=r["utilization"])


def pipe_combined_loading(p):
    if p.load_condition != "operational":
        raise ValueError("This example uses the operational default")
    r = pipe.api_combined_loading_internal_check(
        p.internal_pressure_mpa,
        p.external_pressure_mpa,
        p.effective_tension_kn * 1000,
        0,
        p.outside_diameter_m,
        p.wall_thickness_m,
        material(p),
    )
    return dict(utilisation=r["utilization"])


def slay_strain(p):
    r = slay_bending_check(
        p.outside_diameter_m,
        p.sagbend_radius_m,
        p.overbend_radius_m,
        t=p.wall_thickness_m,
        SMYS=p.smys_mpa,
        sagbend_depth=p.sagbend_water_depth_m,
        overbend_depth=p.overbend_water_depth_m,
        ovality=p.ovality_percent / 100,
        manufacturing=p.manufacturing,
        strain_amplification=p.strain_amplification_factor,
        bending_safety_factor=p.bending_safety_factor,
    )
    return dict(
        sagbend_strain=r["sagbend_strain"],
        overbend_strain=r["overbend_strain"],
        sagbend_utilisation=r["sagbend_utilization"],
        overbend_utilisation=r["overbend_utilization"],
    )


def corrosion_capacity(p):
    r = dnv_f101_single_defect(
        p.outside_diameter_in,
        p.wall_thickness_in,
        p.defect_depth_in,
        p.defect_length_in,
        p.smts_psi,
        temperature_c=p.pipe_temperature_c,
        smts_derating_psi=p.smts_reduction_psi,
    )
    return dict(capacity_psi=r.capacity_pressure_psi)


def thermal_growth(p):
    return dict(
        growth_m=free_thermal_expansion(
            p.length_m,
            p.expansion_coefficient_per_c,
            p.temperature_change_c,
        )
    )


def submerged_pipe_weight(p):
    return dict(
        weight_n_per_m=submerged_weight_per_meter(
            p.outside_diameter_m,
            p.wall_thickness_m,
            p.steel_density_kg_m3,
            p.coating_density_kg_m3,
            p.coating_thickness_m,
            p.contents_density_kg_m3,
            p.water_density_kg_m3,
        )
    )


def morison_pipe_loads(p):
    r = hydrodynamic_loads(
        p.coated_diameter_m,
        p.water_velocity_m_s,
        p.water_acceleration_m_s2,
        p.water_density_kg_m3,
        p.cd,
        p.cm,
        p.cl,
    )
    return dict(
        drag_n_per_m=r.drag_n_per_m,
        inertia_n_per_m=r.inertia_n_per_m,
        horizontal_n_per_m=r.total_horizontal_n_per_m,
        lift_n_per_m=r.lift_n_per_m,
    )


def current_drag(p):
    speed, diameter, rho = p.current_speed_m_s, p.diameter_m, p.water_density_kg_m3
    return dict(
        supplied_n_per_m=drag_per_metre(speed, diameter, p.drag_coefficient, rho),
        roughness_n_per_m=drag_per_metre(
            speed, diameter, dnv_cd_steady(p.roughness_ratio), rho
        ),
        reynolds=reynolds_number(speed, diameter, p.kinematic_viscosity_m2_s),
    )


def seabed_pressure(p):
    return dict(
        pressure_pa=pressure_at_depth(
            p.density_kg_m3,
            p.height_m,
            p.surface_pressure_pa,
            p.gravity_m_s2,
        )
    )


def wave_number(p):
    return dict(
        k_per_m=wavenumber(math.tau / p.period_s, p.water_depth_m, p.gravity_m_s2)
    )


def tank_sloshing_period(p):
    return dict(period_s=api650_convective_period(p.tank_diameter_m, p.liquid_height_m))


def mooring_catenary(p):
    # Only length and submerged mass enter the inextensible solution.
    line = MooringLineProperties(
        LineType.CHAIN,
        p.length_m,
        diameter=80,
        mbl=5000,
        weight_water=p.submerged_weight_kg_per_m,
        ea=1e6,
    )
    r = CatenaryAnalyzer(p.height_m).solve_catenary(line, p.horizontal_tension_kn)
    return dict(
        fairlead_kn=r.fairlead_tension,
        grounded_m=r.grounded_length,
        suspended_m=r.arc_length,
        reach_m=r.horizontal_distance,
    )


def pile_axial_capacity_clay(p):
    if p.tip_condition != "open":
        raise ValueError("This example uses the open pile with known wall")
    r = alpha_method_capacity(
        p.outside_diameter_m,
        p.embedded_length_m,
        p.undrained_shear_strength_kpa,
        p.effective_overburden_kpa,
        p.bearing_capacity_factor,
        wall_thickness_m=p.wall_thickness_m,
    )
    return dict(capacity_kn=r.total_capacity_kn)


def berthing_energy(p):
    r = fender_check(**vars(p))
    return dict(energy_kj=r.berthing_energy_kj, utilisation=r.utilisation)


def bollard_pull_required(p):
    parts = [WindPart(**p.wind_parts)]
    r = required_bollard_pull(**(vars(p) | {"wind_parts": parts}))
    return dict(required_pull_t=r.required_bp_t)


def towline_load(p):
    newtons = 1000 * GRAVITY_M_S2
    gear = TowEquipment(
        p.continuous_bollard_pull_t * newtons,
        1,
        p.selected_mbl_t * newtons,
        bridle_leg_ulc_n=300 * newtons,
    )
    r = check_towing_gear(gear, benign_area=p.towing_area == "benign")
    return dict(
        required_mbl_t=r.required_mbl_n / newtons,
        utilisation=r.required_mbl_n / gear.towline_mbl_n,
    )


def snapback_energy(p):
    return dict(
        energy_kj=snapback_recoil_energy(
            p.line_load_t,
            p.line_length_m,
            p.line_mbl_t,
            p.elongation_at_break_percent / 100,
        )
    )


def sling_tension(p):
    r = calculate_two_leg_sling_forces(p.load_kn, p.angle_from_vertical_deg)
    return dict(tension_kn=r.tension_per_leg)


def wind_lcoe(p):
    return dict(
        lcoe_index=lcoe_fcr(
            p.capex_usd_per_kw,
            p.opex_usd_per_kw_yr,
            p.net_energy_mwh_per_mw_yr,
            p.fixed_charge_rate_percent / 100,
        )
    )


def cost_escalation_factor(p):
    from worldenergydata.cost import escalation_mcp

    try:
        r = escalation_mcp.mcp_tool(vars(p))
    except escalation_mcp.McpInputError as exc:
        if exc.field not in ("base_year", "target_year"):
            raise
        return dict(factor=None, converted_index=None)
    return dict(factor=r["factor"], converted_index=r["amount_usd"])


def cost_scope_crosscheck(p):
    from worldenergydata.cost import scope_crosscheck_mcp

    payload = vars(p).copy()
    payload["quotes"] = {k: dict(v, currency="USD") for k, v in p.quotes.items()}
    try:
        r = scope_crosscheck_mcp.mcp_tool(payload)
    except scope_crosscheck_mcp.ScopeInputError as exc:
        if not exc.field.endswith(".money_year"):
            raise
        return None  # Both shifted years are outside the public series.
    ratios = {}
    for row in r["elements"]:
        key = row["element"]
        position = row["quote"].get("position")
        ratios[key + "_unit"] = (
            position["unit_value"] / row["range"]["high"] if position else None
        )
        if not position and "value_usd_mm_2026" in row["quote"]:
            # The converted amount is available even when the rate range is missing.
            ratios[key + "_converted"] = row["quote"]["value_usd_mm_2026"]
    for row in r["quantity_checks"]:
        if row["position"]:
            ratios[row["quantity"] + "_quantity"] = row["value"] / row["range"]["high"]
    return ratios


CALCULATIONS = {
    fn.__name__: fn
    for fn in (
        pipe_burst,
        pipe_pressure_containment_dnv,
        pipe_wall_thickness,
        pipe_collapse,
        ovality_collapse,
        propagating_buckle,
        pipe_bending_external_pressure,
        pipe_combined_loading,
        slay_strain,
        corrosion_capacity,
        thermal_growth,
        submerged_pipe_weight,
        morison_pipe_loads,
        current_drag,
        seabed_pressure,
        wave_number,
        tank_sloshing_period,
        mooring_catenary,
        pile_axial_capacity_clay,
        berthing_energy,
        bollard_pull_required,
        towline_load,
        snapback_energy,
        sling_tension,
        cost_escalation_factor,
        cost_scope_crosscheck,
        wind_lcoe,
    )
}


def variations(case):
    """Yield two independent cases per numeric leaf. Preserve exact integer steps."""
    for name, value in case.items():
        if isinstance(value, dict):
            for field, pair in variations(value):
                yield f"{name}.{field}", [case | {name: point} for point in pair]
        elif isinstance(value, (int, float)):
            if not math.isfinite(value) or value == 0:
                raise ValueError(f"{name} needs a finite, nonzero baseline")
            step = (
                value // 10
                if isinstance(value, int) and value % 10 == 0
                else value / 10
            )
            yield name, [case | {name: value - step}, case | {name: value + step}]


def percent(value, base):
    if value is None or base is None or base == 0:
        return UNKNOWN
    if not math.isfinite(value) or not math.isfinite(base):
        raise ValueError("Non-finite measurement")
    return round(100 * (float(value) / float(base) - 1), 6) or 0.0


def scope_metrics(field, base):
    """Select the relevant comparisons without mixing unrelated elements."""
    group, key, *_ = field.split(".")
    if group == "quotes":
        return [k for k in (key + "_unit", key + "_converted") if k in base]
    metrics = [key + "_quantity"] if key + "_quantity" in base else []
    unit = ("project_capex" if key == "wells" else key) + "_unit"
    if unit in base:
        metrics.append(unit)
    return metrics


def measure(name, case):
    calculate = CALCULATIONS[name]
    base = calculate(SimpleNamespace(**case))
    changes = {}
    for field, points in variations(case):
        samples = [calculate(SimpleNamespace(**point)) for point in points]
        metrics = (
            scope_metrics(field, base) if name == "cost_scope_crosscheck" else base
        )
        changes[field] = {
            key: [
                percent(sample[key] if sample is not None else None, base[key])
                for sample in samples
            ]
            for key in metrics
        }
    # Keep the public cost comparison relative to its own baseline.
    baseline = {}
    for key, value in base.items():
        if value is None:
            baseline[key] = UNKNOWN
        elif name == "cost_scope_crosscheck":
            baseline[key] = 1
        else:
            baseline[key] = round(float(value), 3 if key.endswith("_mm") else 9)
    return {"baseline": baseline, "change_pct": changes}


def inline(values):
    if all(key.endswith("_mm") for key in values) and all(
        isinstance(v, float) for v in values.values()
    ):
        return "{" + ", ".join(f"{key}: {v:.3f}" for key, v in values.items()) + "}"
    return yaml.safe_dump(
        values, default_flow_style=True, sort_keys=False, width=1000
    ).strip()


def render(text, *, digitalmodel_only=False):
    """Replace only the generated results, preserving the rest of the map verbatim."""
    tools = yaml.safe_load(text)["tools"]
    names = {name for name, t in tools.items() if t["sensitivity"] == "class"}
    if names != CALCULATIONS.keys():
        raise ValueError(f"Unmatched class calculations: {names ^ CALCULATIONS.keys()}")
    for name, tool in tools.items():
        if name not in names:
            continue
        if digitalmodel_only and tool["functions"][0].startswith("worldenergydata."):
            continue
        case = tool["two_point"]["case"]
        if set(case) != set(tool["inputs"]):
            raise ValueError(f"{name}: case and mapped inputs differ")
        for key, fields in tool.get("subfields", {}).items():
            if set(case[key]) != set(tool.get("code_fields", fields)):
                raise ValueError(f"{name}: incomplete {key} inputs")
        results = measure(name, case)
        block = (
            "      baseline: " + inline(results["baseline"]) + "\n      change_pct:\n"
        )
        for field, values in results["change_pct"].items():
            block += f"        {field}: {inline(values)}\n"
        # Bound the edit to these two generated keys inside this tool.
        start = text.index(f"\n  {name}:\n")
        end = text.index("\n\n", start + 1)
        section, count = re.subn(
            r"(?m)^      baseline: .*\n      change_pct:.*\n(?:        [\w.]+: .*\n)*",
            block,
            text[start : end + 1],
        )
        if count != 1:
            raise ValueError(f"{name}: expected one results block")
        text = text[:start] + section + text[end + 1 :]
    return text


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument(
        "--digitalmodel-only", action="store_true", help="check the 25 local cases"
    )
    mode.add_argument("--write", action="store_true", help="refresh the map in place")
    args = parser.parse_args()
    text = MAP.read_text(encoding="utf-8")
    updated = render(text, digitalmodel_only=args.digitalmodel_only)
    if args.write:
        updated = re.sub(
            r"(?m)^  run_date: .+$", f"  run_date: '{date.today()}'", updated
        )
        MAP.write_text(updated, encoding="utf-8")
    elif updated != text:
        raise SystemExit(
            "Class results differ. Review the inputs and rerun with --write."
        )
    scope = "digitalmodel" if args.digitalmodel_only else "All"
    print(f"{scope} class sweeps {'recorded' if args.write else 'reproduced'}")


if __name__ == "__main__":
    main()
