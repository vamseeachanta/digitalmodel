import warnings
from digitalmodel.cathodic_protection.anode_sizing import (
    AnodeSizingInput,
    AnodeType,
    design_cp_system,
)
from digitalmodel.cathodic_protection.b401_tables import (
    AnodeEnvironment,
    AnodeMaterial,
    anode_capacity,
    design_driving_voltage,
)


def _v(x):
    return float(getattr(x, "value", x))


def run(a):
    ed = a["b401_edition"]
    cap = _v(anode_capacity(AnodeMaterial.ALUMINIUM, AnodeEnvironment.SEAWATER, ed))
    volt = _v(design_driving_voltage(AnodeMaterial.ALUMINIUM, ed))
    flush = a["anode_type"] == "flush_mount"
    inp = AnodeSizingInput(
        surface_area_m2=a["surface_area_m2"],
        coating_breakdown_factor=a["mean_coating_breakdown_factor"],
        current_density_mA_m2=a["mean_current_density_ma_m2"],
        initial_breakdown_factor=a["initial_coating_breakdown_factor"],
        final_breakdown_factor=a["final_coating_breakdown_factor"],
        initial_current_density_mA_m2=a["initial_current_density_ma_m2"],
        final_current_density_mA_m2=a["final_current_density_ma_m2"],
        design_life_years=a["design_life_years"],
        anode_type=AnodeType(a["anode_type"]),
        anode_length_m=a["anode_length_m"],
        # glue: Python requires a radius; flush-mount takes half the width
        anode_radius_m=a["anode_width_m"] / 2
        if flush
        else a["anode_equivalent_radius_m"],
        anode_width_m=a.get("anode_width_m"),
        anode_thickness_m=a.get("anode_thickness_m"),
        anode_net_mass_kg=a["anode_net_mass_kg"],
        resistivity_ohm_m=a["seawater_resistivity_ohm_m"],
        anode_capacity_Ah_kg=cap,
        utilization_factor=a["anode_utilisation_factor"],
        driving_voltage_V=volt,
    )
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        r = design_cp_system(inp, edition=ed)
    # glue: key renames only
    return {
        "number_of_anodes": r.number_of_anodes,
        "governing_case": r.governing_case,
        "number_of_anodes_by_case": {
            "mass": r.number_of_anodes_mass,
            "initial_current": r.number_of_anodes_initial,
            "final_current": r.number_of_anodes_final,
        },
        "required_total_net_anode_mass_kg": r.total_anode_mass_kg,
        "installed_net_anode_mass_kg": r.number_of_anodes * a["anode_net_mass_kg"],
        "current_demand_a": {
            "initial": r.initial_current_demand_A,
            "mean": r.current_demand_A,
            "final": r.final_current_demand_A,
        },
        "one_anode": {
            "initial_resistance_ohm": r.anode_resistance_ohm,
            "initial_current_output_a": r.anode_current_output_A,
            "final_resistance_ohm": r.final_anode_resistance_ohm,
            "final_current_output_a": r.final_anode_current_output_A,
        },
        "anode_capacity_ah_per_kg": cap,
        "design_driving_voltage_v": r.driving_voltage_V,
        "standard": r.standard,
    }
