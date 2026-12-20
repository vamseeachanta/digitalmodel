"""Common buckling calculation utilities for subsea pipelines."""

# Standard library imports

# Third party imports
from assetutilities.common.visualization.visualization_templates_matplotlib import (
    VisualizationTemplates,
)
from scipy import interpolate

viz_templates = VisualizationTemplates()

# Factor from the stated unit to pressure times area (psi and inch give lbf).
_TENSION_FACTORS = {None: 1.0, "lbf": 1.0, "kip": 1000.0}


G_STANDARD = 9.80665  # m/s2
N_PER_M_PER_LBF_PER_IN = 4.4482216152605 / 0.0254  # 1 lbf/in in N/m

# How pipeline.system_properties mass in water is to be read as the normal force
# per length (PRO-139, #5467). The buckling calculations work in lbf/in.
# pipe_properties gives mass from lb/in^3 densities and in^2 areas, i.e. lb/in,
# which equals lbf/in at standard gravity; an SI caller gives kg/m, which is
# multiplied by g and converted to lbf/in. The caller states which one it is.
SUBMERGED_LOAD_BASES = {
    "weight_per_length": 1.0,  # already lbf/in
    "mass_kg_per_m": G_STANDARD / N_PER_M_PER_LBF_PER_IN,  # kg/m -> N/m -> lbf/in
}


def submerged_weight_per_length(cfg):
    """Submerged weight per length in lbf/in from ``system_properties`` mass in water.

    ``pipeline.soil.submerged_load_basis`` must say whether the entry is a weight
    per length in lbf/in (``weight_per_length``; lb/in from lb/in^3 densities) or
    a mass in kg/m (``mass_kg_per_m``, multiplied by g and converted to lbf/in,
    the unit of every consumer). A missing or other value is refused: the
    friction normal force is not guessed.
    """
    basis = (cfg["pipeline"].get("soil") or {}).get("submerged_load_basis")
    if basis not in SUBMERGED_LOAD_BASES:
        raise ValueError(
            "pipeline.soil.submerged_load_basis must be 'weight_per_length' (the mass in "
            "water entry is lbf/in, e.g. lb/in from lb/in^3 densities at standard "
            "gravity) or 'mass_kg_per_m' (a mass in kg/m, multiplied by "
            f"g = {G_STANDARD} m/s2 and converted to lbf/in); got {basis!r}"
        )
    mass_in_water = cfg["pipeline"]["system_properties"]["mass"]["water"]["with_internal_fluid"]
    return mass_in_water * SUBMERGED_LOAD_BASES[basis]


def get_tension(cfg, key):
    """``pipeline.tension[key]`` in lbf, converted from ``pipeline.tension.unit``.

    ``key`` is ``lay_tension``, ``start`` or ``end``. A missing value is zero. A
    value without a unit is taken in the force unit of pressure times area.
    """
    tension_cfg = cfg["pipeline"].get("tension") or {}
    unit = tension_cfg.get("unit")
    if unit not in _TENSION_FACTORS:
        raise ValueError(
            f"pipeline.tension.unit {unit!r} is not supported; use one of "
            f"{[item for item in _TENSION_FACTORS if item]}"
        )
    return (tension_cfg.get(key) or 0.0) * _TENSION_FACTORS[unit]


class CommonBucklingCaculations:
    def __init__(self):
        pass

    def run(self, cfg):
        friction_force = self.get_friction_force(cfg)
        cfg["pipeline"]["friction_force"] = friction_force
        lateral_buckling_df = self.get_lateral_buckling(cfg)

        self.save_results(cfg, lateral_buckling_df)

    def get_friction_force(self, cfg):
        """Coulomb friction per length, mu x submerged weight per length (no standard stated).

        Basis: the normal force is system_properties mass in water read on the basis
        the caller states in pipeline.soil.submerged_load_basis (PRO-139, #5467);
        a missing basis is refused.
        """
        pipe_properties = cfg["pipeline"]["pipe_properties"]
        mass_in_water = submerged_weight_per_length(cfg)
        friction_cfg = cfg["pipeline"]["soil"]

        axial_friction_force = (
            mass_in_water * friction_cfg["axial_breakout_friction_coeff"]
        )
        lateral_friction_force = (
            mass_in_water * friction_cfg["lateral_breakout_friction_coeff"]
        )

        friction = {"axial": axial_friction_force, "lateral": lateral_friction_force}

        return friction

    def get_mesh(self, length):
        no_of_elements = 100
        element_array = list(range(0, no_of_elements + 1))
        length_factor_array = [item / no_of_elements for item in element_array]
        length_array = [item * length for item in length_factor_array]

        mesh = {
            "element": element_array,
            "length_factor": length_factor_array,
            "length": length_array,
        }

        return mesh

    def get_internal_pressure(self, cfg, df):
        internal_fluid_cfg = cfg["pipeline"]["crossection"][0]["internal_fluid"]
        pressure_cfg = internal_fluid_cfg["pressure"]
        reference_pressure = pressure_cfg["pressure"]

        water_depth_array = list(df["water_depth"])
        density = internal_fluid_cfg["density"]
        fluid_column = [
            (pressure_cfg["top_side_elevation"] + item) * 12
            for item in water_depth_array
        ]
        pressure_internal = [
            reference_pressure + density * item for item in fluid_column
        ]

        df["pressure_internal"] = pressure_internal

        return df

    def get_external_pressure(self, cfg, df):

        water_depth_array = list(df["water_depth"])
        density = cfg["pipeline"]["crossection"][0]["external_fluid"]["density"]

        fluid_column = [item * 12 for item in water_depth_array]
        pressure_external = [density * item for item in fluid_column]

        df["pressure_external"] = pressure_external

        return df

    def assign_mesh(self, df, length):
        mesh = self.get_mesh(length)
        df["element"] = mesh["element"]
        df["length_factor"] = mesh["length_factor"]
        df["length"] = mesh["length"]

        return df

    def get_differential_temp(self, cfg, df):
        temperature_cfg = cfg["pipeline"]["crossection"][0]["temperature"]

        x_values = temperature_cfg["length_factor"]
        y_values = temperature_cfg["temperature"]

        f = interpolate.interp1d(x_values, y_values)
        length_factor_array = list(df["length_factor"])
        differential_temperature_array = [
            round(float(f(item)), 3) for item in length_factor_array
        ]
        df["differential_temperature"] = differential_temperature_array

        return df

    def get_circumferential_stress(self, cfg, df):

        pipe_properties = cfg["pipeline"]["pipe_properties"]
        A = pipe_properties[0]["section"]["A"]
        Ai = pipe_properties[0]["section"]["Ai"]

        pressure_internal = list(df["pressure_internal"])
        pressure_external = list(df["pressure_external"])
        zipped_items = list(zip(pressure_internal, pressure_external))
        circumferential_stress_array = [
            2 * (item[0] - item[1]) * Ai / A for item in zipped_items
        ]
        df["circumferential_stress"] = circumferential_stress_array

        return df

    def get_longitudinal_stress_fully_restrained(self, cfg, df):
        """True pipe wall stress at full restraint, nu * hoop - E * alpha * dT.

        This stress times the steel area is the true wall force N, not the
        effective force that drives global buckling. See
        ``get_longitudinal_force_fully_restrained``.
        """
        pipe_properties = cfg["pipeline"]["pipe_properties"]

        E = pipe_properties[0]["material"]["E"]
        ThermalExpansionCoefficient = pipe_properties[0]["material"][
            "ThermalExpansionCoefficient"
        ]
        Poissonsratio = pipe_properties[0]["material"]["Poissonsratio"]

        differential_temperature = df["differential_temperature"]
        circumferential_stress_array = df["circumferential_stress"]

        zipped_array = list(zip(circumferential_stress_array, differential_temperature))
        longitudinal_stress_fully_restrained = [
            item[0] * Poissonsratio - E * ThermalExpansionCoefficient * item[1]
            for item in zipped_array
        ]
        df["longitudinal_stress_mid_zone"] = longitudinal_stress_fully_restrained
        df[
            "longitudinal_stress_fully_restrained"
        ] = longitudinal_stress_fully_restrained

        return df

    def get_longitudinal_force_fully_restrained(self, cfg, df):
        """Fully restrained effective axial force S0, compression negative.

        S0 = H - dp_i A_i (1 - 2 nu) - A_s E alpha dT

        DNV-RP-F110 (October 2007) Sec. 5.3.1 Eq. 7, and API RP 1111 (2009)
        Sec. 4.3.1.1 Eq. 7. H is the residual lay tension and dp_i the internal
        pressure less that at laying. Optional inputs in ``pipeline.tension``:
        ``lay_tension`` with its ``unit`` (kip, or the force unit of pressure
        times area when no unit is given) and ``internal_pressure_at_lay``. Both
        default to zero, which gives the larger compression; F110 notes that
        the internal pressure during installation is normally zero.

        Adds ``longitudinal_force_fully_restrained`` (S0) and
        ``true_wall_force_fully_restrained`` (stress times steel area).
        """
        pipe_properties = cfg["pipeline"]["pipe_properties"]
        section = pipe_properties[0]["section"]
        material = pipe_properties[0]["material"]
        A = section["A"]
        tension_cfg = cfg["pipeline"].get("tension") or {}
        lay_tension = get_tension(cfg, "lay_tension")
        pressure_at_lay = tension_cfg.get("internal_pressure_at_lay") or 0.0

        longitudinal_stress_fully_restrained = df[
            "longitudinal_stress_fully_restrained"
        ]
        df["true_wall_force_fully_restrained"] = [
            item * A for item in longitudinal_stress_fully_restrained
        ]
        df["longitudinal_force_fully_restrained"] = [
            lay_tension
            - (pressure - pressure_at_lay) * section["Ai"] * (1 - 2 * material["Poissonsratio"])
            - A * material["E"] * material["ThermalExpansionCoefficient"] * temperature
            for pressure, temperature in zip(
                df["pressure_internal"], df["differential_temperature"]
            )
        ]

        return df

    def get_water_depth(self, cfg, df):
        water_depth_cfg = cfg["pipeline"]["water_depth"]

        x_values = water_depth_cfg["length_factor"]
        y_values = water_depth_cfg["depth"]

        f = interpolate.interp1d(x_values, y_values)
        length_factor_array = df["length_factor"]
        water_depth_array = [round(float(f(item)), 3) for item in length_factor_array]
        df["water_depth"] = water_depth_array

        return df
