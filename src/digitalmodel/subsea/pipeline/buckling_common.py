"""Common buckling calculation utilities for subsea pipelines."""

# Standard library imports
import math
from collections.abc import Mapping

# Third party imports
from assetutilities.common.visualization.visualization_templates_matplotlib import (
    VisualizationTemplates,
)
from scipy import interpolate

from digitalmodel.common import validate as _v

viz_templates = VisualizationTemplates()

# Factor from the stated unit to pressure times area (psi and inch give lbf).
_TENSION_FACTORS = {"lbf": 1.0, "kip": 1000.0}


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
    """Convert a finite signed submerged load to lbf/in.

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
    return _v.finite("submerged load", mass_in_water) * SUBMERGED_LOAD_BASES[basis]


def contact_load(cfg):
    """Normal load per length for unrestrained seabed contact, lbf/in."""
    weight = submerged_weight_per_length(cfg)
    if not math.isfinite(weight) or weight <= 0:
        raise ValueError("seabed friction requires positive submerged weight")
    return weight


def get_tension(cfg, key):
    """``pipeline.tension[key]`` in lbf, converted from ``pipeline.tension.unit``.

    Read a finite signed lay_tension, start or end from a mapping. An absent
    or null block and omitted forces default to zero. Units are lbf (default)
    or kip.
    """
    if not isinstance(key, str) or key not in ("lay_tension", "start", "end"):
        raise ValueError("unknown tension key")
    tension_cfg = cfg["pipeline"].get("tension")
    if tension_cfg is None:
        return 0.0
    if not isinstance(tension_cfg, Mapping):
        raise ValueError("pipeline.tension must be a mapping or null")
    unit = tension_cfg.get("unit", "lbf")
    if not isinstance(unit, str) or unit not in _TENSION_FACTORS:
        raise ValueError("pipeline.tension.unit must be lbf or kip")
    return _v.finite(key, tension_cfg.get(key, 0.0)) * _TENSION_FACTORS[unit]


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
        a missing basis is refused. Both breakout coefficients must be
        finite and nonnegative and the normal load must be positive.
        """
        normal = contact_load(cfg)
        soil = cfg["pipeline"]["soil"]
        friction = {}
        for direction in ("axial", "lateral"):
            key = f"{direction}_breakout_friction_coeff"
            coefficient = _v.non_negative(key, soil[key])
            friction[direction] = _v.non_negative(direction, normal * coefficient)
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

        ri = math.sqrt(Ai / math.pi)
        ro = math.sqrt((Ai + A) / math.pi)
        df["circumferential_stress"] = [
            (pi * ri - po * ro) / (ro - ri)
            for pi, po in zip(df["pressure_internal"], df["pressure_external"])
        ]
        return df

    def get_longitudinal_stress_fully_restrained(self, cfg, df):
        """Mean axial wall stress including radial pressure and residual tension."""
        self.get_longitudinal_force_fully_restrained(cfg, df)
        area = cfg["pipeline"]["pipe_properties"][0]["section"]["A"]
        stress = [force / area for force in df["true_wall_force_fully_restrained"]]
        df["longitudinal_stress_mid_zone"] = stress
        df["longitudinal_stress_fully_restrained"] = stress
        return df

    def get_longitudinal_force_fully_restrained(self, cfg, df):
        """Fully restrained effective axial force S0, compression negative.

        S0 = H - dp_i A_i (1 - 2 nu) - A_s E alpha dT

        DNV-RP-F110 (October 2007) Sec. 5.3.1 Eq. 7, and API RP 1111 (2009)
        Sec. 4.3.1.1 Eq. 7. H is the residual lay tension and dp_i the internal
        pressure less that at laying. Optional inputs in ``pipeline.tension``:
        ``lay_tension`` with its ``unit`` (kip, or the force unit of pressure
        times area when no unit is given) and ``internal_pressure_at_lay``. Both
        default to zero when omitted or when the entire block is null.

        Adds ``longitudinal_force_fully_restrained`` (S0) and
        ``true_wall_force_fully_restrained`` (stress times steel area).
        A single pipe is required. Its two areas and E must be positive.
        Pressures, differential temperature, lay tension, Poisson ratio
        and expansion coefficient are signed. All scalars and column
        entries must be finite reals.
        """
        pipe_properties = cfg["pipeline"]["pipe_properties"]
        if len(pipe_properties) != 1:
            raise ValueError("fully restrained force requires a single pipe")
        section = pipe_properties[0]["section"]
        material = pipe_properties[0]["material"]
        A = _v.positive("A", section["A"])
        Ai = _v.positive("Ai", section["Ai"])
        E = _v.positive("E", material["E"])
        alpha = _v.finite("ThermalExpansionCoefficient", material["ThermalExpansionCoefficient"])
        nu = _v.finite("Poissonsratio", material["Poissonsratio"])
        lay_tension = get_tension(cfg, "lay_tension")
        tension_cfg = cfg["pipeline"].get("tension") or {}
        pressure_at_lay = _v.finite("internal_pressure_at_lay", tension_cfg.get("internal_pressure_at_lay", 0))
        pi = _v.finite_values("pressure_internal", df.get("pressure_internal"))
        po = _v.finite_values("pressure_external", df.get("pressure_external"))
        temperature = _v.finite_values("differential_temperature", df.get("differential_temperature"))

        force = lay_tension - (pi - pressure_at_lay) * Ai * (1 - 2 * nu) - A * E * alpha * temperature
        df["longitudinal_force_fully_restrained"] = force

        # Recover wall force from effective force and the two pressure thrusts.
        df["true_wall_force_fully_restrained"] = force + pi * Ai - po * (Ai + A)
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
