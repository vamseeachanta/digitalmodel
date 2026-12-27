# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Pressure loss calculations for subsea pipeline flow analysis."""

from typing import Any

# Third party imports
import sympy as sp
from sympy import init_printing

from digitalmodel.units import Q_

# from sympy import init_session


init_printing()

# init_session()
# Third party imports
from assetutilities.common.visualization.visualization_templates_matplotlib import (
    VisualizationTemplates,
)

# Reader imports
from digitalmodel.subsea.pipeline.buckling_common import CommonBucklingCaculations

viz_templates = VisualizationTemplates()
cbc = CommonBucklingCaculations()


class Pressureloss:
    """Calculate single-phase friction head using unrounded SI inputs."""

    def __init__(self) -> None:
        """Initialize the stateless pressure-loss calculator."""
        pass

    def run(self, cfg: dict[str, Any]) -> dict[str, Any]:
        """Return flow parameters without writing an unrelated equation plot."""
        pipe_data = self.get_pipe_data(cfg)
        fluid_properties = self.get_fluid_properties(cfg)
        flow_parameters = self.flow_parameters(cfg, pipe_data, fluid_properties)

        cfg["pressure_loss"] = {"flow_parameters": flow_parameters}
        return cfg

    def get_pipe_data(self, cfg: dict[str, Any]) -> dict[str, Any]:
        """Convert pipe dimensions to SI before computing velocity and head."""
        water_depth = cfg["pipe_data"]["water_depth"]
        acceleration = cfg["pipe_data"]["acceleration"]
        inner_diameter = cfg["pipe_data"]["Nominal_Id"]
        roughness = cfg["pipe_data"]["roughness"]

        w = sp.Symbol("w")
        w = water_depth

        a = sp.Symbol("a")
        a = acceleration

        i = sp.Symbol("i")
        i = inner_diameter

        r = sp.Symbol("r")
        r = roughness

        w_in_meters = Q_(w, 'ft').to('m').magnitude
        w_in_meters = float(w_in_meters)
        i_in_meters = Q_(i, 'inch').to('m').magnitude
        i_in_meters = float(i_in_meters)
        r_in_meters = r * 0.001

        internal_area = sp.pi / 4 * (i_in_meters) ** 2
        internal_area = float(internal_area)
        e_by_D = r_in_meters / i_in_meters
        e_by_D = float(e_by_D)

        pipe_data = {
            "acceleration": a,
            "depth_in_meters": w_in_meters,
            "inner_diameter": i_in_meters,
            "internal_area": internal_area,
            "roughness": r_in_meters,
            "e_by_D": e_by_D,
        }
        return pipe_data

    def get_fluid_properties(self, cfg: dict[str, Any]) -> dict[str, Any]:
        """Convert mud weight and viscosity to SI fluid properties."""
        density = cfg["pipe_data"]["mud_weight"]
        viscosity = cfg["pipe_data"]["viscosity"]
        d = sp.Symbol("d")
        d = density
        v = sp.Symbol("v")
        v = viscosity

        d = d * 119.8264
        v = v * 0.001

        fluid_properties = {"density": d, "viscosity": v}
        return fluid_properties

    def flow_parameters(
        self, cfg: dict[str, Any], pipe_data: dict[str, Any],
        fluid_properties: dict[str, Any],
    ) -> dict[str, Any]:
        """Return velocity, Reynolds number and energy heads in SI units."""
        flow_rate = cfg["pipe_data"]["flow_rate"]
        internal_area = pipe_data["internal_area"]
        density = fluid_properties["density"]
        inner_diameter = pipe_data["inner_diameter"]
        viscosity = fluid_properties["viscosity"]
        depth = pipe_data["depth_in_meters"]
        acceleration = pipe_data["acceleration"]

        fr, ia, de, id, v, dm, ac = sp.symbols("fr ia de id v dm ac")
        fr = flow_rate
        ia = internal_area
        de = density
        id = inner_diameter
        v = viscosity
        dm = depth
        ac = acceleration

        fr = fr * 0.1589873 / 60
        U = fr / ia
        # Darcy-Weisbach uses unrounded velocity, Reynolds number and factor.
        reynolds_number = U * de * id / v
        friction_factor_laminar = 64 / reynolds_number

        a = -1.8
        b = 6.9
        d = pipe_data["e_by_D"]
        e = 3.7
        f = 1.11

        expression_1 = sp.log((b / reynolds_number) + (d / e) ** f, 10)
        expression_2 = a * expression_1
        expression_3 = (1 / expression_2) ** 2

        simplified_expression = sp.simplify(expression_3)
        friction_factor_turbulent = float(simplified_expression.evalf())
        turbulent = reynolds_number > 3000
        factor = friction_factor_turbulent if turbulent else friction_factor_laminar
        kinetic_energy = U**2 / 2 / ac
        friction_loss = factor * dm / id * kinetic_energy
        potential_energy = dm
        total_energy = kinetic_energy + potential_energy + friction_loss
        total_energy = round(float(total_energy), 2)

        flow_parameters = {
            "flow_rate": round(fr, 3),
            "U": round(U, 2),
            "reynolds_number": round(reynolds_number, 2),
            "flow_regime": "turbulent" if turbulent else "laminar",
            "friction_loss": friction_loss,
            "friction_factor_laminar": round(friction_factor_laminar, 3),
            "friction_factor_turbulent": round(friction_factor_turbulent, 3),
            "kinetic_energy": round(kinetic_energy, 2),
            "potential_energy": round(potential_energy, 1),
            "total_energy": total_energy,
        }
        return flow_parameters
