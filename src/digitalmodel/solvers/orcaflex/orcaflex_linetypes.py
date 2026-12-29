import math
import os
from numbers import Real

from assetutilities.common.data import SaveData

# Reader imports
from digitalmodel.solvers.orcaflex.orcaflex_model_utilities import (
    OrcaflexModelUtilities,
)

save_data = SaveData()


def _finite(value):
    """True for a real finite number (a bool or text is not one)."""
    if isinstance(value, (bool, str)) or value is None:
        return False
    try:
        return math.isfinite(float(value))
    except (TypeError, ValueError):
        return False


omu = OrcaflexModelUtilities()


class OrcaflexLineTypes:
    def __init__(self):
        pass

    def get_umbilical_lines(self, cfg):
        for line_type in cfg["inputs"]:
            umbilical_properties = self.get_umbilical_properties(line_type, cfg)

        return cfg

    def get_umbilical_properties(self, line_type, cfg):
        umbilical_properties = self.assign_key_umbilical_properties(line_type)
        umbilical_properties_dict = {
            "LineTypes": {
                "New": line_type["name"],
                line_type["name"]: umbilical_properties,
            }
        }
        self.save_model(umbilical_properties_dict, line_type, cfg)

    def assign_key_umbilical_properties(self, line_type):
        """OrcaFlex line type (te, kN, m) from SI inputs.

        ``mass`` is in kg/m, ``seawater_density`` in kg/m3, ``ID`` and ``OD`` in m,
        bending and torsional stiffness in N.m2 and axial stiffness in N.
        ``template_file`` names the OrcaFlex YAML file with the starting line type.
        """
        # #4966: a NaN or negative stiffness was written to the line type as
        # given (round(nan) is nan), and a NaN inner diameter gave a NaN OD.
        for name in ("bending", "axial", "torsion"):
            value = line_type["stiffness"][name]
            if not _finite(value) or value <= 0:
                raise ValueError(f"{name} stiffness must be a finite positive number, got {value!r}")
        for name in ("ID", "OD"):
            value = line_type[name]
            if not _finite(value) or value < 0:
                raise ValueError(f"{name} must be a finite diameter >= 0 m, got {value!r}")
        outer_diameter = self.displaced_outer_diameter(line_type)
        umbilical_template = omu.get_umbilical_LineType_template(
            line_type.get("template_file")
        )
        umbilical_properties = umbilical_template["LineTypes"][
            umbilical_template["LineTypes"]["New"]
        ].copy()
        ID = line_type["ID"]
        MassPerUnitLength = line_type["mass"]["air"] / 1000

        umbilical_properties["OD"] = outer_diameter
        umbilical_properties["ID"] = ID
        umbilical_properties["MassPerUnitLength"] = MassPerUnitLength
        umbilical_properties["EI"][0] = line_type["stiffness"]["bending"] / 1000
        umbilical_properties["EA"] = line_type["stiffness"]["axial"] / 1000
        umbilical_properties["GJ"] = line_type["stiffness"]["torsion"] / 1000
        umbilical_properties["NormalDragLiftDiameter"] = round(line_type["OD"], 3)
        umbilical_properties["AxialDragLiftDiameter"] = round(line_type["OD"], 3)

        return umbilical_properties

    @staticmethod
    def displaced_outer_diameter(line_type):
        """Outside diameter (m) whose displaced volume gives the mass difference.

        OD = sqrt(4 (m_air - m_water) / (pi rho) + ID^2), masses in kg/m, rho in kg/m3.
        """
        density = line_type["seawater_density"]
        # Unit guard, not a design range: water is about 1000 kg/m3, 1 te/m3,
        # 62 lb/ft3 or 10 kN/m3, so this separates kg/m3 from the others.
        if not 900 <= density <= 1200:
            raise ValueError(
                f"seawater_density must be in kg/m3 (about 1025), got {density}"
            )
        air, water = line_type["mass"]["air"], line_type["mass"]["water"]
        if not all(isinstance(x, Real) and _finite(x) for x in (air, water)) or air <= 0:
            raise ValueError("Expected finite masses and positive mass in air (kg/m)")
        displaced_mass = air - water
        if not displaced_mass > 0:
            raise ValueError("mass in air must exceed mass in water (both kg/m)")
        return math.sqrt(displaced_mass * 4 / (math.pi * density) + line_type["ID"] ** 2)

    def save_model(self, yaml_data, line_type, cfg):

        output_dir = line_type["output_dir"]
        if output_dir is None or not os.path.isdir(output_dir):
            output_dir = cfg.Analysis["analysis_root_folder"]

        filename = line_type["output_filename"]

        save_data.saveDataYaml(
            yaml_data, os.path.join(output_dir, filename), default_flow_style=False
        )
