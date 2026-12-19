import math
import os

from assetutilities.common.data import SaveData

# Reader imports
from digitalmodel.solvers.orcaflex.orcaflex_model_utilities import (
    OrcaflexModelUtilities,
)

save_data = SaveData()

# Accepted seawater density units and their factor to kg/m3.
_DENSITY_TO_KG_PER_M3 = {"kg/m3": 1.0, "te/m3": 1000.0}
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
        umbilical_template = omu.get_umbilical_LineType_template()
        umbilical_properties = umbilical_template["LineTypes"][
            umbilical_template["LineTypes"]["New"]
        ].copy()
        # Units (#4963): ID in m; mass in air and in water in kg/m;
        # seawater_density in kg/m3 unless ``seawater_density_unit`` says
        # te/m3.  The displaced mass per unit length (kg/m) divided by the
        # density (kg/m3) is the displaced area (m2) = pi/4 (OD^2 - ID^2).
        ID = line_type["ID"]
        density_unit = line_type.get("seawater_density_unit", "kg/m3")
        if density_unit not in _DENSITY_TO_KG_PER_M3:
            raise ValueError(
                f"seawater_density_unit {density_unit!r} is not supported; "
                f"use one of {sorted(_DENSITY_TO_KG_PER_M3)}"
            )
        rho_kg_m3 = line_type["seawater_density"] * _DENSITY_TO_KG_PER_M3[density_unit]
        displaced_mass_kg_m = line_type["mass"]["air"] - line_type["mass"]["water"]
        OD = round(
            ((displaced_mass_kg_m * 4) / (math.pi * rho_kg_m3) + ID**2) ** 0.5,
            4,
        )
        MassPerUnitLength = round(line_type["mass"]["air"] / 1000, 5)

        umbilical_properties["OD"] = OD
        umbilical_properties["ID"] = ID
        umbilical_properties["MassPerUnitLength"] = MassPerUnitLength
        umbilical_properties["EI"][0] = round(
            line_type["stiffness"]["bending"] / 1000, 3
        )
        umbilical_properties["EA"] = round(line_type["stiffness"]["axial"] / 1000, 3)
        umbilical_properties["GJ"] = round(line_type["stiffness"]["torsion"] / 1000, 3)
        umbilical_properties["NormalDragLiftDiameter"] = round(line_type["OD"], 3)
        umbilical_properties["AxialDragLiftDiameter"] = round(line_type["OD"], 3)

        return umbilical_properties

    def save_model(self, yaml_data, line_type, cfg):

        output_dir = line_type["output_dir"]
        if output_dir is None or not os.path.isdir(output_dir):
            output_dir = cfg.Analysis["analysis_root_folder"]

        filename = line_type["output_filename"]

        save_data.saveDataYaml(
            yaml_data, output_dir + "\\" + filename, default_flow_style=False
        )
