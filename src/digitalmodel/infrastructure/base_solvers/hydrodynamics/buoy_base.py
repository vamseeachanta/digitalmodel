"""Shared workflow of the DNV-RP-H103 circular and rectangular 6D buoy classes.

The methods below were byte-identical in
``code_dnvrph103_hydrodynamics_circular.py`` and
``code_dnvrph103_hydrodynamics_rectangular.py`` (issue #23). Each shape class
inherits them and keeps its own dimensions, coefficients and inertia:
``update_6d_buoy``, ``get_x_dimensions``, ``get_y_dimensions``,
``get_z_dimensions``, ``get_translational_{x,y,z}_ca``,
``get_translational_{x,y,z}_cd``, ``get_translational_ca``,
``get_translational_cd``, ``get_shape_coordinates``,
``get_mass_moment_of_inertia``, ``get_hydrodynamic_intertia``,
``get_area_moment_of_inertia_by_type`` and ``get_added_inertia_coefficient``.
No value is calculated differently from before the move.
"""

import os
import math
import numpy as np

from assetutilities.common.data import SaveData

from digitalmodel.infrastructure.base_solvers.hydrodynamics.buoy_export import (
    update_mass_inertia_buoy_data,
    update_rotational_buoy_data,
    update_translational_coefficients,
)
from digitalmodel.solvers.orcaflex.orcaflex_model_utilities import (
    OrcaflexModelUtilities,
)

save_data = SaveData()
omu = OrcaflexModelUtilities()


class DNVRPH103BuoyBase:
    def __init__(self):
        pass

    def get_orcaflex_6dbuoy(self, cfg):
        properties = self.get_properties(cfg)
        cfg.update({"code_dnvrph103": {"properties": properties}})
        self.save_6d_buoy_models(properties)

        return self.cfg

    def get_properties(self, cfg):
        self.cfg = cfg
        translational_properties = self.get_translational_properties()
        I = self.get_mass_moment_of_inertia()
        rotational_properties = self.get_rotational_properties(translational_properties)
        shape_coordinates = self.get_shape_coordinates()

        properties = {
            "translational": translational_properties,
            "rotational": rotational_properties,
            "I": I,
            "shape_coordinates": shape_coordinates,
        }

        return properties

    def save_6d_buoy_models(self, properties):
        zone = "splash"
        if zone in self.cfg.zones:
            self.save_6d_buoy_by_zone(properties, zone)
        zone = "deep"
        if zone in self.cfg.zones:
            self.save_6d_buoy_by_zone(properties, zone)

    def save_6d_buoy_by_zone(self, properties, zone):
        buoy_6d_template = omu.get_6d_buoy_template()
        buoy_6d = self.update_6d_buoy(buoy_6d_template, properties, zone=zone)
        self.save_model(buoy_6d, zone=zone)

    def save_model(self, yaml_data, zone):

        output_dir = self.cfg["inputs"]["output_dir"]
        if output_dir is None:
            output_dir = self.cfg.Analysis["analysis_root_folder"]
        os.makedirs(output_dir, exist_ok=True)

        filename = self.cfg["inputs"]["output_filename"]

        save_data.saveDataYaml(
            yaml_data,
            os.path.join(output_dir, filename + "_" + zone),
            default_flow_style=False,
        )

    def update_6d_buoy_rotational(self, properties, zone, buoy_data):
        update_rotational_buoy_data(properties, zone, buoy_data)

    def update_6d_buoy_inertia(self, properties, buoy_data):
        update_mass_inertia_buoy_data(properties, buoy_data)

    def update_6d_buoy_translational(self, properties, zone, buoy_data):
        buoy_data.update({"Mass": self.cfg["inputs"]["m_air"] / 1000})

        CentreOfMass = [
            self.cfg["inputs"]["cog"]["x"],
            self.cfg["inputs"]["cog"]["y"],
            self.cfg["inputs"]["cog"]["z"],
        ]
        buoy_data.update({"CentreOfMass": CentreOfMass})

        dimensions = self.get_x_dimensions()
        buoy_data.update({"Volume": round(dimensions["volume"], 5)})
        buoy_data.update({"Height": self.cfg["inputs"]["h"]})

        cov = [
            self.cfg["inputs"]["cov"]["x"],
            self.cfg["inputs"]["cov"]["y"],
            self.cfg["inputs"]["cov"]["z"],
        ]
        buoy_data.update({"CentreOfVolume": cov})

        update_translational_coefficients(properties, zone, buoy_data)

    def get_translational_properties(self):

        x_added_mass, x_ca, x_area_drag, x_cd = self.get_translational_x()
        y_added_mass, y_ca, y_area_drag, y_cd = self.get_translational_y()
        z_added_mass, z_ca, z_area_drag, z_cd = self.get_translational_z()

        translational_properties = {
            "added_mass": {"x": x_added_mass, "y": y_added_mass, "z": z_added_mass},
            "ca": {"x": x_ca, "y": y_ca, "z": z_ca},
            "area_drag": {"x": x_area_drag, "y": y_area_drag, "z": z_area_drag},
            "cd": {
                "deep": {
                    "x": x_cd["deep"],
                    "y": y_cd["deep"],
                    "z": z_cd["deep"],
                },
                "splash": {
                    "x": x_cd["splash"],
                    "y": y_cd["splash"],
                    "z": z_cd["splash"],
                },
            },
        }

        return translational_properties

    def get_translational_x(self):

        added_mass, ca = self.get_translational_x_ca()
        area_drag, cd = self.get_translational_x_cd()

        return added_mass, ca, area_drag, cd

    def get_translational_y(self):
        added_mass, ca = self.get_translational_y_ca()
        area_drag, cd = self.get_translational_y_cd()

        return added_mass, ca, area_drag, cd

    def get_translational_z(self):
        added_mass, ca = self.get_translational_z_ca()
        area_drag, cd = self.get_translational_z_cd()

        return added_mass, ca, area_drag, cd

    def get_splash_from_deep_drag(self, deep):
        splash = 3 * deep
        if splash < 2.5:
            splash = 2.5

        return splash

    def get_translational_circular(self):

        a = b = 2 * self.cfg["properties"]["r"]
        c = self.cfg["l"]

        dimensions = {"a": a, "b": b, "c": c}

        return {"a": a, "b": b, "c": c}

    def get_mass_added_with_perforation(self, mass_added, perforation_ratio):
        if perforation_ratio <= 0.05:
            reduction_factor = 1
        elif perforation_ratio < 0.34:
            reduction_factor = 0.7 + 0.3 * math.cos(
                math.pi * (perforation_ratio - 0.05) / 0.34
            )
        else:
            reduction_factor = math.exp((0.1 - perforation_ratio) / 0.28)

        mass_added_with_perforation = mass_added * reduction_factor

        return mass_added_with_perforation

    def get_rotational_properties(self, translational_properties):
        am = self.get_area_moment_of_intertia(translational_properties)
        cd = self.get_moment_coefficient()
        I = self.get_hydrodynamic_intertia()
        ca = self.get_added_inertia_coefficient()

        rotational_properties = {"am": am, "cd": cd, "I": I, "ca": ca}

        return rotational_properties

    def get_area_moment_of_intertia(self, translational_properties):
        am_splash = self.get_area_moment_of_inertia_by_type(
            translational_properties, type="splash"
        )
        am_deep = self.get_area_moment_of_inertia_by_type(
            translational_properties, type="deep"
        )

        am = {"splash": am_splash, "deep": am_deep}

        return am

    def get_moment_coefficient(self):
        cd = {"x": 1.0, "y": 1.0, "z": 1.0}

        return cd

    def get_ca_intertial_x(self, l, w, h):
        a = l / 2
        b = math.sqrt(w * h / math.pi)
        ratio_1 = b / a
        ratio_2 = a / b

        ca = self.get_newman_ca(a, b, ratio_1, ratio_2)
        return ca

    def get_ca_intertial_y(self, l, w, h):
        a = w / 2
        b = math.sqrt(h * l / math.pi)
        ratio_1 = b / a
        ratio_2 = a / b

        ca = self.get_newman_ca(a, b, ratio_1, ratio_2)
        return ca

    def get_ca_intertial_z(self, l, w, h):
        a = h / 2
        b = math.sqrt(l * w / math.pi)
        ratio_1 = b / a
        ratio_2 = a / b

        ca = self.get_newman_ca(a, b, ratio_1, ratio_2)
        return ca

    def get_newman_ca(self, a, b, ratio_1, ratio_2):
        if ratio_1 < 1.6:
            ratio = self.cfg["look_up"]["rotational"]["ratio"]
            value = self.cfg["look_up"]["rotational"]["m55_upper"]
            p = np.polyfit(ratio, value, deg=6)
            ca = np.polyval(p, ratio_1)
        else:
            ratio = self.cfg["look_up"]["rotational"]["ratio"]
            value = self.cfg["look_up"]["rotational"]["m55_lower"]
            p = np.polyfit(ratio, value, deg=6)
            ca = np.polyval(p, ratio_2) * 2 * b**3 / (a * (a**2 + b**2))

        ca = float(ca)
        return ca
