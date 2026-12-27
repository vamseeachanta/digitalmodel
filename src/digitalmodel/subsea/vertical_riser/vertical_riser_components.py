"""Vertical riser component definitions and properties."""

import logging
import math

from digitalmodel.units import Q_
from assetutilities.common.data import ReadData

from digitalmodel.specialized.custom.PipeSizing import PipeSizing
from digitalmodel.infrastructure.base_solvers.marine.typical_riser_stack_up_calculations import (
    TypicalRiserStackUpCalculations,
)
from digitalmodel.solvers.orcaflex.orcaflex_model_components import (
    OrcaflexModelComponents,
)
from digitalmodel.infrastructure.base_solvers.viv.shear7_model_components import Shear7ModelComponents
from digitalmodel.infrastructure.utils.visualization.visualizations import Visualization
from digitalmodel.common import validate
from digitalmodel.common.units import KPA_PER_PSI


class VerticalRiser:
    def __init__(self, cfg):
        self.cfg = cfg
        self.set_up_pipe_properties()

    def set_up_pipe_properties(self):
        self.pipe_properties = []

    def prepare_riser_model(self):
        self.read_riser_input_data()
        self.assign_key_properties_to_self()
        self.prepare_flexible_joint_data()
        self.prepare_tensioner_data()
        self.prepare_geotechnical_data()

        self.delete_unwanted_joint_rows()
        self.calculate_auxiliary_line_properties()
        self.calculate_joint_properties()
        self.evaluate_stack_up_properties()
        print("Successful riser data preparation.")

    def read_riser_input_data(self):
        read_data = ReadData()
        custom_cfg = {"files": self.cfg["stack_up"]}
        for riser_data_index in range(0, len(custom_cfg["files"]["from_xlsx"])):
            attribute_name = custom_cfg["files"]["from_xlsx"][riser_data_index]["label"]
            setattr(
                self, attribute_name, read_data.from_xlsx(custom_cfg, riser_data_index)
            )

    def assign_key_properties_to_self(self):
        self.host_id = self.cfg["default"]["analysis"]["host"]["id"]
        self.host_name = self.hosts[self.hosts["host_id"] == self.host_id][
            "host_name"
        ].values[0]
        self.host_construction_type = self.hosts[self.hosts["host_id"] == self.host_id][
            "construction_type"
        ].values[0]
        self.well_id = self.cfg["default"]["analysis"]["well"]["id"]
        self.riser_shape = self.cfg["default"]["analysis"]["riser"]["shape"]
        if self.cfg["default"]["analysis"]["riser"]["type"]["drilling"]:
            self.riser_type = "drilling"
        elif self.cfg["default"]["analysis"]["riser"]["type"]["intervention"]:
            self.riser_type = "intervention"
        elif self.cfg["default"]["analysis"]["riser"]["type"]["top_tensioned"]:
            self.riser_type = "top_tensioned"
        if (
            self.stack_up_table[self.stack_up_table["Component"] == "Support Spring"][
                "No. Of. Joints"
            ].values[0]
            == 1
        ):
            self.support_spring = True
        else:
            self.support_spring = False

        self.initial_down_stroke = self.cfg["stack_up"]["stroke_setting"][
            "initial_down_stroke"
        ]
        self.model_stroke_in_and_out_limits = self.cfg["stack_up"]["stroke_setting"][
            "model_stroke_in_and_out_limits"
        ]

        loading = self.cfg["default"]["analysis"]["loading_type"]
        # Preserve the fatigue basis of the combined default configuration.
        self.fea_type = "Extreme" if loading.get("Extreme") and not loading.get("Fatigue") else "Fatigue"
        self.water_depth = Q_(
            self.stack_up_table[self.stack_up_table["Component"] == "MSL"][
                "Component Top Elevation above Mudline"
            ].values[0], 'ft'
        ).to('m').magnitude
        self.loading_index = 0

        if self.fea_type == "Fatigue":
            self.geotechnical_application_type = "cyclic"
        elif self.fea_type == "Extreme":
            self.geotechnical_application_type = "static"
        elif self.fea_type == "Axial":
            self.geotechnical_application_type = "axial"
        self.py_model_name = "p-y_" + self.geotechnical_application_type

        if self.riser_shape == "catenary":
            if self.cfg["default"]["Analysis"]["SLWR"]:
                self.riser_name = "SLWR"
            if self.cfg["default"]["Analysis"]["SCR"]:
                self.riser_name = "SCR"
        elif self.riser_shape == "vertical":
            self.riser_name = "vertical"

    def calculate_joint_properties(self):
        for row_index in range(0, len(self.riser_joints)):
            self.get_fea_properties(row_index)

    def delete_unwanted_joint_rows(self):
        self.riser_joints.columns = self.riser_joints.iloc[0]
        self.riser_joints.drop([0, 1], inplace=True)
        self.riser_joints = self.riser_joints[
            (self.riser_joints["host_id"] == self.host_id)
            | (self.riser_joints["well_id"] == self.well_id)
        ]
        self.riser_joints.reset_index(inplace=True)

    @staticmethod
    def _tube_dimensions(od, wall):
        od = validate.positive("Pipe OD", od)
        wall = validate.positive("Pipe WT", wall)
        if 2 * wall >= od:
            raise ValueError("Pipe OD must exceed twice Pipe WT")
        return od, wall

    def get_fea_properties(self, row_index, weight_method=None):
        joint = self.riser_joints.iloc[row_index]
        od, wall = self._tube_dimensions(joint["Pipe OD"], joint["Pipe WT"])
        material = self.cfg["Material"]
        units = self.cfg.get("default", {}).get("units", {})
        # PipeSizing works in inches and pounds. Older inputs omit units.
        steel_unit = units.get("SteelRho", units.get("Rho", "lb/in3"))
        if steel_unit == "kg/m3":
            steel = dict(material["Steel"])
            steel["Rho"] = validate.positive("Steel Rho", steel["Rho"]) * 0.0254**3 / 0.4536
            material = dict(material, Steel=steel)
        elif steel_unit != "lb/in3":
            raise ValueError("SteelRho must be lb/in3 or kg/m3")

        pipe_data = {
            "Outer_Pipe": {
                "Geometry": {
                    "Nominal_OD": od,
                    "Nominal_ID": None,
                    "Design_WT": wall,
                    "Corrosion_Allowance": 0.0,
                },
                "Material": {
                    "Material": "Steel",
                    "Material_Grade": "API 5L X80",
                    "Insulation": None,
                    "Buoyancy": None,
                },
            },
            "Inner_Pipe": None,
            "Material": material,
        }
        pipe_sizing = PipeSizing(pipe_data)
        property_dictionary = pipe_sizing.get_pipe_system_properties()

        property_dictionary["section_properties"][
            "pipe"
        ] = self.update_property_dictionary_to_si_units(
            property_dictionary["section_properties"]["pipe"]
        )

        cd_array = [
            self.riser_joints.iloc[row_index][
                "Lateral Drag Coefficient, " + self.fea_type + ", Cd"
            ],
            "~",
            self.riser_joints.iloc[row_index][
                "Axial Drag Coefficient, " + self.fea_type + ", Cd"
            ],
        ]
        ca_array = [
            self.riser_joints.iloc[row_index]["Lateral Added mass, Ca"],
            "~",
            self.riser_joints.iloc[row_index]["Axial Added mass, Ca"],
        ]
        pipe_id = Q_(od - 2 * wall, "inch").to("m").magnitude

        if joint["Weight Method"] == "measured":
            logging.info("Calculating based on measured properties")
            length = validate.positive("Length", joint["Length"])
            dry = validate.positive("Dry wt.", joint["Dry wt."])
            wet = validate.finite("Wet wt.", joint["Wet wt."])
            if dry <= wet:
                raise ValueError("Dry wt. must exceed Wet wt. for positive displacement")
            rho = validate.positive("SeaWater Rho", material["SeaWater"]["Rho"])
            kg_per_m = 0.4536 * 1000 / Q_(length, "ft").to("m").magnitude
            dry_weight_per_unit_length = dry * kg_per_m
            wet_weight_per_unit_length = wet * kg_per_m
            buoyancy_diameter = math.sqrt(
                (dry_weight_per_unit_length - wet_weight_per_unit_length)
                * 4
                / math.pi
                / rho
                + pipe_id**2
            )

            property_dictionary["section_properties"]["pipe"].update(
                {"MassPerUnitLength": dry_weight_per_unit_length}
            )
        elif self.riser_joints.iloc[row_index]["Weight Method"] == "calculated":
            logging.info("Calculating properties based on wall thickness")
            buoyancy_diameter = Q_(self.riser_joints.iloc[row_index]["Pipe OD"], 'inch').to('m').magnitude
            dry_weight_per_unit_length = (
                property_dictionary["section_properties"]["pipe"]["MassPerUnitLength"]
                * 0.4536
                / 0.0254
            )
            wet_weight_per_unit_length = self.calculated_wet_mass_per_length(
                dry_weight_per_unit_length,
                buoyancy_diameter,
                pipe_id,
                self.cfg["Material"]["SeaWater"]["Rho"],
            )
            property_dictionary["section_properties"]["pipe"].update(
                {
                    "OD": self.riser_joints.iloc[row_index]["Pipe OD"],
                    "MassPerUnitLength": dry_weight_per_unit_length,
                    "StressOD": self.riser_joints.iloc[row_index]["Pipe OD"],
                }
            )

        else:
            # Neither branch ran, so no buoyancy diameter or wet weight exists
            # for this row; refuse it rather than fail later on an unbound name.
            raise ValueError(
                "Weight Method must be 'measured' or 'calculated' for riser "
                f"joint {self.riser_joints.iloc[row_index]['Component']!r}; got "
                f"{self.riser_joints.iloc[row_index]['Weight Method']!r}"
            )

        drag = joint["Drag Diameter"]
        if drag is None or math.isnan(validate.real("Drag Diameter", drag)):
            drag_diameter = buoyancy_diameter
        else:
            drag_diameter = Q_(validate.positive("Drag Diameter", drag), 'inch').to('m').magnitude

        effective_id = math.sqrt(
            4
            / math.pi
            * (
                property_dictionary["section_properties"]["pipe"]["Ai"]
                + self.auxiliary_lines_properties["Ai"]
            )
        )
        property_dictionary["section_properties"]["pipe"].update(
            {
                "Name": self.riser_joints.iloc[row_index]["Component"],
                "OD": buoyancy_diameter,
                "ID": pipe_id,
                "Category": "General",
                "Cd": cd_array,
                "Ca": ca_array,
                "StressOD": Q_(self.riser_joints.iloc[row_index]["Pipe OD"], 'inch').to('m').magnitude,
                "StressID": pipe_id,
                "drag_diameter": drag_diameter,
                "buoyancy_diameter": buoyancy_diameter,
                "wet_weight_per_unit_length": wet_weight_per_unit_length,
                "internal_fluid_ID": pipe_id,
            }
        )

        flags = self.stack_up_table.loc[
            self.stack_up_table["Component"] == joint["Component"], "Aux Lines Present"
        ]
        if joint["Joint Type"] != "auxiliary_line" and (flags == 1).any():
            property_dictionary["section_properties"]["pipe"]["internal_fluid_ID"] = effective_id

        # TODO Convert this into DF so things can be simple look_up
        self.pipe_properties.append(property_dictionary)

    @staticmethod
    def calculated_wet_mass_per_length(dry_kg_per_m, buoyancy_od_m, bore_id_m, rho_kg_m3):
        """Flooded submerged mass per length (kg/m): dry mass less the water
        displaced by the wall, rho * pi/4 * (OD^2 - ID^2).

        This is the basis of the measured branch, which recovers the buoyancy
        diameter from (dry - wet) = rho * pi/4 * (D^2 - ID^2), and of the
        stack-up, which adds only the contents' weight in excess of sea water.
        The displaced term was divided by 1000 and multiplied by 9.81, a weight
        in kN/m subtracted from a mass in kg/m (#5434): for a 21 in x 0.875 in
        steel joint, 280.18 kg/m dry, it gave 277.93 kg/m instead of 243.59.
        """
        rho_kg_m3 = validate.positive("SeaWater Rho", rho_kg_m3)
        return dry_kg_per_m - math.pi / 4 * rho_kg_m3 * (buoyancy_od_m**2 - bore_id_m**2)

    def update_property_dictionary_to_si_units(self, quantities_imperial):
        """Convert section properties in place for the SI model builder.

        PipeSizing passes material E through in psi, as declared in
        base_configs/modules/vertical_riser/vertical_riser.yml. Return E in
        kPa (kN/m**2), the model builder's SI stress basis.
        """
        # TODO implement KGs lamda concept for unit conversion
        quantities_si = quantities_imperial
        _in2_to_m2 = Q_(1, 'inch**2').to('m**2').magnitude
        _in4_to_m4 = Q_(1, 'inch**4').to('m**4').magnitude
        quantities_si["A"] = quantities_imperial["A"] * _in2_to_m2
        quantities_si["Ai"] = quantities_imperial["Ai"] * _in2_to_m2
        quantities_si["Ao"] = quantities_imperial["Ao"] * _in2_to_m2
        quantities_si["I"] = quantities_imperial["I"] * _in4_to_m4
        quantities_si["Io"] = quantities_imperial["Io"] * _in4_to_m4
        quantities_si["Ii"] = quantities_imperial["Ii"] * _in4_to_m4
        quantities_si["J"] = quantities_imperial["J"] * _in4_to_m4
        quantities_si["Jo"] = quantities_imperial["Jo"] * _in4_to_m4
        quantities_si["Ji"] = quantities_imperial["Ji"] * _in4_to_m4
        quantities_si["EI"] = quantities_imperial["EI"] * KPA_PER_PSI * (0.0254**4)
        quantities_si["EA"] = quantities_imperial["EA"] * KPA_PER_PSI * (0.0254**2)
        quantities_si["GJ"] = quantities_imperial["GJ"] * KPA_PER_PSI * (0.0254**4)
        quantities_si["E"] = Q_(quantities_imperial["E"], "psi").to("kPa").magnitude
        quantities_si["SMYS"] = quantities_imperial["SMYS"] * KPA_PER_PSI
        quantities_si["SMUS"] = quantities_imperial["SMUS"] * KPA_PER_PSI

        return quantities_si

    def prepare_flexible_joint_data(self):
        import logging

        self.project_flexible_joints = self.flexible_joints[
            (self.flexible_joints["host_id"] == self.host_id)
            & (self.flexible_joints["fea_type"] == self.fea_type)
        ]

        logging.info(self.project_flexible_joints)

    def prepare_tensioner_data(self):
        import logging

        self.project_tensioners = self.tensioners[
            (self.tensioners["host_id"] == self.host_id)
        ]

        logging.info(self.project_tensioners)

    def prepare_geotechnical_data(self):
        import logging

        self.project_geotechnical = self.geotechnical[
            (self.geotechnical["well_id"] == self.well_id)
            & (
                self.geotechnical["application_type"]
                == self.geotechnical_application_type
            )
        ]

        self.project_geotechnical = self.project_geotechnical.sort_values(
            by=["depth_below_seabed", "y"]
        ).copy()
        logging.info(self.project_geotechnical)

    def prepare_report_tables(self):
        pass

    def evaluate_stack_up_properties(self):
        stack_up_calculations = TypicalRiserStackUpCalculations(self)
        stack_up_calculations.prepare_stack_up_properties_df()
        self.stack_up_properties_df = stack_up_calculations.stack_up_properties_df

    def calculate_auxiliary_line_properties(self):
        """Sum the bore areas of the auxiliary-line rows, in m**2.

        Each ``Joint Type == "auxiliary_line"`` row contributes
        pi/4 * (Pipe OD - 2 * Pipe WT)**2, with OD and WT in inches. The area is
        taken from the rows themselves because ``prepare_riser_model`` calls
        this method before ``calculate_joint_properties`` fills
        ``pipe_properties``. It had looked the rows up in that still-empty list
        (and added the first entry's area for every match), so the auxiliary
        bore area was always zero and ``internal_fluid_ID`` excluded the
        auxiliary-line contents (#3320).
        """
        auxiliary_lines = self.riser_joints[
            self.riser_joints["Joint Type"] == "auxiliary_line"
        ]
        auxiliary_lines_internal_area = 0.0
        for od_in, wt_in in zip(auxiliary_lines["Pipe OD"], auxiliary_lines["Pipe WT"]):
            od_in, wt_in = self._tube_dimensions(od_in, wt_in)
            bore_m = Q_(od_in - 2 * wt_in, "inch").to("m").magnitude
            auxiliary_lines_internal_area += math.pi / 4 * bore_m**2

        self.auxiliary_lines_properties = {"Ai": auxiliary_lines_internal_area}

    def prepare_fea_model(self):
        print("Building FEA model ... ")
        self.fea_model_prep = OrcaflexModelComponents()
        self.fea_model_prep.orcaflex_model(self)

        print("Building FEA model... COMPLETE")

    def prepare_plots_and_save_data(self):
        self.prepare_plots()
        self.save_data()

    def build_fea_model(self, shear7_flag=False):
        self.fea_model_prep.build_model(shear7_flag)

    def prepare_shear7_model(self):
        print("Building Shear7 model ... ")
        self.shear7_model_comp = Shear7ModelComponents()
        self.shear7_model_comp.prep_shear7_model(self)
        self.shear7_model_comp.save_model()

        print("Building Shear7 model... COMPLETE")

    def save_data(self):
        file_name = {
            "file_name": self.cfg["Analysis"]["result_folder"]
            + self.cfg["Analysis"]["file_name"]
            + "_"
            + "{0}".format("stack_up_properties")
            + ".csv"
        }
        self.fea_model_prep.stack_up_properties_df.to_csv(file_name["file_name"])

    def prepare_plots(self):

        for plot_settings_index in range(0, len(self.cfg["plot_settings"])):
            plt_settings = self.cfg["plot_settings"][plot_settings_index].copy()
            plt_settings.update(
                {
                    "file_name": self.cfg["Analysis"]["result_folder"]
                    + self.cfg["Analysis"]["file_name"]
                    + "_"
                    + "{0}".format(plt_settings["file_name"])
                    + ".png"
                }
            )
            viz = Visualization(plt_settings)
            viz.from_df_columns(self.fea_model_prep.stack_up_properties_df)
            viz.add_title_and_axis_labels()
            viz.plt.grid()
            viz.save_and_close()

    def alter_properties_for_Shear7_software(self):
        minimum_fea_segment_length = self.stack_up_table["FEA Segment Length"][
            1 : len(self.stack_up_table)
        ].min()
        self.stack_up_table["FEA Segment Length"] = minimum_fea_segment_length
