"""Upheaval buckling analysis for subsea pipelines."""

# Standard library imports
import math
import os

# Third party imports
import pandas as pd
from assetutilities.common.visualization.visualization_templates_matplotlib import (
    VisualizationTemplates,
)
from assetutilities.engine import engine as au_engine

# Reader imports
from digitalmodel.subsea.pipeline.buckling_common import CommonBucklingCaculations
from digitalmodel.common.limits import within_limit
from digitalmodel.common.units import MPA_PER_PSI

viz_templates = VisualizationTemplates()
cbc = CommonBucklingCaculations()

# The module works in inches and pounds-force. 1 lbf = 4.4482216152605 N and
# 1 in = 0.0254 m, both exact.
LBF_PER_IN_TO_N_PER_M = 4.4482216152605 / 0.0254
_DOWNLOAD_UNITS = {"N/m": 1.0, "lbf/in": LBF_PER_IN_TO_N_PER_M}


class UpheavalBuckling:
    def __init__(self):
        pass

    def run(self, cfg):

        friction_force = self.get_friction_force(cfg)
        cfg["pipeline"]["friction_force"] = friction_force

        upheaval_buckling_df = self.get_upheaval_buckling(cfg)

        self.save_results(cfg, upheaval_buckling_df)
        return cfg

    def get_friction_force(self, cfg):
        """Coulomb friction per length, mu x system mass in water (no standard stated).

        Basis: the normal force is read from system_properties mass in water; whether
        that entry is a mass or a weight per length is not established here.
        """
        pipe_properties = cfg["pipeline"]["pipe_properties"]
        system_properties = cfg["pipeline"]["system_properties"]

        mass_in_water = system_properties["mass"]["water"]["with_internal_fluid"]
        friction_cfg = cfg["pipeline"]["soil"]

        friction_force = mass_in_water * friction_cfg["friction_coefficient"]

        friction = {
            "axial": friction_force,
            "lateral": friction_force,
            "vertical": friction_force,
        }

        return friction

    def get_upheaval_buckling(self, cfg):

        df = pd.DataFrame()

        length = cfg["pipeline"]["length"] * 12 / 0.3048

        pipe_properties = cfg["pipeline"]["pipe_properties"]
        system_properties = cfg["pipeline"]["system_properties"]
        friction_force = cfg["pipeline"]["friction_force"]
        tension_cfg = cfg["pipeline"]["tension"]

        df = cbc.assign_mesh(df, length)
        df = cbc.get_water_depth(cfg, df)
        df = cbc.get_differential_temp(cfg, df)
        df = cbc.get_internal_pressure(cfg, df)
        df = cbc.get_external_pressure(cfg, df)

        df = cbc.get_circumferential_stress(cfg, df)
        df = cbc.get_longitudinal_stress_fully_restrained(cfg, df)
        df = cbc.get_longitudinal_force_fully_restrained(cfg, df)
        force_in_pipeline_section = self.get_force_in_pipe_section(cfg, df)

        uplift_resistance_model = self.get_uplift_resistance_model(
            cfg, df, force_in_pipeline_section
        )
        trench_and_rock_burial_model = self.get_trench_and_rock_burial_model(cfg, df)
        soil_pipe_friction_model = self.get_soil_pipe_friction_model(cfg)
        level_1_result = self.get_level_1_analysis(
            cfg,
            df,
            uplift_resistance_model,
            trench_and_rock_burial_model,
            soil_pipe_friction_model,
            force_in_pipeline_section,
        )

        available_download = trench_and_rock_burial_model["burial_rock_weight"][
            "pipe_seabed"
        ] * LBF_PER_IN_TO_N_PER_M
        required_download, download_margin, cover_check = self.get_cover_check(
            available_download, self.get_required_download(cfg["pipeline"])
        )
        cfg["pipeline"]["upheaval_buckling"] = {
            "force_in_pipeline_section": force_in_pipeline_section,
            "level_1_analysis": level_1_result,
            "uplift_resistance_model": uplift_resistance_model,
            "trench_and_rock_burial_model": trench_and_rock_burial_model,
            "available_download_N_m": available_download,
            "required_download_N_m": required_download,
            "download_margin_N_m": download_margin,
            "cover_check": cover_check,
        }

        return df

    def get_required_download(self, pipeline_cfg):
        """Required download in N/m from ``pipeline.required_download``, or None.

        The input is ``{value: ..., unit: N/m}`` or ``unit: lbf/in``. The former
        key ``required_download_N_m`` was compared in lbf/in, so its number has
        no certain unit. It is refused: read as N/m, an old lbf/in demand would
        be 175 times too small and a failing cover would pass.
        """
        if "required_download_N_m" in pipeline_cfg:
            raise ValueError(
                "pipeline.required_download_N_m is no longer read: it was compared "
                "in lbf/in despite its name. Give pipeline.required_download with "
                "a value and a unit (N/m or lbf/in; 1 lbf/in = 175.13 N/m)"
            )
        demand = pipeline_cfg.get("required_download")
        if demand is None:
            return None
        if not isinstance(demand, dict) or set(demand) != {"value", "unit"}:
            raise ValueError(
                "pipeline.required_download must hold a value and a unit, "
                "for example {value: 5000, unit: N/m}"
            )
        unit = demand["unit"]
        if unit not in _DOWNLOAD_UNITS:
            raise ValueError(
                f"pipeline.required_download.unit {unit!r} is not supported; "
                f"use one of {list(_DOWNLOAD_UNITS)}"
            )
        value = demand["value"]
        if (
            isinstance(value, bool)
            or not isinstance(value, (int, float))
            or not math.isfinite(value)
            or value <= 0
        ):
            raise ValueError(
                "pipeline.required_download.value must be a positive number; "
                "leave required_download out if the demand has not been calculated"
            )
        return value * _DOWNLOAD_UNITS[unit]

    def get_cover_check(self, available_download, required_download):
        """Compare the available download with the demand, both in N/m.

        The demand is not calculated here. DNV-RP-F110 (October 2007) Sec. 8.3
        derives it from the pipe configuration with the uplift resistance factor
        (Eq. 21, 22) and the load effect factor (Eq. 26 to 28). Without a demand
        the check is reported as not evaluated. The available download is
        unfactored.
        """
        if required_download is None:
            return None, None, "Not evaluated: required_download not given"
        margin = available_download - required_download
        return required_download, margin, (
            "Pass" if within_limit(required_download, available_download) else "Fail"
        )

    def get_level_1_analysis(
        self,
        cfg,
        df,
        uplift_resistance_model,
        trench_and_rock_burial_model,
        soil_pipe_friction_model,
        force_in_pipeline_section,
    ):
        buckle_region_length_factor = 0.01
        l_b = df["length"].iloc[-1] * buckle_region_length_factor

        pipe_properties = cfg["pipeline"]["pipe_properties"]
        system_properties = cfg["pipeline"]["system_properties"]
        friction_force = cfg["pipeline"]["friction_force"]
        tension_cfg = cfg["pipeline"]["tension"]
        qb = trench_and_rock_burial_model["burial_rock_weight"]["pipe_seabed"]
        E = pipe_properties[0]["material"]["E"]
        I = pipe_properties[0]["section"]["I"]

        N = 20.19 * E * I / (l_b**2)

        n_1 = (N / (E * I)) ** 0.5
        # TODO HOLD eigen value solution not implemented.
        NL = 4.493

        # Solve wave equation with boundary conditions
        # Solve maximum allowable thermal differential temperature allowed.

        m_1 = qb / (E * I)
        level_1_analysis = {"N": N, "n_1": n_1, "m_1": m_1, "NL": NL}

        self.get_buckle_result(
            cfg,
            df,
            level_1_analysis,
            uplift_resistance_model,
            trench_and_rock_burial_model,
            soil_pipe_friction_model,
            force_in_pipeline_section,
        )

        return level_1_analysis

    def get_buckle_result(
        self,
        cfg,
        df,
        level_1_analysis,
        uplift_resistance_model,
        trench_and_rock_burial_model,
        soil_pipe_friction_model,
        force_in_pipeline_section,
    ):

        NL = level_1_analysis["NL"]

        pipe_properties = cfg["pipeline"]["pipe_properties"]
        system_properties = cfg["pipeline"]["system_properties"]
        friction_force = cfg["pipeline"]["friction_force"]
        tension_cfg = cfg["pipeline"]["tension"]
        qb = trench_and_rock_burial_model["burial_rock_weight"]["pipe_seabed"]
        E = pipe_properties[0]["material"]["E"]
        I = pipe_properties[0]["section"]["I"]

        L_end = 100
        T_max = 200
        array_length = 101
        Lb_array = [
            item / (array_length - 1) * L_end for item in list(range(0, array_length))
        ]

        buckle_df = pd.DataFrame()
        buckle_df["Lb"] = Lb_array
        for Lb in Lb_array:
            if Lb > 0:
                n1 = 20.19**0.5 / Lb
                N = NL**2 * (E * I) / Lb**2
                C_x = 1 - math.cos(n1)
                B = 10
                F_b = N + B

    def get_soil_pipe_friction_model(self, cfg):
        soil_cfg = cfg["pipeline"]["soil"]
        u_m = soil_cfg["displacement_at_full_friction_mobilization"]

        friction_angle_of_burial_material = soil_cfg["trench"][
            "friction_angle_of_burial_material"
        ]
        friction_coefficient_burial = math.tan(
            math.radians(friction_angle_of_burial_material)
        )

        friction_df = pd.DataFrame()
        u = [item**u_m / 100 for item in list(range(0, 101, 1))]
        friction_df["u"] = u
        friction_coefficient = [
            -1
            * abs(item)
            / item
            * friction_coefficient_burial
            * (1 - math.e ** (-25 * abs(item) / u_m))
            if item > 0
            else 0
            for item in u
        ]
        friction_df["friction_coefficient"] = friction_coefficient

        soil_pipe_friction_model = {"u_m": u_m, "friction_df": friction_df}

        return soil_pipe_friction_model

    def get_uplift_resistance_model(self, cfg, df, force_in_pipeline_section):
        soil_cfg = cfg["pipeline"]["soil"]
        H = soil_cfg["trench"]["burial_depth_to_pipe_center_line"]
        pipe_properties = cfg["pipeline"]["pipe_properties"]
        OD = pipe_properties[0]["coating"][-1]["OD"]

        term_1 = (0.02 + 0.08 * H / OD) * OD
        term_2 = 0.1 * OD
        vertical_displacement_at_max_uplift_resistance = min(term_1, term_2)

        uplift_resistance_model = {
            "vertical_displacement_at_max_uplift_resistance": vertical_displacement_at_max_uplift_resistance
        }

        return uplift_resistance_model

    def get_trench_and_rock_burial_model(self, cfg, df):
        soil_cfg = cfg["pipeline"]["soil"]
        pipe_properties = cfg["pipeline"]["pipe_properties"]
        mass_in_water_with_internal_fluid = cfg["pipeline"]["system_properties"][
            "mass"
        ]["water"]["with_internal_fluid"]
        friction_angle_of_burial_material = soil_cfg["trench"][
            "friction_angle_of_burial_material"
        ]
        trench_angle = soil_cfg["trench"]["trench_angle"]
        friction_angle = math.radians(friction_angle_of_burial_material)
        friction_coefficient_burial = math.tan(friction_angle)
        H = soil_cfg["trench"]["burial_depth_to_pipe_center_line"]
        Ht = soil_cfg["trench"]["trench_depth_below_seabed"]
        OD = pipe_properties[0]["coating"][-1]["OD"]
        zeta_trench_factor = OD / (2 * math.cos(math.radians(trench_angle)))
        density_of_burial_material = soil_cfg["trench"]["density_of_burial_material"]

        burial_rock_weight = 0
        term_1 = density_of_burial_material * H * OD
        term_2 = math.pi / 8 * density_of_burial_material * OD**2
        # No clause is recorded for the cosine reduction in term_4 (pipe near the
        # trench bottom); it is kept, with the friction angle used once.
        term_3 = density_of_burial_material * H**2 * friction_coefficient_burial
        term_4 = term_3 * math.cos(friction_angle)
        if H > OD / 2 and H <= (Ht - zeta_trench_factor) and Ht > 0:
            burial_rock_weight = term_1 - term_2 + term_3
        elif H > (Ht - zeta_trench_factor) and H > OD / 2:
            burial_rock_weight = term_1 - term_2 + term_4

        weight_pipe_seabed = burial_rock_weight + mass_in_water_with_internal_fluid
        trench_and_rock_burial_model = {
            "burial_rock_weight": {
                "burial_pipe": burial_rock_weight,
                "pipe_seabed": weight_pipe_seabed,
            }
        }

        return trench_and_rock_burial_model

    def get_force_in_pipe_section(self, cfg, df):
        pipeline_section_percent = 10
        length_array = list(df["length"])
        section_length = length_array[-1] * pipeline_section_percent / 100
        df_section = df[df["length"] <= section_length]
        # Effective force S0 (DNV-RP-F110 Eq. 7), mean over the hot end section.
        force_in_pipeline_section = df_section[
            "longitudinal_force_fully_restrained"
        ].mean()

        return force_in_pipeline_section

    def save_results(self, cfg, lateral_buckling_df):
        file_name = cfg["Analysis"]["file_name_for_overwrite"] + "_upheaval_buckling.csv"
        file_name = os.path.join(cfg["Analysis"]["result_folder"], file_name)
        lateral_buckling_df.to_csv(file_name, index=False)

        csv_groups = [{"file_name": file_name, "label": ""}]
        if cfg.get("default", {}).get("config", {}).get("generate_plots", True):
            self.save_temperature_plot(cfg, csv_groups.copy())
            self.save_buckling_force_plot_imp(cfg, csv_groups.copy())
            self.save_buckling_force_plot_met(cfg, csv_groups.copy())
            self.save_buckling_stress_plot_imp(cfg, csv_groups.copy())
            self.save_buckling_stress_plot_met(cfg, csv_groups.copy())
            self.save_buckling_strain_plot(cfg, csv_groups.copy())

    def save_temperature_plot(self, cfg, csv_groups):
        plot_yml = viz_templates.get_xy_line_csv(cfg["Analysis"].copy())

        plot_yml["data"]["groups"] = csv_groups
        columns = {"x": ["length"], "y": ["differential_temperature"]}
        plot_yml["master_settings"]["groups"]["columns"] = columns

        transform = [{"column": "length", "scale": 0.0254, "shift": 0}]
        plot_yml["master_settings"]["groups"]["transform"] = transform

        settings = {
            "file_name": cfg["Analysis"]["file_name_for_overwrite"] + "_temperature",
            "title": "Temperature along length",
            "xlabel": "Length (m)",
            "ylabel": "Differential Temperature (deg C)",
        }
        plot_yml["settings"].update(settings)
        au_engine(inputfile=None, cfg=plot_yml, config_flag=False)

    def save_buckling_force_plot_imp(self, cfg, csv_groups):
        plot_yml = viz_templates.get_xy_line_csv(cfg["Analysis"].copy())

        plot_yml["data"]["groups"] = csv_groups

        columns = {
            "x": ["length"],
            "y": [
                "longitudinal_force_hot_end",
                "longitudinal_force_cold_end",
                "fully_restrained_axial_force",
                "effective_axial_force",
                "min_critical_buckling_load",
            ],
        }
        plot_yml["master_settings"]["groups"]["columns"] = columns

        transform = [
            {"column": "length", "scale": 0.0254, "shift": 0},
            {"column": "longitudinal_force_hot_end", "scale": 0.001, "shift": 0},
            {"column": "longitudinal_force_cold_end", "scale": 0.001, "shift": 0},
            {"column": "fully_restrained_axial_force", "scale": 0.001, "shift": 0},
            {"column": "effective_axial_force", "scale": 0.001, "shift": 0},
            {"column": "min_critical_buckling_load", "scale": 0.001, "shift": 0},
        ]
        plot_yml["master_settings"]["groups"]["transform"] = transform

        settings = {
            "file_name": cfg["Analysis"]["file_name_for_overwrite"]
            + "_lateral_buckling_force_imp",
            "title": "Force along length",
            "xlabel": "Length (m)",
            "ylabel": "Force (kips)",
        }
        plot_yml["settings"].update(settings)
        au_engine(inputfile=None, cfg=plot_yml, config_flag=False)

    def save_buckling_force_plot_met(self, cfg, csv_groups):
        plot_yml = viz_templates.get_xy_line_csv(cfg["Analysis"].copy())

        plot_yml["data"]["groups"] = csv_groups

        columns = {
            "x": ["length"],
            "y": [
                "longitudinal_force_hot_end",
                "longitudinal_force_cold_end",
                "fully_restrained_axial_force",
                "effective_axial_force",
                "min_critical_buckling_load",
            ],
        }
        plot_yml["master_settings"]["groups"]["columns"] = columns

        transform = [
            {"column": "length", "scale": 0.0254, "shift": 0},
            {"column": "longitudinal_force_hot_end", "scale": 0.004449816, "shift": 0},
            {"column": "longitudinal_force_cold_end", "scale": 0.004449816, "shift": 0},
            {
                "column": "fully_restrained_axial_force",
                "scale": 0.004449816,
                "shift": 0,
            },
            {"column": "effective_axial_force", "scale": 0.004449816, "shift": 0},
            {"column": "min_critical_buckling_load", "scale": 0.004449816, "shift": 0},
        ]
        plot_yml["master_settings"]["groups"]["transform"] = transform

        settings = {
            "file_name": cfg["Analysis"]["file_name_for_overwrite"]
            + "_lateral_buckling_force_met",
            "title": "Force along length",
            "xlabel": "Length (m)",
            "ylabel": "Force (kN)",
        }
        plot_yml["settings"].update(settings)
        au_engine(inputfile=None, cfg=plot_yml, config_flag=False)

    def save_buckling_stress_plot_imp(self, cfg, csv_groups):
        plot_yml = viz_templates.get_xy_line_csv(cfg["Analysis"].copy())

        plot_yml["data"]["groups"] = csv_groups

        columns = {
            "x": ["length"],
            "y": [
                "longitudinal_stress_hot_end",
                "longitudinal_stress_cold_end",
                "circumferential_stress",
                "thermal_stress",
                "longitudinal_stress_mid_zone",
            ],
        }
        plot_yml["master_settings"]["groups"]["columns"] = columns

        length_in_to_m = 0.0254
        stress_psi_to_ksi = 0.001
        transform = [
            {"column": "length", "scale": length_in_to_m, "shift": 0},
            {
                "column": "longitudinal_stress_hot_end",
                "scale": stress_psi_to_ksi,
                "shift": 0,
            },
            {
                "column": "longitudinal_stress_cold_end",
                "scale": stress_psi_to_ksi,
                "shift": 0,
            },
            {
                "column": "circumferential_stress",
                "scale": stress_psi_to_ksi,
                "shift": 0,
            },
            {"column": "thermal_stress", "scale": stress_psi_to_ksi, "shift": 0},
            {
                "column": "longitudinal_stress_mid_zone",
                "scale": stress_psi_to_ksi,
                "shift": 0,
            },
        ]
        plot_yml["master_settings"]["groups"]["transform"] = transform

        settings = {
            "file_name": cfg["Analysis"]["file_name_for_overwrite"]
            + "_lateral_buckling_stress_imp",
            "title": "Stress along length",
            "xlabel": "Length (m)",
            "ylabel": "Stress (ksi)",
        }
        plot_yml["settings"].update(settings)
        au_engine(inputfile=None, cfg=plot_yml, config_flag=False)

    def save_buckling_stress_plot_met(self, cfg, csv_groups):
        plot_yml = viz_templates.get_xy_line_csv(cfg["Analysis"].copy())

        plot_yml["data"]["groups"] = csv_groups

        columns = {
            "x": ["length"],
            "y": [
                "longitudinal_stress_hot_end",
                "longitudinal_stress_cold_end",
                "circumferential_stress",
                "thermal_stress",
                "longitudinal_stress_mid_zone",
            ],
        }
        plot_yml["master_settings"]["groups"]["columns"] = columns

        length_in_to_m = 0.0254
        stress_psi_to_mpa = MPA_PER_PSI
        transform = [
            {"column": "length", "scale": length_in_to_m, "shift": 0},
            {
                "column": "longitudinal_stress_hot_end",
                "scale": stress_psi_to_mpa,
                "shift": 0,
            },
            {
                "column": "longitudinal_stress_cold_end",
                "scale": stress_psi_to_mpa,
                "shift": 0,
            },
            {
                "column": "circumferential_stress",
                "scale": stress_psi_to_mpa,
                "shift": 0,
            },
            {"column": "thermal_stress", "scale": stress_psi_to_mpa, "shift": 0},
            {
                "column": "longitudinal_stress_mid_zone",
                "scale": stress_psi_to_mpa,
                "shift": 0,
            },
        ]
        plot_yml["master_settings"]["groups"]["transform"] = transform

        settings = {
            "file_name": cfg["Analysis"]["file_name_for_overwrite"]
            + "_lateral_buckling_stress_met",
            "title": "Stress along length",
            "xlabel": "Length (m)",
            "ylabel": "Stress (MPa)",
        }
        plot_yml["settings"].update(settings)
        au_engine(inputfile=None, cfg=plot_yml, config_flag=False)

    def save_buckling_strain_plot(self, cfg, csv_groups):
        plot_yml = viz_templates.get_xy_line_csv(cfg["Analysis"].copy())

        plot_yml["data"]["groups"] = csv_groups

        columns = {
            "x": ["length"],
            "y": ["longitudinal_strain_hot_end", "longitudinal_strain_cold_end"],
        }
        plot_yml["master_settings"]["groups"]["columns"] = columns

        transform = [
            {"column": "length", "scale": 0.0254, "shift": 0},
            {"column": "longitudinal_strain_hot_end", "scale": 1, "shift": 0},
            {"column": "longitudinal_strain_cold_end", "scale": 1, "shift": 0},
        ]
        plot_yml["master_settings"]["groups"]["transform"] = transform

        settings = {
            "file_name": cfg["Analysis"]["file_name_for_overwrite"]
            + "_lateral_buckling_strain",
            "title": "Strain along length",
            "xlabel": "Length (m)",
            "ylabel": "Strain",
        }
        plot_yml["settings"].update(settings)
        au_engine(inputfile=None, cfg=plot_yml, config_flag=False)
