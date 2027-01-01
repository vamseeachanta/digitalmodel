"""Lateral buckling analysis for subsea pipelines."""

# Standard library imports
import logging
import os

# Third party imports
import numpy as np
import pandas as pd
from assetutilities.common.visualization.visualization_templates_matplotlib import (
    VisualizationTemplates,
)
from assetutilities.engine import engine as au_engine
from scipy import interpolate

# Reader imports
from digitalmodel.common import validate as _v
from digitalmodel.subsea.pipeline.buckling_common import (
    CommonBucklingCaculations,
    get_tension,
)
from digitalmodel.common.limits import within_limit, within_limit_each
from digitalmodel.common.units import MPA_PER_PSI

viz_templates = VisualizationTemplates()
cbc = CommonBucklingCaculations()


class LateralBuckling:
    def __init__(self):
        pass

    def run(self, cfg):
        friction_force = self.get_friction_force(cfg)
        cfg["pipeline"]["friction_force"] = friction_force
        lateral_buckling_df = self.get_lateral_buckling(cfg)

        self.save_results(cfg, lateral_buckling_df)
        return cfg

    def save_results(self, cfg, lateral_buckling_df):
        file_name = cfg["Analysis"]["file_name_for_overwrite"] + "_lateral_buckling.csv"
        file_name = os.path.join(cfg["Analysis"]["result_folder"], file_name)
        lateral_buckling_df.to_csv(file_name, index=False)

        csv_groups = [{"file_name": file_name, "label": ""}]
        if cfg.get("default", {}).get("config", {}).get("generate_plots", True):
            self.save_plots(cfg, csv_groups)

    def save_plots(self, cfg, csv_groups):
        self.save_temperature_plot(cfg, csv_groups.copy())
        self.save_buckling_force_plot_imp(cfg, csv_groups.copy())
        self.save_buckling_force_plot_met(cfg, csv_groups.copy())
        self.save_buckling_stress_plot_imp(cfg, csv_groups.copy())
        self.save_buckling_stress_plot_met(cfg, csv_groups.copy())
        self.save_buckling_strain_plot(cfg, csv_groups.copy())

    def get_friction_force(self, cfg):
        """Coulomb loads in lbf/in using pipeline.soil.submerged_load_basis."""
        return cbc.get_friction_force(cfg)

    def get_lateral_buckling(self, cfg):
        """Solve a single pipe on a positive-length route (m).

        Each profile pairs fractions spanning [0, 1] with equally many real
        values (ft or differential degrees C), one value per distance. Areas,
        inertia, modulus and radius are positive. Densities and friction are
        nonnegative. Pressures, elevation, material coefficients and lay tension
        are signed. End tensions must be nonnegative and compatible with
        outward expansion at both ends. All numeric inputs must be finite.
        Profiles requiring interior slip are outside this expansion model.
        """
        pipe = cfg["pipeline"]
        pipe.pop("lateral_buckling", None)
        # The expansion model has no load transfer law between pipes.
        if len(pipe["crossection"]) != 1 or len(pipe["pipe_properties"]) != 1:
            raise ValueError("lateral buckling requires a single pipe")
        length = _v.positive("length", pipe["length"]) / 0.0254
        section = pipe["crossection"][0]
        # Different fractions can represent exactly the same distance in inches.
        # Keep each physical station once, without rounding away adjacent knots.
        distances = set(cbc.get_mesh(length)["length"])
        profiles = {}
        for column, profile, key in (
            ("water_depth", pipe["water_depth"], "depth"),
            ("differential_temperature", section["temperature"], "temperature"),
        ):
            fractions = _v.finite_values(f"{key}.length_factor", profile.get("length_factor"))
            values = _v.finite_values(key, profile.get(key))
            if fractions.ndim != 1 or values.shape != fractions.shape or fractions.size < 2:
                raise ValueError(f"{key} and length_factor require matching vectors of length >= 2")
            if fractions.min() != 0 or fractions.max() != 1:
                raise ValueError(f"{key}.length_factor must span [0, 1]")
            x, first, inverse = np.unique(fractions * length, return_index=True, return_inverse=True)
            if not np.array_equal(values[first][inverse], values):
                raise ValueError(f"conflicting {key} values at the same distance")
            distances.update(x)
            profiles[column] = x, values[first]

        stations = np.array(sorted(distances))
        df = pd.DataFrame({"element": range(len(stations)), "length_factor": stations / length,
                           "length": stations})
        for column, (x, values) in profiles.items():
            df[column] = np.interp(stations, x, values)

        # Check the inputs before pandas arithmetic can coerce non-real values.
        for fluid in ("internal_fluid", "external_fluid"):
            _v.non_negative(f"{fluid}.density", section[fluid]["density"])
        pressure = section["internal_fluid"]["pressure"]
        for key in ("pressure", "top_side_elevation"):
            _v.finite(key, pressure[key])
        for key in ("A", "Ai"):
            _v.positive(key, pipe["pipe_properties"][0]["section"][key])
        _v.positive("system A", pipe["system_properties"]["A"])
        _v.non_negative("axial friction", pipe["friction_force"]["axial"])
        df = cbc.get_internal_pressure(cfg, df)
        df = cbc.get_external_pressure(cfg, df)

        df = self.get_longitudinal_force_and_stress(cfg, df)

        df = cbc.get_circumferential_stress(cfg, df)

        df = self.get_longitudinal_strain_and_thermal_stress(cfg, df)

        lateral_buckling, df = self.calculateLateralBuckling(cfg, df)
        cfg["pipeline"]["lateral_buckling"] = lateral_buckling

        return df

    def calculateLateralBuckling(self, cfg, lateral_buckling_df):
        """Check a single pipe with a finite force profile as in `_force_profile`.

        A, I, E and radius must be finite and positive. Lateral friction
        must be finite and nonnegative.
        """
        pipe = cfg["pipeline"]
        if len(pipe["pipe_properties"]) != 1:
            raise ValueError("lateral buckling requires a single pipe")
        props = pipe["pipe_properties"][0]
        A = _v.positive("A", props["section"]["A"])
        E = _v.positive("E", props["material"]["E"])
        I = _v.positive("I", props["section"]["I"])
        lateral = _v.non_negative("lateral friction", pipe["friction_force"]["lateral"])
        x, force, start, end = self._force_profile(cfg, lateral_buckling_df)
        fully_restrained_axial_force = lateral_buckling_df["longitudinal_force_fully_restrained"].tolist()
        lateral_buckling_df["fully_restrained_axial_force"] = fully_restrained_axial_force
        lateral_buckling_df["effective_axial_force"] = np.interp(lateral_buckling_df["length"], x, force)
        anchor_length = {"start": round(float(x[start]) * 0.0254, 1),
                         "end": round(float(x[end]) * 0.0254, 1)}
        effective_axial_load = {
            "anchor_start": round(float(force[start]) / 1000, 3),
            "anchor_end": round(float(force[end]) / 1000, 3),
        }
        peak_compression = max(0.0, -float(force.min()))

        critical_buckling_load = (
            0.65 * 2.26 * (E * A) ** 0.25 * (E * I) ** 0.25 * lateral ** 0.5
        )

        route_curve_radius = _v.positive("curve_radius", pipe["route"]["curve_radius"]) / 0.0254
        critical_buckling_load_for_route = lateral * route_curve_radius
        min_critical_buckling_load = -min(
            critical_buckling_load, critical_buckling_load_for_route
        )
        lateral_buckling_df["min_critical_buckling_load"] = min_critical_buckling_load

        if within_limit(peak_compression, -min_critical_buckling_load):
            lateral_buckling_check = "Pass"
        else:
            lateral_buckling_check = "Fail"

        lateral_buckling = {
            "anchor_length": anchor_length,
            "peak_compression_kip": peak_compression / 1000,
            "min_critical_buckling_load": min_critical_buckling_load,
            "effective_axial_load": effective_axial_load,
            "lateral_buckling_check": lateral_buckling_check,
            "fully_restrained_axial_force": {
                "L=0": round(fully_restrained_axial_force[0] / 1000, 3),
                "L=L": round(fully_restrained_axial_force[-1] / 1000, 3),
            },
        }

        logging.info(f"Lateral Buckling Check: {lateral_buckling_check}")
        logging.info(f"Lateral Buckling summary: {lateral_buckling}")

        return lateral_buckling, lateral_buckling_df

    def _force_profile(self, cfg, df):
        """Evaluate all vertices of the effective force envelope (in, lbf).

        Compression is negative. Both end friction lines bound the restrained
        force from below. Where they meet above it the expansion zones overlap.
        Provide at least two strictly increasing distances starting at zero
        and one signed restrained force per station. Axial resistance per
        length and imposed end tensions are nonnegative.
        All inputs are finite. The envelope must reproduce both end loads
        and transfer no more than the available friction on each interval.
        """
        x = _v.non_negative_values("length", df.get("length"))
        key = "longitudinal_force_fully_restrained"
        restrained = _v.finite_values(key, df.get(key))
        if (x.ndim != 1 or restrained.shape != x.shape or x.size < 2
                or x[0] != 0 or np.any(np.diff(x) <= 0)):
            raise ValueError("force profile requires increasing stations starting at zero")
        friction = _v.non_negative("axial friction", cfg["pipeline"]["friction_force"]["axial"])
        # This expansion model assumes outward motion. End compression
        # can reverse the direction of slip and friction.
        hot = _v.non_negative("start tension", get_tension(cfg, "start")) - friction * x
        cold = _v.non_negative("end tension", get_tension(cfg, "end")) - friction * (x[-1] - x)
        if not np.isfinite([hot, cold, restrained]).all():
            raise ValueError("effective force profiles must be finite")
        knots = [x]
        for gap in (hot - restrained, cold - restrained, hot - cold):
            i = np.flatnonzero(np.signbit(gap[:-1]) != np.signbit(gap[1:]))
            fraction = gap[i] / (gap[i] - gap[i + 1])
            knots.append(x[i] + fraction * (x[i + 1] - x[i]))
        stations = np.unique(np.concatenate(knots))
        left, middle, right = (np.interp(stations, x, line) for line in (hot, restrained, cold))
        force = np.maximum.reduce([left, middle, right])
        if force[0] != hot[0] or force[-1] != cold[-1]:
            raise ValueError("expansion cannot satisfy the prescribed start and end tensions")
        # End lines have slopes +/- friction by construction. Only a steeper
        # restrained segment can require interior slip. Its gaps to both end
        # lines then change in the same direction, so if it governs anywhere
        # in the interval it must govern at one of the original endpoints.
        active = restrained > np.maximum(hot, cold)
        transferable = within_limit_each(np.abs(np.diff(restrained)), friction * np.diff(x))
        if np.any((active[:-1] | active[1:]) & ~transferable):
            raise ValueError("force change exceeds axial friction between stations")
        # First station leaving the hot line and last leaving the cold line.
        start = np.flatnonzero(~np.isclose(left, force, rtol=1e-12))
        end = np.flatnonzero(~np.isclose(right, force, rtol=1e-12))
        if not start.size and not end.size:
            return stations, force, 0, len(force) - 1
        first = max(0, start[0] - 1) if start.size else len(force) - 1
        last = min(len(force) - 1, end[-1] + 1) if end.size else 0
        return stations, force, first, last

    def get_anchor_length(self, cfg, lateral_buckling_df):
        # Older callers supply only the three stress profiles. Intersect each
        # with the mid-zone stress before rounding, falling back to the point
        # where end friction balances when the crossing is outside the line.
        if "longitudinal_force_fully_restrained" not in lateral_buckling_df:
            df = lateral_buckling_df
            x = df["length"].to_numpy()
            friction = cfg["pipeline"]["friction_force"]["axial"]
            meet = x[-1] / 2 + (get_tension(cfg, "start") - get_tension(cfg, "end")) / (2 * friction)
            anchors = {}
            for key, side in (("start", "hot"), ("end", "cold")):
                gap = df[f"longitudinal_stress_{side}_end"] - df["longitudinal_stress_mid_zone"]
                position = float(interpolate.interp1d(gap, x, bounds_error=False, fill_value=meet)(0))
                anchors[key] = round(position * 0.0254, 1)
            if anchors["start"] > anchors["end"]:
                return dict.fromkeys(anchors, round(meet * 0.0254, 1))
            return anchors
        x, _, first, last = self._force_profile(cfg, lateral_buckling_df)
        return {"start": round(float(x[first]) * 0.0254, 1),
                "end": round(float(x[last]) * 0.0254, 1)}

    def get_longitudinal_strain_and_thermal_stress(self, cfg, lateral_buckling_df):
        material = cfg["pipeline"]["pipe_properties"][0]["material"]
        E = material["E"]
        df = cbc.get_longitudinal_stress_fully_restrained(cfg, lateral_buckling_df)
        # At a given station the pressure thrust is common to both states.
        # Strain relative to full restraint is their wall stress difference / E.
        for side in ("hot", "cold"):
            df[f"longitudinal_strain_{side}_end"] = (
                df[f"longitudinal_stress_{side}_end"] - df["longitudinal_stress_mid_zone"]
            ) / E
        df["thermal_stress"] = -E * material["ThermalExpansionCoefficient"] * df["differential_temperature"]
        return df

    def get_longitudinal_force_and_stress(self, cfg, lateral_buckling_df):

        length_array = list(lateral_buckling_df["length"])

        pipe_properties = cfg["pipeline"]["pipe_properties"]
        system_properties = cfg["pipeline"]["system_properties"]
        friction = cfg["pipeline"]["friction_force"]

        A_system = system_properties["A"]
        A = pipe_properties[0]["section"]["A"]
        Ai = pipe_properties[0]["section"]["Ai"]

        # Wall forces include the local pressure thrust. For a length-only
        # input retain the legacy force increment relative to lay tension.
        if "pressure_internal" in lateral_buckling_df:
            thrust = (lateral_buckling_df["pressure_internal"] * Ai
                      - lateral_buckling_df["pressure_external"] * (A + Ai))
        else:
            pressure = pipe_properties[0]["internal_fluid"]["pressure"]
            thrust = pressure * Ai - get_tension(cfg, "lay_tension")
        x = lateral_buckling_df["length"]
        hot = get_tension(cfg, "start") - friction["axial"] * (x - length_array[0]) + thrust
        cold = get_tension(cfg, "end") - friction["axial"] * (length_array[-1] - x) + thrust
        lateral_buckling_df["longitudinal_force_hot_end"] = hot
        lateral_buckling_df["longitudinal_stress_hot_end"] = hot / A_system
        lateral_buckling_df["longitudinal_force_cold_end"] = cold
        lateral_buckling_df["longitudinal_stress_cold_end"] = cold / A

        return lateral_buckling_df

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

    def get_differential_temp(self, cfg, mesh):
        temperature_cfg = cfg["pipeline"]["crossection"][0]["temperature"]

        x_values = temperature_cfg["length_factor"]
        y_values = temperature_cfg["temperature"]

        f = interpolate.interp1d(x_values, y_values)
        length_factor_array = mesh["length_factor"]
        differential_temperature_array = [
            round(float(f(item)), 3) for item in length_factor_array
        ]

        return differential_temperature_array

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
            "file_name": cfg["Analysis"]["file_name_for_overwrite"] + "_force_imp",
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
            "file_name": cfg["Analysis"]["file_name_for_overwrite"] + "_force_met",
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
            "file_name": cfg["Analysis"]["file_name_for_overwrite"] + "_stress_imp",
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
            "file_name": cfg["Analysis"]["file_name_for_overwrite"] + "_stress_met",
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
            "file_name": cfg["Analysis"]["file_name_for_overwrite"] + "_strain",
            "title": "Strain along length",
            "xlabel": "Length (m)",
            "ylabel": "Strain",
        }
        plot_yml["settings"].update(settings)
        au_engine(inputfile=None, cfg=plot_yml, config_flag=False)
