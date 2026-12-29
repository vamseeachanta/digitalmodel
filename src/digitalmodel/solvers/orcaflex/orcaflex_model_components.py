import logging
import math
import yaml
from collections.abc import Mapping
from copy import copy
from numbers import Real
from pathlib import Path

import numpy as np

from digitalmodel.common import validate
from digitalmodel.common.batch_paths import check_outputs
from digitalmodel.common.yaml_dump import no_alias_safe_dump
from digitalmodel.solvers.orcaflex.vessel_reference_point import rotate_to_global

from digitalmodel.units import Q_
from assetutilities.common.data import SaveData
from digitalmodel.common.units import KPA_PER_PSI


def _has_joints(count):
    return (isinstance(count, Real) and not isinstance(count, bool)
            and count > 0 and float(count).is_integer())


def _native(value):
    if isinstance(value, dict):
        return {_native(k): _native(v) for k, v in value.items()}
    if isinstance(value, (list, tuple)):
        return [_native(item) for item in value]
    if isinstance(value, np.generic):
        return value.item()
    return value


# Orcina, Environment: Wave data. Regular-wave theories; each has one period.
_REGULAR_WAVES = {"airy", "dean stream", "dean", "stokes' 5th", "cnoidal"}


def _wave_type(train):
    kind = train.get("WaveType")
    if not isinstance(kind, str):
        raise ValueError(f"WaveType must be text, got {kind!r}")
    return kind.strip().lower()


# Orcina, Environment: Data for regular waves and Data for JONSWAP and
# ISSC spectra, "Setting the data". Fully specified JONSWAP derives Hs and Tz.
_WAVE_CHECKS = {
    "WaveDirection": validate.finite,
    "WaveHeight": validate.non_negative, "WaveHs": validate.non_negative,
    "WaveHs1": validate.non_negative, "WaveHs2": validate.non_negative,
    "WavePeriod": validate.positive, "WaveTp": validate.positive,
    "WaveTz": validate.positive, "WaveFm": validate.positive, "Wavefm": validate.positive,
    "Wavefm1": validate.positive, "Wavefm2": validate.positive,
    "WaveGamma": validate.positive, "WaveAlpha": validate.positive,
    "WaveSigma1": validate.positive, "WaveSigma2": validate.positive,
}
_JONSWAP_REQUIRED = {
    "": ("WaveHs",),  # Legacy trains use the default parameters.
    "automatic": ("WaveHs", "WaveTz"),
    "partially specified": ("WaveHs", "WaveGamma"),
    "fully specified": ("WaveGamma", "WaveAlpha", "WaveSigma1", "WaveSigma2"),
}


def _wave_data(trains):
    """Validate wave train mappings independently of the damping setting.

    Every train has a text type and finite direction. Regular waves require
    height >= 0 and period > 0. ISSC and default JONSWAP require Hs >= 0.
    Explicit JONSWAP modes take the fields above and one linked period or
    frequency. Periods, frequencies and shape parameters must be positive.
    Other properties may be OrcaFlex keywords, finite scalars or finite lists.
    """
    if not isinstance(trains, (list, tuple)) or not trains:
        raise ValueError("WaveTrains must be a nonempty sequence of mappings")
    for index, train in enumerate(trains, 1):
        if not isinstance(train, Mapping):
            raise TypeError(f"Wave train {index} must be a mapping")
        kind = _wave_type(train)
        label = f"wave train {train.get('Name', index)}"
        required = ()
        if kind in _REGULAR_WAVES:
            required = ("WaveHeight", "WavePeriod")
        elif kind == "jonswap":
            mode = train.get("WaveJONSWAPParameters", "")
            if not isinstance(mode, str) or mode.lower() not in _JONSWAP_REQUIRED:
                raise ValueError(f"Invalid WaveJONSWAPParameters for {label}")
            mode = mode.lower()
            required = _JONSWAP_REQUIRED[mode]
            linked = train.keys() & {"WaveTp", "WaveTz", "WaveFm", "Wavefm"}
            if len(linked) != 1:
                raise ValueError(f"Give one of WaveTp, WaveTz or WaveFm for {label}")
            if mode == "fully specified" and ("WaveHs" in train or "WaveTz" in train):
                raise ValueError(f"Fully specified {label} calculates WaveHs and WaveTz")
            if mode != "fully specified" and train.keys() & {"WaveAlpha", "WaveSigma1", "WaveSigma2"}:
                raise ValueError(f"WaveAlpha and widths require fully specified JONSWAP for {label}")
        elif kind == "issc":
            required = ("WaveHs",)

        for key in ("WaveDirection", *required):
            if key not in train:
                raise TypeError(f"Missing {key} for {label}")
        for key, value in train.items():
            field = f"{key} of {label}"
            if (key == "WaveGamma" and isinstance(value, str) and value == "~"
                    and key not in required):
                continue  # Legacy default token when gamma is not a required input.
            if key in _WAVE_CHECKS:
                _WAVE_CHECKS[key](field, value)
            elif isinstance(value, str):
                if not value.strip():
                    raise ValueError(f"{field} must not be empty")
            elif key == "Name":
                raise ValueError(f"{field} must be text")
            elif isinstance(value, (list, tuple)):
                validate.finite_values(field, value)
            else:
                validate.finite(field, value)


def _check_sections(line, line_types):
    """Every line section needs a defined line type and a length > 0."""
    sections = line.get("LineType, Length, TargetSegmentLength", [])
    names = {line_type.get("Name") for line_type in line_types or []}
    undefined = sorted({str(section[0]) for section in sections} - names)
    if undefined:
        raise ValueError(f"Line sections use undefined line types: {undefined}")
    for index, (_, length, segment) in enumerate(sections, 1):
        validate.positive(f"length of line section {index}", length)
        validate.positive(f"target segment length of line section {index}", segment)


def _damping_period(damping, trains):
    """Use a positive period, the default token or WavePeriod1 from a checked train."""
    period = damping["Period1"]
    if isinstance(period, str) and period == "~":
        return period
    if not isinstance(period, str) or period != "WavePeriod1":
        return validate.positive("Period1", period)
    first = trains[0]
    kind = _wave_type(first)
    if kind in _REGULAR_WAVES:
        return validate.positive("WavePeriod", first.get("WavePeriod"))
    if kind == "jonswap":
        if "WaveFm" in first or "Wavefm" in first:
            frequency = validate.positive("WaveFm", first.get("WaveFm", first.get("Wavefm")))
            return validate.positive("Period1", 1 / frequency)
        return validate.positive("WaveTp", first.get("WaveTp"))
    if kind == "ochi-hubble":
        return 1 / validate.positive("Wavefm1", first.get("Wavefm1"))
    raise ValueError(f"No damping period from WavePeriod1 for wave type {first['WaveType']!r}")


def _fragment_text(path):
    """Text of a model fragment, as written, without its document markers.

    OrcaFlex applies repeated keys in order (a SelectedDirection, then the
    RAO rows for it), so the text is copied rather than loaded and dumped,
    which would keep only the last assignment of each repeated key.
    """
    with open(path, encoding="utf-8-sig") as source:
        text = source.read()
    lines = text.splitlines()
    while lines and (lines[0].startswith("%") or not lines[0].strip()):
        lines.pop(0)
    if lines and lines[0].rstrip() == "---":
        lines.pop(0)
    while lines and (lines[-1].rstrip() == "..." or not lines[-1].strip()):
        lines.pop()
    text = "\n".join(lines) + "\n"
    return yaml.safe_load(text), text


def _fragment_paths(fragments):
    """The model fragments given as files, which a case must not overwrite."""
    return [fragment for fragment in fragments if isinstance(fragment, (str, Path))]


class OrcaflexModelComponents:
    def __init__(self):
        pass

    def orcaflex_model(self, riser_model):
        self.model1 = {}
        self.model2 = {}
        self.riser_model = riser_model
        self.fea_type = riser_model.fea_type
        self.loading_index = riser_model.loading_index
        self.stack_up_properties_df = riser_model.stack_up_properties_df

        cfg_general = {
            "StageDuration": self.riser_model.cfg["FEASettings"]["Stage"][
                self.fea_type
            ]["Duration"],
            "TargetLogSampleInterval": self.riser_model.cfg["FEASettings"]["Stage"][
                self.fea_type
            ]["TargetLogSampleInterval"],
            "ImplicitConstantTimeStep": self.riser_model.cfg["FEASettings"]["Stage"][
                self.fea_type
            ]["ImplicitConstantTimeStep"],
        }
        self.model1.update(self.GetGeneral(cfg_general))

        cfg_environment = {
            "Density": self.riser_model.cfg["Material"]["SeaWater"]["Rho"] / 1000,
            "WaterDepth": self.riser_model.water_depth,
            "SeabedNormalStiffness": self.riser_model.cfg["FEASettings"]["Seabed"][
                "Stiffness"
            ][self.fea_type],
        }

        if self.riser_model.riser_shape == "catenary":
            cfg_environment.update(
                {
                    "SeabedNormalStiffness": self.riser_model.cfg["FEASettings"][
                        "Seabed"
                    ]["Stiffness"][self.fea_type]
                    / (
                        Q_(
                            self.riser_model.cfg["MainPipe"]["InsulationSection"]["OD"]
                            + 2
                            * self.riser_model.cfg["geometry"]["Strakes"][
                                "BaseThickness"
                            ], 'inch'
                        ).to('m').magnitude
                    )
                }
            )
        self.model1.update(self.GetEnvironment(cfg_environment))

        self.model2["RayleighDampingCoefficients"] = []
        self.model2["RayleighDampingCoefficients"].append(
            self.RayleighDampingCoefficients()
        )
        self.riser_joints_to_line_types()

        self.customize_fj_types()
        self.model2["FlexJointTypes"] = self.fj_types

        self.customize_py_models()
        self.model2["P-yModels"] = self.py_models

        self.model2["Vessels"] = []
        self.model2["Vessels"].append(self.vessels())

        self.model2["Lines"] = []
        self.model2["Lines"].append(self.lines())
        if self.riser_model.riser_shape == "catenary":
            _check_sections(self.model2["Lines"][0], self.model2.get("LineTypes"))

        self._build_links()
        self.model2["Links"] = self.links

        # customData = []
        # model1["VariableData"] = self.VariableData(customData)

    def riser_joints_to_line_types(self):
        self.model2["LineTypes"] = []
        for riser_joint_index in range(0, len(self.riser_model.riser_joints)):
            if (
                self.riser_model.riser_joints.loc[riser_joint_index, "Joint Type"]
                != "auxiliary_line"
            ):
                customData = {
                    "Name": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["Name"],
                    "Category": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["Category"],
                    "OD": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["OD"],
                    "ID": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["internal_fluid_ID"],
                    "MassPerUnitLength": self.riser_model.pipe_properties[
                        riser_joint_index
                    ]["section_properties"]["pipe"]["MassPerUnitLength"]
                    / 1000,
                    "EI": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["EI"],
                    "EA": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["EA"],
                    "PoissonRatio": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["PoissonRatio"],
                    "GJ": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["GJ"],
                    "Cd": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["Cd"],
                    "Ca": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["Ca"],
                    "NormalDragLiftDiameter": self.riser_model.pipe_properties[
                        riser_joint_index
                    ]["section_properties"]["pipe"]["drag_diameter"],
                    "AxialDragLiftDiameter": self.riser_model.pipe_properties[
                        riser_joint_index
                    ]["section_properties"]["pipe"]["drag_diameter"],
                    "StressOD": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["StressOD"],
                    "StressID": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["StressID"],
                    "SeabedNormalFrictionCoefficient": self.riser_model.cfg[
                        "FEASettings"
                    ]["Seabed"]["FrictionCoefficient"]["Normal"],
                    "SeabedAxialFrictionCoefficient": self.riser_model.cfg[
                        "FEASettings"
                    ]["Seabed"]["FrictionCoefficient"]["Axial"],
                    "CorrosionThickness": 0,
                    "SMYS": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["SMYS"],
                    "E": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["E"],
                    "SMUS": self.riser_model.pipe_properties[riser_joint_index][
                        "section_properties"
                    ]["pipe"]["SMUS"],
                    "RayleighDampingCoefficients": self.riser_model.cfg["FEASettings"][
                        "Damping"
                    ][self.fea_type]["Name"],
                    "APISTD2RDFd1": self.riser_model.cfg["EnvironmentLoad"][
                        self.fea_type
                    ][self.loading_index]["CodeChecks"]["APISTD2RDFd1"],
                    "APISTD2RDFd2": self.riser_model.cfg["EnvironmentLoad"][
                        self.fea_type
                    ][self.loading_index]["CodeChecks"]["APISTD2RDFd2"],
                    "APISTD2RDDelta": self.riser_model.cfg["EnvironmentLoad"][
                        self.fea_type
                    ][self.loading_index]["CodeChecks"]["APISTD2RDDelta"],
                    "APISTD2RDAlphaFab": self.riser_model.cfg["EnvironmentLoad"][
                        self.fea_type
                    ][self.loading_index]["CodeChecks"]["APISTD2RDAlphaFab"],
                    "APISTD2RDk": self.riser_model.cfg["EnvironmentLoad"][
                        self.fea_type
                    ][self.loading_index]["CodeChecks"]["APISTD2RDk"],
                    "Pen": [2, "Solid", "Yellow"],
                }

                self.model2["LineTypes"].append(self.lineTypes(customData))

    def GetGeneral(self, cfg=None):
        model = {}
        unit_system = {"UnitsSystem": "SI"}
        model.update(unit_system)

        statics = {
            "StaticsMethod": "Whole System statics",
            "BuoysIncludedInStatics": "Individually Specified",
            "StaticsMaxIterations": 800,
        }
        model.update(statics)

        dynamics = {
            "DynamicsSolutionMethod": "Implicit time domain",
            "ImplicitUseVariableTimeStep": "No",
            "ImplicitConstantTimeStep": 0.25,
            "LogPrecision": "Single",
            "TargetLogSampleInterval": 0.1,
        }
        model.update(dynamics)

        stage_duration = {"StageDuration": [10, 100]}
        model.update(stage_duration)

        if cfg is not None:
            model.update({"StageDuration": cfg["StageDuration"]})
            model.update({"TargetLogSampleInterval": cfg["TargetLogSampleInterval"]})
            model.update({"ImplicitConstantTimeStep": cfg["ImplicitConstantTimeStep"]})

        return {"General": model}

    def GetEnvironment(self, cfg=None):

        model = {}
        model.update(self.seaAndSeabed(cfg))
        model.update(self.wave())
        model.update(self.current())
        model.update(self.wind())

        return {"Environment": model}

    def seaAndSeabed(self, cfg):
        model = {}
        # Sea
        model.update({"WaterSurfaceZ": 0})
        model.update({"KinematicViscosity": 1.35e-6})
        model.update({"SeaTemperature": 10})
        model.update({"ReynoldsNumberCalculation": "Flow Direction"})
        # Sea Density
        model.update({"HorizontalWaterDensityFactor": "~"})
        model.update({"VerticalDensityVariation": "Constant"})
        model.update({"Density": 1.025})
        # Seabed
        model.update({"SeabedType": "Flat"})
        model.update({"SeabedOrigin": [0, 0]})
        model.update({"WaterDepth": 30})
        model.update({"SeabedSlopeDirection": 0})
        model.update({"SeabedSlope": 0})
        model.update({"SeabedModel": "Linear"})
        model.update({"SeabedNormalStiffness": 100})
        model.update({"SeabedShearStiffness": "~"})

        if cfg is not None:
            model.update({"Density": cfg["Density"]})
            model.update({"WaterDepth": cfg["WaterDepth"]})
            model.update({"SeabedNormalStiffness": cfg["SeabedNormalStiffness"]})

        return model

    def wave(self):
        """Copy the selected load's trains, using the input domains of _wave_data."""
        if not hasattr(self, "riser_model"):
            return {}
        from digitalmodel.solvers.orcaflex.modular_generator import EnvironmentBuilder

        wave = self.riser_model.cfg["EnvironmentLoad"][self.fea_type][self.loading_index]["Wave"]
        _wave_data(wave["WaveTrains"])
        trains = []
        for index, source in enumerate(wave["WaveTrains"], 1):
            train = dict(source)
            if _wave_type(train) == "jonswap":
                # OrcaFlex reads in order. Changing gamma holds Tz fixed and resets Tp.
                train["WaveType"] = "JONSWAP"
                if "WaveJONSWAPParameters" in train:
                    train["WaveJONSWAPParameters"] = train["WaveJONSWAPParameters"].capitalize()
                train = EnvironmentBuilder._order_wave_train(train)
            elif train["WaveType"] == "Dean Stream":
                train.setdefault("Name", f"Wave{index}")
                train.setdefault("WaveOrigin", [0, 0])
                train.setdefault("WaveTimeOrigin", 0)
                train.setdefault("WaveStreamFunctionOrder", 5)
            trains.append(train)
        model = {**wave, "WaveTrains": trains}
        if any(train["WaveType"] == "Dean Stream" for train in trains):
            model.setdefault("SimulationTimeOrigin", 0)
        return model

    def current(self):
        model = {}
        # Current
        if hasattr(self, "riser_model"):
            if self.riser_model.cfg["EnvironmentLoad"][self.fea_type][
                self.loading_index
            ]["MultipleCurrentDataCanBeDefined"]:
                model.update({"MultipleCurrentDataCanBeDefined": "Yes"})
                model.update(
                    {
                        "Currents": self.riser_model.cfg["EnvironmentLoad"][
                            self.fea_type
                        ][self.loading_index]["Currents"]
                    }
                )
                model.update(
                    {
                        "ActiveCurrent": self.riser_model.cfg["EnvironmentLoad"][
                            self.fea_type
                        ][self.loading_index]["ActiveCurrent"]
                    }
                )
            else:
                model.update({"MultipleCurrentDataCanBeDefined": "No"})
                model.update({"CurrentRamp": "No"})
                model.update({"HorizontalCurrentFactor": "~"})
                model.update({"CurrentMethod": "Interpolated"})
                model.update(
                    {
                        "RefCurrentSpeed": self.riser_model.cfg["EnvironmentLoad"][
                            self.fea_type
                        ][self.loading_index]["Current"]["RefCurrentSpeed"]
                    }
                )
                model.update(
                    {
                        "RefCurrentDirection": self.riser_model.cfg["EnvironmentLoad"][
                            self.fea_type
                        ][self.loading_index]["Current"]["RefCurrentDirection"]
                    }
                )
                model.update(
                    {
                        "CurrentDepth, CurrentFactor, CurrentRotation": self.riser_model.cfg[
                            "EnvironmentLoad"
                        ][
                            self.fea_type
                        ][
                            self.loading_index
                        ][
                            "Current"
                        ][
                            "CurrentDepth, CurrentFactor, CurrentRotation"
                        ]
                    }
                )

        return model

    def wind(self):
        model = {}
        # Wind
        model.update({"IncludeVesselWindLoads": "Yes"})
        model.update({"IncludeLineWindLoads": "Yes"})
        model.update({"IncludeBuoyWingWindLoads": "Yes"})
        model.update({"VerticalWindVariationFactor": "~"})
        model.update({"AirDensity": 0.00128})
        model.update({"WindType": "Constant"})
        model.update({"WindSpeed": 0})
        model.update({"WindDirection": 0})

        return model

    def vesselTypes(self, data):
        pass

    def supportTypes(self, data):
        pass

    def codeChecks(self, data):
        model = {}

        model.update({"APIRP2RDCorrosionThickness": data["CorrosionThickness"]})
        model.update({"APIRP2RDSMYS": data["SMYS"]})
        model.update({"APISTD2RDE": data["E"]})
        model.update({"APISTD2RDS": data["SMYS"]})
        model.update({"APISTD2RDU": data["SMUS"]})
        model.update({"APISTD2RDDelta": data["APISTD2RDDelta"]})
        model.update({"APISTD2RDFd1": data["APISTD2RDFd1"]})
        model.update({"APISTD2RDFd2": data["APISTD2RDFd2"]})
        model.update({"APISTD2RDAlphaFab": data["APISTD2RDAlphaFab"]})
        model.update({"APISTD2RDk": data["APISTD2RDk"]})

        return model

    def RayleighDampingCoefficients(self):
        damping = self.riser_model.cfg["FEASettings"]["Damping"][self.fea_type]
        trains = self.riser_model.cfg["EnvironmentLoad"][self.fea_type][
            self.loading_index]["Wave"]["WaveTrains"]
        return {
            "Name": damping["Name"],
            "Mode": damping["Mode"],
            "DampingRatio": damping["DampingRatio"],
            "Period1": _damping_period(damping, trains),
            "ApplyToGeometricStiffness": damping["ApplyToGeometricStiffness"],
        }

    def lineTypes(self, data):
        model = {}
        if data["Category"] == "General":
            model.update({"Name": data["Name"]})
            model.update({"Category": "General"})
            model.update({"OD": data["OD"]})
            model.update({"ID": data["ID"]})
            model.update({"CG": [0, 0]})
            model.update({"BulkModulus": "Infinity"})
            model.update({"MassPerUnitLength": data["MassPerUnitLength"]})
            model.update({"CompressionIsLimited": "No"})
            model.update({"AllowableTension": "~"})
            model.update({"MinRadius": ["~", "~"]})
            model.update({"EI": [data["EI"], "~"]})
            model.update({"EA": data["EA"]})
            model.update({"PoissonRatio": data["PoissonRatio"]})
            model.update({"GJ": data["GJ"]})
            model.update({"Cd": data["Cd"]})
            model.update({"Cl": 0})
            model.update({"NormalDragLiftDiameter": data["NormalDragLiftDiameter"]})
            model.update({"AxialDragLiftDiameter": data["AxialDragLiftDiameter"]})
            model.update({"Ca": data["Ca"]})
            model.update({"Cm": ["~", "~", "~"]})
            model.update({"ContactDiameter": "~"})
            model.update({"ClashStiffness": 0})
            model.update({"StressOD": data["StressOD"]})
            model.update({"StressID": data["StressID"]})
            model.update({"AllowableStress": "~"})
            model.update({"TensileStressLoadingFactor": 1})
            model.update({"BendingStressLoadingFactor": 1})
            model.update({"ShearStressLoadingFactor": 1})
            model.update({"TorsionalStressLoadingFactor": 1})
            model.update(
                {
                    "SeabedNormalFrictionCoefficient": data[
                        "SeabedNormalFrictionCoefficient"
                    ]
                }
            )
            model.update(
                {
                    "SeabedAxialFrictionCoefficient": data[
                        "SeabedAxialFrictionCoefficient"
                    ]
                }
            )
            model.update(
                {"RayleighDampingCoefficients": data["RayleighDampingCoefficients"]}
            )
            model.update({"CorrosionThickness": data["CorrosionThickness"]})
            model.update({"SMYS": data["SMYS"]})
            model.update(self.codeChecks(data))
            model.update({"Pen": data["Pen"]})
            # model.update({codeChecks(data)})
        elif data["Category"] == "Homogeneous Pipe":
            model.update({"Name": data["Name"]})
            model.update({"Category": data["Category"]})
            model.update({"OD": data["OD"]})
            model.update({"ID": data["ID"]})
            model.update({"MaterialDensity": data["MaterialDensity"]})
            model.update({"E": data["E"]})
            model.update({"PoissonRatio": data["PoissonRatio"]})
            model.update({"Cdn": data["Cdn"]})
            model.update({"Cdz": data["Cdz"]})
            model.update({"Cl": data["Cl"]})
            model.update({"Can": data["Can"]})
            model.update({"Caz": data["Caz"]})
            model.update(
                {
                    "SeabedNormalFrictionCoefficient": data[
                        "SeabedNormalFrictionCoefficient"
                    ]
                }
            )
            model.update(
                {
                    "SeabedAxialFrictionCoefficient": data[
                        "SeabedAxialFrictionCoefficient"
                    ]
                }
            )
            model.update({"ClashStiffness": 0})
            model.update({"AllowableStress": data["AllowableStress"]})
            model.update(
                {"RayleighDampingCoefficients": data["RayleighDampingCoefficients"]}
            )
            model.update({"CoatingThickness": 0})
            model.update({"LiningThickness": 0})
            model.update(self.codeChecks(data))
            model.update({"Pen": data["Pen"]})
        return model

    def lines(self):

        model = {}
        model.update({"Name": self.riser_model.riser_name})

        model.update({"IncludeTorsion": "No"})
        model.update({"TopEnd": "End A"})
        model.update({"DragFormulation": "Standard"})
        model.update({"StaticsVIV": "None"})
        model.update({"DynamicsVIV": "None"})
        model.update({"WaveCalculationMethod": "Specified by Environment"})

        if self.riser_model.riser_shape == "catenary":
            model = self.line_items_catenary(
                self.fea_type, self.loading_index, self.riser_model.cfg, model
            )
            model.update({"PyModel": "(none)"})
        if self.riser_model.riser_shape == "vertical":
            model.update(
                {
                    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzm, ConnectionDec, ConnectionGamma, ReleaseStage, ConnectionzRelativeTo": self.get_connection_definitions()
                }
            )
            model.update(
                {
                    "ConnectionStiffnessX, ConnectionStiffnessY": self.get_connection_stiffnesses()
                }
            )
            model.update(
                {
                    "LineType, Length, TargetSegmentLength": self.get_line_items_vertical()
                }
            )

            self.get_fj_line_definitions()
            model.update(
                {
                    "AttachmentType, Attachmentx, Attachmenty, Attachmentz, AttachmentzRel, AttachmentName": self.fj_line_definitions
                }
            )
            model.update({"PyModel": self.riser_model.py_model_name})

        model.update({"ContentsMethod": "Uniform"})
        model.update({"IncludeAxialContentsInertia": "Yes"})
        model.update(
            {"ContentsDensity": self.riser_model.cfg["Material"]["Fluid"]["Rho"] / 1000}
        )
        model.update({"ContentsPressureRefZ": "~"})
        model.update(
            {
                "ContentsPressure": self.riser_model.cfg["FEASettings"][
                    "DesignPressure"
                ]["Surface"]
                * KPA_PER_PSI
            }
        )
        model.update({"ContentsFlowRate": 0})
        model.update({"IncludedInStatics": "Yes"})
        model.update({"StaticsStep1": "Catenary"})

        if self.riser_model.riser_shape == "catenary":
            model.update({"IncludeSeabedFrictionInStatics": "Yes"})
            model.update({"LayAzimuth": self.global_lay_azimuth()})
            model.update({"AsLaidTension": 0})
        if self.riser_model.riser_shape == "vertical":
            model.update({"StaticsStep2": "Full Statics"})
            model.update({"NodePen": [1, "Solid", "$8080FF"]})
            model.update({"DrawShadedNodesAsSpheres": "Yes"})

        return model

    def global_lay_azimuth(self):
        """Global azimuth from the anchor towards the hang-off, in [0, 360) degrees.

        Orcina line statics: the line is laid "leading away from the bottom
        end", so the lay azimuth points from the anchor to the hang-off. The
        anchor lies at heading + lay_azimuth_to_vessel from the hang-off.
        """
        cfg = self.riser_model.cfg
        shape = "LazyWaveCatenaryDefinition" if cfg["default"]["Analysis"]["SLWR"] else "simpleCatenaryDefinition"
        heading = cfg["EnvironmentLoad"][self.fea_type][self.loading_index]["Vessel"]["Orientation"][2]
        towards_anchor = validate.finite("Vessel heading", heading) + validate.finite(
            "lay_azimuth_to_vessel", cfg[shape]["lay_azimuth_to_vessel"])
        return (towards_anchor + 180) % 360

    def customize_fj_types(self):
        self.fj_types = []
        for line_item_index in range(0, len(self.riser_model.stack_up_table)):
            if self.riser_model.stack_up_table.iloc[line_item_index]["Component"] in [
                "Upper FJ",
                "Lower FJ",
            ]:
                count = self.riser_model.stack_up_table.iloc[line_item_index]["No. Of. Joints"]
                if _has_joints(count):
                    component = self.riser_model.stack_up_table.iloc[line_item_index][
                        "Component"
                    ]
                    stiffness = Q_(
                        self.riser_model.project_flexible_joints[
                            self.riser_model.project_flexible_joints["Component"]
                            == component
                        ]["Rotational Stiffness"].values[0], 'ft * lbf'
                    ).to('kN * m').magnitude
                    self.fj_types.append(
                        {
                            "Name": component,
                            "BendStiffness": [stiffness, "~"],
                            "Pen": [7, "Solid", "Red"],
                        }
                    )

    def customize_py_models(self):
        self.py_models = []
        py_curves = []
        for (
            depth_below_seabed_item
        ) in self.riser_model.project_geotechnical.depth_below_seabed.unique():
            depth_geotechnical_data = self.riser_model.project_geotechnical[
                self.riser_model.project_geotechnical["depth_below_seabed"]
                == depth_below_seabed_item
            ]
            py_curve = {
                "DepthBelowSeabedFrom": depth_below_seabed_item,
                "ModelType": "P-y Table",
            }
            deflection_resistance = []
            for depth_geotechnical_data_index in range(0, len(depth_geotechnical_data)):
                deflection_resistance.append(
                    [
                        depth_geotechnical_data.iloc[depth_geotechnical_data_index][
                            "y"
                        ],
                        depth_geotechnical_data.iloc[depth_geotechnical_data_index][
                            "p"
                        ],
                    ]
                )

            py_curve.update({"Deflection, Resistance": deflection_resistance})
            py_curves.append(py_curve)

        py_model = {"Name": self.riser_model.py_model_name, "P-y Curves": py_curves}
        self.py_models.append(py_model)

    def _build_links(self):
        self.links = []
        # Tensioners and the support spring hold a top-tensioned (vertical)
        # riser. A catenary hangs from its vessel connection and has neither.
        if self.riser_model.riser_shape == "vertical":
            self.add_tensioners()
            self.add_support_spring()

    def add_support_spring(self):
        self.tensioner_vessel_locations(type="support_spring")
        tensioner_index = 0
        self.spring_properties(type="support_spring")
        link = {"Name": "support_spring", "LinkType": "Spring/Damper"}
        connection_array = []
        connection_array.append(
            [
                self.riser_model.host_name + "_vessel",
                self.tensioner_vessel_hang_off_locations[tensioner_index][0],
                self.tensioner_vessel_hang_off_locations[tensioner_index][1],
                self.tensioner_vessel_hang_off_locations[tensioner_index][2] + 40,
            ]
        )
        connection_array.append([self.riser_model.riser_name, 0, 0, 0, "End A"])
        link.update(
            {
                "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo": connection_array
            }
        )
        link.update({"ReleaseStage": "~"})
        link.update({"LinearSpring": "No"})
        link.update({"SpringLength, SpringTension": self.tensioner_spring_properties})
        link.update({"LinearDamper": "No"})
        link.update({"DamperVelocity, DamperTension": [[0, 0]]})
        link.update({"Pen": [1, "Solid", "Red"]})
        link.update({"ShadedDrawingDiameter": 0.25})
        self.links.append(link)

    def add_tensioners(self):
        self.tensioner_vessel_locations(type="tensioner")
        tensioner_bottom_distance_from_endA = float(
            self.stack_up_properties_df.iloc[
                self.riser_model.stack_up_table[
                    self.riser_model.stack_up_table["Component"] == "Tensioners"
                ].index[0]
            ]["component_bottom_elevation_from_end_A"]
        )
        tensioner_bottom_elevation_above_MSL = float(
            self.stack_up_properties_df.iloc[
                self.riser_model.stack_up_table[
                    self.riser_model.stack_up_table["Component"] == "Tensioners"
                ].index[0]
            ]["component_bottom_elevation_from_end_A"]
        )
        for tensioner_index in range(
            0, self.riser_model.project_tensioners["No.of Tensioners"].iloc[0]
        ):
            link = {
                "Name": "Tensioner" + str(tensioner_index),
                "LinkType": "Spring/Damper",
            }
            connection_array = []
            connection_array.append(
                [
                    self.riser_model.host_name + "_vessel",
                    self.tensioner_vessel_hang_off_locations[tensioner_index][0],
                    self.tensioner_vessel_hang_off_locations[tensioner_index][1],
                    self.tensioner_vessel_hang_off_locations[tensioner_index][2],
                ]
            )
            connection_array.append(
                [
                    self.riser_model.riser_name,
                    0,
                    0,
                    tensioner_bottom_distance_from_endA,
                    "End A",
                ]
            )
            # TODO utilize water depth and calculate the global coordinate of tensioner bottom. Calculate spring length and evaluate forces.
            # self.riser_model.water_depth
            link.update(
                {
                    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo": connection_array
                }
            )
            link.update({"ReleaseStage": "~"})
            link.update({"LinearSpring": "No"})
            self.spring_properties(type="tensioner", tensioner_index=tensioner_index)
            link.update(
                {"SpringLength, SpringTension": self.tensioner_spring_properties}
            )
            link.update({"LinearDamper": "No"})
            link.update({"DamperVelocity, DamperTension": [[0, 0]]})
            link.update({"Pen": [1, "Solid", "Red"]})
            link.update({"ShadedDrawingDiameter": 0.25})
            self.links.append(link)

    def tensioner_vessel_locations(self, type="tensioner"):
        self.tensioner_vessel_hang_off_locations = []

        moonpool_length = Q_(
            self.riser_model.project_tensioners["Row length"].iloc[0], 'ft'
        ).to('m').magnitude
        moonpool_breadth = Q_(
            self.riser_model.project_tensioners["Separation between rows"].iloc[0], 'ft'
        ).to('m').magnitude
        vertical_length_of_tensioner = Q_(
            self.riser_model.project_tensioners["vertical_length_of_tensioner"].iloc[0], 'ft'
        ).to('m').magnitude
        self.tensioner_bottom_elevation_above_MSL = float(
            self.stack_up_properties_df.iloc[
                self.riser_model.stack_up_table[
                    self.riser_model.stack_up_table["Component"] == "Tensioners"
                ].index[0]
            ]["elevation_above_MSL"]
        )
        tensioner_top_connection_elevation_above_msl = (
            self.tensioner_bottom_elevation_above_MSL + vertical_length_of_tensioner
        )

        self.riser_model.no_of_tensioners = self.riser_model.project_tensioners[
            "No.of Tensioners"
        ].iloc[0]
        if type == "tensioner":
            if self.riser_model.no_of_tensioners != 6:
                raise NotImplementedError(
                    "Hang-off positions are defined for 6 tensioners only, got "
                    f"{self.riser_model.no_of_tensioners}"
                )
            if self.riser_model.no_of_tensioners == 6:
                self.tensioner_vessel_hang_off_locations.append(
                    [
                        moonpool_length / 2,
                        moonpool_breadth / 2,
                        tensioner_top_connection_elevation_above_msl,
                    ]
                )
                self.tensioner_vessel_hang_off_locations.append(
                    [
                        moonpool_length / 2,
                        0,
                        tensioner_top_connection_elevation_above_msl,
                    ]
                )
                self.tensioner_vessel_hang_off_locations.append(
                    [
                        moonpool_length / 2,
                        -moonpool_breadth / 2,
                        tensioner_top_connection_elevation_above_msl,
                    ]
                )
                self.tensioner_vessel_hang_off_locations.append(
                    [
                        -moonpool_length / 2,
                        moonpool_breadth / 2,
                        tensioner_top_connection_elevation_above_msl,
                    ]
                )
                self.tensioner_vessel_hang_off_locations.append(
                    [
                        -moonpool_length / 2,
                        0,
                        tensioner_top_connection_elevation_above_msl,
                    ]
                )
                self.tensioner_vessel_hang_off_locations.append(
                    [
                        -moonpool_length / 2,
                        -moonpool_breadth / 2,
                        tensioner_top_connection_elevation_above_msl,
                    ]
                )

        elif type == "support_spring":
            self.tensioner_vessel_hang_off_locations.append(
                [
                    0,
                    0,
                    float(self.stack_up_properties_df.elevation_above_MSL.max()) + 30,
                ]
            )

    def spring_properties(self, type="tensioner", tensioner_index=0):
        self.tensioner_spring_properties = []

        if type == "tensioner":
            tensioner_stroke_range = (
                Q_(self.riser_model.project_tensioners["stroke_range"].iloc[0], 'ft').to('m').magnitude
            )
            # #4966: a down-stroke fraction outside 0..1 put the initial
            # position outside the stroke, so the extended length fell below
            # the initial one and the spring table lost its order.
            down_stroke = self.riser_model.initial_down_stroke
            if not (math.isfinite(down_stroke) and 0 <= down_stroke <= 1):
                raise ValueError(
                    "initial_down_stroke is a fraction of the stroke range, "
                    f"0 to 1; got {down_stroke!r}"
                )
            if not (math.isfinite(tensioner_stroke_range) and tensioner_stroke_range > 0):
                raise ValueError(
                    f"stroke_range must be finite and positive, got {tensioner_stroke_range!r}"
                )
            tensioner_initial_stroke_from_collapsed_length = (
                tensioner_stroke_range * self.riser_model.initial_down_stroke
            )
            tensioner_initial_stroke_from_extended_length = (
                tensioner_stroke_range - tensioner_initial_stroke_from_collapsed_length
            )

            distance_between_tensioner_ends = math.sqrt(
                self.tensioner_vessel_hang_off_locations[tensioner_index][0] ** 2
                + self.tensioner_vessel_hang_off_locations[tensioner_index][1] ** 2
                + (
                    self.tensioner_vessel_hang_off_locations[tensioner_index][2]
                    - self.tensioner_bottom_elevation_above_MSL
                )
                ** 2
            )

            total_stretch_of_riser = float(
                self.stack_up_properties_df["axial_stretch"].sum()
            )
            self.tensioner_spring_initial_length = (
                distance_between_tensioner_ends - total_stretch_of_riser
            )
            self.tensioner_spring_collapsed_length = (
                self.tensioner_spring_initial_length
                - tensioner_initial_stroke_from_collapsed_length
            )
            self.tensioner_spring_extended_length = (
                self.tensioner_spring_initial_length
                + tensioner_initial_stroke_from_extended_length
            )

            tensioner_system_stiffness = self.riser_model.project_tensioners[
                "Tensioner system stiffness"
            ].iloc[0]
            idividual_tensioner_stiffness = (
                tensioner_system_stiffness / self.riser_model.no_of_tensioners
            )
            initial_spring_force = (
                float(self.riser_model.total_tensioners_tension)
                / self.riser_model.no_of_tensioners
            )
            fully_collapsed_spring_force = (
                initial_spring_force
                - idividual_tensioner_stiffness
                * (tensioner_initial_stroke_from_collapsed_length)
            )
            fully_extended_spring_force = (
                initial_spring_force
                + idividual_tensioner_stiffness
                * (tensioner_initial_stroke_from_extended_length)
            )

            if self.riser_model.model_stroke_in_and_out_limits:
                self.tensioner_spring_properties.append([0.001, 0.01])
                self.tensioner_spring_properties.append(
                    [
                        self.tensioner_spring_collapsed_length * 0.97,
                        fully_collapsed_spring_force * 0.001,
                    ]
                )
                self.tensioner_spring_properties.append(
                    [
                        self.tensioner_spring_collapsed_length * 0.98,
                        fully_collapsed_spring_force / 5,
                    ]
                )
                self.tensioner_spring_properties.append(
                    [
                        self.tensioner_spring_collapsed_length * 0.99,
                        fully_collapsed_spring_force / 2,
                    ]
                )

            self.tensioner_spring_properties.append(
                [self.tensioner_spring_collapsed_length, fully_collapsed_spring_force]
            )
            self.tensioner_spring_properties.append(
                [self.tensioner_spring_initial_length, initial_spring_force]
            )
            self.tensioner_spring_properties.append(
                [self.tensioner_spring_extended_length, fully_extended_spring_force]
            )

            if self.riser_model.model_stroke_in_and_out_limits:
                self.tensioner_spring_properties.append(
                    [
                        self.tensioner_spring_extended_length * 1.01,
                        fully_extended_spring_force * 2,
                    ]
                )
                self.tensioner_spring_properties.append(
                    [
                        self.tensioner_spring_extended_length * 1.02,
                        fully_extended_spring_force * 4,
                    ]
                )
                self.tensioner_spring_properties.append(
                    [
                        self.tensioner_spring_extended_length * 1.03,
                        fully_extended_spring_force * 20,
                    ]
                )
                self.tensioner_spring_properties.append(
                    [
                        self.tensioner_spring_extended_length * 1.04,
                        fully_extended_spring_force * 100,
                    ]
                )
                self.tensioner_spring_properties.append(
                    [
                        self.tensioner_spring_extended_length * 1.05,
                        fully_extended_spring_force * 1000,
                    ]
                )

            # A down-stroke of exactly 0 or 1 puts the initial point on the
            # collapsed or extended point (the stroke offset is 0, so length
            # and tension are identical); one point is kept, as a repeated
            # length is not a valid table row.
            table = self.tensioner_spring_properties
            self.tensioner_spring_properties = [
                point for i, point in enumerate(table) if i == 0 or point != table[i - 1]
            ]
            self._check_spring_table(self.tensioner_spring_properties)

        elif type == "support_spring":
            # #4966: a NaN or infinite support tension was written to the
            # link table without notice; the tensioner table refuses it.
            support_tension = float(self.riser_model.total_support_tension)
            if not math.isfinite(support_tension):
                raise ValueError(
                    "total_support_tension must be finite, got "
                    f"{self.riser_model.total_support_tension!r}"
                )
            self.tensioner_spring_properties.append(
                [0, self.riser_model.total_support_tension]
            )
            self.tensioner_spring_properties.append(
                [50, self.riser_model.total_support_tension]
            )

    @staticmethod
    def _check_spring_table(table):
        """Refuse a tensioner spring table that is not finite and in order.

        A spring/damper link table gives tension against length; tension
        rises with extension, so lengths must increase strictly and the
        tension must not fall (#4966). Before this check, a NaN tension or
        stiffness, or a stiffness times stroke above the initial tension (a
        negative fully collapsed force, falling tension in the stroke-in
        limit rows), was written to the model without notice.
        """
        for length, tension in table:
            if not (math.isfinite(length) and math.isfinite(tension)):
                raise ValueError(f"tensioner spring table has a non-finite point {[length, tension]}")
        for (l0, t0), (l1, t1) in zip(table, table[1:]):
            if not l1 > l0:
                raise ValueError(
                    f"tensioner spring lengths must increase: {l0} then {l1}"
                )
            if t1 < t0:
                raise ValueError(
                    f"tensioner spring tension falls from {t0} to {t1} as the "
                    f"length grows from {l0} to {l1}"
                )

    def get_connection_definitions(self):
        connection_definitions = []
        connection_definitions.append(["Free", 0, 0, 25, 0, 180, 180, "~"])
        connection_definitions.append(
            [
                "Fixed",
                0,
                0,
                float(self.stack_up_properties_df["elevation_above_MSL"].min()),
                0,
                180,
                180,
                "~",
            ]
        )
        return connection_definitions

    def get_connection_stiffnesses(self):
        connection_stiffnesses = []
        connection_stiffnesses.append([])
        connection_stiffnesses.append([0, "~"])
        return connection_stiffnesses

    def get_fj_line_definitions(self):
        self.fj_line_definitions = []
        for line_item_index in range(0, len(self.riser_model.stack_up_table)):
            if self.riser_model.stack_up_table.iloc[line_item_index]["Component"] in [
                "Upper FJ",
                "Lower FJ",
            ]:
                count = self.riser_model.stack_up_table.iloc[line_item_index]["No. Of. Joints"]
                if _has_joints(count):
                    self.fj_line_definitions.append(
                        [
                            self.riser_model.stack_up_table.iloc[line_item_index][
                                "Component"
                            ],
                            0,
                            0,
                            float(
                                self.stack_up_properties_df.iloc[line_item_index][
                                    "component_bottom_elevation_from_end_A"
                                ]
                            ),
                            "End A",
                            self.riser_model.stack_up_table.iloc[line_item_index][
                                "Component"
                            ],
                        ]
                    )

    def get_line_items_vertical(self):
        self.line_items_vertical = []
        for line_item_index in range(0, len(self.riser_model.stack_up_table)):
            if self.riser_model.stack_up_table.iloc[line_item_index][
                "Component"
            ] not in ["Upper FJ", "Lower FJ", "Tensioners", "Support Spring"]:
                count = self.riser_model.stack_up_table.iloc[line_item_index]["No. Of. Joints"]
                if _has_joints(count):
                    self.line_items_vertical.append(
                        [
                            self.riser_model.stack_up_table.iloc[line_item_index][
                                "Component"
                            ],
                            Q_(self.riser_model.stack_up_table.iloc[line_item_index][
                                "Component Length"
                            ], 'ft').to('m').magnitude
                            * self.riser_model.stack_up_table.iloc[line_item_index][
                                "No. Of. Joints"
                            ],
                            float(
                                self.riser_model.stack_up_table.iloc[line_item_index][
                                    "FEA Segment Length"
                                ]
                            ),
                        ]
                    )

        return self.line_items_vertical

    def VariableData(self, data):
        model = {}
        for i in range(0, len(data)):
            if data[i]["Type"] == "BendingConnectionStiffness":
                model["BendingConnectionStiffness"] = []
                model["BendingConnectionStiffness"].append(
                    self.BendingConnectionStiffness(data[i])
                )
            elif data[i]["Type"] == "LineTypeOuterDiameter":
                model["LineTypeOuterDiameter"] = []
                model["LineTypeOuterDiameter"].append(
                    self.LineTypeOuterDiameter(data[i])
                )

        return model

    def BendingConnectionStiffness(self, data):
        model = {}

        model.update({"Name": data["Name"]})
        model.update({"IndependentValue, DependentValue": data["FlexJointStiffness"]})

        return model

    def LineTypeOuterDiameter(self, data):
        model = {}

        model.update({"Name": data["Name"]})
        model.update(
            {
                "IndependentValue, DependentValue": [
                    [0, data["ThickEndOD"]],
                    [data["ProfileLength"], data["ThinEndOD"]],
                ]
            }
        )

        return model

    def vessels(self):

        customData = {
            "Draught": self.riser_model.cfg["EnvironmentLoad"][self.fea_type][
                self.loading_index
            ]["Vessel"]["Draft"],
            "InitialPosition": self.riser_model.cfg["EnvironmentLoad"][self.fea_type][
                self.loading_index
            ]["Vessel"]["InitialPosition"],
            "Orientation": self.riser_model.cfg["EnvironmentLoad"][self.fea_type][
                self.loading_index
            ]["Vessel"]["Orientation"],
        }

        model = {}

        model.update({"Name": self.riser_model.host_name + "_vessel"})
        model.update({"VesselType": self.riser_model.host_name})
        model.update({"Draught": customData["Draught"]})
        model.update({"Length": "~"})
        model.update({"InitialPosition": customData["InitialPosition"]})
        model.update({"Orientation": customData["Orientation"]})
        model.update({"IncludedInStatics": "None"})
        model.update({"PrimaryMotion": "None"})
        model.update({"SuperimposedMotion": "Displacement RAOs + Harmonic Motion"})
        model.update({"IncludeAppliedLoads": "No"})
        model.update({"IncludeWaveLoad1stOrder": "No"})
        model.update({"IncludeWaveDriftLoad2ndOrder": "No"})
        model.update({"IncludeWaveDriftDamping": "No"})
        model.update({"IncludeSumFrequencyLoad": "No"})
        model.update({"IncludeAddedMassAndDamping": "No"})
        model.update({"IncludeManoeuvringLoad": "No"})
        model.update({"IncludeOtherDamping": "No"})
        model.update({"IncludeCurrentLoad": "No"})
        model.update({"IncludeWindLoad": "No"})

        return model

    def winches(self, data):
        pass

    def groups(self, data):
        pass

    def WriteOrcaflexModel(self, Files):
        keys, parts = set(), []
        for fragment in Files:
            if isinstance(fragment, (str, Path)):
                fragment, text = _fragment_text(fragment)
            else:
                text = None
            if not isinstance(fragment, dict) or keys & fragment.keys():
                raise ValueError("Expected disjoint OrcaFlex model mappings")
            keys |= fragment.keys()
            if text is None and fragment:
                text = no_alias_safe_dump(_native(fragment), sort_keys=False)
            parts.append(text or "")
        document = "".join(parts)
        if set(yaml.safe_load(document) or {}) != keys:
            raise ValueError("OrcaFlex model fragments do not join into one mapping")
        with open(self.riser_model.cfg["Analysis"]["fe_filename"], "w", encoding="utf-8") as f:
            f.write(document)
        print(
            'Successfully write file: "{0}"'.format(
                self.riser_model.cfg["Analysis"]["fe_filename"]
            )
        )

    def _check_loads(self, cfg, FEAType):
        """Check the wave periods of every load before any case is written."""
        damping = cfg["FEASettings"]["Damping"][FEAType]
        for load in cfg["EnvironmentLoad"][FEAType]:
            trains = load["Wave"]["WaveTrains"]
            _wave_data(trains)
            _damping_period(damping, trains)

    def build_model(self, shear7_flag):
        """Build enabled riser loads with distinct model and configuration paths.

        shear7_flag is a Python bool. Each load needs a first wave train with a
        nonempty filename component as Name and wave data accepted by _check_loads.
        The vessel fragment may be a mapping or a file.
        """
        if not isinstance(shear7_flag, bool):
            raise TypeError("shear7_flag must be a boolean")
        original = self.riser_model
        cfg = original.cfg
        fea_type = original.fea_type
        catenary = original.riser_shape == "catenary"
        if catenary:
            flags = cfg["default"]["Analysis"]
        elif original.riser_shape == "vertical":
            flags = cfg["default"]["analysis"]["loading_type"]
        else:
            return
        if not flags[fea_type]:
            return

        self._check_loads(cfg, fea_type)
        names = []
        for load in cfg["EnvironmentLoad"][fea_type]:
            name = load["Wave"]["WaveTrains"][0].get("Name")
            if not isinstance(name, str) or not name.strip() or "/" in name or "\\" in name:
                raise ValueError("Wave train Name must be a nonempty filename component")
            names.append(name)

        analysis = cfg["Analysis"]
        prefix = Path(analysis["fe_folder"]) / analysis["file_name"]
        result = str(Path(analysis["result_folder"]) / analysis["file_name"])
        raos = cfg["default"].get("analysis", {}).get("host", {}).get("raos", {})
        if catenary:
            fragment = raos.get(
                fea_type, f"src/digitalmodel/tests/test_data/catenary_riser/VesselTypes_{fea_type}.yml"
            )
            cases = [
                (kind, index, f"{prefix}_{kind}_FE_{name}{suffix}.yml")
                for kind, suffix in (("SLWR", ""), ("SCR", "_FE")) if flags[kind]
                for index, name in enumerate(names)
            ]
            if not cases:
                return
            check_outputs(_fragment_paths([fragment]), [result + ".yml"] + [
                filename for _, _, filename in cases
            ])
            # Build every requested shape before writing the first case.
            built = []
            try:
                for kind, index, filename in cases:
                    case = copy(original)
                    case.loading_index = index
                    settings = {**flags, "SCR": kind == "SCR", "SLWR": kind == "SLWR"}
                    case.cfg = {**cfg, "default": {**cfg["default"], "Analysis": settings}}
                    self.orcaflex_model(case)
                    built.append((filename, self.model1, self.model2))
            finally:
                self.riser_model = original
            for filename, model1, model2 in built:
                analysis["fe_filename"] = filename
                self.WriteOrcaflexModel([model1, fragment, model2])
        else:
            fragment = raos[fea_type]
            ordinary = [f"{prefix}_{name}_FE.yml" for name in names]
            shear7 = []
            # VIV runs both builds. Reserve both sets before either mesh is written.
            if shear7_flag or flags.get("VIV"):
                shear7 = [f"{prefix}_{name}_shear7_FE.yml" for name in names]
                if len(names) == 1:
                    shear7 = [f"{prefix}_shear7_FE.yml"]
            check_outputs(_fragment_paths([fragment]), [result + ".yml", *ordinary, *shear7])
            for index, filename in enumerate(shear7 if shear7_flag else ordinary):
                analysis["fe_filename"] = filename
                original.loading_index = index
                self.orcaflex_model(original)
                self.WriteOrcaflexModel([self.model1, fragment, self.model2])

        SaveData().saveDataYaml(cfg, result, False)
        logging.info("Wrote riser configuration %s.yml", result)

    def line_items_catenary(self, FEAType, LoadingIndex, data, model):
        vessel = data["EnvironmentLoad"][FEAType][LoadingIndex]["Vessel"]
        vessels = getattr(self, "model2", {}).get("Vessels")
        vessel_name = vessels[0]["Name"] if vessels else "Vessel1"
        hangoff = data["LazyWaveCatenaryDefinition"]["Hangoff"]
        dx, dy = rotate_to_global(
            (hangoff["from_midship"], hangoff["from_centerline"]), vessel["Orientation"][2]
        )
        origin = vessel.get("InitialPosition", (0, 0))
        x, y = origin[0] + dx, origin[1] + dy
        if data["default"]["Analysis"]["SLWR"]:
            absolute_orientation_angle_of_riser = (
                data["EnvironmentLoad"][FEAType][LoadingIndex]["Vessel"]["Orientation"][
                    2
                ]
                + data["LazyWaveCatenaryDefinition"]["lay_azimuth_to_vessel"]
            )
            distance_from_hangoff_to_TDP = (
                data["lazyWaveCatenaryResult"]["Summary"]["HangoffToTDP"]["X"]
                + data["LazyWaveCatenaryDefinition"]["TDPToAnchor"]
                + data["FEASettings"]["AnchorAdjustment"]["SLWR"]
            )
            model.update(
                {
                    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzm, ConnectionDec, ConnectionGamma, ReleaseStage": [
                        [
                            vessel_name,
                            data["LazyWaveCatenaryDefinition"]["Hangoff"][
                                "from_midship"
                            ],
                            data["LazyWaveCatenaryDefinition"]["Hangoff"][
                                "from_centerline"
                            ],
                            data["LazyWaveCatenaryDefinition"]["Hangoff"]["above_keel"],
                            data["LazyWaveCatenaryDefinition"]["lay_azimuth_to_vessel"],
                            180
                            - data["LazyWaveCatenaryDefinition"]["declinationAngle"],
                            data["FEASettings"]["EndOrientation"]["SLWR"]["A"]["Gamma"],
                            "~",
                        ],
                        [
                            "Anchored",
                            x + distance_from_hangoff_to_TDP * math.cos(math.radians(absolute_orientation_angle_of_riser)),
                            y + distance_from_hangoff_to_TDP * math.sin(math.radians(absolute_orientation_angle_of_riser)),
                            Q_(data["MainPipe"]["InsulationSection"]["OD"], 'inch').to('m').magnitude / 2,
                            data["LazyWaveCatenaryDefinition"]["lay_azimuth_to_vessel"],
                            data["FEASettings"]["EndOrientation"]["SLWR"]["B"][
                                "Declination"
                            ],
                            data["FEASettings"]["EndOrientation"]["SLWR"]["B"]["Gamma"],
                            "~",
                        ],
                    ]
                }
            )
        if data["default"]["Analysis"]["SCR"]:
            absolute_orientation_angle_of_riser = (
                data["EnvironmentLoad"][FEAType][LoadingIndex]["Vessel"]["Orientation"][
                    2
                ]
                + data["simpleCatenaryDefinition"]["lay_azimuth_to_vessel"]
            )
            distance_from_hangoff_to_TDP = (
                data["catenaryResult"]["X"]
                + data["simpleCatenaryDefinition"]["TDPToAnchor"]
                + data["FEASettings"]["AnchorAdjustment"]["SCR"]
            )
            model.update(
                {
                    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzm, ConnectionDec, ConnectionGamma, ReleaseStage": [
                        [
                            vessel_name,
                            data["LazyWaveCatenaryDefinition"]["Hangoff"][
                                "from_midship"
                            ],
                            data["LazyWaveCatenaryDefinition"]["Hangoff"][
                                "from_centerline"
                            ],
                            data["LazyWaveCatenaryDefinition"]["Hangoff"]["above_keel"],
                            data["simpleCatenaryDefinition"]["lay_azimuth_to_vessel"],
                            180 - data["simpleCatenaryDefinition"]["declinationAngle"],
                            data["FEASettings"]["EndOrientation"]["SCR"]["A"]["Gamma"],
                            "~",
                        ],
                        [
                            "Anchored",
                            x + distance_from_hangoff_to_TDP * math.cos(math.radians(absolute_orientation_angle_of_riser)),
                            y + distance_from_hangoff_to_TDP * math.sin(math.radians(absolute_orientation_angle_of_riser)),
                            Q_(data["MainPipe"]["InsulationSection"]["OD"], 'inch').to('m').magnitude / 2,
                            data["simpleCatenaryDefinition"]["lay_azimuth_to_vessel"],
                            data["FEASettings"]["EndOrientation"]["SCR"]["B"][
                                "Declination"
                            ],
                            data["FEASettings"]["EndOrientation"]["SCR"]["B"]["Gamma"],
                            "~",
                        ],
                    ]
                }
            )
        model.update(
            {
                "ConnectionStiffnessX, ConnectionStiffnessY": [
                    [
                        data["FEASettings"]["FlexJointStiffness"]["ConnectionLabel"],
                        data["FEASettings"]["FlexJointStiffness"]["ConnectionLabel"],
                    ],
                    [0, "~"],
                ]
            }
        )
        if data["default"]["Analysis"]["SLWR"]:
            SLWR_L_Before_tdp = (
                data["lazyWaveCatenaryResult"]["Summary"]["BuoyancyToTouchDown"]["S"]
                - 30
                - data["FEASettings"]["Mesh"]["BeforeTDP"]["L"]
            )
            if SLWR_L_Before_tdp > 0:
                model.update(
                    {
                        "LineType, Length, TargetSegmentLength": [
                            [
                                "FJExtension1",
                                data["LazyWaveCatenaryDefinition"]["TaperJoint"]["L"],
                                data["FEASettings"]["Mesh"]["Top"]["Size"],
                            ],
                            ["MainPipe", 2, data["FEASettings"]["Mesh"]["Top"]["Size"]],
                            [
                                "MainPipe",
                                2,
                                data["FEASettings"]["Mesh"]["Top"]["Size"] * 2,
                            ],
                            [
                                "MainPipe",
                                data["FEASettings"]["Mesh"]["Top"]["L"]
                                - data["LazyWaveCatenaryDefinition"]["TaperJoint"]["L"]
                                - 4,
                                data["FEASettings"]["Mesh"]["Top"]["Size"] * 2 * 2,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Top"]["Size"] * 4 * 2,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Top"]["Size"] * 8 * 2,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Top"]["Size"] * 16 * 2,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Top"]["Size"] * 24 * 2,
                            ],
                            [
                                "MainPipe",
                                data["lazyWaveCatenaryResult"]["Summary"][
                                    "HangOffToBuoyancy"
                                ]["S"]
                                - data["FEASettings"]["Mesh"]["Top"]["L"]
                                - 80,
                                20,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"] * 6,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"] * 4,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"] * 2,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"],
                            ],
                            [
                                "BuoyPipeStartEnd",
                                2,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"],
                            ],
                            [
                                "BuoyPipe",
                                data["lazyWaveCatenaryResult"]["Summary"]["Buoyancy"][
                                    "S"
                                ]
                                - 4,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"],
                            ],
                            [
                                "BuoyPipeStartEnd",
                                2,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"],
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"],
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"] * 2,
                            ],
                            [
                                "MainPipe",
                                data["lazyWaveCatenaryResult"]["Summary"][
                                    "BuoyancyToTouchDown"
                                ]["S"]
                                - 30
                                - data["FEASettings"]["Mesh"]["BeforeTDP"]["L"],
                                5,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["BeforeTDP"]["Size"] * 4,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["BeforeTDP"]["Size"] * 2,
                            ],
                            [
                                "MainPipe",
                                data["FEASettings"]["Mesh"]["BeforeTDP"]["L"] - 10,
                                data["FEASettings"]["Mesh"]["BeforeTDP"]["Size"],
                            ],
                            [
                                "MainPipe",
                                data["FEASettings"]["Mesh"]["AfterTDP"]["L"] - 10,
                                data["FEASettings"]["Mesh"]["AfterTDP"]["Size"],
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["AfterTDP"]["Size"] * 2,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["AfterTDP"]["Size"] * 4,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["AfterTDP"]["Size"] * 8,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["AfterTDP"]["Size"] * 16,
                            ],
                            [
                                "MainPipe",
                                data["LazyWaveCatenaryDefinition"]["TDPToAnchor"]
                                - 30
                                - data["FEASettings"]["Mesh"]["AfterTDP"]["L"],
                                20,
                            ],
                        ]
                    }
                )
            else:
                model.update(
                    {
                        "LineType, Length, TargetSegmentLength": [
                            [
                                "FJExtension1",
                                data["LazyWaveCatenaryDefinition"]["TaperJoint"]["L"],
                                data["FEASettings"]["Mesh"]["Top"]["Size"],
                            ],
                            ["MainPipe", 2, data["FEASettings"]["Mesh"]["Top"]["Size"]],
                            [
                                "MainPipe",
                                2,
                                data["FEASettings"]["Mesh"]["Top"]["Size"] * 2,
                            ],
                            [
                                "MainPipe",
                                data["FEASettings"]["Mesh"]["Top"]["L"]
                                - data["LazyWaveCatenaryDefinition"]["TaperJoint"]["L"]
                                - 4,
                                data["FEASettings"]["Mesh"]["Top"]["Size"] * 2 * 2,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Top"]["Size"] * 4 * 2,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Top"]["Size"] * 8 * 2,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Top"]["Size"] * 16 * 2,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Top"]["Size"] * 24 * 2,
                            ],
                            [
                                "MainPipe",
                                data["lazyWaveCatenaryResult"]["Summary"][
                                    "HangOffToBuoyancy"
                                ]["S"]
                                - data["FEASettings"]["Mesh"]["Top"]["L"]
                                - 80,
                                20,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"] * 6,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"] * 4,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"] * 2,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"],
                            ],
                            [
                                "BuoyPipeStartEnd",
                                2,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"],
                            ],
                            [
                                "BuoyPipe",
                                data["lazyWaveCatenaryResult"]["Summary"]["Buoyancy"][
                                    "S"
                                ]
                                - 4,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"],
                            ],
                            [
                                "BuoyPipeStartEnd",
                                2,
                                data["FEASettings"]["Mesh"]["Buoyancy"]["Size"],
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["BeforeTDP"]["Size"] * 2,
                            ],
                            [
                                "MainPipe",
                                data["lazyWaveCatenaryResult"]["Summary"][
                                    "BuoyancyToTouchDown"
                                ]["S"]
                                - 10,
                                data["FEASettings"]["Mesh"]["BeforeTDP"]["Size"],
                            ],
                            [
                                "MainPipe",
                                data["FEASettings"]["Mesh"]["AfterTDP"]["L"] - 10,
                                data["FEASettings"]["Mesh"]["AfterTDP"]["Size"],
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["AfterTDP"]["Size"] * 2,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["AfterTDP"]["Size"] * 4,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["AfterTDP"]["Size"] * 8,
                            ],
                            [
                                "MainPipe",
                                10,
                                data["FEASettings"]["Mesh"]["AfterTDP"]["Size"] * 16,
                            ],
                            [
                                "MainPipe",
                                data["LazyWaveCatenaryDefinition"]["TDPToAnchor"]
                                - 30
                                - data["FEASettings"]["Mesh"]["AfterTDP"]["L"],
                                20,
                            ],
                        ]
                    }
                )
        if data["default"]["Analysis"]["SCR"]:
            model.update(
                {
                    "LineType, Length, TargetSegmentLength": [
                        [
                            "FJExtension1",
                            data["LazyWaveCatenaryDefinition"]["TaperJoint"]["L"],
                            data["FEASettings"]["Mesh"]["Top"]["Size"],
                        ],
                        ["MainPipe", 2, data["FEASettings"]["Mesh"]["Top"]["Size"]],
                        ["MainPipe", 2, data["FEASettings"]["Mesh"]["Top"]["Size"] * 2],
                        [
                            "MainPipe",
                            data["FEASettings"]["Mesh"]["Top"]["L"]
                            - data["LazyWaveCatenaryDefinition"]["TaperJoint"]["L"]
                            - 4,
                            data["FEASettings"]["Mesh"]["Top"]["Size"] * 2,
                        ],
                        [
                            "MainPipe",
                            10,
                            data["FEASettings"]["Mesh"]["Top"]["Size"] * 4,
                        ],
                        [
                            "MainPipe",
                            10,
                            data["FEASettings"]["Mesh"]["Top"]["Size"] * 8,
                        ],
                        [
                            "MainPipe",
                            10,
                            data["FEASettings"]["Mesh"]["Top"]["Size"] * 16,
                        ],
                        [
                            "MainPipe",
                            10,
                            data["FEASettings"]["Mesh"]["Top"]["Size"] * 24,
                        ],
                        [
                            "MainPipe",
                            data["catenaryResult"]["S"]
                            - data["FEASettings"]["Mesh"]["Top"]["L"]
                            - data["FEASettings"]["Mesh"]["BeforeTDP"]["L"]
                            - 40,
                            5,
                        ],
                        [
                            "MainPipe",
                            10,
                            data["FEASettings"]["Mesh"]["BeforeTDP"]["Size"] * 2,
                        ],
                        [
                            "MainPipe",
                            data["FEASettings"]["Mesh"]["BeforeTDP"]["L"] - 10,
                            data["FEASettings"]["Mesh"]["BeforeTDP"]["Size"],
                        ],
                        [
                            "MainPipe",
                            data["FEASettings"]["Mesh"]["AfterTDP"]["L"] - 10,
                            data["FEASettings"]["Mesh"]["AfterTDP"]["Size"],
                        ],
                        [
                            "MainPipe",
                            10,
                            data["FEASettings"]["Mesh"]["AfterTDP"]["Size"] * 2,
                        ],
                        [
                            "MainPipe",
                            10,
                            data["FEASettings"]["Mesh"]["AfterTDP"]["Size"] * 4,
                        ],
                        [
                            "MainPipe",
                            10,
                            data["FEASettings"]["Mesh"]["AfterTDP"]["Size"] * 8,
                        ],
                        [
                            "MainPipe",
                            10,
                            data["FEASettings"]["Mesh"]["AfterTDP"]["Size"] * 16,
                        ],
                        [
                            "MainPipe",
                            data["simpleCatenaryDefinition"]["TDPToAnchor"]
                            - 30
                            - data["FEASettings"]["Mesh"]["AfterTDP"]["L"],
                            20,
                        ],
                    ]
                }
            )
        return model

    def variable_data(self):
        # variable_data_1 = {"Type": "BendingConnectionStiffness",
        #                "Name": "FJProfile",
        #                "FlexJointStiffness": data['FEASettings']['FlexJointStiffness'][FEAType]}
        # variable_data_2 = {"Type": "LineTypeOuterDiameter",
        #                "Name": "FJExtension",
        #                "ProfileLength": data['LazyWaveCatenaryDefinition']['TaperJoint']['L'],
        #                "ThickEndOD": (data['MainPipe']['SteelSection']['ID'] + 2 *
        #                               data['LazyWaveCatenaryDefinition']['TaperJoint']['ThickendThickness']) * 0.0254,
        #                "ThinEndOD": (data['MainPipe']['SteelSection']['OD']) * 0.0254}
        # customData.append(variable_data_1)
        # customData.append(variable_data_2)
        pass
