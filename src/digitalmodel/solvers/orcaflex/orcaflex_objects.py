# Standard library imports
import logging
import math
from numbers import Real

import pandas as pd

# Third party imports
# #3838: routed through the facade instead of `import OrcFxAPI`. A module-scope
# import binds the DLL before OrcFxAPIConfig.setLibPath() can select a version,
# and this module is on the import path of the package __init__.
from digitalmodel.solvers.orcaflex.orcaflex_api import available, lazy_api

OrcFxAPI = lazy_api() if available() else None
if OrcFxAPI is None:
    print("OrcaFlex license not available. Run on different computer")


_END_NAMES = ("End A", "End B", "Touchdown")


def _arc_lengths(ArcLength):
    """The one or two arc lengths of a range, as finite non-negative numbers.

    #4966: three or more values used to select the whole line, and NaN, a
    negative arc length or a range from a larger to a smaller arc length went
    to the solver unchecked.
    """
    if len(ArcLength) not in (1, 2):
        raise ValueError(
            f"ArcLength {list(ArcLength)!r} must give one arc length or a start and an end"
        )
    values = []
    for value in ArcLength:
        try:
            number = float(value)
        except (TypeError, ValueError):
            raise ValueError(f"ArcLength {value!r} is not a number") from None
        if not math.isfinite(number) or number < 0:
            raise ValueError(f"ArcLength {value!r} is not a finite arc length >= 0")
        values.append(value)
    if len(values) == 2 and float(values[0]) > float(values[1]):
        raise ValueError(f"ArcLength range {values!r} starts after it ends")
    return values


def _period_times(times):
    """Start and end times of a specified period, checked finite and in order."""
    numbers = []
    for value in times:
        if isinstance(value, bool):
            raise ValueError(f"Simulation period time {value!r} is not a number")
        try:
            number = float(value)
        except (TypeError, ValueError):
            raise ValueError(f"Simulation period time {value!r} is not a number") from None
        if not math.isfinite(number):
            raise ValueError(f"Simulation period time {value!r} is not finite")
        numbers.append(number)
    if numbers[0] > numbers[-1]:
        raise ValueError(f"Simulation period {list(times)!r} starts after it ends")


def _end_name(name):
    """'End A', 'End B' or 'Touchdown' named in ``name``, else None."""
    for end in _END_NAMES:
        if name == end:
            return end
    return None


class OrcaFlexObjects:
    def __init__(self) -> None:
        pass

    def get_orcaflex_objects(self, model_dict, cfg):
        model = model_dict["model"]
        OrcFXAPIObject = self.get_OrcFXAPIObject(model, cfg)

        TimePeriod = self.get_SimulationPeriod(cfg, model_dict)

        ArcLengthArray, arclengthRange = self.get_arc_length_objects(cfg)

        objectExtra = None
        if OrcFXAPIObject is not None:
            objectExtra, arclengthRange_objectExtra = self.get_objectExtra(
                cfg, OrcFXAPIObject
            )
            if arclengthRange is None:
                arclengthRange = arclengthRange_objectExtra

        VariableName = None
        if "Variable" in cfg and OrcFXAPIObject is not None:
            VariableName = cfg["Variable"]

        Statistic_Type = None
        if "Statistic_Type" in cfg and OrcFXAPIObject is not None:
            Statistic_Type = cfg["Statistic_Type"]

        return (
            OrcFXAPIObject,
            TimePeriod,
            arclengthRange,
            objectExtra,
            VariableName,
            Statistic_Type,
        )

    def get_arc_length_objects(self, cfg):
        ArcLengthArray = []
        if "ArcLength" in cfg:
            ArcLengthArray = cfg["ArcLength"]

        # #4951: a bad ArcLength used to fall back to get_ArcLengthObject([]),
        # which lacks the cfg argument, so the user saw a TypeError instead of
        # the real error. Falling back to the whole line would also silently
        # report a different location. The original error now propagates.
        arclengthRange = self.get_ArcLengthObject(ArcLengthArray, cfg)

        return ArcLengthArray, arclengthRange

    def get_ArcLengthObject(self, ArcLength, cfg):

        arclengthRange = None
        if cfg.get("objectExtra"):
            selector = cfg["objectExtra"][0]
            if selector != "Section" and (_end_name(selector) is None or len(cfg["objectExtra"]) != 1):
                raise ValueError(f"Invalid objectExtra {cfg['objectExtra']!r}")
            if ArcLength and ArcLength != selector:
                raise ValueError("Conflicting locations in objectExtra and ArcLength, give one")
            if selector == "End A":
                arclengthRange = OrcFxAPI.oeEndA
            elif selector == "End B":
                arclengthRange = OrcFxAPI.oeEndB
            elif selector == "Touchdown":
                arclengthRange = OrcFxAPI.oeTouchdown

        if ArcLength is None:
            pass
        elif type(ArcLength) is str:
            if ArcLength == "End A":
                arclengthRange = OrcFxAPI.oeEndA
            elif ArcLength == "End B":
                arclengthRange = OrcFxAPI.oeEndB
            elif ArcLength == "Touchdown":
                arclengthRange = OrcFxAPI.oeTouchdown
            else:
                raise ValueError(
                    f"ArcLength {ArcLength!r} is not 'End A', 'End B' or 'Touchdown'"
                )

        elif len(ArcLength) == 0:
            # No arc length: the end named in objectExtra, or the whole line.
            pass
        else:
            if arclengthRange is not None:
                # #4966: the arc lengths used to replace the end named in
                # objectExtra without a word.
                raise ValueError(
                    f"objectExtra {cfg['objectExtra'][0]!r} and ArcLength "
                    f"{list(ArcLength)!r} both give the location; give one"
                )
            values = _arc_lengths(ArcLength)
            arclengthRange = OrcFxAPI.arSpecifiedArclengths(values[0], values[-1])

        return arclengthRange

    def get_OrcFXAPIObject(self, model, cfg):
        OrcFXAPIObject = None
        OrcFXAPIObject = None
        if "ObjectName" in cfg:
            objectName = cfg["ObjectName"]
        else:
            logging.debug(
                f"function input configuration does not have objectName: {cfg}"
            )
            raise Exception("function input configuration does not have objectName")
            logging.debug(
                f"function input configuration does not have objectName: {cfg}"
            )
            raise Exception("function input configuration does not have objectName")

        try:
            OrcFXAPIObject = model[objectName]
        except Exception as e:
            logging.warning(f"Object '{objectName}' not found in model: {str(e)}")

        return OrcFXAPIObject

    def get_SimulationPeriod(self, cfg, model_dict):
        start_time = model_dict["start_time"]
        termination_time = model_dict["current_time"]

        TimePeriod = None
        if "SimulationPeriod" in cfg:
            SimulationPeriod = cfg["SimulationPeriod"]

            if type(SimulationPeriod) is str:
                if SimulationPeriod == "StaticState":
                    TimePeriod = OrcFxAPI.PeriodNum.StaticState
                elif SimulationPeriod == "WholeSimulation":
                    TimePeriod = OrcFxAPI.PeriodNum.WholeSimulation
                elif SimulationPeriod == "LatestWave":
                    TimePeriod = OrcFxAPI.PeriodNum.LatestWave
                else:
                    raise ValueError("Could not specify time period for simulation")
            elif type(SimulationPeriod) is list:
                if len(SimulationPeriod) == 2:
                    if SimulationPeriod[0] is not None:
                        start_time = SimulationPeriod[0]
                    if SimulationPeriod[1] is not None:
                        termination_time = SimulationPeriod[1]

                    TimePeriod = self.get_TimePeriodObject(
                        [start_time, termination_time]
                    )
                elif len(SimulationPeriod) == 1:
                    TimePeriod = self.get_TimePeriodObject(SimulationPeriod)
                else:
                    # #4966: any other length used to give no period at all.
                    raise ValueError(
                        f"SimulationPeriod {SimulationPeriod!r} must give one time "
                        "or a start and an end"
                    )
            else:
                TimePeriod = self.get_TimePeriodObject(SimulationPeriod)

        return TimePeriod

    def get_TimePeriodObject(self, SimulationPeriod):
        """Gets an OrcaFlex time period object based on simulation period settings

        Args:
            SimulationPeriod: Simulation period configuration

        Returns:
            OrcaFlex time period object
        """
        # #4966: a number used to reach len() first and raise TypeError; a
        # name of one or two characters was read as a pair of times.
        named = {
            "StaticState": "StaticState",
            "WholeSimulation": "WholeSimulation",
            "LatestWave": "LatestWave",
        }
        if isinstance(SimulationPeriod, str):
            if SimulationPeriod not in named:
                raise ValueError(
                    f"Could not specify time period for simulation: {SimulationPeriod!r}"
                )
            return getattr(OrcFxAPI.PeriodNum, named[SimulationPeriod])
        if isinstance(SimulationPeriod, (int, float)) and not isinstance(SimulationPeriod, bool):
            SimulationPeriod = [SimulationPeriod]
        if isinstance(SimulationPeriod, (list, tuple)) and len(SimulationPeriod) in (1, 2):
            _period_times(SimulationPeriod)
            TimePeriodObject = OrcFxAPI.SpecifiedPeriod(
                SimulationPeriod[0], SimulationPeriod[-1]
            )
        else:
            raise ValueError(
                f"Could not specify time period for simulation: {SimulationPeriod!r}"
            )

        return TimePeriodObject

    def get_objectExtra(self, cfg, OrcFXAPIObject):
        """
        There are 10s (84 or more) of object types in OrcaFlex.
        Example commands below:
            List: list(OrcFxAPI.ObjectType.__dict__.keys())
            Count: len(list(OrcFxAPI.ObjectType.__dict__.keys()))
            Print: print(list(OrcFxAPI.ObjectType.__dict__.keys())

            #TODO update ObjectExtra to using OrcFxAPI native types rather than external input
        """

        objectExtra = None
        arclengthRange = None

        if "Support" in cfg["Variable"]:
            if "SupportIndex" in cfg:
                objectExtra = OrcFxAPI.oeSupport(SupportIndex=cfg["SupportIndex"])
            else:
                logging.info(
                    "SupportIndex not implemented fully. Edit definition to get acceptance."
                )
                raise Exception(
                    "SupportIndex not implemented fully. Edit definition to get acceptance."
                )

        if cfg.get("objectExtra"):
            self.get_ArcLengthObject(cfg.get("ArcLength"), cfg)
        elif cfg["Variable"] == "Rigid Pipe":
            return self.get_objectExtra_rigid_pipe(cfg), None

        if (
            "objectExtra" in cfg
            and cfg["objectExtra"] is not None
            and len(cfg["objectExtra"]) > 0
        ):
            if cfg["objectExtra"][0] == "Section":
                sections = cfg["objectExtra"][1] if len(cfg["objectExtra"]) > 1 else []
                if len(sections) not in (1, 2):
                    # #4966: no section or three sections used to give no
                    # location, so the whole line was read.
                    raise ValueError(
                        f"objectExtra Section {sections!r} must give one section "
                        "or a first and a last section"
                    )
                objectExtra = OrcFxAPI.arSpecifiedSections(
                    FromSection=sections[0],
                    ToSection=sections[-1],
                )
            elif _end_name(cfg["objectExtra"][0]) == "End A":
                objectExtra = OrcFxAPI.oeEndA
            elif _end_name(cfg["objectExtra"][0]) == "End B":
                objectExtra = OrcFxAPI.oeEndB
            elif _end_name(cfg["objectExtra"][0]) == "Touchdown":
                objectExtra = OrcFxAPI.oeTouchdown
            else:
                # #4966: an unknown name used to give no location at all.
                raise ValueError(
                    f"objectExtra {cfg['objectExtra'][0]!r} is not 'Section', "
                    "'End A', 'End B' or 'Touchdown'"
                )
            arclengthRange = objectExtra

        elif cfg.get("ArcLength"):
            ArcLength = cfg["ArcLength"]
            if isinstance(ArcLength, str):
                end = _end_name(ArcLength)
                if end is None:
                    raise ValueError(
                        f"ArcLength {ArcLength!r} is not 'End A', 'End B' or 'Touchdown'"
                    )
                objectExtra = {"End A": OrcFxAPI.oeEndA, "End B": OrcFxAPI.oeEndB,
                               "Touchdown": OrcFxAPI.oeTouchdown}[end]
            else:
                values = _arc_lengths(ArcLength)
                if len(values) == 1:
                    objectExtra = OrcFxAPI.oeLine(ArcLength=values[0])
                else:
                    arclengthRange = OrcFxAPI.arSpecifiedArclengths(*values)

        if OrcFXAPIObject.type == OrcFxAPI.ObjectType.Vessel:
            objectExtra = self.get_objectExtra_vessel(cfg)

        return objectExtra, arclengthRange

    def get_objectExtra_vessel(self, cfg):
        if "Position" in cfg:
            Position = cfg["Position"]
        else:
            Position = [0, 0, 0]
            # #4966: logged at debug level, so a result at the vessel origin
            # was reported without a trace that no position was given.
            logging.warning(
                "Position not defined for vessel result %r; using the vessel origin [0, 0, 0]",
                cfg.get("Variable"),
            )

        if (not isinstance(Position, (list, tuple)) or len(Position) != 3
                or any(isinstance(x, bool) or not isinstance(x, Real) or not math.isfinite(x)
                       for x in Position)):
            raise ValueError("Vessel Position requires three finite coordinates")
        objectExtra = OrcFxAPI.oeVessel(*Position)

        return objectExtra

    def get_objectExtra_rigid_pipe(self, cfg_time_series):
        objectExtra = None
        if cfg_time_series.__contains__("ArcLength"):
            ArcLength = cfg_time_series["ArcLength"][0]
            RadialPos_text = cfg_time_series["RadialPos"]
            if RadialPos_text == "Outer":
                RadialPos = 1
            elif RadialPos_text == "Inner":
                RadialPos = 0
            else:
                # #4966: any other value used to raise UnboundLocalError.
                raise ValueError(f"RadialPos {RadialPos_text!r} is not 'Outer' or 'Inner'")
            Theta = cfg_time_series["Theta"]
            objectExtra = OrcFxAPI.oeLine(
                ArcLength=ArcLength, RadialPos=RadialPos, Theta=Theta
            )
        else:
            Location = cfg_time_series["Location"]
            objectExtra = OrcFxAPI.oeEnvironment(Location[0], Location[1], Location[2])

        return objectExtra

    def get_input_data_variable_name(self, cfg, OrcFXAPIObject, VariableName):
        if "ObjectName" in cfg:
            objectName = cfg["ObjectName"]
        else:
            raise Exception("Model does not have the objectName")

        if objectName == "Environment":
            if type(VariableName) is list:
                VariableName_0 = VariableName[0]
                if len(VariableName) == 1:
                    SelectedCurrentIndex = 0
                    if "RefCurrent" in VariableName_0:
                        # SelectedCurrentIndex = OrcFXAPIObject.SelectedCurrentIndex
                        OrcFXAPIObject.SelectedCurrent = OrcFXAPIObject.ActiveCurrent
                    VariableName = [VariableName_0, SelectedCurrentIndex]

        return OrcFXAPIObject, VariableName

    def get_model_objects(self, model):
        object_df = pd.DataFrame(columns=["ObjectType", "ObjectName", "ObjectTypeName"])
        objects = model.objects
        
        # Handle missing or None objects gracefully
        object_types = []
        object_names = []
        object_type_names = []
        
        for object in objects:
            try:
                if object is not None and hasattr(object, 'type') and object.type is not None:
                    object_types.append(int(object.type))
                    object_names.append(object.name if object.name is not None else "Unknown")
                    object_type_names.append(object.type.name if hasattr(object.type, 'name') and object.type.name is not None else "Unknown")
                else:
                    # Skip objects that are None or have invalid type
                    print(f"Warning: Skipping invalid object: {object}")
                    continue
            except Exception as e:
                print(f"Warning: Error processing object {object}: {str(e)}")
                continue
        
        object_df["ObjectType"] = object_types
        object_df["ObjectName"] = object_names
        object_df["ObjectTypeName"] = object_type_names

        output_dict = {"object_df": object_df}

        return output_dict

    def get_object_vars(self, cfg, model, object, objectExtra, ResultType):
        """
        Get the variable data for an object.
        """

        output_dict = {}
        var_df = pd.DataFrame(columns=["VarName", "VarUnits", "FullName"])

        try:
            vardetails = object.varDetails(objectExtra=objectExtra)
            var_df["VarName"] = [vardetail.VarName for vardetail in vardetails]
            var_df["VarUnits"] = [vardetail.VarUnits for vardetail in vardetails]
            var_df["FullName"] = [vardetail.FullName for vardetail in vardetails]
        except Exception as e:
            logging.debug(f"Error getting variable details: {e}")

        output_dict["var_df"] = var_df

        VarNames_parameter_keys = list(cfg["parameters"]["VarNames"].keys())
        VarNames = []
        
        # Handle missing or None object.type.name gracefully
        try:
            if object is not None and hasattr(object, 'type') and object.type is not None and hasattr(object.type, 'name'):
                object_type_name = object.type.name
                if object_type_name in VarNames_parameter_keys:
                    VarNames = cfg["parameters"]["VarNames"][object_type_name]
                else:
                    VarNames = list(var_df["VarName"])
            else:
                print(f"Warning: Object has invalid type, using default VarNames from var_df")
                VarNames = list(var_df["VarName"])
        except Exception as e:
            print(f"Warning: Error accessing object.type.name: {str(e)}, using default VarNames")
            VarNames = list(var_df["VarName"])

        output_dict["VarNames"] = VarNames

        return output_dict
