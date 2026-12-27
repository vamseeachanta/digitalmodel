import copy
import os
import warnings
from collections import OrderedDict

from assetutilities.common.saveData import saveDataYaml
from assetutilities.common.yml_utilities import ymlInput
from assetutilities.common.utilities import add_cwd_to_filename

from digitalmodel.common import validate


def _depths(initial, deltas, elevation=False):
    """Depth cases and their file-name parts.

    ``initial`` and every delta must be finite real numbers (NumPy integers
    accepted); a NaN would name every case "nan" and repeat the files.
    """
    validate.finite("initial elevation", initial)
    cases = []
    seen = set()
    for index, delta in enumerate(deltas):
        validate.finite(f"delta_elevations[{index}]", delta)
        value = initial + delta if elevation else delta - initial
        name = str(int(value)) if float(value).is_integer() else str(value)
        if elevation:
            name = name.zfill(5 if delta < 0 else 4)
        if value in seen or name in {case[1] for case in cases}:
            raise ValueError(f"Duplicate installation depth {value}")
        seen.add(value)
        cases.append((delta, name))
    return cases


class OrcInstallation:
    """Legacy OrcaFlex installation model generator.

    .. deprecated::
        Use ``CampaignSpec`` from
        ``digitalmodel.solvers.orcaflex.modular_generator.schema.campaign``
        instead. This class will be removed in a future release.
    """

    def __init__(self):
        warnings.warn(
            "OrcInstallation is deprecated. Use CampaignSpec from "
            "digitalmodel.solvers.orcaflex.modular_generator.schema.campaign "
            "instead.",
            DeprecationWarning,
            stacklevel=2,
        )

    def create_model_for_water_depth(self, cfg):
        self.cfg = cfg

        cfg_str = cfg["structure"]

        #     Read in the base model file(s)
        ref_model_file_name = cfg_str["reference_model_file"]
        ref_model_file_name = add_cwd_to_filename(ref_model_file_name, os.getcwd())
        ref_model_file = OrderedDict(ymlInput(ref_model_file_name))
        ref_elevation_filename = cfg_str["reference_elevation_file"]
        ref_elevation_filename = add_cwd_to_filename(
            ref_elevation_filename, os.getcwd()
        )
        ref_elevation_file = OrderedDict(ymlInput(ref_elevation_filename))

        initial = ref_elevation_file["6DBuoys"][cfg_str["6DBuoys"][0]]["InitialZ"]
        for delta_elevation, elevation_str in _depths(initial, cfg_str["delta_elevations"], True):
            model_file = OrderedDict(BaseFile=cfg_str["BaseFile"])
            orc_object = "6DBuoys"
            self.update_elevation_for_orc_object(
                cfg_str, model_file, ref_elevation_file, delta_elevation, orc_object
            )
            orc_object = "3DBuoys"
            self.update_elevation_for_orc_object(
                cfg_str, model_file, ref_elevation_file, delta_elevation, orc_object
            )

            orc_object = "Lines"
            self.update_lines_for_installation(
                cfg_str, model_file, ref_model_file, delta_elevation, orc_object
            )

            file_base_name = "_el_" + elevation_str + "m"
            file_name = os.path.join(
                cfg["Analysis"]["analysis_root_folder"], file_base_name
            )
            saveDataYaml(model_file, file_name, default_flow_style="OrderedDumper")

            # Generate another new model with appropriate mudmat orientation
            model_str_orientation = OrderedDict({})
            model_str_orientation.update({"BaseFile": file_base_name + ".yml"})
            model_str_orientation.update(
                {"6DBuoys": {cfg_str["6DBuoys"][0]: {"InitialRotation3": 0}}}
            )

            file_base_name = "_el_" + elevation_str + "m" + "_str_orentation"
            file_name = os.path.join(
                cfg["Analysis"]["analysis_root_folder"], file_base_name
            )
            saveDataYaml(
                model_str_orientation, file_name, default_flow_style="OrderedDumper"
            )

            # Generate new model with appropriate final model name
            model_file = OrderedDict({})
            model_file.update({"BaseFile": file_base_name + ".yml"})
            file_base_name = "el_" + elevation_str + "m"
            file_name = os.path.join(
                cfg["Analysis"]["analysis_root_folder"], file_base_name
            )
            saveDataYaml(model_file, file_name, default_flow_style="OrderedDumper")

        return self.cfg

    def update_lines_for_installation(
        self, cfg_str, model_file, ref_model_file, delta_elevation, orc_object
    ):
        if orc_object in cfg_str and len(cfg_str[orc_object]) > 0:
            for line in cfg_str[orc_object]:
                line_dict = OrderedDict({})
                for line_item_key in line:
                    if "name" in line_item_key:
                        pass
                    elif "TargetSegmentLength" in line_item_key:
                        line_dict.update({line_item_key: line[line_item_key]})
                    elif line_item_key.startswith(("EndA", "EndB")):
                        value = ref_model_file[orc_object][line["name"]][line_item_key]
                        if line_item_key in ("EndAZ", "EndBZ"):
                            value += delta_elevation
                        line_dict[line_item_key] = value
                    elif "length_index" in line_item_key:
                        length_index = line[line_item_key]

                        sections = ref_model_file[orc_object][line["name"]]["Sections"]
                        if type(length_index) is not int or not 1 <= length_index <= len(sections):
                            raise ValueError("length_index must identify a one-based line section")
                        ref_line_length = sections[length_index - 1]["Length"]
                        line_length = ref_line_length + abs(delta_elevation)
                        line_dict.update(
                            {"Length[" + str(length_index) + "]": line_length}
                        )
                    else:
                        raise KeyError(
                            "Key not found in line item. Programming/library updates required."
                        )

                model_file.setdefault(orc_object, {})[line["name"]] = line_dict

    def update_elevation_for_orc_object(
        self, cfg_str, model_file, ref_elevation_file, delta_elevation, orc_object
    ):
        if orc_object in cfg_str and len(cfg_str[orc_object]) > 0:
            for buoy in cfg_str[orc_object]:
                reference_elevation = ref_elevation_file[orc_object][buoy]["InitialZ"]
                model_file.setdefault(orc_object, {})[buoy] = {
                    "InitialZ": reference_elevation + delta_elevation
                }

    def create_installation_depth_model(self, cfg=None):
        if cfg is None:
            raise ValueError("cfg is None")

        model_file = OrderedDict(ymlInput(cfg["reference_elevation_file"]))
        file_directory = os.path.dirname(cfg["reference_elevation_file"])

        initial = model_file["6DBuoys"][cfg["structure"]]["InitialZ"]
        for delta_elevation, depth in _depths(initial, cfg["delta_elevations"]):
            model_file_updated = copy.deepcopy(model_file)
            model_file_updated["6DBuoys"][cfg["structure"]][
                "InitialZ"
            ] -= delta_elevation
            model_file_updated["3DBuoys"][cfg["masterlink"]][
                "InitialZ"
            ] -= delta_elevation
            model_file_updated["Lines"][cfg["crane_wire"]]["EndBZ"] -= delta_elevation
            model_file_updated["Lines"][cfg["intermediate_sling"]][
                "EndBZ"
            ] -= delta_elevation
            model_file_updated["Lines"][cfg["crane_wire"]][
                "Length[2]"
            ] += delta_elevation

            file_name = os.path.join(file_directory, f"{cfg['output_basefile']}_{depth}m")
            saveDataYaml(
                model_file_updated, file_name, default_flow_style="OrderedDumper"
            )

    def create_installation_depth_model2(self, cfg=None):
        # For this function, the entire Line object should be defined to avoid serious redefining errors else Orcaflex will assign default LineType to the undefined parameters
        if cfg is None:
            raise ValueError("cfg is None")

        model_file = OrderedDict(ymlInput(cfg["reference_elevation_file"]))
        file_directory = os.path.dirname(cfg["reference_elevation_file"])

        initial = model_file["6DBuoys"][cfg["structure"]]["InitialZ"]
        for delta_elevation, depth in _depths(initial, cfg["delta_elevations"]):
            model_file_updated = copy.deepcopy(model_file)
            model_file_updated["6DBuoys"][cfg["structure"]][
                "InitialZ"
            ] -= delta_elevation
            model_file_updated["3DBuoys"][cfg["masterlink"]][
                "InitialZ"
            ] -= delta_elevation
            model_file_updated["Lines"][cfg["crane_wire"]]["EndBZ"] -= delta_elevation
            if cfg["intermediate_sling"] is not None:
                model_file_updated["Lines"][cfg["intermediate_sling"]][
                    "EndBZ"
                ] -= delta_elevation
            model_file_updated["Lines"][
                # TODO Covert this index into array parameter in yaml input file
                cfg["crane_wire"]
            ]["Sections"][1]["Length"] += delta_elevation

            file_name = os.path.join(file_directory, f"{cfg['output_basefile']}_{depth}m")
            saveDataYaml(
                model_file_updated, file_name, default_flow_style="OrderedDumper"
            )
