import os
import math
from digitalmodel.solvers.orcaflex.utils.installation import line_length_override
from assetutilities.common.update_deep import update_deep_dictionary

from assetutilities.common.yml_utilities import ymlInput
from assetutilities.common.data import SaveData

from assetutilities.common.utilities import is_file_valid_func

from digitalmodel.solvers.orcaflex.orcaflex_linetypes import OrcaflexLineTypes
from digitalmodel.solvers.orcaflex.vessel_reference_point import vessel_origin

save_data = SaveData()
olt = OrcaflexLineTypes()


class Lower2ndEnd:
    def __init__(self):
        pass

    def installation_phase(self, cfg, phase):
        for step in phase["step"]:
            self.installation_step(cfg, step)

        return cfg

    def installation_step(self, cfg, step):
        installation_step_dict = {}

        installation_step_dict = update_deep_dictionary(
            installation_step_dict, {"includefile": step["includefile"]}
        )
        for target_settings in step["target"]:
            target_dict = self.get_target_result(cfg, target_settings, step)
            installation_step_dict = update_deep_dictionary(
                installation_step_dict, target_dict
            )

        # Write step file
        analysis_root_folder = cfg["Analysis"]["analysis_root_folder"]
        filename_path = os.path.join(analysis_root_folder, step["name"])
        save_data.saveDataYaml(
            installation_step_dict, filename_path, default_flow_style=False
        )

    def get_target_result(self, cfg, target_settings, step_cfg):
        if target_settings["type"] == "line_length":
            return self.get_target_line_length(cfg, target_settings)
        elif target_settings["type"] == "reference_distance":
            return self.get_target_reference_distance(cfg, target_settings, step_cfg)
        else:
            raise NotImplementedError("Target type not implemented.")

    def get_target_line_length(self, cfg, target_settings):
        reference_file = target_settings["reference_file"]
        analysis_root_folder = cfg["Analysis"]["analysis_root_folder"]
        file_is_valid, reference_file = is_file_valid_func(
            reference_file, analysis_root_folder
        )
        reference_file_yml = ymlInput(reference_file)
        return line_length_override(reference_file_yml, target_settings)

    def get_target_reference_distance(self, cfg, target_settings, step_cfg):

        lay_direction = cfg["installation"]["lay_direction"]
        reference_distance_definition = cfg["installation"][
            "reference_distance_definition"
        ]
        installation_vessel_reference_location = cfg["installation"][
            "installation_vessel"
        ]["reference_location"]
        reference_distance = target_settings["value"]

        keychain_target_vessel = target_settings["keychain_target_vessel"]

        initial_heading = target_settings["initial_heading"]
        lay_point = (
            reference_distance_definition[0]
            + reference_distance * math.cos(math.radians(lay_direction)),
            reference_distance_definition[1]
            + reference_distance * math.sin(math.radians(lay_direction)),
        )
        initial_x, initial_y = vessel_origin(
            lay_point, installation_vessel_reference_location, initial_heading
        )

        dict = {}
        dict = update_deep_dictionary(
            dict,
            {
                keychain_target_vessel[0]: {
                    keychain_target_vessel[1]: {
                        "InitialX": round(initial_x, 1),
                        "InitialY": round(initial_y, 1),
                        "InitialHeading": round(initial_heading, 1),
                    }
                }
            },
        )

        if any(target_settings.get(key) for key in (
            "keychain_target_line", "keychain_target_6DBuoys", "keychain_target_3DBuoys"
        )):
            lengths = [t for t in step_cfg["target"] if t.get("type") == "line_length"]
            if len(lengths) > 1:
                lines = {key[1] for key in target_settings.get("keychain_target_line") or []}
                lengths = [t for t in lengths if t.get("keychain_target", [None, None])[1] in lines]
            if len(lengths) != 1:
                raise ValueError("lowering requires one unambiguous line_length target")
            elevation = -20 - lengths[0]["value"]

        keychain_target_line = target_settings.get("keychain_target_line", None)
        if keychain_target_line:
            endbx = initial_x
            endby = initial_y
            endbz = elevation
            for keychain_target_line_item in keychain_target_line:
                dict = update_deep_dictionary(
                    dict,
                    {
                        "Lines": {
                            keychain_target_line_item[1]: {
                                "EndBX": round(endbx, 1),
                                "EndBY": round(endby, 1),
                                "EndBZ": round(endbz, 1),
                            }
                        }
                    },
                )

        keychain_target_6DBuoys = target_settings.get("keychain_target_6DBuoys", None)
        if keychain_target_6DBuoys:
            buoy_initial_x = initial_x
            buoy_initial_y = initial_y
            buoy_initial_z = elevation
            for keychain_target_6DBuoys_item in keychain_target_6DBuoys:
                dict = update_deep_dictionary(
                    dict,
                    {
                        "6DBuoys": {
                            keychain_target_6DBuoys_item[1]: {
                                "InitialX": round(buoy_initial_x, 1),
                                "InitialY": round(buoy_initial_y, 1),
                                "InitialZ": round(buoy_initial_z, 1),
                            }
                        }
                    },
                )

        keychain_target_3DBuoys = target_settings.get("keychain_target_3DBuoys", None)
        if keychain_target_3DBuoys:
            buoy_initial_x = initial_x
            buoy_initial_y = initial_y
            buoy_initial_z = elevation

            for keychain_target_3DBuoys_item in keychain_target_3DBuoys:
                dict = update_deep_dictionary(
                    dict,
                    {
                        "3DBuoys": {
                            keychain_target_3DBuoys_item[1]: {
                                "InitialX": round(buoy_initial_x, 1),
                                "InitialY": round(buoy_initial_y, 1),
                                "InitialZ": round(buoy_initial_z, 1),
                            }
                        }
                    },
                )

        return dict
