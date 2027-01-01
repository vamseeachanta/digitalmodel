from assetutilities.common.path_resolver import PathResolver
# #5219: routed through the orcaflex_api gate instead of `import OrcFxAPI`, so
# importing this module never loads the binding before
# orcaflex_api.configure() can select the OrcaFlex version.
from digitalmodel.solvers.orcaflex.orcaflex_api import available as _orcfxapi_available
from digitalmodel.solvers.orcaflex.orcaflex_api import lazy_api as _orcfxapi_lazy_api

from loguru import logger
import os
import pandas as pd
from digitalmodel.solvers.orcaflex.orcaflex_utilities import OrcaflexUtilities
from digitalmodel.solvers.orcaflex.orcaflex_objects import OrcaFlexObjects

OrcFxAPI = _orcfxapi_lazy_api() if _orcfxapi_available() else None
if OrcFxAPI is None:
    print('OrcaFlex license not available. Run on different computer')

ou = OrcaflexUtilities()  # noqa
of_objects = OrcaFlexObjects()  # noqa


class AllVars:
    def __init__(self, cfg=None):
        # Paths written in this run, including calls that bypass router().
        self._written = set()

    def router(self, cfg):
        """Run one export from a configuration mapping.

        When enabled, input_files.sim must be a list or tuple of nonblank
        text paths or PathLike objects with distinct case-insensitive stems.
        """
        self._written.clear()
        orcaflex_license_flag = ou.is_orcaflex_available()
        if not orcaflex_license_flag:
            print("Orcaflex license not available.")

        analysis_flag = False
        if (
            "all_vars" in cfg["orcaflex"]["postprocess"]
            and cfg["orcaflex"]["postprocess"]["all_vars"]["flag"]
        ):
            analysis_flag = True
        if not analysis_flag:
            return cfg

        sim_files = cfg["file_management"]["input_files"]["sim"]
        # Exports are named by file stem in one result folder, so storm/case.sim
        # and calm/case.sim would overwrite each other. Refuse before writing.
        if not isinstance(sim_files, (list, tuple)):
            raise TypeError("sim must be a list or tuple of paths")
        stems = {}
        for sim_file in sim_files:
            if not isinstance(sim_file, (str, os.PathLike)):
                raise TypeError(f"sim file must be a path, got {sim_file!r}")
            path = os.fspath(sim_file)
            stem = os.path.splitext(os.path.basename(path))[0]
            if not isinstance(path, str) or not stem.strip() or "\0" in path:
                raise ValueError(f"Invalid sim file path: {sim_file!r}")
            if stem.casefold() in stems:
                raise ValueError(
                    f"{stems[stem.casefold()]} and {sim_file} share the export label "
                    f"{stem!r}; give the simulation files distinct names"
                )
            stems[stem.casefold()] = sim_file
        var_data_all_files = []
        for fileIndex in range(0, len(sim_files)):
            file_name = sim_files[fileIndex]

            var_data_dict = self.get_var_data_by_model(cfg, file_name)
            if var_data_dict is not None:
                var_data_all_files.append(var_data_dict)

        return var_data_all_files

    def get_var_data_by_model(self, cfg, file_name):
        model_dict = ou.get_model_and_metadata(file_name=file_name)
        model = model_dict["model"]

        var_data_dict = None
        if model is None:
            logger.error(f"No model could be loaded from {file_name}")
        else:
            base_name = os.path.basename(file_name)
            file_label, _ = os.path.splitext(base_name)
            object_dict = of_objects.get_model_objects(model)
            object_df = object_dict["object_df"]
            var_data_dict = self.get_var_data(cfg, model, object_df, file_label)
            var_data_dict.update({"file_name": file_name})
            var_data_dict.update({"file_label": file_label})

        return var_data_dict

    def get_var_data(self, cfg, model, object_df, file_label):
        """
        Get the variable data for an object_df.
        OrcFxAPI.ResultType:
            TimeHistory = 0
            RangeGraph = 1
            LinkedStatistics = 2
            FrequencyDomain = 3
        """
        output_dict = {}
        var_data_StaticResult = self.get_var_data_StaticResult(
            cfg, model, object_df, file_label
        )

        output_dict["StaticResult"] = var_data_StaticResult
        output_dict["TimeHistory"] = None
        output_dict["RangeGraph"] = None
        output_dict["LinkedStatistics"] = None
        output_dict["FrequencyDomain"] = None

        return output_dict

    def get_var_data_StaticResult(self, cfg, model, object_df, file_label):
        output_dict = self.initialize_var_data_output_dict(object_df)

        for df_index in range(0, len(object_df)):
            object_df_row = object_df.iloc[df_index]
            ObjectName = object_df_row["ObjectName"]
            object = model[ObjectName]

            # Get the variable names
            objectExtra = None
            objectExtraName = None
            
            # Handle missing or None object.type.name gracefully
            try:
                if object is not None and hasattr(object, 'type') and object.type is not None and hasattr(object.type, 'name'):
                    if object.type.name == "Line":
                        objectExtra = OrcFxAPI.oeEndB
                        objectExtraName = "EndB"
                else:
                    print(f"Warning: Object {ObjectName} has invalid type, skipping Line-specific settings")
            except Exception as e:
                print(f"Warning: Error accessing object.type.name for {ObjectName}: {str(e)}")

            var_df_dict = of_objects.get_object_vars(
                cfg, model, object, objectExtra, ResultType=None
            )
            VarNames = var_df_dict["VarNames"]

            # Get variable Data
            try:
                if objectExtra is not None:
                    VarData = object.StaticResult(VarNames, objectExtra)
                else:
                    VarData = object.StaticResult(VarNames)

                data_df_row = [file_label, ObjectName, objectExtraName] + list(VarData)
                df_columns = ["file_label", "ObjectName", "objectExtraName"] + VarNames
                VarData_df = pd.DataFrame(columns=df_columns)
                VarData_df.loc[0] = data_df_row
            except Exception as e:
                # Log as debug instead of error to reduce noise for expected missing static results
                logger.debug(
                    f"StaticResult not available for {object_df_row['ObjectName']}: {e}"
                )
                VarData_df = pd.DataFrame()

            ObjectTypeName = object_df_row["ObjectTypeName"]
            ObjectTypeName_df = output_dict[ObjectTypeName].copy()
            ObjectTypeName_df = pd.concat([ObjectTypeName_df, VarData_df], axis=0)
            output_dict[ObjectTypeName] = ObjectTypeName_df.copy()

        # Save the variable data to a file
        self.save_var_data(cfg, output_dict)

        return output_dict

    def initialize_var_data_output_dict(self, object_df):
        """
        Initialize the output dictionary for the object_df.
        """
        output_dict = {}

        ObjectTypeNames = list(object_df["ObjectTypeName"].unique())

        for objectTypeName in ObjectTypeNames:
            output_dict[objectTypeName] = pd.DataFrame()

        return output_dict

    def save_var_data(self, cfg, output_dict):
        """
        Save the variable data to a file.
        """
        # Save the variable data to a file
        for object_type in output_dict.keys():
            var_data_df = output_dict[object_type]
            if not var_data_df.empty:
                result_folder = cfg["Analysis"]["result_folder"]
                file_name = cfg["Analysis"]["file_name_for_overwrite"]
                file_label = var_data_df["file_label"].iloc[0]
                output_name = f"{file_name}_{file_label}_{object_type}_var_data.csv"
                output_file = os.path.join(result_folder, output_name)
                key = os.path.normcase(os.path.abspath(output_file))
                if key in self._written:
                    raise ValueError(
                        f"{output_name} was already written in this run; "
                        "two simulations share the export label"
                    )
                var_data_df.to_csv(output_file, index=False)
                self._written.add(key)
                logger.info(
                    f"Saved variable data for {object_type} " f"to {output_name}"
                )
