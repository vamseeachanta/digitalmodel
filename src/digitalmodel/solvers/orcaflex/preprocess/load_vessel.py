import os
from loguru import logger

from assetutilities.common.utilities import is_file_valid_func

from digitalmodel.solvers.orcaflex import orcaflex_api

# Through the orcaflex_api gate, so importing this module loads no binding.
OrcFxAPI = orcaflex_api.lazy_api()


class LoadVessel:
    def __init__(self):
        pass

    def router(self, cfg):
        settings = cfg["orcaflex"]["preprocess"]["load_vessel"]
        # "input_prgram" is the spelling this key has had; both are read.
        program = settings.get("input_program", settings.get("input_prgram"))
        if program != "aqwa":
            # #4951: any other program used to be skipped without a message.
            raise ValueError(
                f"load_vessel input_program {program!r} is not supported; "
                "only 'aqwa' is"
            )
        self.aqwa_groups(cfg)

        return cfg

    def aqwa_groups(self, cfg):
        # The groups stand next to the other settings, or in the older
        # top-level "preprocess" block.
        groups = cfg["orcaflex"]["preprocess"]["load_vessel"].get("groups")
        if groups is None:
            older = (cfg.get("preprocess") or {}).get("load_vessel") or {}
            groups = older.get("groups")
        if not groups:
            raise ValueError("load_vessel has no groups: nothing to import")
        for group in groups:
            self.aqwa_group_item(cfg, group)

    def aqwa_group_item(self, cfg, group):
        """
        AQWA import on to a template with existing data
        """

        input_file = group["input_file"]
        output_template = group["output_template"]
        output_file = group["output_file"]

        analysis_root_folder = cfg["Analysis"]["analysis_root_folder"]
        file_is_valid, input_file = is_file_valid_func(input_file, analysis_root_folder)

        if not file_is_valid:
            raise Exception(f"File not found: {group['input_file']}")

        file_is_valid, output_template = is_file_valid_func(
            output_template, analysis_root_folder
        )
        if not file_is_valid:
            raise Exception(
                "Output Template for vessel import not found: "
                f"{group['output_template']}"
            )

        if not orcaflex_api.available():
            raise RuntimeError(
                "OrcaFlex license not available. Run on different computer"
            )

        model = OrcFxAPI.Model(output_template, threadCount=1)
        importFileType = OrcFxAPI.iftAQWA
        vt_names = group["vt_names"]

        bodyMaps = []
        for vt_name in vt_names:
            bodyMaps.append(
                OrcFxAPI.VesselTypeDataDiffractionImportBodyMap(vt_name, "Draught1")
            )
        bodyMaps = tuple(bodyMaps)

        multibodyGroupName = group["multibodyGroupName"]
        requestedData = (
            OrcFxAPI.vdtStructure,
            OrcFxAPI.vdtLoadRAOs,
            OrcFxAPI.vdtStiffnessAddedMassDamping,
            # OrcFxAPI.vdtOtherDamping,
            OrcFxAPI.vdtDisplacementRAOs,
            OrcFxAPI.vdtNewmanQTFs,
            OrcFxAPI.vdtFullQTFs,
            # OrcFxAPI.vdtSymmetry,
            # OrcFxAPI.vdtDrawing
        )
        calculationMethods = ("lmHaskind",)

        success, messages = model.ImportVesselTypeData(
            input_file,
            importFileType,
            bodyMaps,
            calculationMethods,
            vt_names,
            multibodyGroupName,
            requestedData,
            clearExistingData=False,
        )

        logger.warning(f"AQWA data import: {messages}")

        if success:
            output_file_name = os.path.join(analysis_root_folder, output_file)
            model.SaveData(output_file_name)
        else:
            logger.error(f"Failed to import AQWA data: {messages}")
            raise Exception(f"Failed to import AQWA data: {input_file}")
