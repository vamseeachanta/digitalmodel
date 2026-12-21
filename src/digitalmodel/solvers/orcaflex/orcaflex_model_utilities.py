from collections import OrderedDict
from pathlib import Path

from assetutilities.common.yml_utilities import WorkingWithYAML

wwy = WorkingWithYAML()


class OrcaflexModelUtilities:
    def __init__(self):
        pass

    def get_6d_buoy_template(self):
        library_name = "digitalmodel"
        library_yaml_cfg = {
            "filename": "base_configs/modules/code_dnvrph103/6d_buoy_template.yml",
            "library_name": library_name,
        }
        buoy_6d_template = wwy.get_library_yaml_file(library_yaml_cfg)

        return buoy_6d_template

    def get_umbilical_LineType_template(self, template_file=None):
        return self._supplied_template(template_file, "umbilical line type")

    def get_wave_template(self, template_file=None):
        return self._supplied_template(template_file, "wave")

    def get_current_template(self, template_file=None):
        return self._supplied_template(template_file, "current")

    @staticmethod
    def _supplied_template(template_file, kind):
        """Read a template from the caller's file. The package does not contain these.

        Export one from an OrcaFlex model as YAML, so its default values come from
        the OrcaFlex version in use.
        """
        if template_file is None:
            raise FileNotFoundError(
                f"digitalmodel has no {kind} template; set 'template_file' to an "
                "OrcaFlex YAML file that contains one"
            )
        if not Path(template_file).is_file():
            raise FileNotFoundError(f"{kind} template not found: {template_file}")
        return wwy.get_library_yaml_file(
            {"filename": str(template_file), "library_name": "digitalmodel"}
        )

    def get_wave_template_with_n_waves(self, n_waves, template_file=None):

        wave_template = self.get_wave_template(template_file)
        if n_waves != 1:
            raise NotImplementedError("Other options not implemented yet.")

        return wave_template

    def get_BaseFile_first(self, model):
        """
        OrderDict to get BaseFile at top of model is not working efficiently.
        Further work needed.
        """
        updated_model = OrderedDict()

        model_keys = list(model.keys())
        if "BaseFile" in model_keys:
            updated_model["BaseFile"] = model["BaseFile"]

        model_keys.remove("BaseFile")
        for key in model_keys:
            updated_model[key] = model[key].copy()

        return updated_model
