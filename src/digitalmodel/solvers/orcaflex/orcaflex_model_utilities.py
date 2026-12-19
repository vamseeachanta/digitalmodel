import os
import pkgutil
from collections import OrderedDict

import yaml
from assetutilities.common.yml_utilities import WorkingWithYAML

wwy = WorkingWithYAML()


class MissingTemplateError(FileNotFoundError):
    """A model template is neither on disk nor in the installed package."""


def _load_template(filename: str, library_name: str = "digitalmodel"):
    """Load a YAML template from disk or the package; raise if it is absent.

    #4963: three templates referenced here are not in the repository or the
    package.  A missing template is an error naming the file, never an
    empty or substitute model.
    """
    if os.path.isfile(filename):
        with open(filename, encoding="utf-8") as f:
            return yaml.safe_load(f)
    try:
        data = pkgutil.get_data(library_name, filename)
    except (FileNotFoundError, OSError):
        data = None
    if data is None:
        raise MissingTemplateError(
            f"Template {filename!r} is not in the working directory or the "
            f"{library_name} package; supply the template file (no default "
            "template is substituted)"
        )
    return yaml.safe_load(data)


class OrcaflexModelUtilities:
    def __init__(self):
        pass

    def get_6d_buoy_template(self):
        buoy_6d_template = _load_template("base_configs/modules/code_dnvrph103/6d_buoy_template.yml")

        return buoy_6d_template

    def get_umbilical_LineType_template(self):
        buoy_6d_template = _load_template("tests/test_data/umbilical_analysis/umbilical_LineType_template.yml")

        return buoy_6d_template

    def get_wave_template(self):
        template = _load_template("tests/test_data/orcaflex_file_preparation/wave_template.yml")

        return template

    def get_current_template(self):
        template = _load_template("tests/test_data/orcaflex_file_preparation/current_template.yml")

        return template

    def get_wave_template_with_n_waves(self, n_waves):

        wave_template = self.get_wave_template()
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
