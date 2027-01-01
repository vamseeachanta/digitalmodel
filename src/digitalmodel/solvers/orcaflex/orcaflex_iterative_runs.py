import os
import logging
import glob
import yaml
import pkgutil
import re
from collections.abc import Mapping
from pathlib import Path

# #5219: routed through the orcaflex_api gate instead of `import OrcFxAPI`, so
# importing this module never loads the binding before
# orcaflex_api.configure() can select the OrcaFlex version.
from digitalmodel.solvers.orcaflex.orcaflex_api import available as _orcfxapi_available
from digitalmodel.solvers.orcaflex.orcaflex_api import lazy_api as _orcfxapi_lazy_api

import shutil

from assetutilities.common.data import SaveData

from digitalmodel.solvers.orcaflex.iterate_settings import iterate_settings
from digitalmodel.solvers.orcaflex.run_state import check_simulation

OrcFxAPI = _orcfxapi_lazy_api() if _orcfxapi_available() else None
if OrcFxAPI is None:
    logging.debug('OrcFxAPI not available')

save_data = SaveData()


class OrcaflexIterativeRuns:
    def __init__(self):
        self.iterative_filenames = []

    def prepare_iterative_runs(self, cfg):
        """Write the copy and the changed model file for every entry with ``iterate_yml``.

        Args:
            cfg: Configuration with ``Files.data`` and the matching
                ``Analysis.input_files.with_ext`` in the same order.

        Raises:
            ValueError: The two lists differ in length.
            FileNotFoundError: An input file is missing. Nothing is written then.
        """
        self.cfg = cfg
        self.iterative_filenames = []
        cfg["Analysis"]["input_files"]["iterate"] = []

        cfg_files = cfg["Files"]["data"]
        filenames = cfg["Analysis"]["input_files"]["with_ext"]
        if len(cfg_files) != len(filenames):
            raise ValueError(
                f"{len(cfg_files)} files are configured but {len(filenames)} were "
                "found; check that every configured file exists"
            )
        missing = [name for name in filenames if not os.path.isfile(name)]
        if missing:
            raise FileNotFoundError(f"Input files not found: {', '.join(missing)}")

        for cfg_file, filename in zip(cfg_files, filenames):
            if "iterate_yml" not in cfg_file:
                logging.warning(f"Iteration analysis for File: {filename} ... SKIP")
                continue
            logging.info(f"Iteration analysis for File: {filename} ... START")
            filename_copy = self.get_filename_copy(filename)
            self.make_copy_per_iterative_guideline(filename, filename_copy)
            cfg["Analysis"]["input_files"]["iterate"].append(filename_copy)

            iterate_cfg = cfg_file["iterate_yml"].copy()
            iterative_yml = self.get_iterative_yaml(iterate_cfg, filename_copy)

            self.save_iterative_file(filename_copy, iterative_yml)
            self.iterative_filenames[-1]["source_filename"] = filename
            logging.info(f"Iteration analysis for File: {filename} ... COMPLETE")

    def make_copy_per_iterative_guideline(self, filename, filename_copy):
        shutil.copyfile(filename, filename_copy)
        logging.info(f"File copy for: {filename} ... PASS")

    def get_filename_copy(self, filename):
        filename_components = self.get_filename_components(filename)
        file_base_orcaflex = filename_components["file_base_orcaflex"]
        file_base_orcaflex_copy = "_" + file_base_orcaflex
        filename_copy = file_base_orcaflex_copy
        filename_copy = os.path.join(filename_components["filepath"], filename_copy)

        return filename_copy

    def save_iterative_file(self, filename, iterative_yml):
        iterative_filename = self.get_iterative_filename(filename)
        self.iterative_filenames.append(iterative_filename)

        save_data.saveDataYaml(
            iterative_yml,
            iterative_filename["iterative_filename_no_ext"],
            default_flow_style=False,
        )

    def get_iterative_filename(self, filename):
        related_files, related_files_variations = self.find_related_files(filename)
        logging.info(f"related_files: {related_files}")
        logging.info(f"related_files_variations: {related_files_variations}")

        file_ext = filename.split(".")[-1]
        file_base = filename.replace(f".{file_ext}", "")
        if len(related_files) > 1:
            logging.warning("Multiple files found ... FIles will be OVERWRITTEN")

        iterative_filename_with_ext = file_base + "_01" + "." + file_ext
        iterative_filename_no_ext = file_base + "_01"

        iterative_filename = {
            "iterative_filename_no_ext": iterative_filename_no_ext,
            "iterative_filename_with_ext": iterative_filename_with_ext,
        }

        return iterative_filename

    def find_related_files(self, filename):
        file_ext = filename.split(".")[-1]
        file_base = filename.replace(f".{file_ext}", "")
        related_files = glob.glob(f"{file_base}*.{file_ext}")

        related_files_variations = []
        for related_file in related_files:
            related_file = related_file.replace("file_base", "")
            related_file = related_file.replace("file_ext", "")
            related_files_variations.append(related_file)

        return related_files, related_files_variations

    def get_iterative_yaml(self, iterate_cfg, filename):
        """Build property edits for a copied model. Paths accept text or Path.

        Supply a mapping with a local or packaged YAML template name and empty
        add, delete and replace lists. The template contains supported variation
        sections. A BaseFile placeholder is replaced by the copied model.
        """
        from .modular_generator.writers import build_variation_document
        from .modular_generator.writers.variation_audit import _ArtifactLoader

        if not isinstance(iterate_cfg, Mapping):
            raise ValueError("iterate_cfg must be a mapping")
        iterate_cfg_yml = iterate_cfg.get("name")
        for field, value in (("name", iterate_cfg_yml), ("filename", filename)):
            if not isinstance(value, (str, Path)) or not str(value).strip() or "\0" in str(value):
                raise ValueError(f"{field} must be a nonempty path")
        for field in ("add", "delete", "replace"):
            if not isinstance(iterate_cfg.get(field), list) or iterate_cfg[field]:
                raise ValueError(f"{field} must be an empty list")

        template = Path(iterate_cfg_yml)
        if template.is_file():
            data = template.read_bytes()
        else:
            data = pkgutil.get_data("digitalmodel", str(iterate_cfg_yml))
            if data is None:
                raise FileNotFoundError("Iteration template unavailable")
        try:
            iterative_yml = yaml.load(data, Loader=_ArtifactLoader)
        except yaml.YAMLError:
            raise ValueError("Invalid iteration YAML") from None
        if not isinstance(iterative_yml, dict):
            raise ValueError("Iteration template must be a mapping")
        iterative_yml.pop("BaseFile", None)
        trial = self.get_iterative_filename(str(filename))
        return build_variation_document(
            filename, iterative_yml, trial["iterative_filename_no_ext"] + ".yml"
        )

    def iterate_add_keys(self, iterative_yml, iterate_cfg):
        if len(iterate_cfg["add"]) > 0:
            raise (Exception("CODE NOT IMPLEMENTED"))

    def iterate_delete_keys(self, iterative_yml, iterate_cfg):
        if len(iterate_cfg["delete"]) > 0:
            raise (Exception("CODE NOT IMPLEMENTED"))

    def iterate_replace_values(self, iterative_yml, iterate_cfg):
        if len(iterate_cfg["replace"]) > 0:
            raise (Exception("CODE NOT IMPLEMENTED"))

    def get_filename_components(self, filename):
        file_ext = filename.split(".")[-1]
        file_base = filename.replace(f".{file_ext}", "")
        file_base_orcaflex = re.split(r"[\\/]", file_base)[-1]
        file_base_orcaflex = file_base_orcaflex + "." + file_ext
        filepath = os.path.split(filename)[0]
        filename_components = {
            "file_base_orcaflex": file_base_orcaflex,
            "file_ext": file_ext,
            "filename": filename,
            "filepath": filepath,
        }
        return filename_components

    def run_iterative_simulations(self):
        for iterative_filename in self.iterative_filenames:
            filename_with_ext = iterative_filename["iterative_filename_with_ext"]
            filename_save_data = iterative_filename["source_filename"]
            filename_save_simulation = os.path.splitext(filename_save_data)[0] + ".sim"
            logging.info(f"Running iterative file: {filename_with_ext}")

            model = OrcFxAPI.Model()
            model.LoadData(filename_with_ext)

            model.RunSimulation()
            # #3838: an unstable run returns success from the call itself; the
            # state is checked before the .sim is written.
            check_simulation(model, context=filename_with_ext)

            model.SaveSimulation(filename_save_simulation)
            if iterate_settings(self.cfg)["overwrite_data"]:
                model.SaveData(filename_save_data)

            logging.info(f"Finished running iterative file: {filename_with_ext}")
