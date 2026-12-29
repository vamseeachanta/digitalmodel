import logging
import os
import pkgutil
import re
import shutil
from pathlib import Path

import yaml
from assetutilities.common.data import SaveData

import digitalmodel
from digitalmodel.common.batch_paths import check_outputs
from digitalmodel.solvers.orcaflex.iterate_settings import iterate_settings

# #5219: routed through the orcaflex_api gate instead of `import OrcFxAPI`, so
# importing this module never loads the binding before
# orcaflex_api.configure() can select the OrcaFlex version.
from digitalmodel.solvers.orcaflex.orcaflex_api import available as _orcfxapi_available
from digitalmodel.solvers.orcaflex.orcaflex_api import lazy_api as _orcfxapi_lazy_api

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
            cfg: Configuration with matching Files.data entries and model
                paths in Analysis.input_files.with_ext. Each iterate_yml.name
                is a local path or a resource relative to digitalmodel.

        Raises:
            ValueError: List lengths differ or outputs overlap inputs or each other.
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
        filenames = [str(Path(name)) for name in filenames]
        missing = [name for name in filenames if not os.path.isfile(name)]
        if missing:
            raise FileNotFoundError(f"Input files not found: {', '.join(missing)}")

        templates = []
        outputs = []
        jobs = []
        for entry, filename in zip(cfg_files, filenames):
            if "iterate_yml" not in entry:
                logging.warning(f"Iteration analysis for File: {filename} ... SKIP")
                continue
            changes = entry["iterate_yml"]
            template = Path(changes["name"])
            templates.append(template)
            if not template.is_file():
                # pkgutil.get_data reads from the package when no local file exists.
                templates.append(Path(digitalmodel.__file__).parent / template)
            filename_copy = self.get_filename_copy(filename)
            trial = self.get_iterative_filename(filename_copy)
            outputs.extend((
                filename_copy,
                trial["iterative_filename_with_ext"],
                os.path.splitext(filename)[0] + ".sim",
            ))
            jobs.append((filename, filename_copy, changes))
        check_outputs([*filenames, *templates], outputs)
        if iterate_settings(cfg).get("overwrite_data") is True:
            check_outputs(templates, [name for name, _, _ in jobs])

        # Read every template while all inputs are still untouched.
        trials = [
            (name, copy, self.get_iterative_yaml(changes, copy))
            for name, copy, changes in jobs
        ]
        for filename, filename_copy, iterative_yml in trials:
            logging.info(f"Iteration analysis for File: {filename} ... START")
            self.make_copy_per_iterative_guideline(filename, filename_copy)
            cfg["Analysis"]["input_files"]["iterate"].append(filename_copy)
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
        """Return the stem and actual saveDataYaml path for a model copy path."""
        stem = os.path.splitext(filename)[0] + "_01"
        return {
            "iterative_filename_no_ext": stem,
            "iterative_filename_with_ext": stem + ".yml",
        }

    def get_iterative_yaml(self, iterate_cfg, filename):
        iterate_cfg_yml = iterate_cfg["name"]
        if os.path.isfile(iterate_cfg_yml):
            with open(iterate_cfg_yml, "r") as ymlfile:
                iterative_yml = yaml.safe_load(ymlfile)
        else:
            data = pkgutil.get_data("digitalmodel", iterate_cfg["name"])
            iterative_yml = yaml.safe_load(data)

        filename_components = self.get_filename_components(filename)
        file_base_orcaflex = filename_components["file_base_orcaflex"]
        iterative_yml["BaseFile"] = file_base_orcaflex

        self.iterate_add_keys(iterative_yml, iterate_cfg)
        self.iterate_delete_keys(iterative_yml, iterate_cfg)
        self.iterate_replace_values(iterative_yml, iterate_cfg)

        return iterative_yml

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
        """Split a model path, keeping the complete basename for BaseFile."""
        return {
            "file_base_orcaflex": re.split(r"[\\/]", os.fspath(filename))[-1],
            "file_ext": os.path.splitext(filename)[1][1:],
            "filename": filename,
            "filepath": os.path.dirname(filename),
        }

    def run_iterative_simulations(self):
        overwrite = iterate_settings(self.cfg).get("overwrite_data", False)
        if not isinstance(overwrite, bool):
            raise ValueError("overwrite_data must be a boolean")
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
            if overwrite:
                model.SaveData(filename_save_data)

            logging.info(f"Finished running iterative file: {filename_with_ext}")
