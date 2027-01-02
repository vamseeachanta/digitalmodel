"""YAML utility functions for configuration loading and merging."""

import logging
import os
import yaml
import pkgutil
import types
from deepdiff import DeepDiff
from collections import OrderedDict
import importlib.util
from pathlib import Path

from pathlib import Path
from collections.abc import Mapping
from .saveData import saveDataYaml
from .utilities import is_file_valid_func, get_common_name_from_2_filenames
from .data import ReadData

logger = logging.getLogger(__name__)
read_data = ReadData()

library_name = __name__.rsplit('.', 1)[0]  # resolves to the asset_integrity package name


class _InputLoader(yaml.SafeLoader):
    """Refuse duplicate keys in each mapping as written, before merge expansion.

    PyYAML flattens a merged mapping in place, so an anchored mapping that is
    merged again would show its inherited and overriding keys side by side;
    each node is therefore checked once, on its original keys. A mapping may
    hold one merge key; several mappings go in its sequence form
    ``<<: [*a, *b]`` (https://yaml.org/type/merge.html).
    """

    def construct_document(self, node):
        # load_all reuses one loader; the previous document's nodes are freed
        # and CPython may reuse their ids, so the checked set is per document.
        self.__dict__.pop('_checked_nodes', None)
        return super().construct_document(node)

    def flatten_mapping(self, node):
        checked = self.__dict__.setdefault('_checked_nodes', set())
        if id(node) not in checked:
            checked.add(id(node))
            seen = set()
            merges = 0
            for key_node, _ in node.value:
                line = key_node.start_mark.line + 1
                if key_node.tag == 'tag:yaml.org,2002:merge':
                    merges += 1
                    if merges > 1:
                        raise ValueError(
                            f"Duplicate merge key '<<' at line {line}; "
                            "use the sequence form <<: [*a, *b]")
                    continue
                key = self.construct_object(key_node, deep=True)
                try:
                    duplicate = key in seen
                    seen.add(key)
                except TypeError:  # unhashable: construct_mapping reports it
                    continue
                if duplicate:
                    raise ValueError(f"Duplicate input {key!r} at line {line}")
        super().flatten_mapping(node)


def ymlInput(defaultYml, updateYml=None):

    if not is_file_valid_func(defaultYml):
        raise Exception("Not valid file. Please check the file path.")

    with open(defaultYml, 'r') as ymlfile:
        try:
            cfg = yaml.load(ymlfile, Loader=_InputLoader)
        except yaml.composer.ComposerError:
            cfg = yml_read_stream(defaultYml)

    if updateYml is not None:
        # A requested overlay that cannot be applied raises; it used to be
        # logged and the base values returned as if it had been applied
        # (#3279 A87). updateYml=None is the only intentionally absent overlay.
        try:
            with open(updateYml, 'r') as ymlfile:
                cfgUpdateValues = yaml.load(ymlfile, Loader=_InputLoader)
        except (OSError, yaml.YAMLError) as exc:
            raise ValueError(
                f"Requested update overlay {updateYml} could not be loaded: {exc}"
            ) from exc
        if not isinstance(cfgUpdateValues, Mapping):
            raise ValueError(
                f"Requested update overlay {updateYml} must be a non-empty "
                f"mapping, got {type(cfgUpdateValues).__name__}"
            )
        cfg = update_deep(cfg, cfgUpdateValues)
        logger.info("Applied update overlay %s", updateYml)

    return cfg


def update_deep(d, u):
    for k, v in u.items():
        # this condition handles the problem
        if not isinstance(d, Mapping):
            d = u
        elif isinstance(v, Mapping):
            # Another load case may reference the same YAML anchor.
            base = d.get(k)
            d[k] = update_deep(dict(base) if isinstance(base, Mapping) else {}, v)
        else:
            d[k] = u[k]

    return d


def yml_read_stream(yaml_file_name):
    stream_dict = {}
    try:
        with open(yaml_file_name, 'r') as ymlfile:
            docs = yaml.load_all(ymlfile, Loader=_InputLoader)
            if type(docs) is types.GeneratorType:
                for doc in docs:
                    if type(doc) is dict:
                        stream_dict = update_deep(stream_dict, doc)
    except ValueError:
        raise
    except Exception:
        raise Exception("Stopping Program")

    return stream_dict


class WorkingWithYAML():

    # Analyze Yaml file
    def analyze_yaml_keys(self, file_name):
        file_name_content = ymlInput(file_name)
        logger.info("yaml root keys: %s", file_name_content.keys())

    # Compare 2 yaml files
    def compare_yaml_root_keys(self, file_name1, file_name2):
        file_name1_content = ymlInput(file_name1)
        file_name2_content = ymlInput(file_name2)
        file_name1_keys = file_name1_content.keys()
        file_name2_keys = file_name2_content.keys()
        if file_name1_keys == file_name2_keys:
            logger.info("Yaml files have the same root keys")
        else:
            logger.info(f"The root keys for {file_name1}: {file_name1_keys}")
            logger.info(f"The root keys for {file_name2}: {file_name2_keys}")

    # Compare 2 yaml files using DeepDiff
    def compare_yaml_files_deepdiff(self, cfg):
        file_name1 = cfg['file_name1']
        file_name2 = cfg['file_name2']
        file_name1_content = ymlInput(file_name1)
        file_name2_content = ymlInput(file_name2)
        file_diff = DeepDiff(file_name1_content,
                             file_name2_content,
                             ignore_order=True)
        if file_diff == {}:    # if there is no difference
            logger.info("Yaml files are the same")
        else:
            # get file root directory
            file_directory = os.path.dirname(file_name1)
            uniquebasename = get_common_name_from_2_filenames(
                file_name1, file_name2)
            self.save_diff_files(file_diff, file_directory, uniquebasename)

    def compare_yaml_file_contents_deepdiff(self, cfg):
        file_name1 = cfg['file_name1']
        file_name2 = cfg['file_name2']

        file_name1_content = read_data.key_chain(ymlInput(file_name1),
                                                 *cfg['map_list']['file_name1'])
        file_name2_content = read_data.key_chain(ymlInput(file_name2),
                                                 *cfg['map_list']['file_name2'])

        file_diff = DeepDiff(file_name1_content,
                             file_name2_content,
                             ignore_order=True)

        self.save_diff_files(file_diff, cfg)

    def save_diff_files(self, file_diff, cfg, deepdiff_save=False):
        file_name1 = cfg['file_name1']
        file_name2 = cfg['file_name2']
        if file_diff == {}:    # if there is no difference
            logger.info("Yaml files are the same")
        else:
            # get file root directory
            file_directory = os.path.dirname(file_name1)
            uniquebasename = get_common_name_from_2_filenames(
                file_name1, file_name2)

            # save the entire diff file. A very messy and overwhelming file
            if deepdiff_save:
                saveDataYaml(
                    file_diff,
                    f"{file_directory}/wwyaml_{uniquebasename}_deepdiff")

            file_name = f"{file_directory}/wwyaml_{uniquebasename}_updated_values.yml"
            with open(file_name, 'w') as f:
                for key, value in file_diff.items():
                    if key == "values_changed":
                        for k, v in value.items():
                            f.write(f"{k}: {v['new_value']}\n")

            saveDataYaml(dict(file_diff),
                         f"{file_directory}/wwyaml_{uniquebasename}_items")

            saveDataYaml(
                dict(file_diff)['values_changed'],
                f"{file_directory}/wwyaml_{uniquebasename}_values_changed")

            logger.info(
                "Yaml files are different. See wwyaml files saved in the current file directory"
            )

    def get_library_yaml_file(self, cfg):
        library_yaml_filename = cfg['filename']
        if os.path.isfile(library_yaml_filename):
            with open(library_yaml_filename, 'r') as ymlfile:
                library_yaml = yaml.load(ymlfile, Loader=_InputLoader)
        else:
            data = pkgutil.get_data(library_name, cfg['filename'])
            library_yaml = yaml.load(data, Loader=_InputLoader)

        return library_yaml

    def get_library_filename(self, cfg):

        filename_with_lib_path = cfg['filename']
        if not os.path.isfile(cfg['filename']):
            lib_spec = importlib.util.find_spec(library_name)
            lib_path = Path(lib_spec.origin).parent
            filename_with_lib_path = os.path.join(lib_path, cfg['filename'])
            if not os.path.isfile(filename_with_lib_path):
                raise FileNotFoundError()
        return filename_with_lib_path
