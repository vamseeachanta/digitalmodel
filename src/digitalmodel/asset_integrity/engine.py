"""Asset integrity analysis engine — orchestrates FFS assessments."""

import os
import sys

from .common.data import SaveData
from .common.yml_utilities import ymlInput
from .common.update_deep import AttributeDict
from .common.ApplicationManager import ConfigureApplicationInputs
from .fracture_mechanics import fracture_mechanics
from .API579 import API579

save_data = SaveData()


def engine(inputfile=None):
    inputfile = validate_arguments_run_methods(inputfile)

    cfg = ymlInput(inputfile, updateYml=None)
    basename = cfg.get("basename") if isinstance(cfg, dict) else None
    if not isinstance(basename, str) or not basename.strip():
        raise ValueError("Input must be a mapping with a non-empty analysis basename")
    cfg = AttributeDict(cfg)

    application_manager = ConfigureApplicationInputs(basename)
    # The legacy configuration loader reads the input path from argv[1].
    argv = sys.argv
    try:
        if len(argv) <= 1:
            sys.argv = [argv[0] if argv else "engine", inputfile]
        application_manager.configure(cfg)
    finally:
        sys.argv = argv

    try:
        if basename == 'fracture_mechanics':
            cfg_base = fracture_mechanics(application_manager.cfg)
        elif basename == 'API579':
            cfg_base = API579(application_manager.cfg)
        else:
            raise (Exception(
                f'Analysis for basename: {basename} not found. ... FAIL'))
    except Exception as e:
        cfg_base = application_manager.cfg.copy()
        cfg_base.update({'Result': {'Exception': str(e)}})
        cfg_base = AttributeDict(cfg_base)
        raise e
    finally:
        save_cfg(cfg_base=cfg_base)

    return cfg_base


def validate_arguments_run_methods(inputfile):
    '''
    Validate inputs for following run methods:  
    - module (i.e. python -m asset_integrity input.yml)
    - from python file (i.e. )
    '''

    if len(sys.argv) > 1 and inputfile is not None:
        raise (Exception(
            '2 Input files provided via arguments & function. Please provide only 1 file ... FAIL'
        ))

    if len(sys.argv) > 1:
        if not os.path.isfile(sys.argv[1]):
            raise (FileNotFoundError(
                f'Input file {sys.argv[1]} not found ... FAIL'))
        else:
            inputfile = sys.argv[1]

    if len(sys.argv) <= 1:
        if not isinstance(inputfile, (str, bytes, os.PathLike)):
            raise ValueError("inputfile must be a file path")
        if not os.path.isfile(inputfile):
            raise (
                FileNotFoundError(f'Input file {inputfile} not found ... FAIL'))
    return inputfile


def save_cfg(cfg_base):
    output_dir = cfg_base.Analysis['analysis_root_folder']

    filename = cfg_base.Analysis['file_name']
    filename_path = os.path.join(output_dir, filename)

    save_data.saveDataYaml(cfg_base, filename_path, default_flow_style=False)
