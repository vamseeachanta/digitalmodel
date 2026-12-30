"""Application lifecycle management for asset integrity analyses."""

import os
import yaml
import datetime
import logging
import functools
import json
import pkgutil
import re
from collections.abc import Mapping
from io import TextIOBase
from uuid import uuid4

from digitalmodel.common import validate

from .update_deep import update_deep_dictionary
from .data import AttributeDict
from .set_logging import set_logging
# from common.database import Database


def applicationTimer(func):
    import functools

    @functools.wraps(func)
    def wrapper_applicationTimer(*args, **kwargs):
        import time
        start_time = time.perf_counter()

        function_value = func(*args, **kwargs)

        end_time = time.perf_counter()
        run_time = end_time - start_time
        print(f"Finished {func.__name__!r} in {run_time:.2f} secs")

        return function_value

    return wrapper_applicationTimer


def setupApplicationRuns(func):

    @functools.wraps(func)
    def wrapper_applicationRuns(*args, **kwargs):
        import logging
        app_runs = ApplicationRuns(basename=func.__name__)
        logging.info("  ******Set Up Application Runs .... ******")
        cfg = app_runs.configureApplication()
        kwargs['cfg'] = cfg

        import time
        save_results = SaveApplicationResults()

        start_time = time.perf_counter()
        function_value = func(*args, **kwargs)
        end_time = time.perf_counter()
        run_time = end_time - start_time
        if cfg.default.__contains__(
                'data_source') and cfg.default['data_source'] == 'db':
            save_results.saveApplicationResultsToDB(cfg=kwargs['cfg'],
                                                    run_time=run_time,
                                                    run_dict=None)

        if cfg.default.__contains__(
                'data_source') and cfg.default['data_source'] == 'db':
            run_df = app_runs.getRuns()
            if (run_df is not None) and (len(run_df) > 0):
                for row_index in range(0, len(run_df)):
                    start_time = time.perf_counter()
                    run_dict = run_df.to_dict('records')[row_index]
                    cfg = app_runs.configureApplication(run_dict)
                    kwargs['cfg'] = cfg
                    function_value = func(*args, **kwargs)

                    end_time = time.perf_counter()
                    run_time = end_time - start_time
                    save_results.saveApplicationResultsToDB(cfg=kwargs['cfg'],
                                                            run_time=run_time,
                                                            run_dict=run_dict)

        logging.info("  ****** Application Runs .... COMPLETE ******")

        return function_value

    return wrapper_applicationRuns


def decoratorWithArgumentExample(func=None, *, kw1=None):
    '''Decotrator with keyword argument Boiler Plate Example'''
    import functools

    @functools.wraps(func)
    def wrapper_decoratorWithArgumentExample(*args, **kwargs):
        cfg = func(*args, **kwargs)
        return cfg

    return wrapper_decoratorWithArgumentExample


class ApplicationRuns():

    def __init__(self, basename):
        self.basename = basename

    def configureApplication(self, run_dict=None):
        configure_app = ConfigureApplicationInputs(self.basename)
        self.cfg = configure_app.configure(run_dict)

        return self.cfg

    def getRuns(self):
        import pandas as pd
        run_df = pd.DataFrame()
        database_runs_flag = self.cfg.default.get('database_runs', None)
        if database_runs_flag is not None and database_runs_flag:
            self.addRunRecordsToDB()
            run_df = self.getApplicatonRunsFromDB()

        return run_df

    def addRunRecordsToDB(self):

        if self.cfg.__contains__('db'):
            db_properties = self.cfg.db
            self.dbe = Database(db_properties)
            self.dbe.set_up_db_connection(db_properties)

            run_file = os.path.join("tests\\cfg\\", self.basename, 'runs.csv')
            run_file_updated = os.path.join("tests\\cfg\\", self.basename,
                                            'runs_added_to_db.csv')

            ApplicationIDQuery = "SELECT TOP 1 ApplicationID from [dbo].[Application] WHERE ApplicationName = :application_name"
            result_df = self.dbe.get_df_from_query(
                ApplicationIDQuery, params={"application_name": self.basename})
            self.ApplicationId = result_df['ApplicationID'].iloc[0]

            if os.path.isfile(run_file):
                import pandas as pd
                df = pd.read_csv(run_file, header='infer')
                df['ApplicationId'] = self.ApplicationId
                self.dbe.save_to_db(df, table_name='ApplicationRuns')
                logging.info("Runs records to add to db")
            else:
                logging.info("No Runs records to add to db")

    def getApplicatonRunsFromDB(self):
        ApplicationRunsQuery = "SELECT * FROM [master].[dbo].[ApplicationRuns] WHERE ApplicationId=:application_id and RunStatus=0"
        run_df = self.dbe.get_df_from_query(
            ApplicationRunsQuery, params={"application_id": self.ApplicationId})

        return run_df


class ConfigureApplicationInputs():

    def __init__(self, basename):
        self.basename = basename

    def configure(self, run_dict):
        self.unify_application_and_default_and_custom_yamls(run_dict=run_dict)
        self.get_application_configuration_parameters(run_dict=run_dict)
        self.configure_overwrite_filenames()
        self.convert_cfg_to_attribute_dictionary()

        set_logging(self.cfg)
        logging.info(self.cfg)

        return self.cfg

    def unify_application_and_default_and_custom_yamls(self, run_dict):
        self.ApplicationInputFile = os.getcwd(
        ) + '\\src\\asset_integrity\\tests\\test_data\\' + self.basename + '.yml'
        self.get_custom_file(run_dict)
        if not os.path.isfile(self.ApplicationInputFile):
            try:
                self.ApplicationInputFile = 'tests/test_data/' + self.basename + "/" + self.basename + '.yml'
                data = pkgutil.get_data(__name__.rsplit('.', 2)[0],
                                        self.ApplicationInputFile)
            except Exception:
                self.ApplicationInputFile = 'tests/test_data/' + self.basename + '.yml'
                data = pkgutil.get_data(__name__.rsplit('.', 2)[0],
                                        self.ApplicationInputFile)
            self.ApplicationInputFile_dict = yaml.safe_load(data)

        # Get updated configuration file for Analysis
        self.cfg = self.generateYMLInput(run_dict)

    def get_custom_file(self, run_dict=None):
        """Select a batch mapping's CustomInputs or the CLI file for a case or None."""
        import sys

        if run_dict is not None and not isinstance(run_dict, Mapping):
            raise ValueError("run_dict must be a mapping or None")
        # The engine also passes the decoded CLI case as run_dict.
        # Only a batch row supplies CustomInputs in place of the CLI file.
        self.CustomInputs = run_dict.get('CustomInputs') if run_dict is not None else None
        if self.CustomInputs is not None:
            self.customYaml = None
            return

        try:
            if (sys.argv[1] != None):
                self.customYaml = sys.argv[1]
                print(
                    "Updating default values with contents in file {0}".format(
                        self.customYaml))
        except Exception:
            self.customYaml = None
            print(
                "No update values file is provided. Running program default values "
                "from {0}".format(self.ApplicationInputFile))

    @classmethod
    def _decode_custom_inputs(cls, text):
        r"""Accept text containing a non-empty JSON or YAML mapping.

        Legacy rows use literal \n between fields or list items and may
        wrap whole field values in escaped single quotes.
        """
        if not isinstance(text, str):
            raise ValueError("CustomInputs must be YAML text")
        try:
            values = json.loads(text)
        except json.JSONDecodeError:
            try:
                values = yaml.safe_load(text)
            except yaml.YAMLError:
                values = None
            # An escaped single-field row parses as one key like "section:\n  field".
            # Look at the plain key only, never at paths in the values.
            key = next(iter(values)) if isinstance(values, dict) and len(values) == 1 else None
            if values is None or (
                isinstance(key, str) and r":\n " in key and text.lstrip().startswith(key)
            ):
                # Unwrap legacy quote pairs only around a complete value.
                legacy = re.sub(r"(: +)\\'([^']*)\\'(?=\\n|$)", r"\1'\2'", text)
                # Match quoted spans before field breaks. YAML would fold
                # a newline inserted inside 'Line\n12.yml' into a space.
                legacy = re.sub(
                    r"""('[^']*'|"(?:[^"\\]|\\.)*")"""
                    r"|\\n(?= *(?:\w+:|- |$))",
                    lambda match: match[1] or "\n",
                    legacy,
                )
                return cls._load_input_mapping(legacy, "CustomInputs")
        if not isinstance(values, dict) or not values:
            raise ValueError("CustomInputs must contain a non-empty YAML mapping")
        return values

    @staticmethod
    def _load_input_mapping(source, name):
        """Load a non-empty YAML mapping from text or a text stream with a path or label."""
        if not isinstance(name, (str, os.PathLike)) or not name:
            raise ValueError("Input name must be a non-empty path or label")
        if not isinstance(source, (str, TextIOBase)):
            raise ValueError(f"{name} must be YAML text or a text stream")
        try:
            values = yaml.safe_load(source)
        except yaml.YAMLError as exc:
            raise ValueError(f"Invalid YAML in {name}") from exc
        if not isinstance(values, dict) or not values:
            raise ValueError(f"{name} must contain a non-empty YAML mapping")
        return values

    def generateYMLInput(self, run_dict):

        if os.path.isfile(self.ApplicationInputFile):
            with open(self.ApplicationInputFile, 'r') as ymlfile:
                cfg = yaml.safe_load(ymlfile)
        else:
            cfg = self.ApplicationInputFile_dict
        # The defaults file actually applied, recorded as Analysis.DefaultInputFile.
        self.default_yaml_file = cfg.get('default_yaml')

        if self.customYaml is not None:
            with open(self.customYaml, 'r', encoding='utf-8') as ymlfile:
                custom = self._load_input_mapping(ymlfile, self.customYaml)
            default_yaml_file = custom.get('default_yaml')
        elif self.CustomInputs is not None:
            custom = self._decode_custom_inputs(self.CustomInputs)
            default_yaml_file = run_dict.get('DefaultInputFile')
            embedded = custom.get('default_yaml')
            if default_yaml_file is None:
                # The row's own reference applies when no separate one is set.
                default_yaml_file = embedded
            elif embedded is not None and embedded != default_yaml_file:
                raise ValueError(
                    "DefaultInputFile and CustomInputs default_yaml name "
                    "different files")
        else:
            return cfg

        if default_yaml_file is not None:
            if not isinstance(default_yaml_file, (str, os.PathLike)) or not default_yaml_file:
                raise ValueError("default_yaml or DefaultInputFile must be a file path")
            with open(default_yaml_file, encoding='utf-8') as fp:
                defaults = self._load_input_mapping(fp, default_yaml_file)
            cfg = update_deep_dictionary(cfg, defaults)

        self.default_yaml_file = default_yaml_file
        return update_deep_dictionary(cfg, custom)

    def get_application_configuration_parameters(self, run_dict=None):
        """Build output paths for a case mapping, a batch mapping or None (CLI).

        Batch RunName accepts finite real numbers or printable text without
        Windows-reserved filename characters. Missing, null and blank names
        get a unique output stem.
        """

        application_start_time = datetime.datetime.now()

        if self.customYaml is not None:
            custom_file_name = os.path.split(self.customYaml)[1].split('.')[0]
            AnalysisRootFolder = os.path.split(self.customYaml)[0]
        elif self.CustomInputs is not None:
            name = run_dict.get("RunName")
            if name is None or (isinstance(name, str) and not name.strip()):
                name = f"run_{uuid4().hex}"
            elif not isinstance(name, str):
                try:
                    validate.finite("RunName", name)
                except TypeError as exc:
                    raise ValueError(str(exc)) from exc
            # Converting the validator's float back to text can round large IDs.
            custom_file_name = str(name)
            # A colon can redirect output to a named NTFS stream.
            if not custom_file_name.isprintable() or any(
                char in custom_file_name for char in r'<>:"/\|?*'
            ):
                raise ValueError(
                    "RunName must be printable and contain no Windows-reserved filename characters"
                )
            AnalysisRootFolder = os.path.join(os.getcwd(), r'tests\cfg',
                                              self.basename)
        else:
            custom_file_name = os.path.split(
                self.ApplicationInputFile)[1].split('.')[0]
            AnalysisRootFolder = os.getcwd()

        file_name_for_overwrite = f"app_{self.basename}_{custom_file_name}"
        file_name = f"{file_name_for_overwrite}_{application_start_time:%Y%m%d_%Hh%Mm}"
        result_folder = AnalysisRootFolder + '\\results\\'
        result_data_folder = result_folder + '\\Data'
        result_plot_folder = result_folder + '\\Plot'
        log_folder = AnalysisRootFolder + '\\logs\\'

        # A batch root such as tests\cfg\<basename> may not exist yet.
        for folder in (result_folder, log_folder, result_data_folder,
                       result_plot_folder):
            os.makedirs(folder, exist_ok=True)

        cfg_array_file_names = None

        application_configuration_parameters = {
            "Analysis": {
                "basename": self.basename,
                "analysis_root_folder": AnalysisRootFolder,
                "file_name": file_name,
                "file_name_for_overwrite": file_name_for_overwrite,
                "result_folder": result_folder,
                "log_folder": log_folder,
                "start_time": application_start_time,
                'cfg_array_file_names': cfg_array_file_names,
                'DefaultInputFile': self.default_yaml_file,
                'CustomInputFile': self.customYaml
            }
        }

        self.cfg = update_deep_dictionary(self.cfg,
                                          application_configuration_parameters)

    def configure_overwrite_filenames(self):
        if self.cfg['default']['config']['overwrite']['output'] == True:
            self.cfg['Analysis']['file_name'] = self.cfg['Analysis'][
                'file_name_for_overwrite']
        try:
            if self.cfg['Analysis']['fe_folder'] == None:
                self.cfg['Analysis']['fe_folder'] = self.cfg['Analysis'][
                    'result_folder']
        except Exception:
            pass

    def convert_cfg_to_attribute_dictionary(self):
        self.cfg = AttributeDict(self.cfg)


class SaveApplicationResults():

    def __init__(self):
        pass

    def saveApplicationResultsToDB(self, cfg, run_time, run_dict=None):
        import json

        import pandas as pd
        import yaml

        from .database import Database

        try:
            db_properties = cfg.db
            dbe = Database(db_properties)
            dbe.set_up_db_connection(db_properties)

            columns = [
                'ApplicationId', 'ProjectId', 'RunName', 'RunStatus',
                'DefaultInputFile', 'CustomInputFile', 'CustomInputs',
                'AnalysisTime', 'RunTimeInSeconds'
            ]
            df = pd.DataFrame(columns=columns)

            ApplicationName = cfg.Analysis['basename']
            ApplicationIDQuery = "SELECT TOP 1 ApplicationID from [dbo].[Application] WHERE ApplicationName = :application_name"
            result_df = dbe.get_df_from_query(
                ApplicationIDQuery, params={"application_name": ApplicationName})
            ApplicationId = result_df['ApplicationID'].iloc[0]

            ProjectName = cfg.get('ProjectName', 'DigitalTwinFeed')
            ProjectIDQuery = "SELECT TOP 1 ProjectId from [dbo].[Project] WHERE ProjectName = :project_name"
            result_df = dbe.get_df_from_query(
                ProjectIDQuery, params={"project_name": ProjectName})
            ProjectId = result_df['ProjectId'].iloc[0]
            if run_dict is not None:
                RunName = run_dict['RunName']
            else:
                RunName = None

            RunStatus = 1
            DefaultInputFile = cfg.Analysis.get('DefaultInputFile', None)

            CustomInputFile = cfg.Analysis.get('CustomInputFile', None)

            if run_dict is None:
                if CustomInputFile is not None:
                    with open(CustomInputFile, 'r') as ymlfile:
                        try:
                            CustomInputs = json.dumps(yaml.safe_load(
                                ymlfile),
                                                      default=str)
                        except Exception:
                            CustomInputs = None
                else:
                    CustomInputs = None
            else:
                CustomInputs = run_dict['CustomInputs'].replace("\\\'",
                                                                "\'").replace(
                                                                    "\\n", "\n")

            AnalysisTime = cfg.Analysis['start_time']
            RunTimeInSeconds = run_time

            ApplicationRunQuery = """
                BEGIN TRAN
                UPDATE [ApplicationRuns]  SET RunStatus=:run_status, RunTimeInSeconds=:run_time_seconds WHERE ApplicationId=:application_id and ProjectId=:project_id and RunName = :run_name and RunStatus=0
                IF @@rowcount = 0
                    BEGIN
                        INSERT INTO [ApplicationRuns] (ApplicationId,ProjectId,RunName,RunStatus,DefaultInputFile,CustomInputFile,CustomInputs,AnalysisTime,RunTimeInSeconds)
                        VALUES (:application_id,:project_id,:run_name,:run_status,:default_input_file,:custom_input_file,:custom_inputs,:analysis_time, :run_time_seconds)
                    END
                COMMIT TRAN
                """
            ApplicationRunParams = {
                "run_status": RunStatus,
                "run_time_seconds": RunTimeInSeconds,
                "application_id": ApplicationId,
                "project_id": ProjectId,
                "run_name": RunName,
                "default_input_file": DefaultInputFile,
                "custom_input_file": CustomInputFile,
                "custom_inputs": CustomInputs,
                "analysis_time": AnalysisTime,
            }

            dbe.executeNoDataQuery(ApplicationRunQuery, params=ApplicationRunParams)
        except Exception:
            print("Encountered error while saving application result to db")
