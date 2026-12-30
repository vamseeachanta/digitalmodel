"""Pipe geometry and property components for asset integrity."""

from digitalmodel.common import validate

from ..custom.MaterialProperties import MaterialProperties
from ..custom.PipeCapacity import PipeCapacity
from ..custom.PipeSizing import PipeSizing
from ..custom.ASMEB31.saveData import saveDataYaml


class PipeComponents:

    def __init__(self, cfg):
        self.cfg = cfg
        self.well_summary_df = None
        if self.cfg.default.__contains__('db'):
            self.environments = list(self.cfg.default['db'].keys())
            self.env = self.environments[0]
        self.add_custom_folder()

    def add_custom_folder(self):
        import os
        if self.cfg.default.__contains__('custom_folder'):
            if self.cfg.default['custom_folder'] is not None:
                if not os.path.exists(self.cfg.default['custom_folder']):
                    os.mkdir(self.cfg.default['custom_folder'])

                if os.path.exists(self.cfg.default['custom_folder']):
                    self.cfg['Analysis']['result_folder'] = self.cfg.default[
                        'custom_folder']

    def get_environments(self):
        self.environments = list(self.cfg.default['db'].keys())

    def set_up_db_connection(self):
        from .database import Database
        db_properties = self.cfg.default['db'][self.env]
        self.dbe = Database(db_properties)
        self.dbe.enable_connection_and_cursor()

    def get_material_data(self):
        query = "SELECT TOP 1 * FROM [dbo].[Witsml] WITH (SNAPSHOT) WHERE WellID = :well_id ORDER BY DateUpdatedInserted DESC"
        df = self.dbe.get_df_from_query(query, params={"well_id": self.well_id})
        self.last_witsml = df

    def evaluate_pipe_capacity(self):

        cfg = self.cfg
        for flag in ('Outer_Pipe', 'Inner_Pipe'):
            pipe = cfg.get(flag)
            if pipe is None:
                continue
            _check_geometry(pipe['Geometry'])
            selected = pipe['Material']
            material = cfg['Material'][selected['Material']]
            grade = material['Grades'][selected['Material_Grade']]
            for field in ('E', 'Rho'):
                validate.positive(field, material[field])
            validate.positive('SMYS', grade['SMYS'])
            selected.update(material)
            selected.update(grade)
            _check_burst_inputs(cfg, flag)

        Pipe = PipeSizing(cfg)
        Pipe.evaluate_pipe_system_properties()
        Material = MaterialProperties(cfg)
        Material.evaluate_material_properties()

        # Evaluate Pipe Capacity
        Pipe_Capacity = PipeCapacity(cfg)
        Pipe_Capacity.evaluate_pipe_wall()

        saveDataYaml(
            cfg,
            cfg['Analysis']['result_folder'] + cfg['Analysis']['file_name'])


def _check_geometry(geometry):
    """PipeSizing can infer any one dimension from OD = ID + 2t."""
    od, bore, wall = (geometry[key] for key in ('Nominal_OD', 'Nominal_ID', 'Design_WT'))
    if sum(value is None for value in (od, bore, wall)) > 1:
        raise ValueError("two of Nominal_OD, Nominal_ID and Design_WT are required")
    for key in ('Nominal_OD', 'Nominal_ID', 'Design_WT'):
        if geometry[key] is not None:
            validate.positive(key, geometry[key])
    # API579.getMAWP retains nominal diameters when it substitutes a measured wall.
    if od is not None and bore is not None and bore >= od:
        raise ValueError("Nominal_ID must be below Nominal_OD")
    if wall is None:
        wall = (od - bore) / 2
    if od is not None and not 0 < wall < od / 2:
        raise ValueError("Design_WT must be positive and below Nominal_OD / 2")
    validate.in_range('Corrosion_Allowance', geometry['Corrosion_Allowance'],
                      0, wall, high_inclusive=False)


def _check_burst_inputs(cfg, flag):
    for condition in cfg['Design']:
        if condition['Load Condition'][flag] != 'internal_pressure':
            continue
        for field in ('InternalPressure', 'ExternalPressure'):
            validate.finite(field, condition[field][flag])
        for codes in condition['Code']:
            code = codes[flag]
            # Both Barlow routes multiply yield strength by these fractions.
            if code == '30 CFR Part 250':
                factor = cfg['DesignFactors'][code]['internal_pressure']['Fd']
            elif isinstance(code, str) and 'ASME B31' in code:
                factor = cfg['DesignFactors'][code]['internal_pressure']
            else:
                continue
            validate.in_range('Fd', factor, 0, 1, low_inclusive=False)
            weld = cfg[flag]['Material']['WeldFactor']['Seamless']
            validate.in_range('Seamless', weld, 0, 1, low_inclusive=False)
