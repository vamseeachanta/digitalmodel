"""Custom input handling for API 579 assessments."""

import pandas as pd
from ...common.yml_utilities import WorkingWithYAML

ww_yaml = WorkingWithYAML()


def ExcelRead(data):
    # dtype=object keeps each cell's Excel type, so a TRUE cell stays a
    # boolean for the caller to refuse instead of becoming 1.0.
    ww_yaml_cfg = {'filename': data['io']}
    data['io'] = ww_yaml.get_library_filename(ww_yaml_cfg)

    df = pd.read_excel(data['io'], sheet_name = data['sheet_name'], \
            skiprows=data['skiprows'], skipfooter= data['skipfooter'], \
            index_col=data['index_col'], dtype=data.get('dtype'))

    return df
