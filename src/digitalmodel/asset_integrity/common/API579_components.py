"""Component helpers for API 579 fitness-for-service calculations."""

import math

import numpy as np
import pandas as pd
from pathlib import Path

from ..custom.API579.plotContourf import plotContourf
from ..custom.API579.customInputs import ExcelRead
from ..custom.MaterialProperties import MaterialProperties
from .data import AttributeDict
from digitalmodel.common import validate
from .pipe_components import PipeComponents

from .DataFrame_To_Image import DataFrame_To_Image
from ..custom.API579.plotCustom import plotCustom
from ..custom.API579.saveData import saveDataYaml
from .DataFrame_To_xlsx import DataFrameArray_To_xlsx_openpyxl


class API579_components():

    def __init__(self, cfg):
        self.cfg = cfg

    def _generate_plots(self):
        return self.cfg.get("default", {}).get("config", {}).get(
            "generate_plots", True
        )

    def _to_builtin(self, value):
        if isinstance(value, dict):
            return {key: self._to_builtin(item) for key, item in value.items()}
        if isinstance(value, list):
            return [self._to_builtin(item) for item in value]
        if isinstance(value, tuple):
            return [self._to_builtin(item) for item in value]
        if isinstance(value, np.generic):
            return value.item()
        return value

    def _inline_grid_to_dataframe(self, data):
        grid = data["grid"]
        values = grid["values"]
        index = grid.get("index")
        if index is None:
            index = list(range(len(values)))
        columns = grid.get("columns")
        if columns is None:
            columns = list(range(len(values[0]))) if len(values) else []
        return pd.DataFrame(values, index=index, columns=columns)

    @staticmethod
    def _fca_samples(samples):
        values = validate.non_negative_values("FCA", samples)
        if values.ndim != 1 or not values.size:
            raise ValueError("FCA requires a non-empty list of allowances")
        return values

    @staticmethod
    def _corrected_wall(df, factor, *, allow_missing=False):
        # Check before multiplication can turn a boolean reading into 0 or 1.
        if allow_missing:
            # Preserve gaps until LML checks their positions against the flaw.
            raw = df.to_numpy()
            measured = pd.notna(raw)
            values = np.full(df.shape, np.nan)
            values[measured] = validate.non_negative_values("wall readings", raw[measured])
        else:
            values = validate.non_negative_values("wall readings", df)
        return pd.DataFrame(values, index=df.index, columns=df.columns) * validate.positive(
            "DataCorrectionFactor", factor)

    def _allowable_fca(self, design_pressure, fca, mawp):
        """Return (allowable FCA or None, status record) for one demand.

        Samples must be finite, FCA strictly increasing and MAWP non-increasing
        with FCA. A value is reported only when the smallest sampled FCA meets
        the design pressure: BRACKETED interpolates between a passing and a
        failing sample; LOWER_BOUND means every sample passes, so the largest
        sampled FCA is a lower bound. NOT_ACCEPTABLE means no sample passes.
        """
        fca = self._fca_samples(fca)
        mawp = validate.non_negative_values("MAWP", mawp)
        pressure = validate.positive("design pressure", design_pressure)
        if fca.size == 0 or fca.shape != mawp.shape:
            raise ValueError(
                "Allowable FCA requires non-empty, aligned FCA and MAWP samples")
        if not (np.isfinite(fca).all() and np.isfinite(mawp).all()
                and math.isfinite(pressure)):
            raise ValueError(
                "Allowable FCA requires finite FCA, MAWP and design pressure; "
                "got FCA={0}, MAWP={1}, pressure={2}".format(
                    fca.tolist(), mawp.tolist(), pressure))
        if np.any(np.diff(fca) <= 0):
            raise ValueError("FCA samples must be strictly increasing; got {0}".format(
                fca.tolist()))
        if np.any(np.diff(mawp) > 0):
            raise ValueError(
                "MAWP must not increase with FCA; got MAWP={0} for FCA={1}".format(
                    mawp.tolist(), fca.tolist()))
        if pressure > mawp[0]:
            return None, {
                "status": "NOT_ACCEPTABLE",
                "reason": ("design pressure {0} exceeds MAWP {1} at the smallest "
                           "sampled FCA {2}; no sampled FCA meets the demand").format(
                               pressure, mawp[0], fca[0]),
            }
        if pressure <= mawp[-1]:
            return float(fca[-1]), {
                "status": "LOWER_BOUND",
                "reason": ("design pressure {0} is met at every sampled FCA; the "
                           "allowable FCA is at least the largest sample {1}").format(
                               pressure, fca[-1]),
            }
        value = float(np.interp(pressure, mawp[::-1], fca[::-1]))
        return value, {
            "status": "BRACKETED",
            "reason": ("design pressure {0} lies between sampled MAWP {1} and {2}; "
                       "linear interpolation between passing and failing samples"
                       ).format(pressure, mawp[0], mawp[-1]),
        }

    def gml(self):
        import pandas as pd

        # Refuse unsupported design codes before any plot, file or folder write.
        MaterialProperties(self.cfg).check_design_codes()
        self.cfg['Result'] = {}
        self.cfg['Result']['Circumference'] = []
        self.cfg['Result']['GML_MAWP'] = []
        self.cfg['Result']['GML_Acceptable_FCA'] = []
        self.cfg['Result']['GML_Acceptable_FCA_Status'] = []

        self.read_gml_grids()

        for fileIndex in range(0, len(self.gml_wt_grids)):
            df = self.gml_wt_grids[fileIndex]
            if self._generate_plots():
                self.prepare_contour_plot_gml(df, fileIndex)

            summary, GMLMAWPResults = self.API579GML(df, fileIndex)
            self.cfg['Result']['Circumference'].append(summary)
            self.cfg['Result']['GML_MAWP'].append(
                self._to_builtin(GMLMAWPResults)
            )

            GMLMAWPResultsDF = pd.DataFrame.from_dict(GMLMAWPResults)
            FileName = self.cfg['Analysis']['result_folder'] + self.cfg[
                'Analysis']['file_name'] + 'Summary_GML_' + str(fileIndex)
            print(FileName)
            if GMLMAWPResults:
                Acceptable_FCA, fca_status = self._allowable_fca(
                    self.cfg['Design'][0]['InternalPressure']['Outer_Pipe'],
                    GMLMAWPResultsDF['FCA'].values,
                    GMLMAWPResultsDF['MAWP'].values)
                if summary["FCA Withheld"]:
                    fca_status["reason"] += "; " + summary["WT Acceptability Reason"]
            else:
                # The local wall criterion failed; the envelope is withheld.
                Acceptable_FCA = None
                fca_status = {
                    "status": "NOT_EVALUATED",
                    "reason": summary.get("WT Acceptability Reason",
                                          "GML pressure envelope withheld"),
                }
            self.cfg['Result']['GML_Acceptable_FCA'].append(
                self._to_builtin(Acceptable_FCA)
            )
            self.cfg['Result']['GML_Acceptable_FCA_Status'].append(
                self._to_builtin(fca_status))
            print("Acceptable GML FCA for design condition 1 is : {0} ({1}: {2})".format(
                Acceptable_FCA, fca_status['status'], fca_status['reason']))

            if self._generate_plots():
                self.plot_and_save_gml_results(Acceptable_FCA, GMLMAWPResultsDF,
                                               fileIndex)

        return self.cfg

    def plot_and_save_gml_results(self, Acceptable_FCA, GMLMAWPResultsDF,
                                  fileIndex):

        if self.cfg.default['Analysis']['GML']['data_source'] == 'xlsx':
            custom_data = self.cfg['ReadingSets'][fileIndex].copy()
        elif self.cfg.default['Analysis']['GML']['data_source'] == 'simulated':
            custom_data = self.cfg['gml_simulated_grid'][fileIndex].copy()
        file_name = self.cfg['Analysis']['result_folder'] + self.cfg[
            'Analysis']['file_name'] + '_' + custom_data['Label'].replace(
                ' ', '_') + '_summary_GML_PLT'
        if Acceptable_FCA is not None and len(GMLMAWPResultsDF) > 0:
            self._plot_gml_mawp(Acceptable_FCA, GMLMAWPResultsDF, custom_data,
                                file_name)
        file_name = self.cfg['Analysis']['result_folder'] + self.cfg[
            'Analysis']['file_name'] + '_' + custom_data['Label'].replace(
                ' ', '_') + '_summary_GML_TBL'
        saveDataYaml(self.cfg, file_name)
        GMLSummaryDF = pd.DataFrame.from_dict(
            self.cfg['Result']['Circumference'])
        GMLSummaryDF = GMLSummaryDF.round(3)
        cols = [
            'Description', "Len (inch)", "Min WT (inch)", "Avg. WT (inch)",
            'Corr. Rate (inch/year)', 'Rem. Life (yrs)', "Max WT (inch)"
        ]
        GMLSummaryDF = GMLSummaryDF[cols]
        DataFrame_To_Image(GMLSummaryDF, file_name + '.png')
        GMLSummaryDF.to_csv(file_name + '.csv')

    def _plot_gml_mawp(self, Acceptable_FCA, GMLMAWPResultsDF, custom_data,
                       file_name):
        custom_plot_data = {
            "PltSupTitle":
                self.cfg['PlotSettings']['GML']['PltSupTitle'],
            "PltTitle":
                self.cfg['PlotSettings']['GML']['PltTitle'] + ', ' +
                custom_data['Label'],
            "PltXLabel":
                self.cfg['PlotSettings']['GML']['PltXLabel'],
            "PltYLabel":
                self.cfg['PlotSettings']['GML']['PltYLabel'],
            'Label': ['MAWP'],
            'PltColumns': ['FCA', 'MAWP'],
            "YLim":
                self.cfg['PlotSettings']['GML']['ylim'],
            'Axhline': [
                self.cfg['Design'][0]['InternalPressure']['Outer_Pipe']
            ],
            'TextFields': [{
                "x":
                    0.0,
                "y":
                    GMLMAWPResultsDF['MAWP'][0] + 100,
                "Text":
                    'MAWP at 0 inch FCA: {0:.0f} psi'.format(
                        GMLMAWPResultsDF['MAWP'][0])
            }, {
                "x":
                    Acceptable_FCA,
                "y":
                    self.cfg['Design'][0]['InternalPressure']['Outer_Pipe'] +
                    150,
                "Text":
                    'Allowable FCA: {0:.4f} inch'.format(Acceptable_FCA)
            }],
            'FileName':
                file_name + '.png'
        }

        plotCustom(GMLMAWPResultsDF, custom_plot_data)

    def prepare_contour_plot_gml(self, df, fileIndex):
        # TODO Move contour plot to vizualization library

        if self.cfg.default['Analysis']['GML']['data_source'] == 'xlsx':
            custom_data = self.cfg['ReadingSets'][fileIndex].copy()
        elif self.cfg.default['Analysis']['GML']['data_source'] == 'simulated':
            custom_data = self.cfg['gml_simulated_grid'][fileIndex].copy()
        file_name = self.cfg['Analysis']['result_folder'] + self.cfg[
            'Analysis']['file_name'] + '_' + custom_data['Label'].replace(
                ' ', '_')

        # Generate Heat Map (X = Circumference, Y = Length)
        custom_plot_data = {
            "Index_Name":
                'Length',
            "Columns_Name":
                'Circumference',
            "FileName":
                file_name,
            "PltSupTitle":
                self.cfg['PlotSettings']['Data']['PltSupTitle'],
            "PltTitle":
                self.cfg['PlotSettings']['Data']['PltTitle'] + ' ' +
                custom_data['Label'] +
                ', Tnom: {0} inch, TminBurst: {1} inch'.format(
                    self.cfg.Outer_Pipe['Geometry']['Design_WT'],
                    self.cfg.Outer_Pipe['Geometry']['tmin']),
            "PltXLabel":
                self.cfg['PlotSettings']['Data']['PltXLabel'],
            "PltYLabel":
                self.cfg['PlotSettings']['Data']['PltYLabel'],
            "PltLims":
                custom_data['Contour'],
        # https://matplotlib.org/api/_as_gen/matplotlib.pyplot.imshow.html
            "PltOrigin":
                'upper',
            "PltShowContourLines":
                False,
            "DataFrameRowReversed":
                True
        }
        # plotHeatMap(df, customdata)
        plotContourf(df, custom_plot_data)
        # Generate Heat Map (X = Length, Y = Circumference)
        custom_plot_data = {
            "Index_Name":
                'Length',
            "Columns_Name":
                'Circumference',
            "FileName":
                file_name + '_Transpose',
            "PltSupTitle":
                self.cfg['PlotSettings']['Data']['PltSupTitle'],
            "PltTitle":
                self.cfg['PlotSettings']['Data']['PltTitle'] + ' ' +
                custom_data['Label'] +
                ', Tnom: {0} inch, TminBurst: {1} inch'.format(
                    self.cfg.Outer_Pipe['Geometry']['Design_WT'],
                    self.cfg.Outer_Pipe['Geometry']['tmin']),
            "PltXLabel":
                self.cfg['PlotSettings']['Data']['PltYLabel'],
            "PltYLabel":
                self.cfg['PlotSettings']['Data']['PltXLabel'],
            "PltLims":
                custom_data['Contour'],
        # https://matplotlib.org/api/_as_gen/matplotlib.pyplot.imshow.html
            "PltOrigin":
                'upper',
            "PltShowContourLines":
                False,
            "DataFrameRowReversed":
                True
        }
        # plotHeatMap(df, customdata)
        plotContourf(df.T, custom_plot_data)

    def lml(self):
        import pandas as pd

        # Refuse unsupported design codes before any plot, file or folder write.
        MaterialProperties(self.cfg).check_design_codes()
        LMLSummaryDFArray = []
        LMLFileNameArray = []
        self.cfg.setdefault('Result', {})
        self.cfg['Result']['LML'] = []
        self.cfg['Result']['LML_Acceptable_FCA'] = []
        for fileIndex in range(0, len(self.cfg['LML']['LTA'])):
            customdata = {
                "io": self.cfg['LML']['LTA'][fileIndex]['io'],
                "sheet_name": self.cfg['LML']['LTA'][fileIndex]['sheet_name'],
                "skiprows": self.cfg['LML']['LTA'][fileIndex]['skiprows'],
                "skipfooter": self.cfg['LML']['LTA'][fileIndex]['skipfooter'],
                "index_col": self.cfg['LML']['LTA'][fileIndex]['index_col'],
                "dtype": object,
            }
            if self.cfg['LML']['LTA'][fileIndex].get('grid') is not None:
                df = self._inline_grid_to_dataframe(
                    self.cfg['LML']['LTA'][fileIndex]
                )
            else:
                df = ExcelRead(customdata)
            df = self._corrected_wall(
                df, self.cfg['LML']['LTA'][fileIndex]['DataCorrectionFactor'],
                allow_missing=True)
            LMLResults = self.API579LML(df, self.cfg, fileIndex)
            LMLSummaryDF = pd.DataFrame.from_dict(LMLResults)
            self.cfg['Result']['LML'].append(self._to_builtin(LMLResults))
            FileName = self.cfg['Analysis']['result_folder'] + self.cfg[
                'Analysis']['file_name'] + 'Summary_LML_' + str(fileIndex)
            LMLFileNameArray.append('LML_' + str(fileIndex) + '_')
            decimalArray = pd.Series(
                [2, 2, 0, 0, 0, 0, 3, 3, 3, 3, 3, 1, 1, 3, 3, 3],
                index=LMLSummaryDF.columns.drop(
                    ["Level 2 qualification", "Level 2 limitation",
                     "Level 2 governing interval",
                     "Circumferential extent check", "Overall disposition",
                     "Disposition reason"]))
            LMLSummaryDF = LMLSummaryDF.round(decimalArray)
            LMLSummaryDFArray.append(LMLSummaryDF)
            if self._generate_plots():
                DataFrame_To_Image(LMLSummaryDF,
                                   FileName + '_TBL' + '.png',
                                   col_width=1.0)
            # LMLSummaryDF.to_csv(FileName + '_TBL' +'.csv')
            # DataFrame_To_xlsx(LMLSummaryDF, customdata)
            no_of_design_conditions = len(self.cfg['Design'])
            fca_records = []
            self.cfg['Result']['LML_Acceptable_FCA'].append(fca_records)
            qualifications = {
                result["Level 2 qualification"] for result in LMLResults}
            for design_condition_index in range(0, no_of_design_conditions):
                print(FileName)
                design_pressure = self.cfg['Design'][design_condition_index][
                    'InternalPressure']['Outer_Pipe']
                if qualifications != {"QUALIFIED"}:
                    # Unqualified Level 2 pressures cannot set an allowance.
                    fca_record = {
                        "value": None,
                        "status": "NOT_EVALUATED",
                        "reason": ("Level 2 MAWPr qualification is {0}; no "
                                   "allowable LML FCA is derived").format(
                                       sorted(qualifications)),
                    }
                else:
                    # Unrounded results; the summary table is display-rounded.
                    value, fca_record = self._allowable_fca(
                        design_pressure,
                        [result["FCA"] for result in LMLResults],
                        [result["MAWPr, L2"] for result in LMLResults])
                    fca_record = dict(fca_record, value=value)
                fca_record["design_condition"] = design_condition_index
                fca_records.append(self._to_builtin(fca_record))
                print("Acceptable LML FCA is : {0} ({1}: {2})".format(
                    fca_record["value"], fca_record["status"],
                    fca_record["reason"]))

                customdata = {
                    "PltSupTitle":
                        self.cfg['PlotSettings']['LML']['PltSupTitle'],
                    "PltTitle":
                        self.cfg['PlotSettings']['LML']['PltTitle'] + ', ' +
                        self.cfg['LML']['LTA'][fileIndex]['Label'],
                    "PltXLabel":
                        self.cfg['PlotSettings']['LML']['PltXLabel'],
                    "PltYLabel":
                        self.cfg['PlotSettings']['LML']['PltYLabel'],
                    'Label': [
                        'MAWP, No Flaw', 'MAWP Reduced, L1', 'MAWP Reduced, L2'
                    ],
                    'PltColumns': ['FCA', 'MAWP', 'MAWPr, L1', 'MAWPr, L2'],
                    "YLim": [10000, 20000],
                    'Axhline': [
                        self.cfg['Design'][design_condition_index]
                        ['InternalPressure']
                    ],
                # 'Text': 'MAWP Reduced, Flaw dimension o: s={0} and c={1},  Min. Measured WT ={2}' .format(LMLSummaryDF.iloc[0]['s'], LMLSummaryDF.iloc[0]['c'], LMLSummaryDF.iloc[0]['tmm']),
                    'TextFields': [{
                        "x": 0.05,
                        "y": 1200,
                        "Text": "MAWP Reduced"
                    }, {
                        "x":
                            0.15,
                        "y":
                            14000,
                        "Text":
                            "Flaw dimension (inch): s={0} and c={1}".format(
                                LMLSummaryDF.iloc[0]['s'],
                                LMLSummaryDF.iloc[0]['c'])
                    }, {
                        "x":
                            0.15,
                        "y":
                            13500,
                        "Text":
                            "Nominal WT (inch) ={0:.3f}".format(
                                self.cfg.Outer_Pipe['Geometry']['Design_WT'])
                    }, {
                        "x":
                            0.15,
                        "y":
                            13000,
                        "Text":
                            "Avg. Measured WT (inch) ={0}".format(
                                LMLSummaryDF.iloc[0]['tavg'])
                    }, {
                        "x":
                            0.15,
                        "y":
                            12000,
                        "Text":
                            "Min. Measured WT (inch)={0}".format(
                                LMLSummaryDF.iloc[0]['tmm'])
                    }, {
                        "x":
                            0.15,
                        "y":
                            11000,
                        "Text":
                            "FCA outsideFlaw = {0} times FCA flaw".format(
                                self.cfg['LML']['LTA'][fileIndex]
                                ['FCANonFlawRatio'])
                    }],
                    'FileName':
                        self.cfg['Analysis']['result_folder'] +
                        self.cfg['Analysis']['file_name'] + 'Summary_LML_' +
                        str(fileIndex) + '_PLT' + '.png'
                }
                if self._generate_plots():
                    plotCustom(LMLSummaryDF, customdata)

                #  For plot without the MAWP
                customdata = {
                    "PltSupTitle":
                        self.cfg['PlotSettings']['LML']['PltSupTitle'],
                    "PltTitle":
                        self.cfg['PlotSettings']['LML']['PltTitle'] + ', ' +
                        self.cfg['LML']['LTA'][fileIndex]['Label'],
                    "PltXLabel":
                        self.cfg['PlotSettings']['LML']['PltXLabel'],
                    "PltYLabel":
                        self.cfg['PlotSettings']['LML']['PltYLabel'],
                    'Label': ['MAWP Reduced, L1', 'MAWP Reduced, L2'],
                    'PltColumns': ['FCA', 'MAWPr, L1', 'MAWPr, L2'],
                    "YLim": [10000, 20000],
                    'Axhline': [
                        self.cfg['Design'][design_condition_index]
                        ['InternalPressure']
                    ],
                # 'Text': 'MAWP Reduced, Flaw dimension o: s={0} and c={1},  Min. Measured WT ={2}' .format(LMLSummaryDF.iloc[0]['s'], LMLSummaryDF.iloc[0]['c'], LMLSummaryDF.iloc[0]['tmm']),
                    'TextFields': [{
                        "x": 0.05,
                        "y": 1200,
                        "Text": "MAWP Reduced"
                    }, {
                        "x":
                            0.15,
                        "y":
                            14000,
                        "Text":
                            "Flaw dimension (inch): s={0} and c={1}".format(
                                LMLSummaryDF.iloc[0]['s'],
                                LMLSummaryDF.iloc[0]['c'])
                    }, {
                        "x":
                            0.15,
                        "y":
                            13500,
                        "Text":
                            "Nominal WT (inch) ={0:.3f}".format(
                                self.cfg.Outer_Pipe['Geometry']['Design_WT'])
                    }, {
                        "x":
                            0.15,
                        "y":
                            13000,
                        "Text":
                            "Avg. Measured WT (inch) ={0}".format(
                                LMLSummaryDF.iloc[0]['tavg'])
                    }, {
                        "x":
                            0.15,
                        "y":
                            12000,
                        "Text":
                            "Min. Measured WT (inch)={0}".format(
                                LMLSummaryDF.iloc[0]['tmm'])
                    }, {
                        "x":
                            0.15,
                        "y":
                            11000,
                        "Text":
                            "FCA outsideFlaw = {0} times FCA flaw".format(
                                self.cfg['LML']['LTA'][fileIndex]
                                ['FCANonFlawRatio'])
                    }],
                    'FileName':
                        self.cfg['Analysis']['result_folder'] +
                        self.cfg['Analysis']['file_name'] + 'Summary_LML_' +
                        str(fileIndex) + '_PLT1' + '.png'
                }
                if self._generate_plots():
                    plotCustom(LMLSummaryDF, customdata)

            #  Send LML Data to Excel Sheet
            customdata = {
                "FileName":
                    self.cfg['Analysis']['result_folder'] +
                    self.cfg['Analysis']['file_name'] + '.xlsx',
                "SheetNames":
                    LMLFileNameArray,
                "thin_border":
                    True
            }
            if self._generate_plots():
                DataFrameArray_To_xlsx_openpyxl(LMLSummaryDFArray, customdata)

        return self.cfg

    def b31g(self):
        from ..custom.API579.customInputs import ExcelRead
        from ..custom.API579.plotCustom import plotCustom

        for fileIndex in range(0, len(self.cfg['B31G'])):
            customdata = {
                "io": self.cfg['B31G'][fileIndex]['io'],
                "sheet_name": self.cfg['B31G'][fileIndex]['sheet_name'],
                "skiprows": self.cfg['B31G'][fileIndex]['skiprows'],
                "skipfooter": self.cfg['B31G'][fileIndex]['skipfooter'],
                "index_col": self.cfg['B31G'][fileIndex]['index_col']
            }
            df = ExcelRead(customdata)
            df.replace(to_replace='No Limit', value=99, inplace=True)
            df.reset_index(level=0, inplace=True)
            df.columns = df.columns.map(str)

            customdata = {
                "PltSupTitle":
                    self.cfg['PlotSettings']['B31G']['PltSupTitle'],
                "PltTitle":
                    self.cfg['PlotSettings']['B31G']['PltTitle'] + ', ' +
                    self.cfg['B31G'][fileIndex]['Label'],
                "PltXLabel":
                    self.cfg['PlotSettings']['B31G']['PltXLabel'],
                "PltYLabel":
                    self.cfg['PlotSettings']['B31G']['PltYLabel'],
                'Label': ['Pipe WT:' + str(x) for x in df.columns]
                         [1:len(df.columns)],
                'PltColumns': [str(x) for x in df.columns],
                "YLim": [0, 20],
                'Axhline': [self.cfg['B31G'][fileIndex]['LengthLimit']],
            # 'Text': 'MAWP Reduced, Flaw dimension o: s={0} and c={1},  Min. Measured WT ={2}' .format(LMLSummaryDF.iloc[0]['s'], LMLSummaryDF.iloc[0]['c'], LMLSummaryDF.iloc[0]['tmm']),
                'TextFields': [{
                    "x": 0.05,
                    "y": 1200,
                    "Text": " "
                }, {
                    "x": 0.05,
                    "y": 1000,
                    "Text": " "
                }],
                'FileName':
                    self.cfg['Analysis']['result_folder'] +
                    self.cfg['Analysis']['file_name'] + 'B31G_' +
                    str(fileIndex) + '_PLT' + '.png'
            }

            plotCustom(df, customdata)

        return self.cfg

    def read_gml_grids(self):
        readers = {
            'xlsx': self.read_gml_grids_from_excel,
            'simulated': self.read_gml_grids_from_simulations,
            'inline': self.read_gml_grids_from_inline,
        }
        data_source = self.cfg.default['Analysis']['GML']['data_source']
        if data_source not in readers:
            raise ValueError(
                "Unsupported GML data_source {0!r}; expected one of {1}".format(
                    data_source, sorted(readers)))
        readers[data_source]()
        if not self.gml_wt_grids:
            raise ValueError(
                "GML requires at least one reading set; none were supplied "
                "for data_source {0!r}".format(data_source))

    def _append_gml_grid(self, df, sets_key, fileIndex):
        # Rejecting (not skipping) keeps grids aligned with their metadata.
        if len(df) == 0 or len(df.columns) == 0:
            label = self.cfg[sets_key][fileIndex].get('Label')
            raise ValueError(
                "GML reading set {0} index {1} ({2!r}) has no wall readings "
                "(shape {3}); it cannot be assessed".format(
                    sets_key, fileIndex, label, df.shape))
        self.gml_wt_grids.append(df)

    def read_gml_grids_from_inline(self):
        self.gml_wt_grids = []
        for fileIndex in range(0, len(self.cfg['ReadingSets'])):
            df = self._inline_grid_to_dataframe(self.cfg['ReadingSets'][fileIndex])
            df = self._corrected_wall(df, self.cfg['ReadingSets'][fileIndex]['DataCorrectionFactor'])
            self._append_gml_grid(df, 'ReadingSets', fileIndex)

    def read_gml_grids_from_simulations(self):
        self.gml_wt_grids = []
        for fileIndex in range(0, len(self.cfg['gml_simulated_grid'])):
            custom_data = self.cfg['gml_simulated_grid'][fileIndex]
            df = self.simulate_wt_grid(custom_data)
            self._append_gml_grid(df, 'gml_simulated_grid', fileIndex)

    def simulate_wt_grid(self, data):
        import math

        import pandas as pd

        rows = data['grid_length']
        columns = int(self.cfg.Outer_Pipe['Geometry']['Nominal_OD'] * math.pi)
        axial = data['axial_length']
        width = data['circumferencial_length']
        for key, size, limit in (('grid_length', rows, rows),
                                 ('axial_length', axial, rows),
                                 ('circumferencial_length', width, columns)):
            if (isinstance(size, bool) or not isinstance(size, (int, np.integer))
                    or not 0 < size <= limit):
                raise ValueError(f"{key} must be a positive integer within the grid")
        wall = self.cfg.Outer_Pipe['Geometry']['Design_WT']
        df = pd.DataFrame(wall * data['wt_to_nominal_outside_loss_area'],
                          index=range(rows), columns=range(columns), dtype=float)
        start = (rows - axial) // 2
        left = (columns - width) // 2
        df.iloc[start:start + axial, left:left + width] = (
            wall * data['wt_to_nominal_loss_area'])

        return df

    def read_gml_grids_from_excel(self):
        self.gml_wt_grids = []
        for fileIndex in range(0, len(self.cfg['ReadingSets'])):
            customdata = {
                "io": self.cfg['ReadingSets'][fileIndex]['io'],
                "sheet_name": self.cfg['ReadingSets'][fileIndex]['sheet_name'],
                "skiprows": self.cfg['ReadingSets'][fileIndex]['skiprows'],
                "skipfooter": self.cfg['ReadingSets'][fileIndex]['skipfooter'],
                "index_col": self.cfg['ReadingSets'][fileIndex]['index_col'],
                "dtype": object,
            }
            df = ExcelRead(customdata)
            df = self._corrected_wall(df, self.cfg['ReadingSets'][fileIndex]['DataCorrectionFactor'])
            self._append_gml_grid(df, 'ReadingSets', fileIndex)

    def API579GML(self, df, fileIndex):
        import math

        cfg = self.cfg
        customdata = {
            "tmin":
                cfg.Outer_Pipe['Geometry']['tmin'],
            "NominalID":
                cfg.Outer_Pipe['Geometry']['Nominal_OD'] -
                2 * cfg.Outer_Pipe['Geometry']['Design_WT'],
            "RSFa":
                cfg['API579Parameters']['RSFa'],
            "NominalWT":
                cfg.Outer_Pipe['Geometry']['Design_WT'],
            "Age":
                cfg['API579Parameters']['Age'],
            "FCARateFloor":
                cfg['API579Parameters']['FCARateFloor'],
            "FutureCorrosionRate":
                self.cfg.default['Analysis']['GML']['FCARate']
        }

        allowances = self._fca_samples(cfg.default['Analysis']['GML']['FCA'])
        offsets = validate.finite_values("circumferential coordinates", df.columns)
        if not offsets.size or np.any(np.diff(offsets) <= 0):
            raise ValueError("GML circumferential coordinates must increase")
        period = validate.positive(
            "Nominal_OD", cfg.Outer_Pipe['Geometry']['Nominal_OD']) * math.pi
        if offsets[-1] - offsets[0] >= period:
            raise ValueError(
                "GML circumferential coordinates span {0} inch, not less than the "
                "circumference {1} inch".format(offsets[-1] - offsets[0], period))
        # Perform AssementLengthEvaluation for all data
        data = self.GMLAssessmentLengthEvaluation(df.min(), customdata)
        # AssessmentLength determination
        if cfg['default']['Analysis']['GML']['Circumference']:
            RemainingLife_df = df.copy()
            FutureCorrosionRate_df = df.copy()
            HistoricalCorrosionRate_df = df.copy()
            Tmin_df = df.copy()
            Tmax_df = df.copy()
            Tmean_df = df.copy()
            WTAcceptabilityRatio_df = df.copy()
            AveragingLength_df = df.copy()
            COVWT_df = df.copy()
            MAWP_df = df.copy()

            if (cfg.default['settings']
                ['AssessmentLengthCeilingFactor_Circumference'] != None):
                LengthCeilLimit = cfg.default['settings']['AssessmentLengthCeilingFactor_Circumference'] * math.pi * \
                                  cfg['Geometry']['NominalOD']
                if data['AveragingLength'] > LengthCeilLimit:
                    data['AveragingLength'] = LengthCeilLimit

            trial_length = data['AveragingLength']
            wt_acceptability_ratios = []
            # Construct thickness profile array
            for MarchingLengthIndex in range(0, len(df)):
                for MarchingCircumIndex in range(0, len(df.columns)):
                    # Offsets are measured from this window's own start.
                    window = self._circumferential_offsets(
                        offsets, MarchingCircumIndex, period)
                    AveragingIndexRange = self.get_nearest_vector_index(
                        window, trial_length)
                    DataArray = [
                        df.iloc[MarchingLengthIndex, (MarchingCircumIndex + i) % len(offsets)]
                        for i in range(AveragingIndexRange)
                    ]
                    data = self.GMLAssessmentLengthEvaluation(
                        DataArray, customdata)

                    if (cfg.default['settings']
                        ['AssessmentLengthCeilingFactor_Circumference'] !=
                            None):
                        LengthCeilLimit = cfg.default['settings']['AssessmentLengthCeilingFactor_Circumference'] * math.pi * \
                                          cfg.Outer_Pipe['Geometry']['Nominal_OD']
                        if data['AveragingLength'] > LengthCeilLimit:
                            data['AveragingLength'] = LengthCeilLimit

                    AveragingIndexRange2 = self.get_nearest_vector_index(
                        window, data['AveragingLength'])
                    # Rebuild the final window independently of the trial window.
                    DataArray = [
                        df.iloc[MarchingLengthIndex, (MarchingCircumIndex + i) % len(offsets)]
                        for i in range(AveragingIndexRange2)
                    ]
                    data = self.GMLAssessmentLengthEvaluation(DataArray, customdata)
                    data['AveragingLength'] = window[AveragingIndexRange2 - 1]

                    # Variable-length windows can share an end but never a start.
                    ColumnIndex = MarchingCircumIndex
                    customdata.update(data)
                    data = self.GMLAcceptability(customdata)
                    customdata.update(data)
                    wt_acceptability_ratios.append(
                        customdata['WTAcceptabilityRatio'])

                    RemainingLife_df.iloc[
                        MarchingLengthIndex,
                        ColumnIndex] = customdata['remainingLife']
                    FutureCorrosionRate_df.iloc[
                        MarchingLengthIndex,
                        ColumnIndex] = customdata['futureCorrosionRate']
                    HistoricalCorrosionRate_df.iloc[
                        MarchingLengthIndex,
                        ColumnIndex] = customdata['HistoricalCorrosionRate']
                    Tmin_df.iloc[MarchingLengthIndex,
                                 ColumnIndex] = customdata['tmm']
                    Tmax_df.iloc[MarchingLengthIndex,
                                 ColumnIndex] = customdata['tmax']
                    Tmean_df.iloc[MarchingLengthIndex,
                                  ColumnIndex] = customdata['tam']
                    WTAcceptabilityRatio_df.iloc[
                        MarchingLengthIndex,
                        ColumnIndex] = customdata['WTAcceptabilityRatio']
                    AveragingLength_df.iloc[
                        MarchingLengthIndex,
                        ColumnIndex] = customdata['AveragingLength']

            PrefixFileName = cfg['Analysis']['result_folder'] + cfg['Analysis'][
                'file_name'] + '_Circumference_' + str(fileIndex) + '_'
            self.SaveResults(RemainingLife_df,
                             PrefixFileName + 'RemainingLife_df')
            self.SaveResults(FutureCorrosionRate_df,
                             PrefixFileName + 'FutureCorrosionRate_df')
            self.SaveResults(HistoricalCorrosionRate_df,
                             PrefixFileName + 'HistoricalCorrosionRate_df')
            self.SaveResults(Tmin_df, PrefixFileName + 'Tmin_df')
            self.SaveResults(Tmax_df, PrefixFileName + 'Tmax_df')
            self.SaveResults(Tmean_df, PrefixFileName + 'Tmean_df')
            self.SaveResults(WTAcceptabilityRatio_df,
                             PrefixFileName + 'WTAcceptabilityRatio_df')
            self.SaveResults(AveragingLength_df,
                             PrefixFileName + 'AveragingLength_df')

            if self.cfg.default['Analysis']['GML']['data_source'] == 'xlsx':
                custom_grid_data = self.cfg['ReadingSets'][fileIndex].copy()
            elif self.cfg.default['Analysis']['GML'][
                    'data_source'] == 'simulated':
                custom_grid_data = self.cfg['gml_simulated_grid'][
                    fileIndex].copy()
            elif self.cfg.default['Analysis']['GML']['data_source'] == 'inline':
                custom_grid_data = self.cfg['ReadingSets'][fileIndex].copy()

            file_name = self.cfg['Analysis']['result_folder'] + self.cfg[
                'Analysis']['file_name'] + '_' + custom_grid_data[
                    'Label'].replace(' ', '_')

            summary = {
                "Description":
                    custom_grid_data['Label'],
                "Rem. Life (yrs)":
                    RemainingLife_df.min(axis=0, skipna=True).min(),
                "Corr. Rate (inch/year)":
                    FutureCorrosionRate_df.max(axis=0, skipna=True).max(),
            #  "Max Historical Corrosion Rate (inch/year)": HistoricalCorrosionRate_df.max(axis=0, skipna=True).max(),
                "Min WT (inch)":
                    Tmin_df.min(axis=0, skipna=True).min(),
                "Max WT (inch)":
                    Tmax_df.max(axis=0, skipna=True).max(),
                "Avg. WT (inch)":
                    Tmean_df.min(axis=0, skipna=True).min(),
                "Len (inch)":
                    AveragingLength_df.min(axis=0, skipna=True).min()
            }

            # Thickness-based life assumes the average wall thins down to tmin, an
            # allowance of tam - tmin, so the local minimum must still satisfy
            # Table 4.4 with that allowance (tmm - FCAml) in every window.
            ratios = np.asarray(wt_acceptability_ratios, dtype=float)
            min_ratio = float(ratios.min()) if ratios.size else math.nan
            summary["Min WT Acceptability Ratio"] = min_ratio
            if ratios.size and np.isfinite(ratios).all() and min_ratio >= 1.0:
                summary["Rem. Life Reason"] = (
                    "min WTAcceptabilityRatio {0} >= 1.0".format(min_ratio))
            else:
                summary["Rem. Life (yrs)"] = None
                summary["Rem. Life Reason"] = (
                    "min WTAcceptabilityRatio {0} is below 1.0 or not finite; "
                    "remaining life withheld".format(min_ratio))

            # API 579-1/ASME FFS-1 2007 Table 4.4, minimum measured thickness:
            # (tmm - FCA) >= max(0.5 tmin, max(0.2 tnom, 0.10 inch)), with FCA
            # the allowance being assessed. A row that fails has no MAWP.
            tmm = Tmin_df.min(axis=0, skipna=True).min()
            limit = self._local_thickness_limit(customdata)
            GMLMAWPResults = []
            withheld = []
            for FCA in allowances:
                local_ratio = float((tmm - FCA) / limit)
                if not local_ratio >= 1.0:
                    withheld.append(FCA)
                    continue
                t = Tmean_df.min(axis=0, skipna=True).min() - FCA

                MAWP = self.getMAWP(t, cfg)
                GMLResult = {"FCA": FCA, "t": t, "MAWP": MAWP,
                             "Local WT Ratio": local_ratio}
                GMLMAWPResults.append(GMLResult)

            summary["FCA Withheld"] = withheld
            criterion = "(tmm - FCA) >= {0} with tmm {1}".format(limit, tmm)
            if not withheld:
                summary["WT Acceptability Status"] = "ACCEPTABLE"
                summary["WT Acceptability Reason"] = (
                    "{0} holds at every sampled FCA".format(criterion))
            elif GMLMAWPResults:
                summary["WT Acceptability Status"] = "LIMITED_FCA"
                summary["WT Acceptability Reason"] = (
                    "{0} fails at FCA {1}; MAWP withheld there".format(
                        criterion, withheld))
            else:
                summary["WT Acceptability Status"] = "NOT_ACCEPTABLE"
                summary["WT Acceptability Reason"] = (
                    "{0} fails at every sampled FCA; GML pressure envelope "
                    "withheld".format(criterion))

        return summary, GMLMAWPResults

    def GMLAssessmentLengthEvaluation(self, DataArray, data):
        import math

        import numpy as np

        values = validate.non_negative_values("GML thickness profile", DataArray)
        if values.ndim != 1 or not values.size:
            raise ValueError("GML thickness profile must be a non-empty vector")
        tmin = validate.positive("tmin", data['tmin'])
        diameter = validate.positive("NominalID", data['NominalID'])
        rsfa = validate.in_range("RSFa", data['RSFa'], 0, 1, low_inclusive=False)
        tmm = values.min()
        tam = values.mean()
        tmax = values.max()

        FCAml = tam - tmin
        nominalWTml = validate.positive("tmin - FCAml", tmin - FCAml)
        IDml = validate.positive("adjusted NominalID", diameter + 2 * FCAml)
        Rt = (tmm - FCAml) / nominalWTml

        if Rt < rsfa:
            lengthParameter = 1.123 * math.sqrt((
                (1 - Rt) / (1 - Rt / rsfa))**2 - 1)
        else:
            lengthParameter = 50.00

        AveragingLength = lengthParameter * math.sqrt(IDml * nominalWTml)

        AssessmentLengthResult = {
            "AveragingLength": AveragingLength,
            "tmm": tmm,
            "FCAml": FCAml,
            "tam": tam,
            "LengthParameter": lengthParameter,
            "tmax": tmax
        }
        return AssessmentLengthResult

    @staticmethod
    def _local_thickness_limit(data):
        """Table 4.4 limit on tmm - FCA for piping and vessels (inch)."""
        return max(0.5 * data['tmin'], max(0.2 * data['NominalWT'], 0.1))

    def GMLAcceptability(self, data):
        age = validate.positive("Age", data["Age"])
        nominal = validate.positive("NominalWT", data["NominalWT"])
        tam = validate.non_negative("tam", data["tam"])
        tmin = validate.positive("tmin", data["tmin"])
        LHS = validate.non_negative("tmm", data["tmm"]) - validate.finite(
            "FCAml", data["FCAml"])
        RHS = self._local_thickness_limit({"tmin": tmin, "NominalWT": nominal})
        WTAcceptabilityRatio = LHS / RHS

        HistoricalCorrosionRate = (nominal - tam) / age
        rate = data["FutureCorrosionRate"]
        if rate == "Historical":
            floor = validate.non_negative("FCARateFloor", data["FCARateFloor"])
            rate = max(floor, HistoricalCorrosionRate)
        futureCorrosionRate = validate.positive("FutureCorrosionRate", rate)
        remainingLife = (tam - tmin) / futureCorrosionRate

        result = {
            "WTAcceptabilityRatio": WTAcceptabilityRatio,
            "remainingLife": remainingLife,
            "futureCorrosionRate": futureCorrosionRate,
            "HistoricalCorrosionRate": HistoricalCorrosionRate
        }

        return result

    @staticmethod
    def _circumferential_offsets(positions, start, period):
        """Distances from ``positions[start]`` to each station in marching order.

        ``positions`` are finite, strictly increasing circumferential
        coordinates (inch) spanning less than ``period``, the circumference
        pi * Nominal_OD. Stations before ``start`` are reached by wrapping
        round the pipe, so they lie ``period`` further on.
        """
        order = (start + np.arange(len(positions))) % len(positions)
        ahead = positions[order]
        return np.where(order >= start, ahead, ahead + period) - positions[start]

    def get_nearest_vector_index(self, array, value):
        vector_index = None
        for i in range(0, len(array)):
            if array[i] > value:
                vector_index = i
                break

        if vector_index != None:
            return vector_index
        else:
            return len(array)

    def SaveResults(self, df, FileName):
        df.to_csv(FileName + '.csv')

    def API579LML(self, df, cfg, fileIndex):
        LMLResults = self.LMLAcceptability(df, cfg, fileIndex)
        return LMLResults

    def LMLAcceptability(self, df, cfg, fileIndex):
        import math

        lta = cfg['LML']['LTA'][fileIndex]
        for key, limit in (("sIndex", len(df)), ("cIndex", len(df.columns))):
            bounds = lta[key]
            if (not isinstance(bounds, (list, tuple)) or len(bounds) != 2
                    or any(isinstance(i, bool) or not isinstance(i, (int, np.integer))
                           for i in bounds)
                    or not 0 <= bounds[0] < bounds[1] <= limit):
                raise ValueError(f"{key} must define a nonempty slice within the grid")
        sIndex0, sIndex1 = lta['sIndex']
        cIndex0, cIndex1 = lta['cIndex']
        lmsd = validate.non_negative("Lmsd", lta["Lmsd"])
        outside_ratio = validate.non_negative("FCANonFlawRatio", lta["FCANonFlawRatio"])
        allowances = self._fca_samples(lta['FCA'])
        dfLTA = df.iloc[sIndex0:sIndex1, cIndex0:cIndex1].copy()

        # The flaw must be complete. Count each measured background cell once.
        tmm = validate.non_negative_values("LML flaw wall readings", dfLTA).min()
        walls = df.to_numpy()
        outside = pd.notna(walls)
        outside[sIndex0:sIndex1, cIndex0:cIndex1] = False
        if not outside.any():
            raise ValueError("LML needs reference wall readings outside the flaw")
        trd = validate.non_negative_values(
            "LML background wall readings", walls[outside]).mean()

        source_label = Path(
            cfg['LML']['LTA'][fileIndex].get('io')
            or cfg['LML']['LTA'][fileIndex]['Label']
        ).stem
        customdata = {
            "Index_Name":
                'Length',
            "Columns_Name":
                'Circumference',
            "FileName":
                self.cfg.Analysis['result_folder'] + '\\Plot\\Flaw_' +
                source_label + '_' +
                cfg['LML']['LTA'][fileIndex]['Label'],
            "PltSupTitle":
                cfg['PlotSettings']['Data']['PltSupTitle'],
            "PltTitle":
                cfg['PlotSettings']['Data']['PltTitle'] + ' ' +
                cfg['LML']['LTA'][fileIndex]['Label'] +
                ', Tnom: {0} inch, Tmin: {1} inch'.format(
                    cfg.Outer_Pipe['Geometry']['Design_WT'],
                    cfg.Outer_Pipe['Geometry']['tmin']),
            "PltXLabel":
                cfg['PlotSettings']['Data']['PltXLabel'],
            "PltYLabel":
                cfg['PlotSettings']['Data']['PltYLabel'],
            "PltLims":
                cfg['LML']['LTA'][fileIndex]['Contour'],
        # https://matplotlib.org/api/_as_gen/matplotlib.pyplot.imshow.html
            "PltOrigin":
                'upper',
            "PltShowContourLines":
                False,
            "DataFrameRowReversed":
                True
        }
        # plotHeatMap(df, customdata)

        if self._generate_plots():
            plotContourf(dfLTA, customdata)

        LMLResults = []
        for FCA in allowances:
            tc = validate.positive("wall after outside FCA", trd - FCA * outside_ratio)
            s = dfLTA.index.max() - dfLTA.index.min() + 1
            c = dfLTA.columns.max() - dfLTA.columns.min() + 1

            Rt = (tmm - FCA) / tc
            cfg.Outer_Pipe['Geometry']['Nominal_ID'] = cfg.Outer_Pipe['Geometry']['Nominal_OD'] - 2 * \
                                                       cfg.Outer_Pipe['Geometry']['Design_WT']
            LongitudinalFlawLengthParameter = 1.285 * s / math.sqrt(
                cfg.Outer_Pipe['Geometry']['Nominal_ID'] * tc)

            if (Rt >= 0.2) and (tmm - FCA >= 0.05) and (
                    lmsd >= 1.8 *
                    math.sqrt(cfg.Outer_Pipe['Geometry']['Nominal_ID'] * tc)):
                MAWP = self.getMAWP(tc, cfg)
            else:
                MAWP = None
                Level1Outcome = 'Fail'
                raise Exception("LML Level 1 and 2 are failed.")

            if MAWP != None:
                customData = {
                    "LongitudinalFlawLengthParameter":
                        LongitudinalFlawLengthParameter,
                    "Rt":
                        Rt,
                    "RSFa":
                        cfg['API579Parameters']['RSFa'],
                    "MAWP":
                        MAWP,
                    "tc":
                        tc,
                    "NominalID":
                        cfg.Outer_Pipe['Geometry']['Nominal_ID']
                }

                # Level 1 Evaluation
                data = self.LMLMAWPrEvaluation(customData, cfg, Level=1)
                MAWPrL1 = data['MAWPr']
                MtL1 = data['Mt']
                MAWPrEvaluationL1 = data['MAWPrEvaluation']
                RSFL1 = data['RSF']

                # Level 2 Evaluation
                if cfg['Geometry']['NominalID'] is None:
                    cfg['Geometry']['NominalID'] = cfg['Geometry'][
                        'NominalOD'] - 2 * cfg['Geometry']['DesignWT']
                intervals = self.LMLLevel2Intervals(dfLTA)
                tavgiL2 = [interval['mean_wall'] for interval in intervals]
                sL2 = [interval['length'] for interval in intervals]
                RSFL2 = []
                MAWPrL2 = []
                MtL2 = []
                MAWPrEvaluationL2 = []
                for L2EvalIndex in range(0, len(tavgiL2)):
                    AARatio = (tavgiL2[L2EvalIndex] - FCA) / tc
                    interval_parameter = 1.285 * sL2[
                        L2EvalIndex] / math.sqrt(
                            cfg['Geometry']['NominalID'] * tc)
                    customData.update({
                        "AARatio":
                            AARatio,
                        "LongitudinalFlawLengthParameter":
                            interval_parameter
                    })
                    data = self.LMLMAWPrEvaluation(customData, cfg, Level=2)
                    RSFL2.append(data['RSF'])
                    MAWPrL2.append(data['MAWPr'])
                    MtL2.append(data['Mt'])
                    MAWPrEvaluationL2.append(data['MAWPrEvaluation'])

                # Select by pressure, retaining the matching geometry and factors.
                # Equal pressures use the first start-major/end-major interval.
                governing_index = min(range(len(intervals)), key=MAWPrL2.__getitem__)
                governing_interval = dict(intervals[governing_index])
                governing_interval.update({
                    "FCA": FCA,
                    "adjusted_mean_wall": intervals[governing_index]['mean_wall'] - FCA,
                    "MAWPr": MAWPrL2[governing_index],
                    "RSF": RSFL2[governing_index],
                    "Mt": MtL2[governing_index],
                })

            LMLResult = {
                "FCA": FCA,
                "tc": tc,
                "s": s,
                "c": c,
                "tmm": tmm,
                "MAWP": MAWP,
                "Rt": Rt,
                "Flaw Parameter": LongitudinalFlawLengthParameter,
                "Mt, L1": MtL1,
                "MAWPrEval, L1": MAWPrEvaluationL1,
                "RSF, L1": RSFL1,
                "MAWPr, L1": MAWPrL1,
                "MAWPr, L2": min(MAWPrL2),
                "RSF, L2": min(RSFL2),
                "Level 2 governing interval": governing_interval,
                "Level 2 qualification": "NOT_EVALUATED",
                "Level 2 limitation": (
                    "Spatial integration only; edition-specific API 579 "
                    "procedure and pressure equations remain unqualified. "
                    "s uses index span + 1; Level 2 uses endpoint distance. "
                    "A flaw parameter outside the supplied Folias table range "
                    "is refused; table source values require qualification."
                ),
                "Mt, L2": min(MtL2),
                "tavg": trd,
                "Circumferential extent check": "NOT_EVALUATED",
                "Overall disposition": "NOT_EVALUATED",
                "Disposition reason": (
                    "Circumferential extent c={0} is reported but not checked "
                    "against a circumferential acceptance criterion; no overall "
                    "LML disposition is issued.".format(c)),
            }
            LMLResults.append(LMLResult)

        return LMLResults

    def getMAWP(self, measured_thickness, cfg_temp):
        import copy

        # Accepted: a real, finite wall > 0 (in); PipeComponents checks t < OD / 2.
        # Checked here, as None would let the wall fall back to (OD - ID) / 2.
        measured_thickness = validate.positive('Design_WT', measured_thickness)
        cfg_temp = AttributeDict(copy.deepcopy(cfg_temp))
        geometry = cfg_temp['Outer_Pipe']['Geometry']
        geometry['Design_WT'] = measured_thickness
        if geometry.get('Nominal_OD') is not None:
            geometry['Nominal_ID'] = None  # Recompute the bore for the measured wall.
        # Callers pass a wall with the assessed FCA already deducted and read
        # the zero-allowance result, so the design allowance does not apply.
        geometry['Corrosion_Allowance'] = 0
        pc = PipeComponents(cfg_temp)
        pc.evaluate_pipe_capacity()
        design_code = cfg_temp['Design'][0]['Code'][0]['Outer_Pipe']
        max_pressure_based_on_thickness = \
            cfg_temp['Result']['Outer_Pipe']['internal_pressure'][design_code]['Design_WT_Max_Pressure'][
            'Zero Corrosion Allowance']
        return max_pressure_based_on_thickness

    @staticmethod
    def _folias_table(cfg):
        """Return the supplied cylindrical Folias table as checked arrays.

        At least two pairs with finite, strictly increasing abscissae
        and finite factors Mt >= 1. Values are the caller's; none are
        standards-derived constants.
        """
        table = cfg['API579Parameters']['FoliasFactor']
        flaw = validate.non_negative_values(
            "FoliasFactor FlawParameter", table['FlawParameter'])
        mt = validate.finite_values(
            "FoliasFactor Mt Cylindrical", table['Mt']['Cylindrical'])
        if flaw.ndim != 1 or flaw.shape != mt.shape or flaw.size < 2:
            raise ValueError(
                "FoliasFactor FlawParameter and Mt Cylindrical must be paired "
                "1-D lists of at least two entries, got {0} and {1}".format(
                    flaw.shape, mt.shape))
        if not np.all(np.diff(flaw) > 0):
            raise ValueError("FoliasFactor FlawParameter must be strictly increasing")
        if not np.all(mt >= 1):
            raise ValueError("FoliasFactor Mt Cylindrical must be at least 1")
        return flaw, mt

    def LMLMAWPrEvaluation(self, data, cfg, Level):
        """Folias factor, RSF and reduced MAWP for one LML flaw parameter.

        Accepted domain: ``Level`` is the integer 1 or 2 (NumPy integers
        accepted, booleans refused); flaw parameter finite, >= 0 and inside
        the supplied table's range (an edge within rel_tol 1e-9 counts as on
        it; outside the range is refused, not clamped); ``Rt`` finite and positive;
        ``RSFa`` in (0, 1]; ``MAWP`` finite and positive. Level 2 also needs
        ``AARatio`` finite and not below ``Rt``: a mean-wall ratio cannot be
        below the minimum-wall ratio of the same flaw (equal within
        rel_tol 1e-9 counts as equal).
        """
        if isinstance(Level, (bool, np.bool_)) or not isinstance(
                Level, (int, np.integer)) or Level not in (1, 2):
            raise ValueError("Level must be the integer 1 or 2, got {0!r}".format(Level))
        flaw_parameter = validate.non_negative(
            "LongitudinalFlawLengthParameter", data['LongitudinalFlawLengthParameter'])
        Rt = validate.positive("Rt", data['Rt'])
        RSFa = validate.in_range("RSFa", data['RSFa'], 0, 1, low_inclusive=False)
        MAWP = validate.positive("MAWP", data['MAWP'])
        if Level == 2:
            AARatio = validate.finite("AARatio", data['AARatio'])
            if AARatio < Rt and not math.isclose(AARatio, Rt, rel_tol=1e-9):
                raise ValueError(
                    "AARatio {0!r} is below Rt {1!r}: a mean-wall ratio cannot be "
                    "below the minimum-wall ratio".format(AARatio, Rt))

        # API 579-1/ASME FFS-1, Fitness-For-Service (2016), Part 5,
        # Table 5.2, Folias Factor: use the caller-supplied cylindrical table.
        # Source values and edition coverage remain the caller's responsibility;
        # this interpolation adds no standards-derived constants.
        flaw_table, mt_table = self._folias_table(cfg)
        low, high = float(flaw_table[0]), float(flaw_table[-1])
        if math.isclose(flaw_parameter, low, rel_tol=1e-9, abs_tol=0.0):
            flaw_parameter = low
        elif math.isclose(flaw_parameter, high, rel_tol=1e-9):
            flaw_parameter = high
        if not low <= flaw_parameter <= high:
            raise ValueError(
                "LongitudinalFlawLengthParameter {0!r} is outside the supplied "
                "Folias table range [{1}, {2}]; no factor is extrapolated".format(
                    flaw_parameter, low, high))
        Mt = float(np.interp(flaw_parameter, flaw_table, mt_table))
        # A fixed short/long flaw screen cannot override a stricter target.
        # Evaluate the supplied factor first, including Mt = RSFa = 1.
        ratio = Rt if Level == 1 else AARatio
        RSF = ratio / ((Mt - 1 + ratio) / Mt)
        MAWPrEvaluation = RSF < RSFa
        MAWPr = MAWP * (RSF / RSFa) if MAWPrEvaluation else MAWP
        if not MAWPrEvaluation:
            # Preserve the legacy unity marker for a screened, unreduced case.
            if flaw_parameter <= 0.354:
                RtFloor = 0.2
            elif flaw_parameter > 20:
                RtFloor = 0.9
            elif Mt == RSFa:
                RtFloor = 1.0
            else:
                RtFloor = RSFa * (Mt - 1) / (Mt - RSFa)
            if Rt > RtFloor:
                RSF = 1

        result = {
            "MAWPrEvaluation": MAWPrEvaluation,
            "Mt": Mt,
            "MAWPr": MAWPr,
            "RSF": RSF
        }

        return result

    def LMLLevel2Evaluation(self, dfLTA, data):
        """Return mean-wall and length lists in measured interval order.

        Compatibility wrapper for :meth:`LMLLevel2Intervals`; ``data`` is
        retained for callers. No edition-specific qualification is implied.
        """
        intervals = self.LMLLevel2Intervals(dfLTA)
        return (
            [interval['mean_wall'] for interval in intervals],
            [interval['length'] for interval in intervals],
        )

    def LMLLevel2Intervals(self, dfLTA):
        """Return endpoint geometry and integration evidence for each interval.

        Rows are strictly increasing longitudinal coordinates, columns are
        circumferential planes. The critical profile is the minimum wall at
        each longitudinal station. Coordinates and walls share a length unit.
        Every pair of measured endpoints is included, without extrapolation or
        sorting readings. Piecewise-linear wall is assumed between readings.
        Ordering is start row, end row. Positions are zero-based within the
        supplied grid; coordinates are the corresponding original row labels.
        ``length`` and ``mean_wall`` use the input length unit, ``area`` its
        square. Wall means are measured, before future corrosion allowance.

        Profile basis: API 579-1/ASME FFS-1, Fitness-For-Service (2016),
        Part 5, Required Data/Measurements for a FFS Assessment; Part 4,
        Required Data/Measurements for a FFS Assessment (critical profiles).

        Integration source: NIST DLMF (2010), §3.5(i), Eq. 3.5.1,
        https://dlmf.nist.gov/3.5.E1, applied separately to each segment:
        A = sum((x[k+1]-x[k]) * (t[k]+t[k+1])/2), mean = A/(x[end]-x[start]).
        This is exact for the assumed linear segments; the factor 2 is the
        trapezoid endpoint average, not an API 579 coefficient.

        Qualification remains NOT_EVALUATED: geometric regressions do not
        qualify an edition-specific Level 2 procedure. The sole production
        caller is LMLAcceptability via API579LML and lml; its saved RSF/MAWPr
        outputs from the old sorted method require reassessment from raw grids.
        No inventory or qualification of external saved results is established.
        """
        if len(dfLTA.index) < 2 or len(dfLTA.columns) < 1:
            raise ValueError("Spatial profiles require two rows and one column")
        try:
            coordinates = validate.finite_values("coordinates", dfLTA.index)
            walls = validate.finite_values("walls", dfLTA)
        except (TypeError, ValueError) as exc:
            raise ValueError("Profiles require finite numeric coordinates and walls") from exc
        if not np.isfinite(coordinates).all() or not np.isfinite(walls).all():
            raise ValueError("Profiles require finite numeric coordinates and walls")
        if not np.all(coordinates[1:] > coordinates[:-1]):
            raise ValueError("Profile coordinates must be strictly increasing")
        if np.any(walls < 0):
            raise ValueError("Profile walls must be nonnegative")

        intervals = []
        critical_wall = walls.min(axis=1)
        for start in range(len(coordinates) - 1):
            area = 0.0
            for end in range(start + 1, len(coordinates)):
                pitch = coordinates[end] - coordinates[end - 1]
                # NIST DLMF (2010), Eq. 3.5.1: trapezoidal segment area.
                area += pitch * (critical_wall[end - 1] + critical_wall[end]) / 2
                length = coordinates[end] - coordinates[start]
                intervals.append({
                    "start_position": start,
                    "end_position": end,
                    "start_coordinate": float(coordinates[start]),
                    "end_coordinate": float(coordinates[end]),
                    "length": float(length),
                    "area": float(area),
                    "mean_wall": float(area / length),
                })

        return intervals
