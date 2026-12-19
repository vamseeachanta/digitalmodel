"""Regression tests for #4958: names, units and limits in results_analysis.

Covers the column-name classification (csv_parser, component_classifier),
file-name decoding (loading_decoder) and engineering-limit checks
(data_validator). Expected values are hand-derived from the names given.
"""
import math
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.results_analysis.component_classifier import (
    ComponentClassifier,
    ParameterType,
    classify_quantity,
    extract_unit,
)
from digitalmodel.solvers.orcaflex.results_analysis.csv_parser import CSVParser, FileType
from digitalmodel.solvers.orcaflex.results_analysis.data_validator import (
    DataValidator,
    Severity,
    ValidationCategory,
)
from digitalmodel.solvers.orcaflex.results_analysis.loading_decoder import LoadingDecoder


# ---------------------------------------------------------------------------
# loading_decoder: file names
# ---------------------------------------------------------------------------

class TestLoadingDecoderNames:
    @pytest.fixture
    def decoder(self):
        return LoadingDecoder()

    def test_wave_2_5m_is_hs_2_5(self, decoder):
        env = decoder.decode_from_filename(Path("/data/wave_2.5m.csv")).environmental
        assert env.wave_height == pytest.approx(2.5)

    def test_fst1_is_not_a_period(self, decoder):
        env = decoder.decode_from_filename(Path("/data/fst1_case.csv")).environmental
        assert env.wave_period is None

    def test_explicit_tokens_still_decode(self, decoder):
        env = decoder.decode_from_filename(Path("/data/fst1_hs2.5m_tp8.0s.csv")).environmental
        assert env.wave_height == pytest.approx(2.5)
        assert env.wave_period == pytest.approx(8.0)

    def test_parent_directories_do_not_decode(self, decoder):
        # Path components above the file's own directory are not decoded.
        env = decoder.decode_from_filename(Path("/t5/h3/case/run.csv")).environmental
        assert env.wave_height is None and env.wave_period is None

    @pytest.mark.parametrize("text", ["fst1", "hst1", "path2", "wt4958"])
    def test_letters_inside_words_are_not_tokens(self, decoder, text):
        env = decoder._extract_environmental_conditions(text)
        assert env.wave_height is None
        assert env.wave_period is None

    def test_greedy_wind_and_direction(self, decoder):
        env = decoder._extract_environmental_conditions("wind_12.5m_dir_135")
        assert env.wind_speed == pytest.approx(12.5)
        assert env.wave_direction is None
        assert env.unassigned_directions == [135.0]


# ---------------------------------------------------------------------------
# csv_parser: column names and file type
# ---------------------------------------------------------------------------

class TestCsvParserNames:
    def test_max_tension_is_tension_not_displacement(self):
        col = CSVParser().parse_column_metadata("Max Tension (kN)")
        assert col.parameter == "tension"
        assert col.unit == "kN"

    def test_moment_column(self):
        col = CSVParser().parse_column_metadata("Mx (kNm)")
        assert col.parameter == "moment_x"
        assert col.unit == "kNm"

    def test_velocity_unit_not_read_as_metres(self):
        col = CSVParser().parse_column_metadata("Surge velocity (m/s)")
        assert col.unit == "m/s"
        assert col.parameter == "velocity"

    def test_unrecognised_parameter_is_none(self):
        assert CSVParser().parse_column_metadata("Max value").parameter is None

    def test_results_in_name_without_time_column_is_not_time_trace(self, tmp_path):
        p = tmp_path / "results_summary.csv"
        pd.DataFrame({"Line": ["a"], "Max Tension (kN)": [1.0]}).to_csv(p, index=False)
        assert CSVParser().identify_file_type(p) == FileType.UNKNOWN

    def test_time_column_makes_time_trace(self, tmp_path):
        p = tmp_path / "results_line1.csv"
        pd.DataFrame({"Time (s)": [0.0, 0.1], "Tension (kN)": [1.0, 2.0]}).to_csv(p, index=False)
        assert CSVParser().identify_file_type(p) == FileType.TIME_TRACE


# ---------------------------------------------------------------------------
# component_classifier: parameters from names and units
# ---------------------------------------------------------------------------

class TestComponentClassifierNames:
    @pytest.mark.parametrize("name, expected", [
        ("Mx (kNm)", ParameterType.MOMENT_X),
        ("fst1_Mx_kNm", ParameterType.MOMENT_X),
        ("Fz (kN)", ParameterType.FORCE_Z),
        ("Max Tension (kN)", ParameterType.TENSION),
        ("X (m)", ParameterType.DISPLACEMENT_X),
        ("X (deg)", ParameterType.ROTATION_X),
        ("Rz_deg", ParameterType.ROTATION_Z),
        ("Surge velocity (m/s)", ParameterType.VELOCITY),
    ])
    def test_parameter_from_name_and_unit(self, name, expected):
        _, param, _ = ComponentClassifier().classify_column(name)
        assert param == expected

    def test_unrecognised_is_other(self):
        _, param, conf = ComponentClassifier().classify_column("Max value")
        assert param == ParameterType.OTHER
        assert conf == 0.0

    @pytest.mark.parametrize("name, unit", [
        ("Mx (kNm)", "kNm"), ("Fx_kN", "kN"), ("x_m", "m"), ("v [m/s]", "m/s"),
        ("Max value", None), ("Tension (kips)", "kips"),
    ])
    def test_extract_unit(self, name, unit):
        assert extract_unit(name) == unit

    def test_classify_quantity_unknown_unit(self):
        q = classify_quantity("Tension (kips)")
        assert q.quantity == "force"
        assert q.unit == "kips"
        assert q.to_base is None


# ---------------------------------------------------------------------------
# data_validator: each quantity judged against its own limit and units
# ---------------------------------------------------------------------------

def _limit_issues(result, severity=None):
    return [i for i in result.issues
            if i.category == ValidationCategory.ENGINEERING_LIMITS
            and (severity is None or i.severity == severity)]


class TestDataValidatorLimits:
    def test_rotation_not_judged_as_displacement(self):
        # 200 deg is within the +/-360 deg rotation limit; the old code judged
        # 'Rx_deg' (contains 'x') against the +/-100 m displacement limit.
        df = pd.DataFrame({"Rx_deg": [200.0] * 5})
        res = DataValidator().validate_analysis_data(df)
        assert _limit_issues(res, Severity.ERROR) == []

    def test_velocity_not_judged_as_displacement(self):
        df = pd.DataFrame({"vel_x_m/s": [60.0] * 5})  # > 50 m/s velocity limit
        res = DataValidator().validate_analysis_data(df)
        errs = _limit_issues(res, Severity.ERROR)
        assert len(errs) == 1 and "velocit" in errs[0].message

    def test_millimetres_converted_before_limit(self):
        # 5000 mm = 5 m, inside the 100 m displacement limit.
        df = pd.DataFrame({"x_mm": [5000.0] * 5})
        res = DataValidator().validate_analysis_data(df)
        assert _limit_issues(res, Severity.ERROR) == []

    def test_kilonewtons_converted_before_limit(self):
        # 2e5 kN = 2e8 N, above the 1e8 N force limit (was compared as 2e5).
        df = pd.DataFrame({"Fx_kN": [2e5] * 5})
        res = DataValidator().validate_analysis_data(df)
        assert len(_limit_issues(res, Severity.ERROR)) == 1

    def test_radians_converted_before_limit(self):
        # 7 rad = 401 deg, above the 360 deg rotation limit.
        df = pd.DataFrame({"Rz_rad": [7.0] * 5})
        res = DataValidator().validate_analysis_data(df)
        assert len(_limit_issues(res, Severity.ERROR)) == 1

    def test_unknown_units_not_evaluated(self):
        df = pd.DataFrame({"Fx_kips": [5e9] * 5, "x": [500.0] * 5})
        res = DataValidator().validate_analysis_data(df)
        assert _limit_issues(res, Severity.ERROR) == []
        info = [i.message for i in _limit_issues(res, Severity.INFO)]
        assert any("Fx_kips" in m and "not evaluated" in m for m in info)
        assert any("'x'" in m and "not evaluated" in m for m in info)
