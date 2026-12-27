"""Fail-closed regressions for API 579 GML/LML components (issue 3279).

Findings A65-A69 (``common/API579_components.py``) and A88 (``API579.py``).
Pipe capacity (``getMAWP``) and the Folias/RSF routine are isolated by stubs
where they are not the subject; stub pressures are synthetic, not reference
values.
"""

import math
import os

import pytest

from digitalmodel.asset_integrity.API579 import API579
from digitalmodel.asset_integrity.common.API579_components import API579_components
from digitalmodel.asset_integrity.common.data import AttributeDict

CODE = "ASME B31.8-2016 Chapter VIII Pipeline"
LENGTH_DATA = {"tmin": 0.2, "NominalID": 11, "RSFa": 0.9}


def _gml_cfg(tmp_path, values, pressure=100.0, reading_sets=None):
    if reading_sets is None:
        reading_sets = [{"Label": "set A", "DataCorrectionFactor": 1,
                         "grid": {"values": values}}]
    return AttributeDict({
        "default": {
            "config": {"generate_plots": False},
            "Analysis": {"GML": {"data_source": "inline", "Circumference": True,
                                 "FCARate": "Historical", "FCA": [0.0, 0.05]}},
            "settings": {"AssessmentLengthCeilingFactor_Circumference": None},
        },
        "Analysis": {"result_folder": str(tmp_path) + os.sep, "file_name": "case"},
        "Outer_Pipe": {"Geometry": {"Nominal_OD": 4.0, "Design_WT": 0.5, "tmin": 0.3}},
        "Geometry": {"NominalID": 3.0},
        "API579Parameters": {"RSFa": 0.9, "Age": 10, "FCARateFloor": 0.001},
        "Design": [{"InternalPressure": {"Outer_Pipe": pressure},
                    "Code": [{"Outer_Pipe": CODE}]}],
        "ReadingSets": reading_sets,
    })


def _gml(cfg, mawp=lambda t: 1000.0 * t):
    component = API579_components(cfg)
    component.getMAWP = lambda t, cfg: mawp(t)
    return component.gml()["Result"]


def _lml_cfg(columns=(0, 1), pressure=100.0):
    return AttributeDict({
        "default": {"config": {"generate_plots": False}},
        "Analysis": {"result_folder": "", "file_name": "case"},
        "PlotSettings": {key: {"PltSupTitle": "", "PltTitle": "",
                               "PltXLabel": "", "PltYLabel": ""}
                         for key in ("Data", "LML")},
        "Outer_Pipe": {"Geometry": {"Nominal_OD": 100, "Design_WT": 10, "tmin": 1}},
        "Geometry": {"NominalID": 80},
        "Design": [{"InternalPressure": {"Outer_Pipe": pressure},
                    "Code": [{"Outer_Pipe": CODE}]}],
        "API579Parameters": {"RSFa": 0.9},
        "LML": {"LTA": [{
            "sIndex": [0, 2], "cIndex": [0, 2], "Label": "lta", "Contour": {},
            "FCA": [0, 1], "FCANonFlawRatio": 0, "Lmsd": 100, "io": None,
            "sheet_name": None, "skiprows": 0, "skipfooter": 0, "index_col": 0,
            "DataCorrectionFactor": 1,
            "grid": {"values": [[4.0, 4.0, 10.0], [4.0, 4.0, 10.0], [10.0, 10.0, 10.0]],
                     "index": [0, 1, 2], "columns": list(columns) + [200]},
        }]},
    })


def _lml(cfg):
    component = API579_components(cfg)
    component.getMAWP = lambda t, cfg: 1000.0
    component.LMLMAWPrEvaluation = lambda data, cfg, Level: {
        "MAWPr": 900.0, "Mt": 1.0, "MAWPrEvaluation": False, "RSF": 1.0}
    return component.lml()["Result"]


# --- A65 -------------------------------------------------------------------

@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_a65_nonfinite_profile_reading_raises(bad):
    """A65: a missing reading must not enter the permissive averaging branch."""
    with pytest.raises(ValueError, match="finite"):
        API579_components({}).GMLAssessmentLengthEvaluation([bad, 0.2, 0.2], LENGTH_DATA)


@pytest.mark.parametrize("key", ["tmin", "NominalID", "RSFa"])
def test_a65_nonfinite_reference_value_raises(key):
    """A65: reference values must be finite before an assessment length exists."""
    data = dict(LENGTH_DATA, **{key: math.nan})
    with pytest.raises(ValueError, match=key):
        API579_components({}).GMLAssessmentLengthEvaluation([0.2, 0.2, 0.2], data)


def test_a65_empty_profile_raises():
    """A65: an empty profile has no minimum and is not assessable."""
    with pytest.raises(ValueError, match="profile"):
        API579_components({}).GMLAssessmentLengthEvaluation([], LENGTH_DATA)


def test_a65_finite_profile_unchanged():
    """A65: complete finite profiles keep the legacy permissive-branch result."""
    result = API579_components({}).GMLAssessmentLengthEvaluation([0.2, 0.2, 0.2], LENGTH_DATA)
    assert result["LengthParameter"] == 50.0
    assert result["tmm"] == pytest.approx(0.2)


# --- A66 -------------------------------------------------------------------

def test_a66_failed_life_ratio_withholds_life_only(tmp_path):
    """A66: life is withheld; rows that meet Table 4.4 at their own FCA stay.

    Hand check for a four-reading window (tmin 0.3, tam 1.75/4 = 0.4375,
    tmm 0.25): limit = max(0.5*0.3, 0.2*0.5, 0.1) = 0.15.
    Life (allowance 0.4375 - 0.3 = 0.1375): (0.25 - 0.1375)/0.15 = 0.75 < 1.
    Rows: (0.25 - 0)/0.15 = 1.667 and (0.25 - 0.05)/0.15 = 1.333, both pass.
    The stations sit at 0-3 inch on a pi * 4 = 12.566 inch circumference, so
    wrapping from the 3-inch station back to 0 is 9.566 inch, not 1. The
    window at 2 inch is (0.25, 0.5) with tam 0.375, the smallest mean; with
    the stub MAWP = 1000 t the rows are 1000 * 0.375 and 1000 * 0.325.
    """
    result = _gml(_gml_cfg(tmp_path, [[0.5, 0.5, 0.25, 0.5]] * 2))
    summary = result["Circumference"][0]
    assert summary["Min WT Acceptability Ratio"] == pytest.approx(0.75)
    assert summary["Rem. Life (yrs)"] is None
    assert "withheld" in summary["Rem. Life Reason"]
    assert summary["WT Acceptability Status"] == "ACCEPTABLE"
    rows = result["GML_MAWP"][0]
    assert [r["Local WT Ratio"] for r in rows] == pytest.approx([5 / 3, 4 / 3])
    assert [r["MAWP"] for r in rows] == pytest.approx([375.0, 325.0])


def test_a66_row_failing_table_4_4_is_withheld_and_caps_allowable_fca(tmp_path):
    """A66: tmm 0.18 meets the 0.15 limit at FCA 0 (1.2) but not at 0.05 (0.867).

    The demand is met at every pressure row, so only the local criterion stops
    the 0.05 allowance; the allowable FCA must not exceed the last passing row.
    """
    result = _gml(_gml_cfg(tmp_path, [[0.5, 0.5, 0.18, 0.5]] * 2))
    summary = result["Circumference"][0]
    assert summary["WT Acceptability Status"] == "LIMITED_FCA"
    assert summary["FCA Withheld"] == [0.05]
    assert [r["FCA"] for r in result["GML_MAWP"][0]] == [0.0]
    assert result["GML_Acceptable_FCA"] == [0.0]
    assert "MAWP withheld" in result["GML_Acceptable_FCA_Status"][0]["reason"]


def test_a66_local_failure_at_zero_fca_withholds_everything(tmp_path):
    """A66: tmm 0.12 is below the 0.15 limit with no allowance at all."""
    result = _gml(_gml_cfg(tmp_path, [[0.5, 0.5, 0.12, 0.5]] * 2))
    summary = result["Circumference"][0]
    assert summary["WT Acceptability Status"] == "NOT_ACCEPTABLE"
    assert summary["Rem. Life (yrs)"] is None
    assert result["GML_MAWP"] == [[]]
    assert result["GML_Acceptable_FCA"] == [None]
    assert result["GML_Acceptable_FCA_Status"][0]["status"] == "NOT_EVALUATED"


def test_a66_wall_at_exactly_the_limit_passes(tmp_path):
    """A66: Table 4.4 is an inclusive limit; a reviewer's case stays assessable.

    tmin 0.30, nominal 0.55, one cell 0.38: limit 0.15; FCA 0.05 gives 2.2.
    """
    cfg = _gml_cfg(tmp_path, [[0.55, 0.55, 0.38, 0.55]] * 2)
    cfg["Outer_Pipe"]["Geometry"]["Design_WT"] = 0.55
    rows = _gml(cfg)["GML_MAWP"][0]
    assert [r["FCA"] for r in rows] == [0.0, 0.05]
    limit = API579_components._local_thickness_limit({"tmin": 0.3, "NominalWT": 0.55})
    assert limit == pytest.approx(0.15)


def test_a66_passing_local_wall_ratio_keeps_envelope(tmp_path):
    """A66: a uniform 0.5 wall (ratio 2.0) keeps the legacy MAWP envelope."""
    result = _gml(_gml_cfg(tmp_path, [[0.5, 0.5, 0.5, 0.5]] * 2))
    summary = result["Circumference"][0]
    assert summary["WT Acceptability Status"] == "ACCEPTABLE"
    assert summary["Min WT Acceptability Ratio"] == pytest.approx(2.0)
    assert [r["MAWP"] for r in result["GML_MAWP"][0]] == pytest.approx([500.0, 450.0])


# --- A67 -------------------------------------------------------------------

def test_a67_no_reading_sets_raises(tmp_path):
    """A67: an empty ReadingSets list must not produce an empty 'result'."""
    with pytest.raises(ValueError, match="at least one"):
        _gml(_gml_cfg(tmp_path, None, reading_sets=[]))


def test_a67_zero_row_grid_raises_with_identity(tmp_path):
    """A67: a zero-row set is rejected under its own label and index."""
    sets = [
        {"Label": "good", "DataCorrectionFactor": 1, "grid": {"values": [[0.5, 0.5]] * 2}},
        {"Label": "empty", "DataCorrectionFactor": 1,
         "grid": {"values": [], "columns": [0, 1]}},
    ]
    with pytest.raises(ValueError, match=r"index 1.*empty"):
        _gml(_gml_cfg(tmp_path, None, reading_sets=sets))


def test_a67_unknown_data_source_raises(tmp_path):
    """A67: an unrecognised data source must not leave grids undefined."""
    cfg = _gml_cfg(tmp_path, [[0.5, 0.5]] * 2)
    cfg.default["Analysis"]["GML"]["data_source"] = "csv"
    with pytest.raises(ValueError, match="data_source"):
        _gml(cfg)


# --- A68 -------------------------------------------------------------------

def test_a68_unbracketed_demand_reports_no_allowable_fca(tmp_path):
    """A68: design pressure above MAWP at every FCA yields no allowable FCA.

    Legacy np.interp(2000, [450, 500], [0.05, 0]) returned the 0.0 endpoint.
    """
    result = _gml(_gml_cfg(tmp_path, [[0.5] * 4] * 2, pressure=2000.0))
    assert result["GML_Acceptable_FCA"] == [None]
    status = result["GML_Acceptable_FCA_Status"][0]
    assert status["status"] == "NOT_ACCEPTABLE"
    assert "2000" in status["reason"]


def test_a68_bracketed_demand_interpolates(tmp_path):
    """A68: MAWP 500 -> 450 psi over FCA 0 -> 0.05 brackets 475 psi at 0.025."""
    result = _gml(_gml_cfg(tmp_path, [[0.5] * 4] * 2, pressure=475.0))
    assert result["GML_Acceptable_FCA"] == [pytest.approx(0.025)]
    assert result["GML_Acceptable_FCA_Status"][0]["status"] == "BRACKETED"


def test_a68_demand_met_at_all_fca_is_lower_bound(tmp_path):
    """A68: demand met at all samples reports the largest sampled FCA as a bound."""
    result = _gml(_gml_cfg(tmp_path, [[0.5] * 4] * 2, pressure=100.0))
    assert result["GML_Acceptable_FCA"] == [pytest.approx(0.05)]
    assert result["GML_Acceptable_FCA_Status"][0]["status"] == "LOWER_BOUND"


@pytest.mark.parametrize("mawp", [lambda t: math.nan, lambda t: 1000.0 * (1.0 - t)])
def test_a68_nonfinite_or_unordered_mawp_raises(tmp_path, mawp):
    """A68: NaN MAWP or MAWP rising with FCA cannot be interpolated."""
    with pytest.raises(ValueError, match="MAWP"):
        _gml(_gml_cfg(tmp_path, [[0.5] * 4] * 2, pressure=100.0), mawp=mawp)


def test_a68_lml_unqualified_level2_derives_no_allowable_fca():
    """A68: LML Level 2 is NOT_EVALUATED, so no allowable FCA is derived."""
    result = _lml(_lml_cfg())
    records = result["LML_Acceptable_FCA"][0]
    assert len(records) == 1
    assert records[0]["value"] is None
    assert records[0]["status"] == "NOT_EVALUATED"
    assert "Level 2" in records[0]["reason"]


# --- A69 -------------------------------------------------------------------

@pytest.mark.parametrize("columns", [(0, 1), (0, 100)])
def test_a69_circumferential_extent_withholds_disposition(columns):
    """A69: c is reported but unchecked, so no overall disposition is issued."""
    rows = _lml(_lml_cfg(columns=columns))["LML"][0]
    for row in rows:
        assert row["c"] == columns[1] - columns[0] + 1
        assert row["Circumferential extent check"] == "NOT_EVALUATED"
        assert row["Overall disposition"] == "NOT_EVALUATED"
        assert "c=" in row["Disposition reason"]


# --- A88 -------------------------------------------------------------------

def _entry_cfg():
    return {
        "default": {"Analysis": {"GML": {"Circumference": False},
                                 "LML": False, "B31G": False}},
        "Result": {"acceptable": True},
    }


def test_a88_disabled_checks_replace_stale_result():
    """A88: a prior 'acceptable' result must not survive a run that assessed nothing."""
    result = API579(_entry_cfg())["Result"]
    assert "acceptable" not in result
    status = result["API579_check_status"]
    assert set(status) == {"GML", "LML", "B31G"}
    for record in status.values():
        assert record["status"] == "NOT_EVALUATED"
        assert "disabled" in record["reason"]
        assert record["input_digest"]


def test_a88_input_digest_tracks_input_revision():
    """A88: the status record binds to the inputs of the current execution."""
    first = API579(_entry_cfg())["Result"]["API579_check_status"]["GML"]
    cfg = _entry_cfg()
    cfg["Revision"] = 2
    second = API579(cfg)["Result"]["API579_check_status"]["GML"]
    assert first["input_digest"] != second["input_digest"]
