"""Synthetic inch/psi cases. The pressure stub P = 1000 t isolates wall inputs."""

import math
import sys

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.common.API579_components import API579_components

from .test_fail_open_3279_api579_components import _gml, _gml_cfg, _lml, _lml_cfg
from .test_fail_open_3279_lml_folias import _cfg, _data, _evaluate
from .test_fail_open_3279_lml_folias import _lml_cfg as _profile_cfg


def test_loss_patch_axes_and_bounds(tmp_path):
    component = API579_components(_gml_cfg(tmp_path, None))
    patch = dict(grid_length=8, axial_length=2, circumferencial_length=5,
                 wt_to_nominal_outside_loss_area=1, wt_to_nominal_loss_area=0.6)
    grid = component.simulate_wt_grid(patch)
    # 8 axial stations by floor(pi * 4) = 12 circumferential stations.
    assert grid.shape == (8, 12)
    loss = grid < 0.5
    assert loss.any(axis=1).sum() == 2
    assert loss.any(axis=0).sum() == 5
    assert grid.min().min() == pytest.approx(0.3)


@pytest.mark.parametrize("extent", [0, 9, True])
def test_invalid_patch_cannot_disappear_or_exceed_grid(tmp_path, extent):
    with pytest.raises(ValueError, match="axial_length"):
        API579_components(_gml_cfg(tmp_path, None)).simulate_wt_grid(dict(
            grid_length=8, axial_length=extent, circumferencial_length=5,
            wt_to_nominal_outside_loss_area=1, wt_to_nominal_loss_area=0.6))


def test_full_window_uses_each_reading_once(tmp_path):
    # 1.500 / 4 = 0.375. Rate (0.500 - 0.375)/10 = 0.0125, life 0.075/0.0125.
    cfg = _gml_cfg(tmp_path, [[0.32, 0.36, 0.40, 0.42]])
    result = _gml(cfg)
    assert result["GML_MAWP"][0][0]["t"] == pytest.approx(0.375)
    assert result["Circumference"][0]["Rem. Life (yrs)"] == pytest.approx(6)


def test_windows_are_saved_at_each_start_even_when_lengths_differ(tmp_path):
    cfg = _gml_cfg(tmp_path, [[0.50, 0.25, 0.28, 0.46]])
    _gml(cfg)
    means = pd.read_csv(tmp_path / "case_Circumference_0_Tmean_df.csv", index_col=0)
    # Consecutive windows contain 2, 3, 4 and 4 readings, wrapping at the edge.
    assert means.iloc[0].tolist() == pytest.approx([0.75/2, 0.99/3, 1.49/4, 1.49/4])


def test_circumference_length_is_independent_of_origin(tmp_path):
    cfg = _gml_cfg(tmp_path, [[0.4] * 4])
    cfg.ReadingSets[0]["grid"]["columns"] = [10, 11, 12, 13]
    assert _gml(cfg)["Circumference"][0]["Len (inch)"] == 13 - 10


@pytest.mark.parametrize("field, bad", [
    ("Age", -10), ("Age", 0), ("Age", None), ("Age", math.nan),
    ("FCARateFloor", math.nan), ("FutureCorrosionRate", 0),
    ("FutureCorrosionRate", True), ("FutureCorrosionRate", "0.01"),
    ("FutureCorrosionRate", math.nan), ("FutureCorrosionRate", -1),
    ("NominalWT", math.nan),
])
def test_life_requires_valid_wall_time_and_rate(field, bad):
    data = dict(tmm=0.35, FCAml=0.1, tmin=0.3, NominalWT=0.5, tam=0.4,
                Age=10, FutureCorrosionRate="Historical", FCARateFloor=0.001)
    component = API579_components({})
    # 0.100 remaining / (0.100 lost in 10 years) = 10 years.
    assert component.GMLAcceptability(data)["remainingLife"] == pytest.approx(10)
    with pytest.raises((ValueError, TypeError), match=field):
        component.GMLAcceptability({**data, field: bad})


@pytest.mark.parametrize("field, bad", [
    ("RSFa", 0), ("RSFa", -1), ("NominalID", 0), ("NominalID", None),
    ("tmin", 0.2),  # reference wall = 2 * 0.200 - 0.400 = 0
])
def test_length_requires_valid_geometry_and_strength(field, bad):
    data = dict(tmin=0.3, NominalID=3, RSFa=0.9)
    with pytest.raises((TypeError, ValueError), match=field):
        API579_components({}).GMLAssessmentLengthEvaluation([0.4, 0.4], {**data, field: bad})


@pytest.mark.parametrize("samples", [[-0.1], [], [math.nan], [False]])
def test_fca_cannot_add_wall_or_pass_without_samples(tmp_path, samples):
    cfg = _gml_cfg(tmp_path, [[0.4] * 4], pressure=430)
    cfg.default["Analysis"]["GML"]["FCA"] = samples
    with pytest.raises(ValueError, match="FCA"):
        _gml(cfg)


@pytest.mark.parametrize("pressure", [False, -1, None])
def test_invalid_demand_cannot_establish_allowance(pressure):
    with pytest.raises((TypeError, ValueError), match="pressure"):
        API579_components({})._allowable_fca(pressure, [0, 0.1], [500, 400])


def _profile(**changes):
    cfg = _profile_cfg([0, 1, 2])
    cfg.LML["LTA"][0].update(changes)
    component = API579_components(cfg)
    component.getMAWP = lambda t, cfg: 1000 * t
    return component.lml()["Result"]["LML"][0][0]


def test_lml_background_weights_each_remaining_cell_once():
    row = _profile(sIndex=[0, 2], grid={
        "values": [[0.3, 0.4], [0.3, 0.4], [0.6, 0.5]], "index": [0, 0.5, 1]})
    # Four outside readings sum to 1.900, giving 0.475 and stub pressure 475.
    assert row["tc"] == pytest.approx(1.9 / 4)
    assert row["MAWP"] == pytest.approx(475)


def test_saved_flaw_parameter_matches_full_flaw_and_level_one_factor():
    row = _profile()
    # s = 1 - 0 + 1, ID = 25 - 2 * 0.500, tc = 0.500. Synthetic Mt = 1 + lambda.
    expected = 1.285 * 2 / math.sqrt(24 * 0.5)
    assert row["Flaw Parameter"] == pytest.approx(expected)
    assert row["Mt, L1"] == pytest.approx(1 + expected)


@pytest.mark.parametrize("field, bad", [
    ("FCA", [-0.1]), ("FCA", []), ("FCANonFlawRatio", -1),
    ("sIndex", [0, 99]), ("cIndex", [-2, 1]), ("Lmsd", math.inf),
])
def test_lml_rejects_invalid_allowance_or_geometry(field, bad):
    with pytest.raises(ValueError, match=field):
        _profile(**{"FCA": [0.1], field: bad})


def test_boolean_gml_readings_are_not_one_inch(tmp_path):
    cfg = _gml_cfg(tmp_path, [[True, True]])
    cfg.Outer_Pipe["Geometry"].update(tmin=0.8, Design_WT=1)
    with pytest.raises(ValueError, match="wall"):
        _gml(cfg)


def test_gml_still_requires_a_complete_grid(tmp_path):
    with pytest.raises(ValueError, match="wall"):
        _gml(_gml_cfg(tmp_path, [[0.4, math.nan, 0.4, 0.4]]))


@pytest.mark.parametrize("last, tc, level1, level2", [
    (0.5, 2.8 / 6, 399.664043, 449.271002),
    (math.nan, 2.3 / 5, 397.305141, 444.932646),
])
def test_lml_averages_only_measured_background_cells(last, tc, level1, level2):
    # First column is the flaw. The background has two 0.400 readings and
    # four or three 0.500 readings. Hand check with r = 0.300 / tc and
    # Mt = 1 + 1.285 L / sqrt(24 tc) for L = 3 (L1) and 1 (first L2 pitch):
    # P = 1000 tc r Mt / ((Mt - 1 + r) 0.9).
    row = _profile(grid={"values": [[0.3, 0.4, 0.5], [0.3, 0.4, 0.5], [0.5, 0.5, last]]})
    assert row["tc"] == pytest.approx(tc)
    assert row["MAWPr, L1"] == pytest.approx(level1)
    assert row["MAWPr, L2"] == pytest.approx(level2)


def test_lml_scales_measured_walls_and_preserves_gaps():
    row = _profile(DataCorrectionFactor=0.1, sIndex=[0, 2], grid={
        "values": [[3, 4], [3, math.nan], [6, 5]], "index": [0, 0.5, 1]})
    # The third row includes a reference reading in the flaw column.
    assert row["tc"] == pytest.approx(0.1 * (4 + 6 + 5) / 3)
    assert row["tmm"] == pytest.approx(0.3)


def test_lml_requires_a_measured_background():
    with pytest.raises(ValueError, match="outside the flaw"):
        _profile(grid={"values": [[0.3, math.nan], [0.3, math.nan], [0.4, math.nan]]})


def test_lml_requires_every_flaw_cell_before_calculating_pressure():
    cfg = _profile_cfg([0, 1, 2])
    component = API579_components(cfg)
    component.getMAWP = lambda *args: pytest.fail("incomplete flaw reached pressure calculation")
    grid = pd.DataFrame([[0.3, 0.5], [math.nan, 0.5], [0.4, 0.5]])
    with pytest.raises(ValueError, match="wall"):
        component.API579LML(grid, cfg, 0)


@pytest.mark.parametrize("bad", [True, "0.5", math.inf, -math.inf, -0.1])
def test_invalid_lml_background_must_not_supply_pressure(bad):
    with pytest.raises(ValueError, match="wall"):
        _profile(grid={"values": [[0.3, 0.4], [0.3, 0.4], [0.4, bad]]})


@pytest.mark.parametrize("walls, x", [([True, 0.4], [0, 1]), ([0.3, 0.5], [0, True]),
                                     ([0.3, 0.5], ["0", "1"])])
def test_invalid_profile_measurements_are_not_cast_to_numbers(walls, x):
    with pytest.raises(ValueError, match="finite numeric"):
        API579_components({}).LMLLevel2Intervals(pd.DataFrame(walls, index=x))


def test_both_lml_plots_label_the_design_wall(monkeypatch):
    module = sys.modules[API579_components.__module__]
    cfg = _lml_cfg()
    cfg.default["config"]["generate_plots"] = True
    cfg.LML["LTA"][0]["grid"]["values"] = [[4., 4., 8.], [4., 4., 8.], [8., 8., 8.]]
    labels = []
    for name in ("plotContourf", "DataFrame_To_Image", "DataFrameArray_To_xlsx_openpyxl"):
        monkeypatch.setattr(module, name, lambda *args, **kwargs: None)
    monkeypatch.setattr(module, "plotCustom", lambda df, opts: labels.append(
        opts["TextFields"][2]["Text"]))
    _lml(cfg)
    assert [float(label.split("=")[1]) for label in labels] == [10, 10]


@pytest.mark.parametrize("rt", [-0.1, 0])
def test_consumed_ligament_cannot_have_positive_capacity(rt):
    with pytest.raises(ValueError, match="Rt"):
        _evaluate(_data(Rt=rt, LongitudinalFlawLengthParameter=1 if rt else 0),
                  _cfg((0, 1), (1, 1.05)))


def test_bulging_factor_below_unity_cannot_amplify_strength():
    with pytest.raises(ValueError, match="Mt"):
        _evaluate(_data(Rt=0.3, LongitudinalFlawLengthParameter=1), _cfg((0, 1), (1, 0.8)))


@pytest.mark.parametrize("level", [1, 2])
@pytest.mark.parametrize("lam, mt, rt, target, pressure", [
    (1, 1, 0.3, 1, 1000),
    (0.3, 1.1, 0.21, 0.95, 784.380306),
    (25, 5, 0.91, 0.98, 945.592086),
])
def test_screen_cannot_bypass_requested_strength(level, lam, mt, rt, target, pressure):
    # Uniform wall. RSF = Rt*Mt/(Mt-1+Rt), P = 1000 min(1, RSF/target).
    data = _data(LongitudinalFlawLengthParameter=lam, Rt=rt, AARatio=rt, RSFa=target)
    result = _evaluate(data, _cfg((0, lam), (1, mt)), level)
    assert result["MAWPr"] == pytest.approx(pressure)
    assert result["MAWPrEvaluation"] is (pressure < 1000)


# --- Round 2: uneven circumferential spacing and Excel cell types -------------

def test_window_offsets_start_at_each_station_and_wrap_round_the_pipe():
    positions = np.array([1, 1.5, 4, 6, 8, 10])
    # Period 40: from 10 the next station, 1, lies 40 - 10 + 1 = 31 on.
    offsets = API579_components._circumferential_offsets(positions, 5, 40.0)
    assert offsets.tolist() == pytest.approx([0, 31, 31.5, 34, 36, 38])
    # From 1.5 the next station is 2.5 away, not the 0.5 of the first pair.
    offsets = API579_components._circumferential_offsets(positions, 1, 40.0)
    assert offsets.tolist() == pytest.approx([0, 2.5, 4.5, 6.5, 8.5, 39.5])


def _uneven_gml(tmp_path, columns, ceiling=0.05):
    cfg = _gml_cfg(tmp_path, [[0.350, 0.312, 0.350, 0.350, 0.350, 0.350]])
    cfg.ReadingSets[0]["grid"]["columns"] = columns
    cfg.default["settings"]["AssessmentLengthCeilingFactor_Circumference"] = ceiling
    cfg.Geometry["NominalOD"] = 4.0
    return _gml(cfg)


@pytest.mark.parametrize("columns", [
    [1, 1.5, 4, 6, 8, 10], np.array([2, 3, 8, 12, 16, 20], dtype=np.int32) / 2])
def test_uneven_spacing_cannot_widen_a_window_past_the_ceiling(tmp_path, columns):
    # Ceiling 0.05 * pi * 4 = 0.628 inch. Only the 1 to 1.5 pair is that close,
    # so the 0.312 station at 1.5 stands alone (next reading 2.5 inch on).
    # Stub MAWP = 1000 t gives 1000 * 0.312 and 1000 * (0.312 - 0.05).
    result = _uneven_gml(tmp_path, columns)
    rows = result["GML_MAWP"][0]
    assert [r["MAWP"] for r in rows] == pytest.approx([312.0, 262.0])
    assert result["Circumference"][0]["Avg. WT (inch)"] == pytest.approx(0.312)


@pytest.mark.parametrize("columns", [[0, 1, 2, 3, 4, 4 * math.pi],
                                     [0, 1, 2, 3, 4, np.int32(13)]])
def test_coordinates_cannot_span_the_whole_circumference(tmp_path, columns):
    with pytest.raises(ValueError, match="circumference"):
        _uneven_gml(tmp_path, columns)


def _xlsx(path, rows):
    from openpyxl import Workbook

    book = Workbook()
    sheet = book.active
    sheet.append([None, 0, 1])
    for index, row in enumerate(rows):
        sheet.append([index, *row])
    book.save(path)
    return str(path)


def _excel_gml(tmp_path, rows):
    cfg = _gml_cfg(tmp_path, None, reading_sets=[{
        "Label": "set A", "DataCorrectionFactor": 1, "io": _xlsx(tmp_path / "w.xlsx", rows),
        "sheet_name": 0, "skiprows": 0, "skipfooter": 0, "index_col": 0}])
    cfg.default["Analysis"]["GML"]["data_source"] = "xlsx"
    return _gml(cfg)


@pytest.mark.parametrize("cell", [True, False, None, "0.400", "TRUE"])
def test_excel_gml_cells_are_checked_before_numeric_conversion(tmp_path, cell):
    # TRUE once became 1.000 inch; a blank cell (a fully missing column) is a gap.
    with pytest.raises(ValueError, match="wall"):
        _excel_gml(tmp_path, [[cell, 0.400], [0.625, None if cell is None else 0.625]])


def test_excel_gml_numeric_cells_still_assess(tmp_path):
    # Columns 0 and 1 on a 12.566-inch circumference; tmm 0.400 at FCA 0.
    rows = _excel_gml(tmp_path, [[0.400, 0.400], [0.450, 0.450]])["GML_MAWP"][0]
    assert rows[0]["MAWP"] == pytest.approx(400.0)


@pytest.mark.parametrize("cell", [True, "0.4"])
def test_excel_lml_cells_are_checked_before_numeric_conversion(tmp_path, cell):
    path = _xlsx(tmp_path / "l.xlsx", [[0.3, 0.4], [0.3, 0.4], [0.4, cell]])
    with pytest.raises(ValueError, match="wall"):
        _profile(grid=None, io=path, sheet_name=0, sIndex=[0, 2], cIndex=[0, 1])


def test_excel_lml_keeps_blank_background_cells_as_gaps(tmp_path):
    path = _xlsx(tmp_path / "l.xlsx", [[0.3, 0.4], [0.3, 0.4], [0.4, None]])
    row = _profile(grid=None, io=path, sheet_name=0, sIndex=[0, 2], cIndex=[0, 1])
    # Background: 0.4, 0.4 and 0.4; the blank cell is left out.
    assert row["tc"] == pytest.approx(0.4)


def test_allowance_uses_last_passing_sample_on_pressure_plateau():
    component = API579_components({})
    # Both 0.050 and 0.100 in meet 400 psi. The next segment loses
    # 100 psi in 0.050 in, so 350 psi permits another 0.025 in.
    for demand, expected in [(400, 0.100), (350, 0.125)]:
        value, status = component._allowable_fca(
            demand, [0, 0.05, 0.10, 0.15], [500, 400, 400, 300])
        assert value == pytest.approx(expected)
        assert status["status"] == "BRACKETED"


@pytest.mark.parametrize("field", ["wt_to_nominal_outside_loss_area", "wt_to_nominal_loss_area"])
@pytest.mark.parametrize("bad", [True, None, "0.6", math.nan, -0.1])
def test_simulated_wall_requires_numeric_nonnegative_ratios(tmp_path, field, bad):
    component = API579_components(_gml_cfg(tmp_path, None))
    patch = dict(grid_length=8, axial_length=2, circumferencial_length=5,
                 wt_to_nominal_outside_loss_area=1, wt_to_nominal_loss_area=0.6)
    with pytest.raises((TypeError, ValueError), match=field):
        component.simulate_wt_grid({**patch, field: bad})


@pytest.mark.parametrize("field,bad", [
    ("Design_WT", True), ("Design_WT", -1), ("Design_WT", 0),
    ("Design_WT", math.nan), ("Nominal_OD", True), ("Nominal_OD", None),
    ("Nominal_OD", 1.0),
])
def test_simulation_requires_physical_pipe(tmp_path, field, bad):
    cfg = _gml_cfg(tmp_path, None)
    cfg.Outer_Pipe["Geometry"][field] = bad
    with pytest.raises((TypeError, ValueError), match="Design_WT|Nominal_OD|Nominal_ID"):
        API579_components(cfg).simulate_wt_grid(dict(
            grid_length=4, axial_length=2, circumferencial_length=2,
            wt_to_nominal_outside_loss_area=1, wt_to_nominal_loss_area=0.6))


def test_gml_ceiling_uses_pipe_circumference_without_duplicate_od(tmp_path):
    cfg = _gml_cfg(tmp_path, [[0.350, 0.312, 0.350, 0.350]])
    cfg.default["settings"]["AssessmentLengthCeilingFactor_Circumference"] = 0.05
    # 0.05 * pi * 4 = 0.628 in < 1 in pitch, hence the minimum stands alone.
    assert _gml(cfg)["GML_MAWP"][0][0]["MAWP"] == pytest.approx(312)


@pytest.mark.parametrize("bad", [math.nan, True, -0.1, "0.05"])
def test_invalid_ceiling_cannot_disable_gml_window_limit(tmp_path, bad):
    with pytest.raises((TypeError, ValueError), match="AssessmentLengthCeilingFactor"):
        _uneven_gml(tmp_path, [0, 1, 2, 3, 4, 5], ceiling=bad)


@pytest.mark.parametrize("field,bad", [
    ("Design_WT", True), ("Design_WT", -1), ("Design_WT", 0),
    ("NominalID", True), ("NominalID", 0), ("NominalID", -1), ("NominalID", 240),
])
def test_lml_requires_one_physical_bore_for_both_levels(field, bad):
    cfg = _profile_cfg([0, 1, 2, 5, 10])
    geometry = cfg.Geometry if field == "NominalID" else cfg.Outer_Pipe["Geometry"]
    geometry[field] = bad
    component = API579_components(cfg)
    component.getMAWP = lambda t, cfg: 1000 * t
    with pytest.raises((TypeError, ValueError), match=field):
        component.lml()


def test_lml_level_two_uses_pipe_bore_when_legacy_id_is_null():
    cfg = _profile_cfg([0, 1, 2])
    cfg.Geometry["NominalID"] = None
    component = API579_components(cfg)
    component.getMAWP = lambda t, cfg: 1000 * t
    row = component.lml()["Result"]["LML"][0][0]
    # ID = 25 - 2 * 0.500 = 24 in. Full interval mean = (0.300 + 0.350)/2.
    # r = 0.325 / 0.500, Mt = 1 + 1.285 / sqrt(24 * 0.500).
    mt = 1 + 1.285 / math.sqrt(12)
    assert row["MAWPr, L2"] == pytest.approx(500 * 0.65 * mt / (mt - 0.35) / 0.9)


@pytest.mark.parametrize("columns", [[0, math.nan, 2], [0, 0, 2], [0, True, 2], ["a", "b", "c"]])
def test_lml_extent_needs_distinct_numeric_stations(columns):
    with pytest.raises(ValueError, match="circumferential coordinates"):
        _profile(cIndex=[0, 2], grid={
            "values": [[0.3, 0.4, 0.5], [0.3, 0.4, 0.5], [0.4, 0.4, 0.5]],
            "columns": columns})


def test_lml_axial_extent_rejects_text_before_subtraction():
    with pytest.raises(ValueError, match="axial coordinates"):
        _profile(grid={"values": [[0.3, 0.5], [0.3, 0.5], [0.4, 0.5]],
                       "index": ["a", "b", "c"]})


def test_lml_empty_flaw_list_cannot_be_marked_evaluated():
    from digitalmodel.asset_integrity.API579 import API579

    cfg = _profile_cfg([0, 1, 2])
    cfg.default["Analysis"] = dict(GML=dict(Circumference=False), LML=True, B31G=False)
    cfg.LML["LTA"] = []
    with pytest.raises(ValueError, match="LTA"):
        API579(cfg)
