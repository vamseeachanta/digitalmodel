"""Fail-closed regressions for the LML Folias/RSF helper (issue 3279 A70, A71).

``API579_components.LMLMAWPrEvaluation`` interpolates a caller-supplied Folias
table. The tables here are synthetic (Mt = 1 + lambda/10 on [0, 30], or
Mt = 1 + lambda on [0, 1]); they are not API 579 values.
"""

import math

import numpy as np
import pytest

from digitalmodel.asset_integrity.common.API579_components import API579_components


def _cfg(flaw=(0, 30), mt=(1, 4)):
    return {"API579Parameters": {"FoliasFactor": {
        "FlawParameter": list(flaw), "Mt": {"Cylindrical": list(mt)}}}}


def _data(**overrides):
    data = {"LongitudinalFlawLengthParameter": 2.0, "Rt": 0.1, "RSFa": 0.9,
            "MAWP": 1000.0, "AARatio": 0.2}
    data.update(overrides)
    return data


def _evaluate(data, cfg=None, level=1):
    return API579_components({}).LMLMAWPrEvaluation(data, cfg or _cfg(), Level=level)


# --- A70: outside the supplied table --------------------------------------
@pytest.mark.parametrize("level", [1, 2])
def test_a70_audit_probe_flaw_parameter_beyond_table_is_refused(level):
    # Audit probe: lambda=100 against a table covering [0, 1]; np.interp
    # would return the last Mt (2) as if the table covered it.
    data = _data(LongitudinalFlawLengthParameter=100, Rt=0.1, AARatio=0.1)
    with pytest.raises(ValueError, match="outside the supplied Folias table"):
        _evaluate(data, _cfg((0, 1), (1, 2)), level)


def test_a70_flaw_parameter_below_table_is_refused():
    with pytest.raises(ValueError, match="outside the supplied Folias table"):
        _evaluate(_data(LongitudinalFlawLengthParameter=0.5), _cfg((1, 30), (1, 4)))


def test_a70_table_edges_count_as_covered():
    # 0.1 * 3 = 0.30000000000000004 sits on the 0.3 edge of a decimal table.
    cfg = _cfg((0.0, 0.3), (1.0, 1.03))
    low = _evaluate(_data(LongitudinalFlawLengthParameter=0.0), cfg)
    high = _evaluate(_data(LongitudinalFlawLengthParameter=0.1 * 3), cfg)
    assert low["Mt"] == pytest.approx(1.0)
    assert high["Mt"] == pytest.approx(1.03)
    # Hand value at the top edge, Level 1: RSF = Rt / (1 - (1 - Rt)/Mt)
    # = 0.1 / (1 - 0.9/1.03) = 0.1 * 1.03 / 0.13 = 0.792308.
    assert high["RSF"] == pytest.approx(0.1 * 1.03 / 0.13)


def test_a70_first_and_last_entry_of_a_longer_table():
    cfg = _cfg((0, 10, 20, 30), (1, 2, 3, 4))
    assert _evaluate(_data(LongitudinalFlawLengthParameter=0), cfg)["Mt"] == 1
    assert _evaluate(_data(LongitudinalFlawLengthParameter=30), cfg)["Mt"] == 4
    with pytest.raises(ValueError, match="outside"):
        _evaluate(_data(LongitudinalFlawLengthParameter=30.001), cfg)


@pytest.mark.parametrize("flaw, mt", [
    ((0, 1), (1,)),                 # unpaired element
    ((0,), (1,)),                   # one point gives no coverage
    ((0, 1, 1), (1, 2, 3)),         # repeated abscissa
    ((1, 0), (2, 1)),               # decreasing abscissa
    ((0, float("nan")), (1, 2)),
    ((0, 1), (1, float("inf"))),
    ((0, 1), (1, 0)),               # Mt must be positive
    ((0, True), (1, 2)),
    ((0, None), (1, 2)),
])
def test_a70_malformed_table_is_refused(flaw, mt):
    with pytest.raises((TypeError, ValueError)):
        _evaluate(_data(LongitudinalFlawLengthParameter=0.5), _cfg(flaw, mt))


# --- A71: Level 2 area ratio inconsistent with the minimum ratio ----------
def test_a71_audit_probe_area_ratio_below_minimum_ratio_is_refused():
    # Audit probe: Rt=0.8 above its floor returned RSF=1 and ignored
    # AARatio=0.01. A mean-wall ratio cannot be below the minimum-wall ratio.
    cfg = _cfg((0, 20), (1, 10))
    data = _data(LongitudinalFlawLengthParameter=1, Rt=0.8, RSFa=0.9,
                 MAWP=1000, AARatio=0.01)
    with pytest.raises(ValueError, match="AARatio"):
        _evaluate(data, cfg, level=2)


def test_a71_area_ratio_equal_to_minimum_ratio_is_accepted():
    # Uniform wall: the mean ratio is the minimum ratio; 0.1 * 3 vs 0.3.
    result = _evaluate(_data(Rt=0.3, AARatio=0.1 * 3), level=2)
    # Mt at lambda=2 is 1.2; RSF = 0.3 / (1 - 0.7/1.2) = 0.3 * 1.2 / 0.5 = 0.72.
    assert result["RSF"] == pytest.approx(0.72)
    assert result["MAWPr"] == pytest.approx(1000 * 0.72 / 0.9)


def test_a71_level2_without_area_ratio_is_refused():
    data = _data()
    del data["AARatio"]
    with pytest.raises(KeyError, match="AARatio"):
        _evaluate(data, level=2)


@pytest.mark.parametrize("level", [0, 3, True, 1.0, "1", None])
def test_unknown_level_is_refused(level):
    with pytest.raises((TypeError, ValueError)):
        _evaluate(_data(), level=level)


def test_numpy_integer_level_and_inputs_are_accepted():
    data = _data(LongitudinalFlawLengthParameter=np.int32(2), MAWP=np.int32(1000))
    result = _evaluate(data, level=np.int32(2))
    # Mt=1.2, AARatio=0.2: RSF = 0.2 / (1 - 0.8/1.2) = 0.2 * 1.2 / 0.4 = 0.6.
    assert result["RSF"] == pytest.approx(0.6)


@pytest.mark.parametrize("key", ["LongitudinalFlawLengthParameter", "Rt", "RSFa",
                                 "MAWP", "AARatio"])
@pytest.mark.parametrize("bad", [float("nan"), float("inf"), None, True,
                                 np.bool_(True), "0.5", 0.5 + 0j])
def test_every_input_refuses_non_real_values(key, bad):
    with pytest.raises((TypeError, ValueError)):
        _evaluate(_data(**{key: bad}), level=2)


@pytest.mark.parametrize("key, bad", [
    ("LongitudinalFlawLengthParameter", -0.1),
    ("RSFa", 0.0), ("RSFa", 1.2), ("MAWP", 0.0), ("MAWP", -5.0),
])
def test_out_of_domain_scalars_are_refused(key, bad):
    with pytest.raises(ValueError):
        _evaluate(_data(**{key: bad}))


# --- caller: API579_components.lml() ---------------------------------------
def _lml_cfg(flaw_table):
    from digitalmodel.asset_integrity.common.data import AttributeDict

    return AttributeDict({
        "default": {"config": {"generate_plots": False}},
        "Analysis": {"result_folder": "", "file_name": "case"},
        "PlotSettings": {key: {"PltSupTitle": "", "PltTitle": "",
                               "PltXLabel": "", "PltYLabel": ""}
                         for key in ("Data", "LML")},
        "Outer_Pipe": {"Geometry": {"Nominal_OD": 25, "Design_WT": 0.5, "tmin": 0.1}},
        "Geometry": {"NominalID": 24},
        "Design": [],
        "API579Parameters": {"RSFa": 0.9, "FoliasFactor": {
            "FlawParameter": list(flaw_table),
            "Mt": {"Cylindrical": [1 + x for x in flaw_table]}}},
        "LML": {"LTA": [{
            "sIndex": [0, 3], "cIndex": [0, 1], "Label": "synthetic", "Contour": {},
            "FCA": [0], "FCANonFlawRatio": 0, "Lmsd": 100, "io": None,
            "sheet_name": None, "skiprows": 0, "skipfooter": 0, "index_col": 0,
            "DataCorrectionFactor": 1,
            "grid": {"values": [[0.3, 0.5], [0.3, 0.5], [0.4, 0.5]],
                     "index": [0, 0.5, 1]},
        }]},
    })


def test_lml_caller_refuses_flaw_beyond_table_instead_of_reporting_numbers():
    # Hand: ID = 25 - 2*0.5 = 24; tc = mean wall outside the LTA = 0.5;
    # Level 1 s = 1 - 0 + 1 = 2, lambda = 1.285*2/sqrt(24*0.5) = 0.742,
    # outside a [0, 0.5] table. Pipe capacity is isolated (MAWP = 1).
    component = API579_components(_lml_cfg([0, 0.5]))
    component.getMAWP = lambda *args: 1.0
    with pytest.raises(ValueError, match="outside the supplied Folias table"):
        component.lml()


def test_lml_caller_runs_when_table_covers_every_flaw_parameter():
    component = API579_components(_lml_cfg([0, 1]))
    component.getMAWP = lambda *args: 1.0
    result = component.lml()["Result"]["LML"][0][0]
    lam = 1.285 * 2 / math.sqrt(24 * 0.5)
    assert result["Mt, L1"] == pytest.approx(1 + lam)
    assert "is refused" in result["Level 2 limitation"]
