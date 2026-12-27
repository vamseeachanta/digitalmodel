"""Anchor input register and solver-neutral case matrix (#7320)."""

from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.geotechnical.anchor_cases import (
    AnchorCaseError,
    anchor_case_matrix,
    load_anchor_methods,
    write_case_specs,
)
from digitalmodel.geotechnical.anchors import DRAG_ANCHOR_POWER_LAW, KN_PER_KIP

DATA = Path(__file__).resolve().parents[2] / "data" / "anchors"
WEIGHTS_KN = (10 * KN_PER_KIP, 50 * KN_PER_KIP, 100 * KN_PER_KIP)


def test_method_register_names_source_locators_and_gaps():
    methods = load_anchor_methods()
    drag = methods["drag_embedment"]
    assert drag["status"] == "implemented"
    assert drag["locator"] == "Section 7.5.2, Equation 7-2, Table 7.5-1"
    assert drag["source_id"] == "navfac_sp2209"
    assert set(drag["anchor_models"]) == set(DRAG_ANCHOR_POWER_LAW)
    assert methods["vertically_loaded_plate"]["status"] == "implemented"
    assert methods["dynamically_installed"]["status"] == "not established"
    assert methods["dynamically_installed"]["gap"]


def test_worked_matrix_count_and_spot_value():
    cases = anchor_case_matrix(("stevpris_mk3", "bruce_ffts", "danforth"), WEIGHTS_KN,
                               ("soft_clay", "sand"))
    assert len(cases) == 3 * 3 * 2
    first = cases[0]
    assert first["case_id"] == "drag-stevpris_mk3-w44.5kn-soft_clay"
    # NAVFAC SP-2209-OCN Table 7.5-1: 22.7 * 10**0.92 = 188.81 kips = 839.9 kN.
    assert first["result"]["holding_capacity_kn"] == pytest.approx(839.9, abs=0.1)
    assert first["result"]["status"] == "computed"
    assert first["method"]["locator"] == "Section 7.5.2, Equation 7-2, Table 7.5-1"
    assert first["soil"] == {"soil_type": "soft_clay", "handbook_group": "soft"}
    assert first["load_case"]["line_angle_at_seabed"] == "parallel to the seafloor (handbook condition)"


def test_pairs_without_a_published_curve_stay_not_established():
    cases = anchor_case_matrix(("stevpris_mk5",), (10 * KN_PER_KIP,), ("sand",))
    assert cases[0]["result"]["holding_capacity_kn"] == "not established"
    assert cases[0]["result"]["status"] == "no published value"


def test_weight_above_plotted_curves_is_flagged():
    cases = anchor_case_matrix(("stevpris_mk3",), (150 * KN_PER_KIP,), ("soft_clay",))
    assert cases[0]["result"]["status"] == "extrapolated"


@pytest.mark.parametrize("args", [
    (("nonesuch",), WEIGHTS_KN, ("sand",)),
    (("stevpris_mk3",), (0.1,), ("sand",)),
    (("stevpris_mk3",), WEIGHTS_KN, ("silt",)),
    ((), WEIGHTS_KN, ("sand",)),
])
def test_bad_inputs_are_refused(args):
    with pytest.raises(AnchorCaseError):
        anchor_case_matrix(*args)


def test_case_specs_write_as_yaml(tmp_path):
    cases = anchor_case_matrix(("danforth",), (10 * KN_PER_KIP,), ("sand",))
    [path] = write_case_specs(cases, tmp_path)
    assert path.name == "drag-danforth-w44.5kn-sand.yml"
    loaded = yaml.safe_load(path.read_text(encoding="utf-8"))
    # Table 7.5-1 hard group for danforth: 20.0 * 10**0.80 = 126.19 kips = 561.3 kN.
    assert loaded["result"]["holding_capacity_kn"] == pytest.approx(561.3, abs=0.1)


def test_sources_file_holds_each_cited_source():
    sources = yaml.safe_load((DATA / "sources.yml").read_text(encoding="utf-8"))["sources"]
    methods = load_anchor_methods()
    for method in methods.values():
        assert method["source_id"] is None or method["source_id"] in sources
    assert methods["dynamically_installed"]["source_id"] is None


# After-merge read of #7340: case ids must be unique, so no spec file is lost.

def test_near_equal_weights_with_the_same_label_are_refused():
    # 44.51 and 44.54 kN both format as "w44.5kn" (one decimal), so both cases
    # would be "drag-danforth-w44.5kn-sand" and one spec file would be lost.
    with pytest.raises(AnchorCaseError, match="duplicate case_id drag-danforth-w44.5kn-sand"):
        anchor_case_matrix(["danforth"], [44.51, 44.54], ["sand"])


def test_kip_weights_that_round_to_one_label_are_refused():
    # 10.00 kips = 44.482 kN and 10.01 kips = 44.527 kN: both "w44.5kn".
    with pytest.raises(AnchorCaseError, match="duplicate case_id"):
        anchor_case_matrix(["danforth"], [10.00 * KN_PER_KIP, 10.01 * KN_PER_KIP], ["sand"])


@pytest.mark.parametrize("args", [
    (["danforth"], [50.0, 50.0], ["sand"]),
    (["danforth", "danforth"], [50.0], ["sand"]),
    (["danforth"], [50.0], ["sand", "sand"]),
])
def test_repeated_entries_are_refused(args):
    with pytest.raises(AnchorCaseError, match="duplicate case_id"):
        anchor_case_matrix(*args)


def test_weights_one_label_apart_are_kept():
    # 44.44 kN formats as w44.4kn and 44.46 kN as w44.5kn: two distinct ids.
    cases = anchor_case_matrix(["danforth"], [44.44, 44.46], ["sand"])
    assert [c["case_id"] for c in cases] == ["drag-danforth-w44.4kn-sand",
                                             "drag-danforth-w44.5kn-sand"]


def test_write_case_specs_refuses_a_repeated_path_and_writes_nothing(tmp_path):
    [case] = anchor_case_matrix(["danforth"], [44.51], ["sand"])
    other = dict(case, geometry=dict(case["geometry"], weight_in_air_kn=44.54))
    with pytest.raises(AnchorCaseError, match="duplicate case_id"):
        write_case_specs([case, other], tmp_path)
    assert list(tmp_path.iterdir()) == []


@pytest.mark.parametrize("cases", [
    [{}],                                   # no case_id key
    [{"case_id": None}],
    [{"case_id": ""}],
    [{"case_id": "../outside"}],
    [{"case_id": "a/b"}],
    ["drag-danforth-w44.5kn-sand"],         # not a mapping
    "drag-danforth-w44.5kn-sand",           # a bare string, not a list of cases
])
def test_write_case_specs_refuses_bad_cases(tmp_path, cases):
    with pytest.raises(AnchorCaseError):
        write_case_specs(cases, tmp_path / "out")
    assert not (tmp_path / "out").exists() or list((tmp_path / "out").iterdir()) == []
    assert not (tmp_path / "outside.yml").exists()


@pytest.mark.parametrize("weights", [
    [float("nan")],
    [np.nan],
    [None],
    [float("inf")],
    ["50"],
    [True],
    [np.bool_(True)],
    [np.timedelta64(50, "s")],
    [np.datetime64("2026-12-26")],
    [50 + 0j],
    [10**400],
    np.ma.masked_array([50.0, 60.0], mask=[False, True]),
    np.array([np.timedelta64(50, "s")]),
    "50",
    50.0,                                   # a scalar, not a list of weights
    [[50.0, 60.0]],                         # nested, not a flat list
])
def test_unusual_weights_are_refused_with_anchor_case_error(weights):
    with pytest.raises(AnchorCaseError):
        anchor_case_matrix(["danforth"], weights, ["sand"])


@pytest.mark.parametrize("weights", [
    [np.int64(100)], [np.int32(100)], [100], np.array([100.0]), [np.float32(100.0)],
])
def test_numpy_and_int_weights_are_accepted(weights):
    [case] = anchor_case_matrix(["danforth"], weights, ["sand"])
    # danforth, hard group: 20.0 * (100 / 4.44822 kips)**0.80 * 4.44822 = 1073.17 kN.
    assert case["result"]["holding_capacity_kn"] == pytest.approx(1073.17, abs=0.01)
    assert type(case["geometry"]["weight_in_air_kn"]) is float


@pytest.mark.parametrize("field, value", [
    ("anchor_types", "danforth"),           # a bare string, read letter by letter on main
    ("anchor_types", [True]),
    ("anchor_types", [["danforth"]]),
    ("soil_types", "sand"),
    ("soil_types", [None]),
    ("soil_types", [{"sand"}]),
])
def test_bad_names_are_refused(field, value):
    args = {"anchor_types": ["danforth"], "weights_kn": [50.0], "soil_types": ["sand"]}
    args[field] = value
    with pytest.raises(AnchorCaseError, match="list of"):
        anchor_case_matrix(**args)


@pytest.mark.parametrize("methods", [{}, {"plate": {}}, ["drag_embedment"]])
def test_methods_without_drag_embedment_are_refused(methods):
    with pytest.raises(AnchorCaseError, match="drag_embedment"):
        anchor_case_matrix(["danforth"], [50.0], ["sand"], methods=methods)
