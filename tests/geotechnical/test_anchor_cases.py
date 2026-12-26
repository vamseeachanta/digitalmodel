"""Anchor input register and solver-neutral case matrix (#7320)."""

from pathlib import Path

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
