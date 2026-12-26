"""Hand checks for the solver-neutral collapse-result reader (#3840 item 4).

The reader takes one JSON document of a damaged-state or collapse analysis and
passes each section to the existing summary: the load-factor curve to
summarise_load_factor_curve, member and joint UCs to summarise_unity_checks
and pile axial compression loads to summarise_pile_fos. All inputs are
synthetic.
"""

import json
import math

import pytest

from digitalmodel.geotechnical.pile_capacity import alpha_method_capacity
from digitalmodel.technical_safety.collapse_result_reader import (
    SCHEMA,
    read_collapse_result,
)

SOURCE = "synthetic required FOS for the test, not a code value"


def _doc():
    return {
        "schema": SCHEMA,
        "load_factor_curve": {
            "steps": [0, 1, 2, 3, 4],
            "load_factors": [0.0, 1.2, 2.4, 2.6, 2.1],
            "reference_base_shear_n": 10.0e6,
            "design_base_shear_n": 8.0e6,
        },
        "member_uc": {"M101": 0.82, "M102": 1.07, "M103": 1.31},
        "joint_uc": {"J11": 0.64, "J12": 0.91},
        "pile_axial_compression_kn": {"A1": 1000.0, "A2": 1500.0},
    }


def _cap():
    # D 1.0 m, L 20 m, Su 50 kPa, sigma_v' 100 kPa, closed tip: 2574.87 kN (see test_pile_fos_summary).
    return alpha_method_capacity(1.0, 20.0, 50.0, 100.0, tip_condition="closed")


def test_all_sections_by_hand(tmp_path):
    path = tmp_path / "collapse.json"
    path.write_text(json.dumps(_doc()), encoding="utf-8")
    cap = _cap()
    r = read_collapse_result(path, pile_capacities={"A1": cap, "A2": cap},
                             required_fos=2.0, required_fos_source=SOURCE)
    # RSR = 2.6 x 10 MN / 8 MN = 3.25; the curve falls to 2.1 after the peak.
    assert r.load_factor.reserve_strength_ratio == pytest.approx(3.25, rel=1e-12)
    assert r.load_factor.status == "collapse_reached"
    assert r.load_factor.peak_step == 3.0
    assert r.members.governing_id == "M103"
    assert r.members.over_limit_ids == ("M103", "M102")
    assert r.joints.status == "within_limit"
    assert r.joints.governing_uc == pytest.approx(0.91)
    q = math.pi * 20.0 * (0.5 * 0.5 ** -0.5) * 50.0 + 9.0 * 50.0 * math.pi / 4.0
    assert r.piles.governing_id == "A2"
    assert r.piles.governing_fos == pytest.approx(q / 1500.0, rel=1e-12)
    assert r.not_evaluated == ("pile_axial_tension_kn",)


def test_mapping_input_and_absent_sections_are_named():
    doc = {"schema": SCHEMA, "member_uc": {"M1": 0.5}}
    r = read_collapse_result(doc)
    assert r.members.governing_id == "M1"
    assert r.load_factor is None and r.joints is None and r.piles is None
    assert r.not_evaluated == ("load_factor_curve", "joint_uc", "pile_axial_compression_kn",
                               "pile_axial_tension_kn")


def test_pile_loads_without_capacities_are_not_evaluated():
    doc = _doc()
    r = read_collapse_result(doc)
    assert r.piles is None
    assert "pile_axial_compression_kn" in r.not_evaluated
    assert "no pile capacities" in r.notes["pile_axial_compression_kn"]


def test_uc_limit_from_document():
    doc = _doc()
    doc["uc_limit"] = 1.1
    r = read_collapse_result(doc)
    assert r.members.over_limit_ids == ("M103",)


@pytest.mark.parametrize(
    "change, message",
    [
        (lambda d: d.update(schema="other/1"), "schema"),
        (lambda d: d.pop("schema"), "schema"),
        (lambda d: d.update(member_ucs={"M1": 1.0}), "unknown key"),
        (lambda d: d["load_factor_curve"].update(extra=1), "unknown key"),
        (lambda d: d["load_factor_curve"].pop("design_base_shear_n"), "design_base_shear_n"),
        (lambda d: d.update(member_uc=[["M1", 1.0]]), "mapping"),
        (lambda d: d["member_uc"].update(M104=float("nan")), "finite"),
        (lambda d: d.update(uc_limit=True), "uc_limit"),
    ],
)
def test_refusals(change, message):
    doc = _doc()
    change(doc)
    with pytest.raises(ValueError, match=message):
        read_collapse_result(doc)


def test_empty_document_is_refused():
    with pytest.raises(ValueError, match="no result section"):
        read_collapse_result({"schema": SCHEMA})


def test_capacities_without_required_fos_are_refused():
    cap = _cap()
    with pytest.raises(ValueError, match="required_fos"):
        read_collapse_result(_doc(), pile_capacities={"A1": cap, "A2": cap})


def test_json_constants_nan_are_refused(tmp_path):
    path = tmp_path / "bad.json"
    path.write_text('{"schema": "%s", "member_uc": {"M1": NaN}}' % SCHEMA, encoding="utf-8")
    with pytest.raises(ValueError, match="NaN"):
        read_collapse_result(path)


def test_reader_summarises_the_tension_section():
    doc = {"schema": SCHEMA, "pile_axial_tension_kn": {"B1": 400.0, "B2": 900.0}}
    r = read_collapse_result(doc, pile_tension_capacities={"B1": 1200.0, "B2": 1350.0},
                             required_tension_fos=1.5, required_tension_fos_source=SOURCE)
    assert r.tension_piles.governing_id == "B2"
    assert r.tension_piles.governing_fos == pytest.approx(1.5)
    assert r.tension_piles.status == "meets_required"
    assert "pile_axial_tension_kn" not in r.not_evaluated
    assert "pile_axial_compression_kn" in r.not_evaluated


def test_reader_tension_section_without_capacities_is_not_evaluated():
    r = read_collapse_result({"schema": SCHEMA, "pile_axial_tension_kn": {"B1": 400.0}})
    assert r.tension_piles is None
    assert "pile_axial_tension_kn" in r.not_evaluated
    assert "no pile tension capacities" in r.notes["pile_axial_tension_kn"]


def test_reader_absent_tension_section_is_named():
    r = read_collapse_result({"schema": SCHEMA, "member_uc": {"M1": 0.5}})
    assert r.notes["pile_axial_tension_kn"] == "section absent from the document"


def test_reader_tension_capacities_without_required_fos_are_refused():
    with pytest.raises(ValueError, match="required_tension_fos"):
        read_collapse_result({"schema": SCHEMA, "pile_axial_tension_kn": {"B1": 400.0}},
                             pile_tension_capacities={"B1": 1200.0})


def test_reader_takes_shaft_friction_of_a_pile_capacity_result_in_tension():
    from digitalmodel.geotechnical.pile_capacity import alpha_method_capacity

    cap = alpha_method_capacity(1.0, 20.0, 50.0, 100.0, tip_condition="closed")
    doc = {"schema": SCHEMA, "pile_axial_tension_kn": {"B1": 1000.0}}
    r = read_collapse_result(doc, pile_tension_capacities={"B1": cap},
                             required_tension_fos=2.0, required_tension_fos_source=SOURCE)
    # Qf = pi x 1.0 x 20 x 0.70711 x 50 = 2221.44 kN; the 353.43 kN tip is not used.
    assert r.tension_piles.governing_fos == pytest.approx(2.22144, abs=1e-5)
    assert r.tension_piles.rows[0].not_established


# After-merge read of #7685: a repeated JSON key must be refused, not resolved to the last value.
_HEAD = '{"schema": "%s", ' % SCHEMA


@pytest.mark.parametrize(
    "body",
    [
        # Member M1 at UC 1.31 exceeds 1.0; keeping only the last value (0.50) reads as a pass.
        '"member_uc": {"M1": 1.31, "M1": 0.50}}',
        '"joint_uc": {"J1": 1.2, "J1": 0.9}}',
        # The whole section given twice.
        '"member_uc": {"M1": 1.31}, "member_uc": {"M1": 0.5}}',
        # uc_limit given twice: 1.31 is over 1.0 but within 2.0.
        '"uc_limit": 1.0, "uc_limit": 2.0, "member_uc": {"M1": 1.31}}',
        # load_factors twice: the first list gives RSR 2.6 x 1e7 / 8e6 = 3.25 at collapse.
        '"load_factor_curve": {"load_factors": [0.0, 1.2, 2.4, 2.6, 2.1], '
        '"load_factors": [0.0, 1.2], "reference_base_shear_n": 1.0e7, '
        '"design_base_shear_n": 8.0e6}}',
        '"schema": "%s", "member_uc": {"M1": 0.5}}' % SCHEMA,
    ],
    ids=["member_id", "joint_id", "section", "uc_limit", "curve_key", "schema"],
)
def test_repeated_json_key_is_refused(tmp_path, body):
    path = tmp_path / "repeated.json"
    path.write_text(_HEAD + body, encoding="utf-8")
    with pytest.raises(ValueError, match="repeated"):
        read_collapse_result(path)


def test_repeated_pile_id_is_refused(tmp_path):
    # A1 at 1500 kN: FOS 2574.87 / 1500 = 1.717 < 2.0. Keeping only 100 kN gives 25.75, a pass.
    path = tmp_path / "repeated_pile.json"
    path.write_text(_HEAD + '"pile_axial_compression_kn": {"A1": 1500, "A1": 100}}',
                    encoding="utf-8")
    cap = _cap()
    with pytest.raises(ValueError, match="'A1' is repeated"):
        read_collapse_result(path, pile_capacities={"A1": cap}, required_fos=2.0,
                             required_fos_source=SOURCE)


def test_same_id_in_different_sections_is_accepted(tmp_path):
    # A repeat is per object: the same id in two sections, or in a nested object, is not a repeat.
    path = tmp_path / "same_id.json"
    path.write_text(_HEAD + '"member_uc": {"X1": 1.31}, "joint_uc": {"X1": 0.5}}',
                    encoding="utf-8")
    r = read_collapse_result(path)
    assert r.members.status == "exceeds_limit"
    assert r.members.governing_uc == pytest.approx(1.31)
    assert r.joints.status == "within_limit"
