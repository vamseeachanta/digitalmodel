"""Tension pile FOS from a collapse result (#3840 item 4).

FOS = caller tension capacity / tension load, both in kN, checked by hand.
``pile_capacity`` results are refused for tension: their total includes end
bearing, and a tension capacity from them is not established. Inputs and the
required FOS are synthetic, not code values.
"""

import pytest

from digitalmodel.geotechnical.pile_capacity import alpha_method_capacity
from digitalmodel.technical_safety.collapse_result_reader import SCHEMA, read_collapse_result
from digitalmodel.technical_safety.pile_fos_summary import summarise_pile_tension_fos

SOURCE = "synthetic required FOS for the test, not a code value"


def test_tension_fos_by_hand_and_governing_pile():
    s = summarise_pile_tension_fos({"B1": 400.0, "B2": 900.0}, {"B1": 1200.0, "B2": 1350.0},
                                   required_fos=2.0, required_fos_source=SOURCE)
    # 1200 / 400 = 3.0 and 1350 / 900 = 1.5 < 2.0.
    assert [r.fos for r in s.rows] == [pytest.approx(3.0), pytest.approx(1.5)]
    assert s.governing_id == "B2" and s.below_required_ids == ("B2",)
    assert s.status == "below_required" and s.margin == pytest.approx(-0.5)
    assert s.loading == "tension"
    assert "in tension" in s.note
    assert s.rows[0].capacity_basis == "caller tension capacity [kN]"


def test_compression_summary_keeps_its_loading_label():
    from digitalmodel.technical_safety.pile_fos_summary import summarise_pile_fos
    s = summarise_pile_fos({"A1": 100.0}, {"A1": 300.0}, required_fos=2.0,
                           required_fos_source=SOURCE)
    assert s.loading == "compression"


def test_pile_capacity_result_is_refused_for_tension():
    cap = alpha_method_capacity(1.0, 20.0, 50.0, 100.0, tip_condition="closed")
    with pytest.raises(ValueError, match="not established"):
        summarise_pile_tension_fos({"B1": 400.0}, {"B1": cap}, required_fos=2.0,
                                   required_fos_source=SOURCE)


@pytest.mark.parametrize("load", [-400.0, 0.0, float("nan"), True])
def test_tension_load_must_be_a_positive_magnitude(load):
    with pytest.raises(ValueError):
        summarise_pile_tension_fos({"B1": load}, {"B1": 1200.0}, required_fos=2.0,
                                   required_fos_source=SOURCE)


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
