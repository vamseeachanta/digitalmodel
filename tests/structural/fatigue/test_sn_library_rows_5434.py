"""BS 7608 and AWS rows of StandardSNCurves come from the shared catalogue
with their edition (#5434, PRO-118)."""

import pytest

from digitalmodel.fatigue.sn_library import get_library_curve
from digitalmodel.structural.fatigue.sn_curves import StandardSNCurves


def test_bs_class_b_life_at_400_mpa_is_the_table_18_value():
    # Table 18 class B: m = 4, log10 C2 = 15.00. The former row (A 3.9e12, m 3)
    # gave 60,938 cycles at 400 MPa against 39,063 (1.56x long).
    curve = StandardSNCurves.get_curve("BS", "B")
    assert curve.m == 4.0
    assert curve.get_allowable_cycles(400.0) == pytest.approx(1e15 / 400.0**4, rel=1e-9)
    assert curve.standard_edition == "2014"


@pytest.mark.parametrize(
    "name, record",
    [("A", "AWS-D1.1:A:air"), ("B1", "AWS-D1.1:B':air"), ("E1", "AWS-D1.1:E':air")],
)
def test_aws_rows_are_the_catalogue_rows(name, record):
    # Category A: log10 A = 12.90 (7.94e12 MPa^3); the former row had 8.11e11.
    rec = get_library_curve(record)
    curve = StandardSNCurves.get_curve("AWS", name)
    assert curve.A == pytest.approx(10.0**rec.log_a1, rel=1e-12)
    assert curve.fatigue_limit == rec.endurance_limit
    assert curve.standard_edition == "2020"


def test_aws_c1_has_no_catalogue_row_and_is_refused():
    with pytest.raises(ValueError, match="Unknown AWS curve class"):
        StandardSNCurves.get_curve("AWS", "C1")


def test_bs_w_is_class_w1_of_the_2014_edition():
    rec = get_library_curve("BS7608:W1:air")
    curve = StandardSNCurves.get_curve("BS", "W")
    assert curve.A == pytest.approx(10.0**rec.log_a1, rel=1e-12)
    assert curve.m2 == rec.m2


def test_yaml_entry_with_a_class_outside_the_catalogue_is_refused(tmp_path, monkeypatch):
    from digitalmodel.structural.fatigue import sn_curves as module

    with pytest.raises(ValueError, match="C'"):
        module._library_block(tmp_path / "x.yaml", "AWS", {"C1": {"A": 1e11, "m": 3.0, "fatigue_limit": 55.0}})


@pytest.mark.parametrize("name", ["B", "D", "E", "F", "F2", "G", "W"])
def test_signal_processing_bs_rows_agree_with_standard_curves(name):
    # The signal-processing SNCurve carried a copy of the same former BS rows.
    from digitalmodel.signal_processing.signal_analysis.fatigue import SNCurve

    signal = SNCurve(curve_type="standard", standard="BS", **{"class": name})
    standard = StandardSNCurves.get_curve("BS", name)
    for stress in (400.0, 100.0, 30.0, 10.0):
        assert float(signal.get_allowable_cycles(stress)) == pytest.approx(
            float(standard.get_allowable_cycles(stress)), rel=1e-9
        )


@pytest.mark.parametrize("name, record, stress", [("E1", "AWS-D1.1:E':air", 20.0),
                                                  ("E", "AWS-D1.1:E:air", 32.0)])
def test_aws_life_above_ten_million_cycles_is_not_capped(name, record, stress):
    # Codex review on #5446: E' at 20 MPa is 2.494e7 cycles, not the 1e7 default cap.
    rec = get_library_curve(record)
    expected = 10.0**rec.log_a1 * stress ** (-rec.m1)
    assert expected > 1e7
    curve = StandardSNCurves.get_curve("AWS", name)
    assert curve.get_allowable_cycles(stress) == pytest.approx(expected, rel=1e-12)
    assert curve.get_allowable_cycles(rec.endurance_limit) == float("inf")
