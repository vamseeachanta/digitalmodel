"""Later-edition DNV-RP-C203 values reported by public sources (#6023).

The stored values are the October 2011 ones. A public paper reports that the
2021 edition gives class C1 a thickness exponent of 0.10 in air and with
cathodic protection (2011: 0.15). One source only, so the value is recorded
as "assumed" and the stored 2011 value does not change; the C1 records say so.
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.fatigue import c203_sn_tables as c203
from digitalmodel.fatigue.sn_library import get_library_curve


@pytest.mark.parametrize("environment", ["air", "seawater_cp"])
def test_c1_record_notes_the_reported_2021_exponent(environment):
    note = get_library_curve(f"DNV-RP-C203:C1:{environment}").note
    assert "k = 0.10" in note, note
    assert "assumed" in note, note
    assert "the 2021 edition was not checked" in note, note


@pytest.mark.parametrize("environment", ["air", "seawater_cp"])
def test_c1_stored_value_stays_2011(environment):
    r = get_library_curve(f"DNV-RP-C203:C1:{environment}")
    assert r.standard_edition == "2011"
    assert r.thickness_exponent == pytest.approx(0.15, rel=0, abs=0)


@pytest.mark.parametrize(
    "curve_id",
    ["DNV-RP-C203:C1:free_corrosion", "DNV-RP-C203:D:air", "DNV-RP-C203:C:air"],
)
def test_other_records_carry_no_reported_value(curve_id):
    """Free-corrosion C1 is reported unchanged (0.15); D unchanged; C not reported."""
    assert "assumed" not in get_library_curve(curve_id).note


def test_reported_entry_is_assumed_and_differs_from_2011():
    (entry,) = c203.later_edition_reported("C1", "air")
    assert entry.edition == "2021"
    assert entry.field == "k"
    assert entry.value == pytest.approx(0.10, rel=0, abs=0)
    assert entry.status == "assumed"
    assert "10.3390/wind4030013" in entry.source
    assert entry.value != c203.BILINEAR["C1"].k


@pytest.mark.parametrize(
    ("curve_class", "environment"),
    [
        ("C1", "free_corrosion"),
        ("c1", "air"),
        (float("nan"), "air"),
        (np.float64("nan"), "air"),
        (np.int32(1), "air"),
        ("C1", None),
        (None, None),
    ],
)
def test_unusual_keys_return_nothing(curve_class, environment):
    assert c203.later_edition_reported(curve_class, environment) == ()


def test_numpy_string_key_is_accepted():
    assert c203.later_edition_reported(np.str_("C1"), np.str_("seawater_cp"))
