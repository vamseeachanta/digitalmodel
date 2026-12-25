"""Issue #7272: wind inputs refuse booleans and numeric text instead of reading them as numbers.

Before the fix, ``float()`` read ``True`` as 1.0 and ``"35"`` as 35.0, so
``FroyaTypeModel.speed(True, 600, 10)`` returned 1.0459726 m/s and
``speed("35", 600, 10)`` returned 38.864476 m/s without complaint.
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.wind.averaging import FroyaTypeModel, compare_conversions, period_seconds
from digitalmodel.wind.sources import as_number, load_register

pytestmark = pytest.mark.timeout(10)

BOOLEANS = [True, False, np.bool_(True), np.array(True)]
TEXT = ["35", b"35", np.str_("35")]


@pytest.fixture(scope="module")
def model():
    return FroyaTypeModel.from_mapping("dnv", load_register()["froya.dnv.coefficients"])


@pytest.mark.parametrize("bad", BOOLEANS + TEXT, ids=repr)
def test_as_number_refuses_boolean_and_text(bad):
    with pytest.raises(ValueError, match="must be a number"):
        as_number(bad, "speed")


@pytest.mark.parametrize("bad", BOOLEANS, ids=repr)
def test_speed_refuses_boolean_in_each_argument(model, bad):
    with pytest.raises(ValueError, match="reference speed must be a number"):
        model.speed(bad, 600, 10)
    with pytest.raises(ValueError, match="averaging period must be a number"):
        model.speed(35, bad, 10)
    with pytest.raises(ValueError, match="height must be a number"):
        model.speed(35, 600, bad)


@pytest.mark.parametrize("bad", TEXT, ids=repr)
def test_speed_refuses_numeric_text(model, bad):
    with pytest.raises(ValueError, match="must be a number"):
        model.speed(bad, 600, 10)
    with pytest.raises(ValueError, match="must be a number"):
        model.speed(35, 600, bad)


@pytest.mark.parametrize("bad", BOOLEANS + ["35"], ids=repr)
def test_reference_speed_and_convert_share_the_check(model, bad):
    with pytest.raises(ValueError, match="must be a number"):
        model.reference_speed(bad, "10 min", 10.0)
    with pytest.raises(ValueError, match="must be a number"):
        model.convert(bad, 600.0, 3600.0, 10.0)
    with pytest.raises(ValueError, match="must be a number"):
        compare_conversions(bad, "10 min", 10.0, [model])


def test_period_labels_still_accepted():
    assert period_seconds("10 min") == 600.0
    with pytest.raises(ValueError, match="unknown averaging period label"):
        period_seconds("35")


@pytest.mark.parametrize("u0", [35, 35.0, np.int64(35), np.float32(35.0), np.array(35.0)], ids=repr)
def test_numeric_inputs_unchanged(model, u0):
    # archived-run comparator: the value #7272 reports for the numeric call.
    assert model.speed(u0, 600, 10) == pytest.approx(38.864476, abs=1e-6)
    # Benchmark control case averaging-froya-convert-10min-to-1h (#6017 test).
    assert model.convert(u0, 600.0, 3600.0, 10.0) == pytest.approx(31.698419, abs=1e-6)
