"""FATG zero-exposure rows use the exposed-row spreading rule and name their row (#4349).

Review P3s on the shared #4427 code: the zero-row bypass checked spreading with its
own finite, non-negative test, so (0.5, 0.3, 0.1) (sum 0.9) passed on a zero row
while an exposed row rejected it; and its hs/tz/spreading errors carried no row index.
"""

import math

import pytest

from digitalmodel.fatigue.fatg import FatgSeaState, fatg_annual_damage
from tests.fatigue.test_fatg_workflow import OMEGA, RAO

FULL = FatgSeaState(3.0, 5.0, 1.0)


def annual(*states):
    return fatg_annual_damage(OMEGA, RAO, [FULL, *states])


@pytest.mark.parametrize("occurrence", [0.0, 0.5], ids=["zero-row", "exposed-row"])
def test_spreading_not_summing_to_one_is_rejected_on_every_row(occurrence):
    full = FatgSeaState(3.0, 5.0, 1.0 - occurrence)
    with pytest.raises(ValueError, match=r"spreading .*sum to 1 within 0\.001"):
        fatg_annual_damage(OMEGA, RAO, [full, FatgSeaState(3.0, 5.0, occurrence, (0.5, 0.3, 0.1))])


@pytest.mark.parametrize("spreading", [
    (0.5, 0.3, 0.1), (0.5, 0.5), (math.nan, 0.5, 0.5), (-0.1, 0.6, 0.5),
], ids=["sum-0.9", "two-weights", "nan", "negative"])
def test_zero_row_spreading_error_names_the_row(spreading):
    with pytest.raises(ValueError, match=r"sea_states\[1\]\.spreading"):
        annual(FatgSeaState(3.0, 5.0, 0.0, spreading))


@pytest.mark.parametrize("field", ["hs", "tz"])
@pytest.mark.parametrize("value", [math.nan, math.inf, 0.0, -1.0])
def test_zero_row_hs_tz_error_names_the_row(field, value):
    bad = {"hs": 3.0, "tz": 5.0, "occurrence": 0.0, field: value}
    with pytest.raises(ValueError, match=rf"sea_states\[1\]\.{field} must be finite and positive"):
        annual(FatgSeaState(**bad))


def test_valid_zero_row_is_kept_with_zero_damage():
    result = annual(FatgSeaState(3.0, 0.4, 0.0, (0.5, 0.3, 0.2)))
    assert result.annual_damage == pytest.approx(fatg_annual_damage(OMEGA, RAO, [FULL]).annual_damage)
    assert result.sea_states[1].damage_per_year == 0.0
    assert result.sea_states[1].significant_stress_range is None
