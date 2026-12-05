"""FATG exposed rows name their row and share the zero-row hs rule (#4349, after #4481).

ENG-01 #4481 P3: exposed-row hs, tz and spreading errors carried no row index, and
hs 0 was rejected on a zero row ("must be finite and positive") but on an exposed
row only failed later as a zero significant stress range. Both rows now apply the
same labelled checks before any response is calculated.
"""

import math

import pytest

from digitalmodel.fatigue.fatg import FatgSeaState, fatg_annual_damage, fatg_significant_stress_range
from tests.fatigue.test_fatg_workflow import OMEGA, RAO


def annual(bad_row):
    return fatg_annual_damage(OMEGA, RAO, [FatgSeaState(3.0, 5.0, 0.5), bad_row])


@pytest.mark.parametrize("field", ["hs", "tz"])
@pytest.mark.parametrize("value", [math.nan, math.inf, 0.0, -1.0])
def test_exposed_row_hs_tz_error_names_the_row(field, value):
    bad = {"hs": 3.0, "tz": 5.0, "occurrence": 0.5, field: value}
    with pytest.raises(ValueError, match=rf"sea_states\[1\]\.{field} must be finite and positive"):
        annual(FatgSeaState(**bad))


@pytest.mark.parametrize("spreading", [
    (0.5, 0.3, 0.1), (0.5, 0.5), (math.nan, 0.5, 0.5), (-0.1, 0.6, 0.5),
], ids=["sum-0.9", "two-weights", "nan", "negative"])
def test_exposed_row_spreading_error_names_the_row(spreading):
    with pytest.raises(ValueError, match=r"sea_states\[1\]\.spreading"):
        annual(FatgSeaState(3.0, 5.0, 0.5, spreading))


@pytest.mark.parametrize("occurrence", [0.0, 0.5], ids=["zero-row", "exposed-row"])
def test_hs_zero_has_one_rule_on_every_row(occurrence):
    with pytest.raises(ValueError, match=r"sea_states\[1\]\.hs must be finite and positive; got 0\.0"):
        fatg_annual_damage(OMEGA, RAO, [FatgSeaState(3.0, 5.0, 1.0 - occurrence),
                                        FatgSeaState(0.0, 5.0, occurrence)])


def test_public_stress_range_still_accepts_zero_height():
    # The standalone response function keeps hs >= 0: a calm sea has zero response.
    assert fatg_significant_stress_range(OMEGA, RAO, 0.0, 5.0) == 0.0


# Independent derivation, re-typed without the package (python -I):
#   sigma_s = Hs sqrt(2 trapz(RAO^2 1400 exp(-700/(Tz^4 w^4)) / (Tz^4 w^5))) on the
#   synthetic deck; base = 31536000 f / (3 Tz) cycles per block and heading group.
#   (3, 5, 0.5), uniform: every heading carries base.
#   (8, 7, 0.5, (0.5, 0.3, 0.2)): heading weights (0.475*0.5 + 0.5*0.3 + 0.025*0.2,
#   0.25*0.5 + 0.5*0.3 + 0.25*0.2, 0.025*0.5 + 0.5*0.3 + 0.475*0.2) = (0.3925, 0.325, 0.2575).
#   Damage = sum over blocks (1.271, 0.59, 0.28) and general heading factors
#   (1, cos(pi/4), cos(7 pi/16)) of n (sigma_s block heading)^3 / 10^18.2845 (curve F, m 3):
#   0.567331582085956 + 1.9258906649058802 = 2.493222246991836.
EXPOSED_PAIR_DAMAGE = 2.493222246991836


def test_valid_exposed_rows_unchanged():
    states = [FatgSeaState(3.0, 5.0, 0.5), FatgSeaState(8.0, 7.0, 0.5, (0.5, 0.3, 0.2))]
    result = fatg_annual_damage(OMEGA, RAO, states)
    assert result.annual_damage == pytest.approx(EXPOSED_PAIR_DAMAGE, rel=1e-12, abs=0.0)
    assert all(s.significant_stress_range > 0 for s in result.sea_states)
