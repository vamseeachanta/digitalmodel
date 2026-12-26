"""Steady wind adapter preserves the sourced calculations and exclusions."""
import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.core import resolve_inputs


def test_wind_force_spread_and_scope():
    result = code_sensitivity("wind_basis", {"speed_m_s": 60*0.514444, "period_s": 30},
                              "OCIMF MEG4 (2018)")
    rows = {r["code"]: r for r in result["codes"]}
    assert rows["OCIMF MEG4 (2018)"]["value"] == pytest.approx(0.5*1.225*(60*0.514444)**2)
    assert rows["API RP 2SK (2005) Method 1"]["value"] == pytest.approx(550.9, abs=0.05)
    assert all(r["verdict"] is None for r in rows.values())
    assert all(r["basis"] for r in rows.values())
    assert not result["verdict_changes"]
    assert any("Method 2" in r["code"] for r in result["not_comparable"])
    assert result["lowest"]["value"] == pytest.approx(504.8, abs=0.05)


def test_each_difference_names_its_cause():
    # BS 6349-1 takes 0.85 on speed, 0.85**2 = 0.7225 on force; the others differ only in averaging period.
    result = code_sensitivity("wind_basis", {"speed_m_s": 60*0.514444, "period_s": 30}, "OCIMF MEG4 (2018)")
    rows = {r["code"]: r for r in result["codes"]}
    assert rows["BS 6349-1 (2000)"]["main_cause"] == "code_factor"
    assert rows["API RP 2SK (2005) Method 1"]["main_cause"] == "averaging_factor"
    assert not any(r["cause_not_separable"] for r in rows.values())


def test_area_and_coefficient_scale_every_code():
    inputs = {"speed_m_s": 30, "period_s": 600}
    one = code_sensitivity("wind_basis", inputs, "OCIMF MEG4 (2018)")
    six = code_sensitivity("wind_basis", {**inputs, "area_m2": 3, "cf": 2}, "OCIMF MEG4 (2018)")
    for a, b in zip(one["codes"], six["codes"], strict=True):
        assert b["value"] == pytest.approx(6*a["value"])


# #7108: True passed the downstream positive-and-finite check and was read as 1,
# so a boolean wind speed gave a force of 0.56 N with no error.
@pytest.mark.parametrize("name", ["speed_m_s", "period_s", "rho", "area_m2", "cf"])
@pytest.mark.parametrize("bad", [True, False, "30", "", [], None, float("nan"), float("inf"),
                                 pytest.param(10**400, id="oversized-int")])
def test_non_number_inputs_are_refused(name, bad):
    inputs = {"speed_m_s": 30.0, "period_s": 600.0, name: bad}
    with pytest.raises(ValueError, match=name):
        code_sensitivity("wind_basis", inputs, "BS 6349-1 (2000)")


@pytest.mark.parametrize("name", ["speed_m_s", "period_s", "rho", "area_m2", "cf"])
@pytest.mark.parametrize("bad", [0, -1])
def test_wind_input_check_requires_positive_values(name, bad):
    with pytest.raises(ValueError, match=name):
        resolve_inputs(REGISTRY["wind_basis"], {"speed_m_s": 30, "period_s": 600, name: bad})


@pytest.mark.parametrize("name, bad", [
    ("speed_m_s", 1e130), ("speed_m_s", 1e-100), ("rho", 5e-324),
])
def test_unresolved_wind_speed_or_zero_reference_force_is_refused(name, bad):
    with pytest.raises(ValueError, match=name):
        code_sensitivity("wind_basis", {"speed_m_s": 30, "period_s": 600, name: bad}, "BS 6349-1 (2000)")
