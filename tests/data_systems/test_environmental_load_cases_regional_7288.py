# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Environmental load cases with governing extremes from a public region (#7288).

Extremes are the API Bulletin 2INT-MET (May 2007) values in
``data/regional_metocean``: West-Central Gulf of Mexico, Table 4.5.2-1A,
100-year Hs 12.3 m, Tp 14.4 s, 1-hour mean wind at 10 m 38.1 m/s, surface
current 1.91 m/s. The associated (non-governing) values below are synthetic
caller inputs for hand checking only: the source gives no associated values.
"""

import pytest

from digitalmodel.data_systems import environmental_load_cases as elc
from digitalmodel.data_systems.regional_metocean import RegionalMetoceanError

ASSOCIATED = {"wave": {"hs_m": 9.0, "tp_s": 13.0}, "wind": {"speed_m_s": 30.0},
              "current": {"speed_m_s": 1.2}}
ALIGNMENTS = {"collinear": {"wind_deg": 0.0, "current_deg": 0.0}}


def test_regional_events_take_the_listed_extremes_with_their_locator():
    out = elc.regional_events("gom_west_central", 100, water_depth_m=1500.0,
                              associated=ASSOCIATED)
    events = out["events"]
    assert events["wave"]["extreme"] == {"hs_m": 12.3, "tp_s": 14.4}
    assert events["wind"]["extreme"] == {"speed_m_s": 38.1}
    assert events["current"]["extreme"] == {"speed_m_s": 1.91}
    assert events["wave"]["associated"] == ASSOCIATED["wave"]
    metocean = out["metocean"]
    assert metocean["extreme_status"] == "cited"
    assert metocean["associated_status"] == "caller-supplied"
    assert metocean["locator"] == "Table 4.5.2-1A"
    assert "2INT-MET" in metocean["citation"]
    assert metocean["wind_averaging"] == "1-hour mean at 10 m (wind_1h_10m_m_s)"
    assert metocean["water_depth_m"] == 1500.0


def test_worked_matrix_carries_the_regional_provenance():
    rules = elc.load_rules()
    out = elc.regional_events("gom_west", 100, water_depth_m=1200.0, associated=ASSOCIATED)
    cases = elc.generate_cases(
        rules=rules, rule_id="permanent-mooring-uls", return_period_years=100,
        events=out["events"], headings=[0, 90, 180, 270], alignments=ALIGNMENTS,
        basis_id="gom-west-100y", metocean=out["metocean"])
    assert len(cases) == 3 * 4 * 1  # three combination rules x four headings x one alignment
    wave_governs = [c for c in cases if c["load_case"]["governing"] == "wave"]
    # Table 4.5.1-1A, 100 years: Hs 13.1 m, Tp 15.1 s; wind and current associated.
    assert wave_governs[0]["environment"]["wave"]["hs_m"] == 13.1
    assert wave_governs[0]["environment"]["wave"]["tp_s"] == 15.1
    assert wave_governs[0]["environment"]["wind"]["speed_m_s"] == 30.0
    for case in cases:
        prov = case["provenance"]
        assert prov["metocean_status"] == "extremes cited; associated caller-supplied"
        assert prov["metocean"]["locator"] == "Table 4.5.1-1A"


def test_without_regional_metocean_the_status_is_unchanged():
    rules = elc.load_rules()
    out = elc.regional_events("gom_west", 100, water_depth_m=1200.0, associated=ASSOCIATED)
    (case, *_) = elc.generate_cases(
        rules=rules, rule_id="permanent-mooring-uls", return_period_years=100,
        events=out["events"], headings=[0], alignments=ALIGNMENTS, basis_id="b")
    assert case["provenance"]["metocean_status"] == "caller-supplied"
    assert "metocean" not in case["provenance"]


@pytest.mark.parametrize("depth, component", [(800.0, "wave"), (100.0, "wave")])
def test_water_depth_outside_the_table_is_not_established(depth, component):
    with pytest.raises(ValueError, match=f"not established.*{component}"):
        elc.regional_events("gom_west", 100, water_depth_m=depth, associated=ASSOCIATED)


def test_unlisted_return_period_and_bad_inputs_are_refused():
    with pytest.raises(RegionalMetoceanError, match="not interpolated"):
        elc.regional_events("gom_west", 500, water_depth_m=1500.0, associated=ASSOCIATED)
    with pytest.raises(ValueError, match="associated"):
        elc.regional_events("gom_west", 100, water_depth_m=1500.0,
                            associated={"wave": ASSOCIATED["wave"]})
    with pytest.raises(ValueError, match="water_depth_m"):
        elc.regional_events("gom_west", 100, water_depth_m=float("nan"),
                            associated=ASSOCIATED)
    with pytest.raises(ValueError, match="metocean"):
        elc.generate_cases(
            rules=elc.load_rules(), rule_id="permanent-mooring-uls", return_period_years=100,
            events=elc.regional_events("gom_west", 100, water_depth_m=1500.0,
                                       associated=ASSOCIATED)["events"],
            headings=[0], alignments=ALIGNMENTS, basis_id="b",
            metocean={"return_period_years": 10})
