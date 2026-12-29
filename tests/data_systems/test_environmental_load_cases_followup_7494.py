# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Follow-up to #7494 (after-merge read): the regional ``metocean`` block.

Point 1: ``generate_cases`` records "extremes cited" only for extremes equal
to the block's own extremes, and only for a block naming its region,
citation and locator. Point 2: the depth refusal of ``regional_events``
gives the region's depth-limit status (re-read from the source on 2026-12-26, #7308).

Extremes are API Bulletin 2INT-MET (May 2007) values in
``data/regional_metocean`` at 100 years: West (Table 4.5.1-1A) Hs 13.1 m,
Tp 15.1 s, wind 39.9 m/s, current 2.0 m/s; West-Central (Table 4.5.2-1A)
Hs 12.3 m, Tp 14.4 s, wind 38.1 m/s, current 1.91 m/s. The associated values
are synthetic caller inputs for hand checking only.
"""

import copy
import dataclasses
import datetime

import numpy as np
import pytest

from digitalmodel.data_systems import environmental_load_cases as elc
from digitalmodel.data_systems.regional_metocean import load_regional_metocean

ASSOCIATED = {"wave": {"hs_m": 9.0, "tp_s": 13.0}, "wind": {"speed_m_s": 30.0},
              "current": {"speed_m_s": 1.2}}
ALIGNMENTS = {"collinear": {"wind_deg": 0.0, "current_deg": 0.0}}
RULE = "permanent-mooring-uls"

# Inputs refused for every number of these functions.
BAD_NUMBERS = [True, np.bool_(True), None, float("nan"), float("inf"), np.ma.masked,
               np.ma.array(1000.0, mask=True), datetime.timedelta(days=1),
               np.timedelta64(1000), np.datetime64("2020-01-01"),
               datetime.datetime(2020, 1, 1), 1000 + 0j, "1000", "abc", 10**400]


def _west(depth=1200.0):
    return elc.regional_events("gom_west", 100, water_depth_m=depth, associated=ASSOCIATED)


def _cases(events, metocean, years=100, headings=(0,)):
    return elc.generate_cases(
        rules=elc.load_rules(), rule_id=RULE, return_period_years=years, events=events,
        headings=headings, alignments=ALIGNMENTS, basis_id="b", metocean=metocean)


# Point 1 -----------------------------------------------------------------

def test_block_carries_the_extremes_per_component():
    out = _west()
    assert out["metocean"]["extremes"] == {
        "wave": {"hs_m": 13.1, "tp_s": 15.1}, "wind": {"speed_m_s": 39.9},
        "current": {"speed_m_s": 2.0}}
    (case, *_) = _cases(out["events"], out["metocean"])
    assert case["provenance"]["metocean"]["extremes"]["wave"]["hs_m"] == 13.1


def test_events_of_another_region_are_refused():
    # West-Central Hs 12.3 m with the West block (Table 4.5.1-1A, Hs 13.1 m).
    central = elc.regional_events("gom_west_central", 100, water_depth_m=1200.0,
                                  associated=ASSOCIATED)
    with pytest.raises(ValueError, match="metocean: wave extremes .* differ"):
        _cases(central["events"], _west()["metocean"])


def test_edited_extremes_are_refused():
    out = _west()
    events = copy.deepcopy(out["events"])
    events["wave"]["extreme"] = {"hs_m": 5.0, "tp_s": 9.0}
    with pytest.raises(ValueError, match="metocean: wave extremes .* differ"):
        _cases(events, out["metocean"])


def test_masked_extreme_status_cannot_establish_cited_cases():
    out = _west()
    out["metocean"]["extreme_status"] = np.ma.masked
    with pytest.raises(ValueError, match="metocean.extreme_status"):
        _cases(out["events"], out["metocean"], years=np.int64(100), headings=[0, 90])


def test_minimal_block_is_refused():
    with pytest.raises(ValueError, match="metocean.region"):
        _cases(_west()["events"], {"return_period_years": 100, "extreme_status": "cited"})


@pytest.mark.parametrize("key", ["region", "citation", "locator"])
@pytest.mark.parametrize("value", ["", "  ", None, 7])
def test_block_needs_a_nonempty_region_citation_and_locator(key, value):
    out = _west()
    block = {**out["metocean"], key: value}
    with pytest.raises(ValueError, match=f"metocean.{key}"):
        _cases(out["events"], block)


@pytest.mark.parametrize("component", ["wave", "wind", "current"])
def test_block_with_a_missing_component_is_refused(component):
    out = _west()
    block = copy.deepcopy(out["metocean"])
    del block["extremes"][component]
    with pytest.raises(ValueError, match=f"{component}"):
        _cases(out["events"], block)


@pytest.mark.parametrize("bad", BAD_NUMBERS)
def test_block_extreme_values_are_checked(bad):
    out = _west()
    block = copy.deepcopy(out["metocean"])
    block["extremes"]["wave"]["hs_m"] = bad
    with pytest.raises(ValueError, match="metocean"):
        _cases(out["events"], block)


@pytest.mark.parametrize("bad", ["100", True, None, float("nan"), np.timedelta64(100),
                                 100.5, {}, []])
def test_block_return_period_domain(bad):
    out = _west()
    with pytest.raises(ValueError, match="return_period_years"):
        _cases(out["events"], {**out["metocean"], "return_period_years": bad})


def test_assumed_region_status_is_not_recorded_as_cited():
    catalogue = load_regional_metocean()
    regions = copy.deepcopy(dict(catalogue.regions))
    regions["gom_west"] = {**regions["gom_west"], "basis_status": "assumed: test"}
    catalogue = dataclasses.replace(catalogue, regions=regions)
    out = elc.regional_events("gom_west", 100, water_depth_m=1200.0,
                              associated=ASSOCIATED, catalogue=catalogue)
    assert out["metocean"]["extreme_status"] == "assumed: test"
    with pytest.raises(ValueError, match="metocean.extreme_status"):
        _cases(out["events"], out["metocean"])


# Point 2 -----------------------------------------------------------------

@pytest.mark.parametrize("depth, component", [(999.999, "wave"), (0.0, "wave")])
def test_depth_refusal_gives_the_limit_status(depth, component):
    with pytest.raises(ValueError) as info:
        _west(depth)
    message = str(info.value)
    assert message.startswith("not established")
    assert component in message
    # The region's status: depth limits re-read on 2026-12-26 (#7308).
    assert "re-read 2026-12-26" in message and "1000 m" in message


def test_depth_refusal_uses_the_region_applicability_status():
    catalogue = load_regional_metocean()
    regions = copy.deepcopy(dict(catalogue.regions))
    regions["gom_west"] = {**regions["gom_west"], "applicability_status": "assumed (x)"}
    catalogue = dataclasses.replace(catalogue, regions=regions)
    with pytest.raises(ValueError, match=r"assumed \(x\)"):
        elc.regional_events("gom_west", 100, water_depth_m=10.0,
                            associated=ASSOCIATED, catalogue=catalogue)


# Input domains -----------------------------------------------------------

@pytest.mark.parametrize("bad", BAD_NUMBERS + [-1.0])
def test_regional_events_water_depth_domain(bad):
    with pytest.raises(ValueError, match="water_depth_m"):
        _west(bad)


@pytest.mark.parametrize("bad", BAD_NUMBERS + [-1.0])
def test_regional_events_associated_domain(bad):
    associated = copy.deepcopy(ASSOCIATED)
    associated["current"]["speed_m_s"] = bad
    with pytest.raises(ValueError, match="current.associated.speed_m_s"):
        elc.regional_events("gom_west", 100, water_depth_m=1200.0, associated=associated)


def test_numpy_numbers_are_accepted():
    out = elc.regional_events("gom_west", np.int64(100), water_depth_m=np.int64(1000),
                              associated=ASSOCIATED)
    assert out["metocean"]["return_period_years"] == 100
    assert type(out["metocean"]["return_period_years"]) is int
    assert out["metocean"]["water_depth_m"] == 1000.0
    cases = _cases(out["events"], out["metocean"], years=np.int64(100),
                   headings=np.array([0.0, 90.0]))
    assert len(cases) == 3 * 2
    assert cases[0]["provenance"]["return_period_check"]["return_period_years"] == 100


@pytest.mark.parametrize("bad", BAD_NUMBERS + [0, -100, 100.5])
def test_generate_cases_return_period_domain(bad):
    with pytest.raises(ValueError, match="return_period_years"):
        _cases(_west()["events"], None, years=bad)


@pytest.mark.parametrize("bad", BAD_NUMBERS)
def test_generate_cases_heading_domain(bad):
    with pytest.raises(ValueError, match="headings"):
        _cases(_west()["events"], None, headings=[0.0, bad])


def test_generate_cases_masked_heading_array_is_refused():
    with pytest.raises(ValueError, match="headings"):
        _cases(_west()["events"], None, headings=np.ma.array([0.0, 90.0], mask=[0, 1]))


@pytest.mark.parametrize("component", ["wave", "wind", "current"])
def test_generate_cases_missing_component_is_refused(component):
    events = copy.deepcopy(_west()["events"])
    del events[component]
    with pytest.raises(ValueError, match=f"missing {component}"):
        _cases(events, None)


def test_audit_maximum_depth():
    catalogue = load_regional_metocean()
    applicability = catalogue.regions["gom_west"]["applicability"]
    applicability["max_water_depth_m"] = 1400
    with pytest.raises(ValueError, match="not established.*1400"):
        elc.regional_events("gom_west", 100, water_depth_m=1500, associated=ASSOCIATED,
                            catalogue=catalogue)


def test_audit_missing_independent_extremes():
    with pytest.raises(ValueError, match="not established.*tp_s.*surface_current_m_s"):
        elc.regional_events("north_sea_buchan_deep", 50, water_depth_m=120,
                            associated=ASSOCIATED)


def test_audit_regional_identity_and_duplicate_writes(tmp_path):
    cases = [_cases(**_west(depth))[0] for depth in (1200, 1400)]
    assert len(set(elc.write_case_specs(cases, tmp_path))) == 2
    with pytest.raises(ValueError, match="duplicate"):
        elc.write_case_specs(cases * 2, tmp_path / "duplicates")
    assert not list((tmp_path / "duplicates").glob("*.yml"))
