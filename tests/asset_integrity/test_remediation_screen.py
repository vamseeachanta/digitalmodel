# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Independent hand checks for the air-gap remediation option screen (#3443).

Basis (synthetic, shared datum, the method document's example): deck underside
D=10, still water W=2, crest C=3, required clearance 1 metre, so
clearance = 5 - S and shortfall = 1 - (5 - S) = S - 4.

Samples S: 2000: 0, 2001: 2, 2002: 4, 2003: 5, 2004: 6.5.
- Through 2002: shortfalls -4, -2, 0 -> no breach, lift 0.
- Through 2003: shortfall at 2003 = 5 - 4 = 1 m -> lift 1.0, governing 2003.
- Through 2004: shortfall at 2004 = 6.5 - 4 = 2.5 m -> lift 2.5, governing 2004.
A deck raised by the lift has clearance 5 - S + L, which meets 1 m at every sample.
"""

from dataclasses import replace

import pytest

from digitalmodel.asset_integrity.air_gap import (
    AirGapBasis,
    Elevation,
    SubsidenceSample,
    evaluate_sampled_air_gap,
    screen_remediation_options,
)

DATUM = "shared datum"


@pytest.fixture
def basis():
    return AirGapBasis(Elevation(10.0, DATUM), Elevation(2.0, DATUM), 3.0, 1.0)


@pytest.fixture
def samples():
    pairs = [(2000, 0.0), (2001, 2.0), (2002, 4.0), (2003, 5.0), (2004, 6.5)]
    return [SubsidenceSample(label, s) for label, s in pairs]


def _option(screen, name):
    return next(option for option in screen.options if option.name == name)


def test_no_breach_through_target_needs_no_lift(basis, samples):
    screen = screen_remediation_options(basis, samples, 2002)
    assert screen.first_sampled_breach is None
    assert screen.required_lift_m == 0.0
    assert screen.governing_label is None
    assert _option(screen, "continue").air_gap_sufficient is True
    assert _option(screen, "raise_topside").air_gap_sufficient is True
    assert screen.decision.startswith("not established")
    assert screen.screening_only is True


@pytest.mark.parametrize("through, lift, governing", [(2003, 1.0, 2003), (2004, 2.5, 2004)])
def test_required_lift_is_largest_sampled_shortfall(basis, samples, through, lift, governing):
    screen = screen_remediation_options(basis, samples, through)
    assert screen.first_sampled_breach == 2003
    assert screen.required_lift_m == pytest.approx(lift, abs=1e-12)
    assert screen.governing_label == governing
    assert _option(screen, "continue").air_gap_sufficient is False
    raise_option = _option(screen, "raise_topside")
    assert raise_option.air_gap_sufficient is None
    assert f"{lift:.3f} m" in raise_option.note
    assert _option(screen, "decommission").air_gap_sufficient is None


def test_raised_deck_meets_minimum_at_every_sample(basis, samples):
    screen = screen_remediation_options(basis, samples, 2004)
    raised = replace(basis, deck_underside=Elevation(10.0 + screen.required_lift_m, DATUM))
    result = evaluate_sampled_air_gap(raised, samples)
    assert result.first_sampled_breach is None
    assert result.samples[-1].air_gap.margin_m == pytest.approx(0.0, abs=1e-12)


def test_governing_sample_need_not_be_the_last(basis):
    rows = [SubsidenceSample(2003, 5.0), SubsidenceSample(2004, 4.5)]
    screen = screen_remediation_options(basis, rows, 2004)
    assert screen.required_lift_m == pytest.approx(1.0, abs=1e-12)
    assert screen.governing_label == 2003


@pytest.mark.parametrize("capacity, enough", [(2.0, False), (2.5, True), (3.0, True)])
def test_supplied_lift_capacity_decides_raise_option(basis, samples, capacity, enough):
    screen = screen_remediation_options(basis, samples, 2004, lift_capacity_m=capacity)
    assert _option(screen, "raise_topside").air_gap_sufficient is enough
    assert screen.lift_capacity_m == capacity


def test_samples_after_target_are_ignored(basis, samples):
    assert screen_remediation_options(basis, samples, 2003).required_lift_m == pytest.approx(1.0)


@pytest.mark.parametrize("through", [2005, 2002.0, True, 1999])
def test_target_without_supplied_sample_is_refused(basis, samples, through):
    with pytest.raises(ValueError):
        screen_remediation_options(basis, samples, through)


def test_target_between_samples_is_refused(basis):
    rows = [SubsidenceSample(2000, 0.0), SubsidenceSample(2010, 6.0)]
    with pytest.raises(ValueError, match="no extrapolation"):
        screen_remediation_options(basis, rows, 2005)


@pytest.mark.parametrize("capacity", [0.0, -1.0, float("nan"), float("inf"), True, "2"])
def test_invalid_lift_capacity_is_refused(basis, samples, capacity):
    with pytest.raises(ValueError):
        screen_remediation_options(basis, samples, 2004, lift_capacity_m=capacity)
