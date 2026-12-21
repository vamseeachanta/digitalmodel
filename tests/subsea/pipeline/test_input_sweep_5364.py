"""Input sweep #5364 (PRO-58): API RP 1111 checks refuse NaN and negative sizes."""

import math

import pytest

from digitalmodel.subsea.pipeline.pipeline_pressure import (
    api_combined_loading_external_check,
    api_ovality_reduction_factor,
    api_propagating_buckle_check,
)

# Installation bending term 3.33 x 0.008 / (0.02 / 1.0) = 1.332: fails on bending alone.
BEND = dict(epsilon=0.008, p_e=0.0, p_i=0.0, D=0.5, t=0.02, SMYS=450.0)


def test_valid_bending_case_keeps_its_answer():
    r = api_combined_loading_external_check(**BEND)
    assert r["utilization"] == pytest.approx(1.332)
    assert r["pass"] is False


@pytest.mark.parametrize(
    "name, value",
    [
        ("D", math.nan),     # main: epsilon_b NaN, bending term set to 0, pass
        ("D", -0.5),         # main: epsilon_b < 0, bending term set to 0, pass
        ("t", math.nan),
        ("t", -0.02),
        ("t", 0.3),          # wall thicker than the radius
        ("SMYS", -450.0),
        ("epsilon", math.nan),
        ("p_e", math.nan),
        ("ovality", -0.01),  # main: g(delta) = 1.25, allowable raised
    ],
)
def test_bad_combined_loading_input_is_refused(name, value):
    with pytest.raises(ValueError, match=name):
        api_combined_loading_external_check(**dict(BEND, **{name: value}))


def test_ovality_factor_refuses_nan_and_negative():
    assert api_ovality_reduction_factor(0.005) == pytest.approx(1 / 1.1)
    for bad in (math.nan, -0.005):
        with pytest.raises(ValueError, match="ovality"):
            api_ovality_reduction_factor(bad)


# A thin pipe deep enough to need arrestors.
PROP = dict(depth=2_000.0, D=0.5, t=0.012, SMYS=450.0)


def test_valid_propagating_case_keeps_its_answer():
    assert api_propagating_buckle_check(**PROP)["pass"] is False


@pytest.mark.parametrize(
    "name, value",
    [
        ("depth", -2_000.0),  # main: water pressure 0, pass
        ("depth", math.nan),
        ("rho_sw", -1_025.0),  # main: negative water pressure, pass
        ("rho_sw", math.nan),
        ("D", math.nan),
        ("t", -0.012),
    ],
)
def test_bad_propagating_input_is_refused(name, value):
    with pytest.raises(ValueError, match=name):
        api_propagating_buckle_check(**dict(PROP, **{name: value}))
