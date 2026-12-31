"""Input checks of rig_capability found by the #7104 module report review.

F1: a NaN walk speed scored full pad mobility (1.0) and a negative one scored
below zero. F2: a negative ``mud_max_circulating_psi`` became a negative mud gate
that every rig passed. F3: a NaN scoring weight returned a NaN fit score.
F4: an unknown class key in ``source`` gave a rig with no capability values and
no warning, so it failed every numeric gate at 0.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.field_development.rig_capability import (
    RIG_CLASS_DEFAULTS,
    assess,
    derive_required_capability,
    resolve_rig,
    score_rig,
)


def _flexrig(**overrides):
    return {"id": "r", "source": "hp_flexrig", "overrides": overrides}


@pytest.mark.parametrize("speed", [math.nan, -50.0, math.inf])
def test_walk_speed_outside_finite_non_negative_is_refused(speed):
    with pytest.raises(ValueError, match="walk_speed_ft_hr"):
        assess({"candidate_rigs": [_flexrig(walk_speed_ft_hr=speed)]})


def test_zero_walk_speed_still_scores_zero_mobility():
    rig = assess({"required_capability": {"pad_capability": "any"},
                  "candidate_rigs": [_flexrig(walk_speed_ft_hr=0.0)]})["ranked_rigs"][0]
    assert rig["dimension_scores"]["pad_mobility"] == 0.0


@pytest.mark.parametrize("key,value", [
    ("mud_max_circulating_psi", -5.0),
    ("mud_max_circulating_psi", math.nan),
    ("heaviest_string_lbf", -1.0e6),
    ("heaviest_string_lbf", math.nan),
])
def test_well_design_values_are_checked(key, value):
    with pytest.raises(ValueError, match=key):
        derive_required_capability({"program": {"well_design": {key: value}}})


@pytest.mark.parametrize("weight", [math.nan, -0.1, math.inf])
def test_scoring_weight_outside_finite_non_negative_is_refused(weight):
    with pytest.raises(ValueError, match="pad_mobility"):
        assess({"scoring_weights": {"pad_mobility": weight},
                "candidate_rigs": [_flexrig()]})


@pytest.mark.parametrize("weights", [
    {"capability_margin": -0.5, "pad_mobility": 1.0},
    {"pad_mobility": math.nan},
    {"pad_mobility": math.inf},
])
def test_direct_score_rejects_invalid_weights(weights):
    with pytest.raises(ValueError, match="scoring_weights"):
        score_rig(RIG_CLASS_DEFAULTS["hp_flexrig"], derive_required_capability({}), weights)


def test_hand_fit_score_of_default_flexrig_is_unchanged():
    # Default H&P FlexRig class at the super-spec gates: margins 0, walk 100 ft/hr -> 1,
    # automation 1, power 0.6 + 0.4 = 1, HT 0.5; weights 0.25/0.20/0.20/0.15/0.20.
    # fit = 0.20 + 0.20 + 0.15 + 0.20 x 0.5 = 0.65.
    rig = assess({"candidate_rigs": [_flexrig()]})["ranked_rigs"][0]
    assert rig["fit_score"] == pytest.approx(0.65, abs=1e-12)


def test_unknown_class_key_in_source_is_refused():
    # F4: "hp_flexrg" (misspelt) used to resolve to a rig with no values.
    with pytest.raises(ValueError, match="hp_flexrg") as err:
        assess({"candidate_rigs": [{"id": "r", "source": "hp_flexrg"}]})
    for key in RIG_CLASS_DEFAULTS:
        assert key in str(err.value)


@pytest.mark.parametrize("source", ["", None, 0, False, ["hp_flexrig"], {"name": "hp_flexrig"}])
def test_invalid_explicit_source_cannot_qualify_through_overrides(source):
    candidate = {"id": "r", "overrides": RIG_CLASS_DEFAULTS["hp_flexrig"]}
    assert assess({"candidate_rigs": [candidate]})["ranked_rigs"][0]["qualified"]
    with pytest.raises(ValueError, match="unknown rig class source"):
        assess({"candidate_rigs": [{**candidate, "source": source}]})


def test_a_rig_without_source_is_still_built_from_its_overrides():
    rig = resolve_rig({"id": "own", "overrides": {"hookload_lbf": 750000}})
    assert rig["rig_id"] == "own" and rig["hookload_lbf"] == 750000
