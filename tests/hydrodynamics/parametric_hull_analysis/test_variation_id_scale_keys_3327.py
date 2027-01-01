# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Passing-ship hull parameters keep underscore keys (#3327 module report, F5).

``HullParametricSpace`` names its keys ``length_scale``, ``beam_scale``,
``draft_scale`` and ``depth_scale`` and joins ``key=value`` pairs with ``_``.
``_parse_variation_id`` split the suffix on every ``_``, so those ids came back
as ``{"scale": <last value>}`` and the passing-ship results lost the hull
parameters.
"""
import pytest

from digitalmodel.hydrodynamics.hull_library.parametric_hull import _make_variation_id
from digitalmodel.hydrodynamics.parametric_hull_analysis.passing_ship_sweep import (
    _parse_variation_id,
)


def test_hull_library_scale_keys_round_trip():
    combo = {"length_scale": 0.9, "beam_scale": 1.1, "draft_scale": 1.25}
    variation_id = _make_variation_id("base", 0, combo)
    assert variation_id == "base__beam_scale=1.1_draft_scale=1.25_length_scale=0.9"
    assert _parse_variation_id(variation_id) == combo


def test_single_underscore_key():
    assert _parse_variation_id("hull__depth_scale=1.05") == {"depth_scale": 1.05}


def test_non_numeric_value_skipped_with_underscore_keys():
    assert _parse_variation_id("hull__cb_mode=high_beam_scale=1.2") == {"beam_scale": 1.2}


def test_index_suffix_without_pairs_gives_no_params():
    assert _parse_variation_id("base__var0003") == {}


def test_base_can_itself_be_a_variant():
    base = _make_variation_id("base", 0, {"length_scale": 1.1})
    label = _make_variation_id(base, 0, {"beam_scale": 1.2})
    assert _parse_variation_id(label) == {"beam_scale": 1.2}


@pytest.mark.parametrize("label", ["h__beam_scale=1_2", "h__beam_scale=1_extra"])
def test_last_value_also_ends_at_first_underscore(label):
    assert _parse_variation_id(label) == {"beam_scale": 1.0}


@pytest.mark.parametrize("bad", ["=2", "beam_scale=1=2", "beam_scale=nan",
                                 "beam_scale=inf", "beam_scale=1e309",
                                 "beam_scale=0", "beam_scale=-1", "beam_scale=1e-324"])
def test_invalid_pair_does_not_pollute_other_parameters(bad):
    assert _parse_variation_id(f"h__{bad}_draft_scale=1.2") == {"draft_scale": 1.2}


@pytest.mark.parametrize("bad", [None, True, float("nan"), 0, -1, 1e300, [], {}])
def test_variation_id_requires_text(bad):
    with pytest.raises(ValueError, match="variation_id"):
        _parse_variation_id(bad)


def test_signed_form_parameters_and_finite_scales():
    label = "base__offset=-1_bilge_radius_fraction=0_beam_scale=1e+300"
    assert _parse_variation_id(label) == {
        "offset": -1, "bilge_radius_fraction": 0, "beam_scale": 1e300,
    }
