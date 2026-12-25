# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Passing-ship hull parameters keep underscore keys (#3327 module report, F5).

``HullParametricSpace`` names its keys ``length_scale``, ``beam_scale``,
``draft_scale`` and ``depth_scale`` and joins ``key=value`` pairs with ``_``.
``_parse_variation_id`` split the suffix on every ``_``, so those ids came back
as ``{"scale": <last value>}`` and the passing-ship results lost the hull
parameters.
"""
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
