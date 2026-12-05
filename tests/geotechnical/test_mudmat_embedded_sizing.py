# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Embedded centred-undrained grid sizing (#264), checked by independent arithmetic."""

import importlib
import math
from types import SimpleNamespace
from unittest.mock import Mock

import pytest


@pytest.fixture
def sizing():
    return importlib.import_module("digitalmodel.geotechnical.mudmat_sizing")


@pytest.fixture
def inputs():
    return dict(width_candidates_m=[1, 2, 3], aspect_ratio=1,
                vertical_load_kn=150, horizontal_load_kn=10,
                undrained_shear_strength_kpa=10,
                submerged_unit_weight_kn_m3=8, factor_of_safety=2,
                embedment_depth_m=1)


def _hand_q_ult(width, depth, su=10.0, gamma=8.0):
    # Undrained Brinch Hansen terms written out by hand for B = L:
    # su * (pi + 2) * (1 + 0.2 B/L) * (1 + 0.4 D/B) + gamma' * D, with D/B <= 1.
    return su * (math.pi + 2) * 1.2 * (1 + 0.4 * depth / width) + gamma * depth


def test_embedded_selection_matches_hand_arithmetic(sizing, inputs):
    result = sizing.size_embedded_mudmat(**inputs)
    assert result.scope == "centred-embedded-undrained screening (D/B <= 1)"
    assert result.embedment_depth_m == 1.0
    for width, row in zip([1, 2, 3], result.evaluations, strict=True):
        q = _hand_q_ult(width, 1.0)
        assert row.q_ult_kpa == pytest.approx(q, rel=1e-12)
        assert row.vertical_capacity_kn == pytest.approx(q * width**2, rel=1e-12)
        assert row.sliding_capacity_kn == pytest.approx(10 * width**2, rel=1e-12)
    # 1 m: 47.2 kN allowable vertical < 150 kN; 2 m: 164.1 kN >= 150 kN, sliding 20 kN >= 10 kN.
    assert result.selected is result.evaluations[1]


def test_depth_is_forwarded_explicitly_for_every_candidate(sizing, inputs, monkeypatch):
    capacities = [500, 0, 600]  # nonmonotonic: a later failure must not stop the grid
    spy = Mock(side_effect=[SimpleNamespace(
        standard="synthetic", q_ult_kpa=1, vertical_capacity_kn=value,
        sliding_capacity_kn=value) for value in capacities])
    monkeypatch.setattr(sizing, "mudmat_bearing_capacity", spy)
    inputs.update(embedment_depth_m=0.5)
    result = sizing.size_embedded_mudmat(**inputs)
    assert spy.call_count == 3
    assert [row.bearing_pass for row in result.evaluations] == [True, False, True]
    assert result.selected is result.evaluations[0]
    for width, call in zip([1, 2, 3], spy.call_args_list, strict=True):
        assert call.kwargs == dict(width_b_m=width, length_l_m=width,
                                  embedment_depth_m=0.5, moment_knm=0,
                                  condition="undrained", vertical_load_kn=150,
                                  submerged_unit_weight_kn_m3=8,
                                  undrained_shear_strength_kpa=10)


def test_no_candidate_keeps_the_full_trace(sizing, inputs):
    inputs.update(vertical_load_kn=1e6)
    result = sizing.size_embedded_mudmat(**inputs)
    assert result.status == "NO_CANDIDATE"
    assert len(result.evaluations) == 3


@pytest.mark.parametrize("depth", [-0.1, math.nan, math.inf, True, "1", None])
def test_invalid_depth_is_refused_before_any_capacity_call(sizing, inputs, monkeypatch, depth):
    spy = Mock()
    monkeypatch.setattr(sizing, "mudmat_bearing_capacity", spy)
    inputs.update(embedment_depth_m=depth)
    with pytest.raises(ValueError, match="embedment_depth_m"):
        sizing.size_embedded_mudmat(**inputs)
    assert spy.call_count == 0


def test_depth_above_the_smallest_width_is_refused_before_evaluation(sizing, inputs, monkeypatch):
    spy = Mock()
    monkeypatch.setattr(sizing, "mudmat_bearing_capacity", spy)
    inputs.update(embedment_depth_m=math.nextafter(1.0, 2.0))
    with pytest.raises(ValueError, match=r"D/B <= 1"):
        sizing.size_embedded_mudmat(**inputs)
    assert spy.call_count == 0


def test_depth_equal_to_the_smallest_width_is_accepted(sizing, inputs):
    inputs.update(embedment_depth_m=1.0, width_candidates_m=[1.0, 2.0])
    result = sizing.size_embedded_mudmat(**inputs)
    assert result.evaluations[0].q_ult_kpa == pytest.approx(_hand_q_ult(1.0, 1.0), rel=1e-12)


def test_zero_depth_reproduces_the_centred_screen(sizing, inputs):
    centred_inputs = {k: v for k, v in inputs.items() if k != "embedment_depth_m"}
    centred = sizing.size_mudmat(**centred_inputs)
    embedded = sizing.size_embedded_mudmat(**{**inputs, "embedment_depth_m": 0})
    assert embedded.evaluations == centred.evaluations
    assert embedded.selected == centred.selected
    assert embedded.embedment_depth_m == 0.0
    assert centred.embedment_depth_m == 0.0
    assert centred.scope == "centred-unembedded-undrained screening"


def test_trace_rows_equal_the_capacity_api(sizing, inputs):
    """Delegation check only: the new API calls the existing calculator unchanged."""
    from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity

    result = sizing.size_embedded_mudmat(**{**inputs, "embedment_depth_m": 0.75})
    for row in result.evaluations:
        direct = mudmat_bearing_capacity(
            width_b_m=row.width_b_m, length_l_m=row.length_l_m, embedment_depth_m=0.75,
            condition="undrained", submerged_unit_weight_kn_m3=8, vertical_load_kn=150,
            moment_knm=0.0, undrained_shear_strength_kpa=10,
        )
        assert (row.q_ult_kpa, row.vertical_capacity_kn, row.sliding_capacity_kn) == (
            direct.q_ult_kpa, direct.vertical_capacity_kn, direct.sliding_capacity_kn)


def test_result_positional_construction_is_unchanged(sizing):
    result = sizing.MudmatSizingResult((1.0,), 1.0, 1.0, 0.0, 1.0, 0.0, 1.0, (), None)
    assert result.scope == "centred-unembedded-undrained screening"
    assert result.embedment_depth_m == 0.0


@pytest.mark.parametrize("keyword", ["condition", "moment_knm"])
def test_embedded_api_rejects_unsupported_keywords(sizing, inputs, keyword):
    with pytest.raises(TypeError):
        sizing.size_embedded_mudmat(**inputs, **{keyword: 0})
