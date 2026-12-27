"""Coating and concrete layers in the free-span submerged weight (#7298)."""
import math

import pytest

from digitalmodel.subsea.pipeline.free_span.span_cases import (
    GRAVITY_M_S2,
    NOT_ESTABLISHED,
    evaluate_case,
    expand_cases,
    submerged_weight_n_per_m,
)

# Caller inputs for the arithmetic check, not catalogue values.
FBE = {"name": "fbe", "thickness_m": 0.0005, "density_kgm3": 1440.0}
CWC = {"name": "concrete", "thickness_m": 0.05, "density_kgm3": 3040.0}
PIPE = {"name": "p1", "od_m": 0.3239, "wt_m": 0.0159, "coatings": [FBE, CWC]}


def _one(pipe):
    return expand_cases(pipes=[pipe], span_lengths_m=[20.0], gaps_m=[0.5],
                        current_velocities_ms=[0.3])[0]


def _ring(d_in, t):
    return math.pi / 4 * ((d_in + 2 * t) ** 2 - d_in**2)


def test_coated_submerged_weight_by_hand():
    case = _one(PIPE)
    od, wt = 0.3239, 0.0159
    d_out = od + 2 * (0.0005 + 0.05)
    steel = math.pi / 4 * (od**2 - (od - 2 * wt) ** 2) * 7850.0
    content = math.pi / 4 * (od - 2 * wt) ** 2 * 900.0
    layers = _ring(od, 0.0005) * 1440.0 + _ring(od + 0.001, 0.05) * 3040.0
    buoyancy = math.pi / 4 * d_out**2 * 1025.0
    expected = GRAVITY_M_S2 * (steel + content + layers - buoyancy)
    assert submerged_weight_n_per_m(case) == pytest.approx(expected, rel=1e-12)
    assert case["geometry"]["outer_diameter_m"] == pytest.approx(d_out, rel=1e-12)
    assert [c["name"] for c in case["geometry"]["coatings"]] == ["fbe", "concrete"]


def test_bare_pipe_weight_unchanged_and_outer_diameter_is_steel_od():
    bare = _one({"name": "p1", "od_m": 0.3239, "wt_m": 0.0159})
    assert bare["geometry"]["coatings"] == []
    assert bare["geometry"]["outer_diameter_m"] == 0.3239
    coated = _one(PIPE)
    assert submerged_weight_n_per_m(coated) > submerged_weight_n_per_m(bare)


def test_evaluate_reports_coated_weight_and_names_the_dynamic_gap():
    result = evaluate_case(_one(PIPE))
    assert result["submerged_weight_n_per_m"] == pytest.approx(
        submerged_weight_n_per_m(_one(PIPE)))
    assert any(gap.startswith(NOT_ESTABLISHED) and "coating" in gap
               for gap in result["gaps"])


@pytest.mark.parametrize("bad", [
    {"name": "x", "thickness_m": 0.0, "density_kgm3": 1000.0},
    {"name": "x", "thickness_m": -0.01, "density_kgm3": 1000.0},
    {"name": "x", "thickness_m": 0.01, "density_kgm3": float("nan")},
    {"name": "x", "thickness_m": 0.01},
    {"thickness_m": 0.01, "density_kgm3": 1000.0},
    {"name": "x", "thickness_m": 0.01, "density_kgm3": 1000.0, "kc": 0.33},
])
def test_bad_coating_is_refused(bad):
    with pytest.raises(ValueError):
        _one({"name": "p1", "od_m": 0.3239, "wt_m": 0.0159, "coatings": [bad]})
