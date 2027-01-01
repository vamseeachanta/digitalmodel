"""Shoulder soil stiffness of a free-span case, DNV-RP-F105 (2006) Sec. 7.4.10 (#7298).

Hand case: bare pipe OD 0.3239 m, WT 0.0159 m, steel 7850 kg/m3, empty, sea
water 1025 kg/m3. Steel mass 120.7723 kg/m, displaced water 84.4570 kg/m, so
rs = 1.429986 (1.2 < rs < 2.0). Firm clay, undrained (nu = 0.5), Table 7-6
CV = 3000 and CL = 2600 kN/m^5/2:
    KV = 3000 / 0.5 x (2/3 x 1.429986 + 1/3) x sqrt(0.3239) = 4393.591 kN/m/m
    KL = 2600 x 1.5 x 1.286657 x 0.569122 = 2855.834 kN/m/m
"""
import copy

import pytest

from digitalmodel.subsea.pipeline.free_span.span_cases import (
    NOT_ESTABLISHED,
    evaluate_case,
    expand_cases,
    soil_stiffness_for_case,
    with_soil_stiffness,
)

OD, WT = 0.3239, 0.0159


def _case(content_density_kgm3=0.0):
    return expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT}],
                        span_lengths_m=[20.0], gaps_m=[0.5], current_velocities_ms=[0.5],
                        water_depth_m=100.0, content_density_kgm3=content_density_kgm3)[0]


def test_firm_clay_undrained_hand_values():
    out = soil_stiffness_for_case(_case(), soil="clay", soil_class="firm", drainage="undrained")
    assert out["specific_mass_ratio"] == pytest.approx(1.429986, rel=1e-6)
    assert out["kv_kn_m_m"] == pytest.approx(4393.591, rel=1e-6)
    assert out["kl_kn_m_m"] == pytest.approx(2855.834, rel=1e-6)
    assert out["outer_diameter_m"] == OD
    assert out["source"].startswith("DNV-RP-F105")


def test_class_from_strength_matches_named_class():
    by_name = soil_stiffness_for_case(_case(), soil="clay", soil_class="firm", drainage="undrained")
    # 40 kPa is inside the firm-clay range of Table 7-2 (25-50 kPa).
    by_su = soil_stiffness_for_case(_case(), soil="clay", strength=40.0, drainage="undrained")
    assert by_su["soil_class"] == "firm"
    assert by_su["kv_kn_m_m"] == by_name["kv_kn_m_m"]


def test_class_and_strength_are_exclusive():
    with pytest.raises(ValueError, match="exactly one of soil_class or strength"):
        soil_stiffness_for_case(_case(), soil="clay", drainage="undrained")
    with pytest.raises(ValueError, match="exactly one of soil_class or strength"):
        soil_stiffness_for_case(_case(), soil="clay", soil_class="firm", strength=40.0,
                                drainage="undrained")


def test_full_pipe_outside_rs_validity_is_refused():
    # Contents 900 kg/m3 give rs = 2.144, outside 1.2 < rs < 2.0 of Sec. 7.4.10.
    with pytest.raises(ValueError, match="1.2 < rs < 2.0"):
        soil_stiffness_for_case(_case(900.0), soil="clay", soil_class="firm",
                                drainage="undrained")


def test_with_soil_stiffness_records_values_and_narrows_the_gap():
    case = _case()
    before = copy.deepcopy(case)
    stiffness = soil_stiffness_for_case(case, soil="clay", soil_class="firm", drainage="undrained")
    updated = with_soil_stiffness(case, stiffness)
    assert case == before  # the input case is not changed
    assert updated["soil"]["dynamic_stiffness"]["kv_kn_m_m"] == stiffness["kv_kn_m_m"]
    gaps = evaluate_case(updated)["gaps"]
    assert not any("was not read from the standard" in gap for gap in gaps)
    assert any(gap.startswith(NOT_ESTABLISHED) and "boundary condition" in gap for gap in gaps)
    assert evaluate_case(updated)["status"] == "incomplete"
    # Screening values are unchanged: the stiffness is recorded, not applied.
    assert evaluate_case(updated)["fn_IL_hz"] == evaluate_case(case)["fn_IL_hz"]


def test_with_soil_stiffness_refuses_a_value_from_another_case():
    other = expand_cases(pipes=[{"name": "p2", "od_m": 0.508, "wt_m": 0.0254}],
                         span_lengths_m=[20.0], gaps_m=[0.5], current_velocities_ms=[0.5],
                         content_density_kgm3=0.0)[0]
    stiffness = soil_stiffness_for_case(other, soil="clay", soil_class="firm",
                                        drainage="undrained")
    with pytest.raises(ValueError, match="outer diameter"):
        with_soil_stiffness(_case(), stiffness)


def test_coated_stiffness_uses_layer_diameter():
    case = _case()
    g = case["geometry"]
    g["coatings"] = [{"name": "coating", "thickness_m": 0.003, "density_kgm3": 950.0},
                     {"name": "concrete", "thickness_m": 0.010, "density_kgm3": 2400.0}]
    del g["outer_diameter_m"]
    # Ring masses at diameters 0.3239, 0.3299 and 0.3499 m, then the firm-clay equations above.
    result = soil_stiffness_for_case(case, soil="clay", soil_class="firm", drainage="undrained")
    assert result["outer_diameter_m"] == pytest.approx(0.3499)
    assert result["specific_mass_ratio"] == pytest.approx(1.515085)
    assert result["kv_kn_m_m"] == pytest.approx(4767.880, abs=0.0005)
    assert result["kl_kn_m_m"] == pytest.approx(3099.122, abs=0.0005)
    assert with_soil_stiffness(case, result)["soil"]["dynamic_stiffness"] == result

    g["outer_diameter_m"] = OD
    with pytest.raises(ValueError, match="outer_diameter_m"):
        soil_stiffness_for_case(case, soil="clay", soil_class="firm", drainage="undrained")


@pytest.mark.parametrize("key", ["kv_kn_m_m", "kl_kn_m_m"])
@pytest.mark.parametrize("bad", ["missing", None, float("nan"), float("inf"), 0, -1, True])
def test_both_stiffnesses_required_before_recording(key, bad):
    case = _case()
    result = soil_stiffness_for_case(case, soil="clay", soil_class="firm", drainage="undrained")
    if bad == "missing":
        del result[key]
    else:
        result[key] = bad
    with pytest.raises(ValueError, match=key):
        with_soil_stiffness(case, result)


@pytest.mark.parametrize("empty", [None, {}, {"kv_kn_m_m": 4393.591}])
def test_empty_or_partial_stiffness_stays_unestablished(empty):
    case = _case()
    original_gap = evaluate_case(case)["gaps"][0]
    case["soil"]["dynamic_stiffness"] = empty
    assert evaluate_case(case)["gaps"][0] == original_gap
