"""Concrete stiffness factor CSF, DNV-RP-F105 (February 2006) Sec. 6.2.5 and 6.2.7 (#7298)."""
import math

import pytest

from digitalmodel.subsea.pipeline.free_span.concrete_stiffening import (
    KC_BY_CORROSION_COATING,
    concrete_stiffness_factor,
    concrete_young_modulus_pa,
)
from digitalmodel.subsea.pipeline.free_span.span_cases import (
    concrete_stiffness_for_case,
    expand_cases,
)

# Caller inputs for the arithmetic check (generic, assumed), not catalogue values.
OD, WT, E_STEEL = 0.3239, 0.0159, 207e9
FCN_PA = 45e6
FBE = {"name": "fbe", "thickness_m": 0.0005, "density_kgm3": 1440.0}
CWC = {"name": "concrete", "thickness_m": 0.05, "density_kgm3": 3040.0}


def test_kc_values_are_the_sec_6_2_5_constants():
    assert KC_BY_CORROSION_COATING["asphalt"]["value"] == 0.33
    assert KC_BY_CORROSION_COATING["pp_pe"]["value"] == 0.25
    assert "Sec. 6.2.5" in KC_BY_CORROSION_COATING["asphalt"]["source"]


def test_concrete_modulus_sec_6_2_7():
    # Econc = 10000 fcn^0.3, both in N/mm2: fcn = 45 N/mm2 gives 31 330.242 N/mm2.
    assert concrete_young_modulus_pa(FCN_PA) == pytest.approx(31330.242337e6, rel=1e-9)


def test_csf_by_hand():
    result = concrete_stiffness_factor(
        steel_od_m=OD, steel_wt_m=WT, steel_e_modulus_pa=E_STEEL,
        concrete_inner_diameter_m=0.3249, concrete_thickness_m=0.05,
        concrete_strength_pa=FCN_PA, corrosion_coating="asphalt")
    ei_steel = E_STEEL * math.pi / 64 * (OD**4 - (OD - 2 * WT) ** 4)
    ei_conc = 31330.242337266653e6 * math.pi / 64 * (0.4249**4 - 0.3249**4)
    assert result["ei_steel_nm2"] == pytest.approx(ei_steel, rel=1e-12)
    assert result["ei_concrete_nm2"] == pytest.approx(ei_conc, rel=1e-9)
    assert result["csf"] == pytest.approx(0.33 * (ei_conc / ei_steel) ** 0.75, rel=1e-9)
    assert result["csf"] == pytest.approx(0.297602, abs=1e-6)
    assert result["kc"] == 0.33
    assert result["within_validity"] is None


def test_pp_pe_kc_and_explicit_kc():
    common = dict(steel_od_m=OD, steel_wt_m=WT, steel_e_modulus_pa=E_STEEL,
                  concrete_inner_diameter_m=0.3249, concrete_thickness_m=0.05,
                  concrete_strength_pa=FCN_PA)
    pp = concrete_stiffness_factor(**common, corrosion_coating="pp_pe")
    assert pp["csf"] == pytest.approx(0.225456, abs=1e-6)
    with pytest.raises(ValueError, match="corrosion_coating"):
        concrete_stiffness_factor(**common, corrosion_coating="fbe")


def test_thick_concrete_is_outside_validity():
    result = concrete_stiffness_factor(
        steel_od_m=OD, steel_wt_m=WT, steel_e_modulus_pa=E_STEEL,
        concrete_inner_diameter_m=0.3249, concrete_thickness_m=0.16,
        concrete_strength_pa=FCN_PA, corrosion_coating="asphalt")
    assert result["within_validity"] is False
    assert any("150 mm" in w for w in result["warnings"])


def test_joint_lengths_checked_when_given():
    common = dict(steel_od_m=OD, steel_wt_m=WT, steel_e_modulus_pa=E_STEEL,
                  concrete_inner_diameter_m=0.3249, concrete_thickness_m=0.05,
                  concrete_strength_pa=FCN_PA, corrosion_coating="asphalt")
    unchecked = concrete_stiffness_factor(**common)
    assert any("not checked" in w for w in unchecked["warnings"])
    for joint in ({"pipe_joint_length_m": 12.2}, {"field_joint_length_m": 0.7}):
        assert concrete_stiffness_factor(**common, **joint)["within_validity"] is None
    assert concrete_stiffness_factor(**common, pipe_joint_length_m=12)["within_validity"] is False
    ok = concrete_stiffness_factor(**common, pipe_joint_length_m=12.2,
                                   field_joint_length_m=0.7)
    assert ok["within_validity"] is True
    assert not any("not checked" in w for w in ok["warnings"])
    short = concrete_stiffness_factor(**common, pipe_joint_length_m=12.0,
                                      field_joint_length_m=0.7)
    assert short["within_validity"] is False
    long_fj = concrete_stiffness_factor(**common, pipe_joint_length_m=12.2,
                                        field_joint_length_m=1.2)
    assert long_fj["within_validity"] is False


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf])
def test_rejects_bad_strength(bad):
    with pytest.raises(ValueError):
        concrete_young_modulus_pa(bad)


def test_rejects_boolean_strength():
    # digitalmodel.common.validate refuses a non-real type with TypeError (#7793 follow-up).
    with pytest.raises(TypeError):
        concrete_young_modulus_pa(True)


def test_case_helper_uses_the_ring_below_the_concrete():
    case = expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT, "coatings": [FBE, CWC]}],
                        span_lengths_m=[20.0], gaps_m=[0.5], current_velocities_ms=[0.3])[0]
    result = concrete_stiffness_for_case(case, layer="concrete", concrete_strength_pa=FCN_PA,
                                         corrosion_coating="asphalt")
    assert result["concrete_inner_diameter_m"] == pytest.approx(0.3249, rel=1e-12)
    assert result["csf"] == pytest.approx(0.297602, abs=1e-6)
    with pytest.raises(ValueError, match="no coating layer"):
        concrete_stiffness_for_case(case, layer="cwc", concrete_strength_pa=FCN_PA,
                                    corrosion_coating="asphalt")


def test_ambiguous_concrete_layer_is_refused():
    ring = dict(CWC, thickness_m=0.025)
    case = expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT, "coatings": [FBE, ring, ring]}],
                        span_lengths_m=[20.0], gaps_m=[0.5], current_velocities_ms=[0.3])[0]
    with pytest.raises(ValueError, match="multiple.*concrete"):
        concrete_stiffness_for_case(case, layer="concrete", concrete_strength_pa=FCN_PA,
                                    corrosion_coating="asphalt")
