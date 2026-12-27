# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Tests for the DNV-RP-F103 bracelet anode design module (issue #2211).

The headline case is review Appendix A3, written from the Table A.1 row
for FBE (a = 0.010, b = 0.0003) rather than the a = 0.030 the review's
reviewer recalled.
"""

from __future__ import annotations

import math
from typing import Any

import numpy as np
import pytest

from digitalmodel.cathodic_protection.dnv_rp_f103 import (
    STEEL_RESISTIVITY,
    BraceletDesignInput,
    BraceletDesignResult,
    design_bracelet_cp,
    protected_length,
)
from digitalmodel.cathodic_protection.f103_tables import (
    Exposure,
    FieldJointCoating,
    LinepipeCoating,
    mean_current_density,
)

EDITION = "2010"


def _a3_input(**overrides: Any) -> BraceletDesignInput:
    base: dict[str, Any] = dict(
        outer_diameter_m=0.3239,
        wall_thickness_m=0.0127,
        length_m=10000.0,
        linepipe_coating=LinepipeCoating.FBE,
        exposure=Exposure.NON_BURIED,
        fluid_temperature_c=20.0,
        design_life_years=25.0,
        seawater_resistivity_ohm_m=0.30,
        bracelet_net_mass_kg=40.0,
        bracelet_length_m=0.30,
        bracelet_thickness_m=0.04,
    )
    base.update(overrides)
    return BraceletDesignInput(**base)


class TestReviewAppendixA3:
    """10 km x 12.75 in FBE flowline, non-buried, fluid <= 50 °C, 25 yr.

    A = pi * 0.3239 * 10 000 = 10 175.6 m2 (review: 10 176 m2).
    i_cm = 0.050 A/m2 (Table 5-1, non-buried, <= 50 °C).
    Table A.1 FBE: a = 0.010, b = 0.0003 -> f_cm = 0.010 + 0.0003 * 12.5
    = 0.01375; f_cf = 0.010 + 0.0003 * 25 = 0.0175.
    I_cm = 10 175.6 * 0.050 * 0.01375 = 6.9957 A (review: 6.996 A).
    I_cf = 10 175.6 * 0.050 * 0.0175 = 8.9037 A.
    M = 6.9957 * 25 * 8760 / (2000 * 0.80) = 957.54 kg (review: 957.7 kg
    from the rounded 6.996 A); 40 kg bracelets -> ceil(23.94) = 24 anodes.
    Bracelet 0.30 m long: final exposed area = inner face against the pipe
    (DNV-RP-B401 (2010) Clause 7.9.6), A_a = pi * 0.3239 * 0.30 = 0.30527 m2;
    R_a = 0.315 * 0.30 / sqrt(0.30527) = 0.17104 ohm; I_a = 0.25 / 0.17104
    = 1.4617 A; N_final = ceil(8.9037 / 1.4617) = 7. (The outer cylinder
    pi * (0.3239 + 0.08) * 0.30 = 0.38067 m2 gave 0.15316 ohm, 1.6322 A, 6.)
    N = max(24, 7) = 24, governing 'mass'; spacing 10 000 / 24 = 416.7 m.
    PL (Eq. 14, f_cf = 0.0175, rho_me = 2.0e-7, delta_E_me = 0.15 V):
    sqrt(0.15 * 0.0127 * 0.3112 / (2e-7 * 0.3239 * 0.0175 * 0.050))
    = sqrt(5.9283e-4 / 5.6683e-11) = sqrt(1.04588e7) = 3234.0 m;
    spacing 416.7 m <= 2 * 3234 m.
    """

    def test_appendix_a3_numbers(self):
        result = design_bracelet_cp(_a3_input(), edition=EDITION)
        assert isinstance(result, BraceletDesignResult)
        assert result.surface_area_m2 == pytest.approx(10175.6, abs=0.1)
        assert result.field_joint_area_m2 == 0.0
        assert result.mean_current_density_A_m2 == pytest.approx(0.050)
        assert result.f_cm_linepipe == pytest.approx(0.01375)
        assert result.f_cf_linepipe == pytest.approx(0.0175)
        assert result.mean_current_demand_A == pytest.approx(6.9957, abs=1e-3)
        assert result.final_current_demand_A == pytest.approx(8.9037, abs=1e-3)
        assert result.utilisation_factor == pytest.approx(0.80)
        assert result.anode_capacity_Ah_kg == pytest.approx(2000.0)
        assert result.driving_voltage_V == pytest.approx(0.25)
        assert result.total_net_mass_kg == pytest.approx(957.54, abs=0.05)
        assert result.number_of_anodes_mass == 24
        assert result.bracelet_exposed_area_m2 == pytest.approx(0.30527, abs=1e-5)
        assert result.anode_resistance_ohm == pytest.approx(0.17104, abs=1e-5)
        assert result.anode_current_output_A == pytest.approx(1.4617, abs=1e-4)
        assert result.number_of_anodes_final == 7
        assert result.number_of_anodes == 24
        assert result.governing_case == "mass"
        assert result.anode_spacing_m == pytest.approx(416.67, abs=0.01)
        assert result.protected_length_m == pytest.approx(3234.0, abs=0.5)
        assert result.spacing_ok
        assert result.current_output_ok

    def test_appendix_a3_hand_formulas(self):
        """The result equals the formulas evaluated explicitly in the test."""
        result = design_bracelet_cp(_a3_input(), edition=EDITION)
        area = math.pi * 0.3239 * 10000.0
        I_cm = area * 0.050 * (0.010 + 0.0003 * 12.5)
        M = I_cm * 25.0 * 8760.0 / (2000.0 * 0.80)
        assert result.mean_current_demand_A == pytest.approx(I_cm, rel=1e-12)
        assert result.total_net_mass_kg == pytest.approx(M, rel=1e-12)
        assert result.number_of_anodes_mass == math.ceil(M / 40.0)
        PL = math.sqrt(
            0.15 * 0.0127 * (0.3239 - 0.0127) / (2.0e-7 * 0.3239 * 0.0175 * 0.050)
        )
        assert result.protected_length_m == pytest.approx(PL, rel=1e-12)

    def test_citations_and_provenance(self):
        result = design_bracelet_cp(_a3_input(), edition=EDITION)
        assert result.citations == [
            "dnv-rp-f103 2010 Table 5-1",
            "dnv-rp-f103 2010 Table A.1",
            "dnv-rp-b401 2011 Table 10-8",
            "dnv-rp-b401 2011 Table 10-6",
            "dnv-rp-b401 2011 Table 10-6 with Sec. 5.4.1 (design protective potential)",
        ]
        assert result.edition_used == "2010"
        assert result.standard == "DNV-RP-F103 (October 2010)"
        assert result.provenance == "verified-2010-tables"

    def test_2019_edition_uses_its_own_tables(self):
        """A3 at 20 °C under 2019: i_cm 0.050 (Table 6-2, <=25), FBE a = 0.030,
        b = 0.0010 without concrete (Table A-1); more anodes than 2010."""
        r10 = design_bracelet_cp(_a3_input(), edition="2010")
        r19 = design_bracelet_cp(_a3_input(), edition="2019")
        assert r19.mean_current_density_A_m2 == r10.mean_current_density_A_m2 == 0.050
        assert r19.f_cm_linepipe == pytest.approx(0.030 + 0.0010 * 12.5)
        assert r19.number_of_anodes > r10.number_of_anodes
        assert r19.standard == "DNVGL-RP-F103 (September 2019, amended May 2021)"
        assert r19.provenance == "verified-2019-tables"
        assert r19.citations[0] == "dnv-rp-f103 2019-09 Table 6-2"

    def test_2016_edition_warns_and_uses_2019_tables(self):
        with pytest.warns(UserWarning, match="July 2016 print is not on file"):
            r16 = design_bracelet_cp(_a3_input(), edition="2016")
        assert r16.edition_used == "2019"
        assert r16.model_dump() == design_bracelet_cp(_a3_input(), edition="2019").model_dump()

    def test_missing_edition_warns_and_defaults_to_2019(self):
        with pytest.warns(UserWarning, match="defaulting to DNV-RP-F103 2019"):
            result = design_bracelet_cp(_a3_input())
        assert result.edition_used == "2019"
        assert result.model_dump() == design_bracelet_cp(_a3_input(), edition="2019").model_dump()


class TestFieldJoints:
    def test_bare_field_joints_raise_demand_and_shorten_protected_length(self):
        """2 % bare field joints (Table A.2 'None': a 0.30, b 0.03).

        f_cm,fjc = 0.30 + 0.03 * 12.5 = 0.675; f_cf,fjc = 1.0 (capped).
        I_cm = 0.98 A_lp i f_cm,lp + 0.02 A i 0.675 grows from 6.996 to
        10 175.6 * 0.05 * (0.98 * 0.01375 + 0.02 * 0.675) = 13.72 A.
        """
        result = design_bracelet_cp(
            _a3_input(field_joint_area_fraction=0.02), edition=EDITION
        )
        plain = design_bracelet_cp(_a3_input(), edition=EDITION)
        assert result.field_joint_area_m2 == pytest.approx(0.02 * plain.surface_area_m2)
        assert result.f_cm_field_joint == pytest.approx(0.675)
        assert result.f_cf_field_joint == 1.0
        expected = 10175.6186 * 0.05 * (0.98 * 0.01375 + 0.02 * 0.675)
        assert result.mean_current_demand_A == pytest.approx(expected, rel=1e-6)
        assert result.protected_length_m < plain.protected_length_m
        assert "dnv-rp-f103 2010 Table A.2" in result.citations
        assert "dnv-rp-f103 2010 Table A.2" not in plain.citations

    def test_joint_count_equals_area_fraction(self):
        """820 joints x 0.244 m on 10 km is the same 2 % as the fraction."""
        by_count = design_bracelet_cp(
            _a3_input(field_joint_count=820, field_joint_length_m=0.24390243902439),
            edition=EDITION,
        )
        by_fraction = design_bracelet_cp(
            _a3_input(field_joint_area_fraction=0.02), edition=EDITION
        )
        assert by_count.field_joint_area_m2 == pytest.approx(by_fraction.field_joint_area_m2, rel=1e-9)
        assert by_count.mean_current_demand_A == pytest.approx(by_fraction.mean_current_demand_A, rel=1e-9)

    def test_joint_count_requires_length(self):
        with pytest.raises(ValueError, match="field_joint_length_m"):
            _a3_input(field_joint_count=100)

    @pytest.mark.parametrize("count", [10, 11])
    def test_joints_must_leave_some_linepipe(self, count):
        with pytest.raises(ValueError, match="total field-joint length"):
            _a3_input(length_m=100.0, field_joint_count=count, field_joint_length_m=10.0)

    def test_decimal_joint_lengths_fill_pipeline(self):
        with pytest.raises(ValueError, match="total field-joint length"):
            _a3_input(length_m=29.0, field_joint_count=100, field_joint_length_m=0.29)

    def test_decimal_joint_lengths_leave_linepipe(self):
        inp = _a3_input(
            length_m=math.nextafter(29.0, math.inf), field_joint_count=100, field_joint_length_m=0.29
        )
        assert design_bracelet_cp(inp, edition=EDITION).linepipe_area_m2 > 0.0

    def test_design_rechecks_joint_length_after_mutation(self):
        inp = _a3_input(length_m=100.0, field_joint_count=9, field_joint_length_m=10.0)
        inp.field_joint_count = 10
        with pytest.raises(ValueError, match="total field-joint length"):
            design_bracelet_cp(inp, edition=EDITION)

    def test_fraction_and_count_exclusive(self):
        with pytest.raises(ValueError, match="not both"):
            _a3_input(field_joint_area_fraction=0.02, field_joint_count=10, field_joint_length_m=0.3)

    def test_coated_field_joints(self):
        result = design_bracelet_cp(
            _a3_input(
                field_joint_coating=FieldJointCoating.FJC_3A_FBE,
                field_joint_area_fraction=0.02,
            ),
            edition=EDITION,
        )
        # 3A FBE: a 0.03, b 0.003 -> f_cm 0.0675, f_cf 0.105
        assert result.f_cm_field_joint == pytest.approx(0.0675)
        assert result.f_cf_field_joint == pytest.approx(0.105)


class TestBuriedAndGeometry:
    def test_buried_uses_sediment_capacity_and_lower_density(self):
        """Buried <= 50 °C: i_cm 0.020 A/m2; Al in sediments 1500 Ah/kg."""
        result = design_bracelet_cp(_a3_input(exposure=Exposure.BURIED), edition=EDITION)
        assert result.mean_current_density_A_m2 == pytest.approx(0.020)
        assert result.anode_capacity_Ah_kg == pytest.approx(1500.0)
        # Al in sediments: E_a = -0.95 V -> driving voltage -0.80 - (-0.95) = 0.15 V
        assert result.driving_voltage_V == pytest.approx(0.15)

    def test_explicit_exposed_area_overrides_thickness(self):
        result = design_bracelet_cp(
            _a3_input(bracelet_exposed_area_m2=0.5, bracelet_thickness_m=None),
            edition=EDITION,
        )
        assert result.bracelet_exposed_area_m2 == 0.5
        assert result.anode_resistance_ohm == pytest.approx(0.315 * 0.30 / math.sqrt(0.5))

    def test_final_exposed_area_is_inner_face_b401_7_9_6(self):
        """B401 (2010) Cl. 7.9.6: final area = initial area facing the pipe, pi D L.

        Article case (D 0.3239 m, t 0.04 m, L 0.2 m, rho 0.30 ohm-m, 0.25 V):
        A 0.20351 m2 (outer cylinder gave 0.25378), R 0.20948 ohm (0.18759),
        I_a 1.1934 A (1.3327). Thickness does not change the area.
        """
        inp = _a3_input(bracelet_length_m=0.2)
        result = design_bracelet_cp(inp, edition="2019")
        assert inp.bracelet_area_m2 == pytest.approx(math.pi * 0.3239 * 0.2, rel=1e-12)
        assert result.bracelet_exposed_area_m2 == pytest.approx(0.20351, abs=1e-5)
        assert result.anode_resistance_ohm == pytest.approx(0.20948, abs=1e-5)
        assert result.driving_voltage_V == pytest.approx(0.25)
        assert result.anode_current_output_A == pytest.approx(1.1934, abs=1e-4)
        thick = _a3_input(bracelet_length_m=0.2, bracelet_thickness_m=0.08)
        assert thick.bracelet_area_m2 == inp.bracelet_area_m2

    def test_bracelet_area_required(self):
        with pytest.raises(ValueError, match="bracelet"):
            _a3_input(bracelet_thickness_m=None)

    def test_wall_thickness_must_fit(self):
        with pytest.raises(ValueError, match="wall_thickness_m"):
            _a3_input(wall_thickness_m=0.2)

    def test_final_case_can_govern(self):
        """400 kg bracelets with a 0.005 m2 exposed face: N_mass = ceil(957.5 / 400)
        = 3; R = 0.315 * 0.30 / sqrt(0.005) = 1.336 ohm, I_a = 0.25 / 1.336 =
        0.187 A, N_final = ceil(8.904 / 0.187) = 48 > 3, so 'final' governs."""
        result = design_bracelet_cp(
            _a3_input(bracelet_net_mass_kg=400.0, bracelet_exposed_area_m2=0.005, bracelet_thickness_m=None),
            edition=EDITION,
        )
        assert result.number_of_anodes_mass == 3
        assert result.number_of_anodes_final == 48
        assert result.number_of_anodes == 48
        assert result.governing_case == "final"
        assert result.current_output_ok


class TestProtectedLength:
    """Eq. 14 against the calc-008 attenuation table (moved from the B401 doc-verified file, #2213).

    Source: ``docs/domains/cathodic_protection/examples/calc-008-dnv-b401-2005-slhr-deepwater.md``,
    "Attenuation Analysis (DNV-RP-F103 §5.6.7)": rho_me = 2.0e-7 ohm-m,
    delta_E_me = 0.15 V, insulating line-pipe coating f_cf = 0.0042.
    """

    def test_doc_verified_12in_riser(self):
        """12 in production upper pipe: D 0.329, WT 0.022, i_cm 0.250.

        PL = sqrt(0.15 * 0.022 * 0.307 / (2e-7 * 0.329 * 0.0042 * 0.250))
           = sqrt(1.0131e-3 / 6.9090e-11) = 3829.3 m (calc-008: 3829 m).
        """
        PL = protected_length(0.15, 0.022, 0.329, STEEL_RESISTIVITY, 0.0042, 0.250, edition=EDITION)
        assert PL == pytest.approx(3829.3, abs=0.5)

    def test_doc_verified_8in_gas_lift_riser(self):
        """8 in gas-lift upper pipe: D 0.219, WT 0.0239, i_cm 0.235 (MDT 65 °C).

        PL = sqrt(0.15 * 0.0239 * 0.1951 / (2e-7 * 0.219 * 0.0042 * 0.235))
           = sqrt(6.9944e-4 / 4.3222e-11) = 4022.3 m (calc-008: 4022 m).
        """
        PL = protected_length(0.15, 0.0239, 0.219, STEEL_RESISTIVITY, 0.0042, 0.235, edition=EDITION)
        assert PL == pytest.approx(4022.3, abs=0.5)

    def test_b401_wrapper_is_the_same_function(self):
        from digitalmodel.cathodic_protection.dnv_rp_b401 import (
            protected_length as b401_protected_length,
        )

        direct = protected_length(0.15, 0.022, 0.329, 2.0e-7, 0.0042, 0.250, edition="2010")
        via_b401 = b401_protected_length(0.15, 0.022, 0.329, 2.0e-7, 0.0042, 0.250, edition="2010")
        assert via_b401 == pytest.approx(direct, rel=1e-12)
        assert b401_protected_length(
            0.15, 0.022, 0.329, 2.0e-7, 0.0042, 0.250, edition="2021"
        ) == pytest.approx(direct, rel=1e-12)

    def test_validation(self):
        with pytest.raises(ValueError, match="WT must be less than D"):
            protected_length(0.15, 0.4, 0.329, 2.0e-7, 0.0042, 0.250, edition=EDITION)
        with pytest.raises(ValueError, match="f_cf"):
            protected_length(0.15, 0.022, 0.329, 2.0e-7, 0.0, 0.250, edition=EDITION)

    def test_package_exports(self):
        import digitalmodel.cathodic_protection as cp

        assert cp.f103_protected_length is protected_length
        assert cp.f103_design_bracelet_cp is design_bracelet_cp
        assert cp.F103BraceletDesignInput is BraceletDesignInput


class TestMcpWorkedCaseAndInputContract:
    """Appendix A3 case for the MCP port, and the input limits (#5052)."""

    def test_a3_case_2019_edition(self):
        """A3 under the 2019 edition: i_cm 0.050, FBE a = 0.030, b = 0.0010.

        f_cm = 0.030 + 0.0010 * 12.5 = 0.0425; f_cf = 0.030 + 0.0010 * 25 = 0.055.
        I_cm = 10 175.6 * 0.050 * 0.0425 = 21.623 A; I_cf = 27.983 A.
        M = 21.623 * 25 * 8760 / (2000 * 0.80) = 2959.7 kg -> ceil(73.99) = 74.
        N_final = ceil(27.983 / 1.4617) = 20; mass governs; 10 000 / 74 = 135.14 m.
        PL = 3234.0 * sqrt(0.0175 / 0.055) = 1824.2 m.
        """
        result = design_bracelet_cp(_a3_input(), edition="2019")
        assert result.mean_current_demand_A == pytest.approx(21.623, abs=1e-3)
        assert result.final_current_demand_A == pytest.approx(27.983, abs=1e-3)
        assert result.total_net_mass_kg == pytest.approx(2959.67, abs=0.01)
        assert result.number_of_anodes_mass == result.number_of_anodes == 74
        assert result.number_of_anodes_final == 20
        assert result.governing_case == "mass"
        assert result.anode_spacing_m == pytest.approx(135.14, abs=0.01)
        assert result.protected_length_m == pytest.approx(1824.2, abs=0.1)
        assert result.spacing_ok
        assert result.current_output_ok

    @pytest.mark.parametrize(
        "name",
        [
            "outer_diameter_m",
            "wall_thickness_m",
            "length_m",
            "design_life_years",
            "seawater_resistivity_ohm_m",
            "steel_resistivity_ohm_m",
            "bracelet_net_mass_kg",
            "bracelet_length_m",
            "bracelet_thickness_m",
            "bracelet_exposed_area_m2",
            "delta_E_me_V",
        ],
    )
    @pytest.mark.parametrize("value", [math.nan, math.inf, 0.0, -1.0])
    def test_positive_inputs_are_named(self, name, value):
        with pytest.raises(ValueError, match=name):
            _a3_input(**{name: value})

    @pytest.mark.parametrize("name", ["fluid_temperature_c", "anode_surface_temperature_c"])
    @pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf, -300.0])
    def test_temperatures_are_named(self, name, value):
        with pytest.raises(ValueError, match=name):
            _a3_input(**{name: value})

    @pytest.mark.parametrize("edition", ["2010", "2019"])
    def test_anode_temperature_outside_the_table_is_named(self, edition):
        with pytest.raises(ValueError, match="anode_surface_temperature_c=85"):
            design_bracelet_cp(_a3_input(anode_surface_temperature_c=85.0), edition=edition)

    @pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf])
    def test_table_lookup_rejects_nonfinite_fluid_temperature(self, value):
        """A NaN used to fall through to the open-ended > 120 °C column."""
        with pytest.raises(ValueError, match="fluid_temp_c"):
            mean_current_density(Exposure.NON_BURIED, value, EDITION)

    def test_changed_field_is_checked_again(self):
        inp = _a3_input()
        inp.fluid_temperature_c = math.nan
        with pytest.raises(ValueError, match="fluid_temperature_c"):
            design_bracelet_cp(inp, edition=EDITION)

    def test_joint_length_alone_is_rejected(self):
        """It used to be ignored, so the joints were designed as coated linepipe."""
        with pytest.raises(ValueError, match="field_joint_length_m"):
            _a3_input(field_joint_length_m=0.3)

    def test_bracelet_longer_than_pipeline_is_rejected(self):
        with pytest.raises(ValueError, match="bracelet_length_m must not exceed length_m"):
            _a3_input(length_m=0.2)

    def test_anodes_that_do_not_fit_are_rejected(self):
        """rho = 1e5 ohm-m: R = 0.315e5 / sqrt(0.30527) = 57 013 ohm, I_a = 4.385e-6 A,
        so about 2.03 million anodes, 0.005 m apart, for 0.30 m bracelets."""
        inp = _a3_input(seawater_resistivity_ohm_m=1.0e5)
        with pytest.raises(ValueError, match="do not fit on length_m"):
            design_bracelet_cp(inp, edition=EDITION)


# ---------------------------------------------------------------------------
# PR #6324 review round 2: CP doc text matches what the code returns
# ---------------------------------------------------------------------------

from pathlib import Path  # noqa: E402

_CP_DOCS = Path(__file__).resolve().parents[2] / "docs" / "domains" / "cathodic_protection"
_EX01 = _CP_DOCS / "examples" / "example-01-pipeline-dnv-f103-2010.md"


def _mean_factor_25yr(coating, edition, cwc):
    """f_cm = a + b x t/2 at t = 25 years."""
    from digitalmodel.cathodic_protection.f103_tables import linepipe_coating_constants

    a, b = linepipe_coating_constants(coating, edition, concrete_weight_coating=cwc)
    return float(a.value) + float(b.value) * 12.5


class TestExample01EditionNote:
    def test_fbe_2019_slope_depends_on_concrete_and_doc_gives_both(self):
        from digitalmodel.cathodic_protection.f103_tables import LinepipeCoating

        no_cwc = _mean_factor_25yr(LinepipeCoating.FBE, "2019", False)
        cwc = _mean_factor_25yr(LinepipeCoating.FBE, "2019", True)
        # 0.03 + 12.5 x 0.001 = 0.0425; 0.03 + 12.5 x 0.0003 = 0.03375
        assert no_cwc == pytest.approx(0.04250)
        assert cwc == pytest.approx(0.03375)
        assert no_cwc / cwc - 1.0 == pytest.approx(0.259, abs=5e-4)
        text = " ".join(_EX01.read_text(encoding="utf-8").split())
        assert "(0.030, 0.001) without concrete weight coating" in text
        assert "(0.030, 0.0003) with it" in text
        assert "0.04250 and 0.03375" in text
        assert "25.9 % more mean current" in text

    def test_polychloroprene_differs_between_editions_and_doc_says_so(self):
        from digitalmodel.cathodic_protection.f103_tables import (
            LinepipeCoating,
            linepipe_coating_constants,
        )

        a10, b10 = linepipe_coating_constants(LinepipeCoating.POLYCHLOROPRENE, "2010")
        a19, b19 = linepipe_coating_constants(LinepipeCoating.POLYCHLOROPRENE, "2019")
        assert (float(a10.value), float(b10.value)) == pytest.approx((0.001, 0.0001))
        assert (float(a19.value), float(b19.value)) == pytest.approx((0.010, 0.001))
        text = " ".join(_EX01.read_text(encoding="utf-8").split())
        assert "Polychloroprene: 2010 (0.001, 0.0001); 2019 (0.010, 0.001)" in text

    def test_three_layer_constants_are_the_only_unchanged_rows_claimed(self):
        from digitalmodel.cathodic_protection.f103_tables import (
            LinepipeCoating,
            linepipe_coating_constants,
        )

        for coating in (LinepipeCoating.THREE_LAYER_FBE_PE, LinepipeCoating.THREE_LAYER_FBE_PP):
            for cwc in (False, True, np.bool_(False)):
                old = linepipe_coating_constants(coating, "2010", concrete_weight_coating=cwc)
                new = linepipe_coating_constants(coating, "2019", concrete_weight_coating=cwc)
                assert [float(v.value) for v in old] == pytest.approx([float(v.value) for v in new])
        text = " ".join(_EX01.read_text(encoding="utf-8").split())
        assert "the FBE constants differ (a = 0.03, b = 0.001) and" not in text

    def test_main_example_charge_uses_unrounded_mean_current(self):
        area = math.pi * 0.3239 * 10000.0
        i_cm = area * 0.001375 * 0.060
        q = i_cm * 25 * 8760
        assert round(q) == 183_848
        assert round(0.839 * 25 * 8760) == 183_741  # the rounded current is not the basis
        text = _EX01.read_text(encoding="utf-8")
        assert "183,847" not in text
        assert text.count("183,848") == 3


class TestPipelineIndexHolidayVoltage:
    def test_helper_sources_match_index_row(self):
        from digitalmodel.cathodic_protection.pipeline_cp import holiday_detection_voltage

        # SP0490 section 5: 525 x sqrt(0.4 / 0.0254) = 2,083.4 V
        assert holiday_detection_voltage(0.4, "FBE") == pytest.approx(2083.4, abs=0.05)
        assert holiday_detection_voltage(np.float64(0.4), "FBE") == pytest.approx(2083.4, abs=0.05)
        # F106 Annex 1: min(10 kV/mm x 3 mm, 25 kV) = 25,000 V
        assert holiday_detection_voltage(3.0, "3LPE") == pytest.approx(25_000.0)
        assert holiday_detection_voltage(np.int32(3), "3LPE") == pytest.approx(25_000.0)
        row = next(
            line
            for line in (_CP_DOCS / "_index.md").read_text(encoding="utf-8").splitlines()
            if line.startswith("| `pipeline_cp.py`")
        )
        cp_part, _, voltage_part = row.partition("holiday-detection voltage helper")
        assert "SP0169" in cp_part and "15589-1" in cp_part
        assert "SP0490" in voltage_part and "dnv_rp_f106.py" in voltage_part
        assert "SP0169" not in voltage_part
