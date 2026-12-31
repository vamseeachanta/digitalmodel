"""Tests for the shared CP formula kernel (issue #2211).

Hand calculations use the kernel formulas. DNV equation numbers are assumed
pending edition checks (CP module report, finding F5).
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.cathodic_protection import _kernels as k
from digitalmodel import cathodic_protection as cp


def test_pipeline_attenuation_kernels_match_f103_equations() -> None:
    # F103:2019 Eq. (12): A=pi*d*(D-d)=pi*0.025*(0.5-0.025).
    assert k.pipeline_steel_area(0.5, 0.025) == pytest.approx(0.0373064127614)
    # R'=rho/A=2e-7/0.0373064127614 ohm/m.
    resistance = k.longitudinal_resistance_per_m(2.0e-7, 0.5, 0.025)
    assert resistance == pytest.approx(5.36100860941e-6)
    # Eq. (15): q=pi*0.5*0.036*0.06=0.00339292006588 A/m;
    # dE=R'*q*100^2=0.000181894736842 V.
    assert k.conservative_metallic_drop(
        resistance, 0.00339292006588, 100.0
    ) == pytest.approx(0.000181894736842)


def test_parallel_bank_and_f103_eq20_root() -> None:
    # Ten identical 0.2-ohm branches: 1/R=sum(1/0.2)=50, hence R=0.02 ohm.
    assert k.parallel_resistance([0.2] * 10) == pytest.approx(0.02)
    # Eq. (20): A=R'q, B=2*0.1*q, C=-0.25; root=364.8461285 m.
    assert k.positive_quadratic_root(
        5.36100860941e-6 * 0.00339292006588,
        2.0 * 0.1 * 0.00339292006588,
        -0.25,
    ) == pytest.approx(364.846128533)


def test_pipeline_bank_kernels_are_public_package_aliases() -> None:
    assert cp.kernel_pipeline_steel_area is k.pipeline_steel_area
    assert cp.kernel_longitudinal_resistance_per_m is k.longitudinal_resistance_per_m
    assert cp.kernel_parallel_resistance is k.parallel_resistance
    assert cp.kernel_conservative_metallic_drop is k.conservative_metallic_drop
    assert cp.kernel_positive_quadratic_root is k.positive_quadratic_root


class TestDemandMassBreakdown:
    def test_current_demand_eq_1(self):
        """I_c = 1021 * 0.220 * 0.11 = 24.71 A."""
        assert k.current_demand(1021.0, 0.220, 0.11) == pytest.approx(24.7082, abs=1e-4)

    def test_current_demand_zero_breakdown_is_zero(self):
        assert k.current_demand(1000.0, 0.2, 0.0) == 0.0

    @pytest.mark.parametrize(
        "kwargs, name",
        [
            ({"area_m2": -1.0, "current_density_A_m2": 0.1, "breakdown_factor": 0.5}, "area_m2"),
            ({"area_m2": 1.0, "current_density_A_m2": -0.1, "breakdown_factor": 0.5}, "current_density_A_m2"),
            ({"area_m2": 1.0, "current_density_A_m2": 0.1, "breakdown_factor": 1.5}, "breakdown_factor"),
            ({"area_m2": 1.0, "current_density_A_m2": float("nan"), "breakdown_factor": 0.5}, "current_density_A_m2"),
        ],
    )
    def test_current_demand_rejects_bad_inputs_naming_parameter(self, kwargs, name):
        with pytest.raises(ValueError, match=name):
            k.current_demand(**kwargs)

    def test_anode_mass_eq_2(self):
        """M = 800 * 25 * 8760 / (2000 * 0.90) = 97 333.3 kg (review A2)."""
        assert k.anode_mass(800.0, 25.0, 2000.0, 0.90) == pytest.approx(97333.333, abs=0.01)

    @pytest.mark.parametrize(
        "args, name",
        [
            ((10.0, 0.0, 2000.0, 0.9), "life_years"),
            ((10.0, 25.0, 0.0, 0.9), "capacity_Ah_kg"),
            ((10.0, 25.0, 2000.0, 0.0), "utilisation"),
            ((10.0, 25.0, 2000.0, 1.2), "utilisation"),
            ((-1.0, 25.0, 2000.0, 0.9), "I_mean_A"),
        ],
    )
    def test_anode_mass_rejects_bad_inputs(self, args, name):
        with pytest.raises(ValueError, match=name):
            k.anode_mass(*args)

    def test_mass_consumed_is_faraday_without_utilisation(self):
        """1 A for 1 yr at 2000 Ah/kg dissolves 4.38 kg."""
        assert k.mass_consumed(1.0, 1.0, 2000.0) == pytest.approx(4.38)

    def test_coating_breakdown_mean_and_final(self):
        """FBE Table A.1 (a = 0.010, b = 0.0003), 25 yr: f_cm 0.01375, f_cf 0.0175."""
        assert k.coating_breakdown_linear(0.010, 0.0003, 12.5) == pytest.approx(0.01375)
        assert k.coating_breakdown_mean(0.010, 0.0003, 25.0) == pytest.approx(0.01375)
        assert k.coating_breakdown_final(0.010, 0.0003, 25.0) == pytest.approx(0.0175)

    def test_coating_breakdown_clamped_at_one(self):
        assert k.coating_breakdown_final(0.30, 0.03, 40.0) == 1.0
        assert k.coating_breakdown_mean(0.30, 0.03, 60.0) == 1.0

    def test_coating_breakdown_rejects_negative(self):
        with pytest.raises(ValueError, match="t_years"):
            k.coating_breakdown_linear(0.01, 0.003, -1.0)


class TestOutputAndCounts:
    def test_anode_current_output(self):
        assert k.anode_current_output(0.25, 0.0790) == pytest.approx(3.1646, abs=1e-4)

    def test_anode_current_output_rejects_zero_resistance(self):
        with pytest.raises(ValueError, match="R_a"):
            k.anode_current_output(0.25, 0.0)

    def test_anode_count_ceiling_and_even(self):
        assert k.anode_count(1030.0, 119.0) == 9
        assert k.anode_count(1030.0, 119.0, round_to_even=True) == 10
        assert k.anode_count(0.0, 119.0) == 0

    def test_anode_count_zero_unit_mass_raises_value_error(self):
        with pytest.raises(ValueError, match="anode_net_mass_kg"):
            k.anode_count(100.0, 0.0)

    def test_anodes_for_current(self):
        assert k.anodes_for_current(1600.0, 3.1648) == 506
        with pytest.raises(ValueError, match="anode_output_A"):
            k.anodes_for_current(1.0, 0.0)

    def test_exact_multiple_is_not_rounded_up_by_float_noise(self):
        # #7101: 2.1 / 0.7 is 3.0000000000000004 in binary floating point;
        # 2.1 A of demand at 0.7 A per anode needs exactly 3 anodes, not 4.
        assert k.anodes_for_current(2.1, 0.7) == 3
        # 4.2 kg at 0.6 kg net per anode needs exactly 7 anodes, not 8.
        assert k.anode_count(4.2, 0.6) == 7
        assert k.anode_count(4.2, 0.6, round_to_even=True) == 8
        # A real excess of one part in a million still adds an anode.
        assert k.anodes_for_current(2.1 * (1 + 1e-6), 0.7) == 4


class TestTable107Resistance:
    def test_long_slender_standoff_review_a2(self):
        """rho 0.30, L 2.0, r 0.1076: 0.30/(4 pi) (ln(74.35) - 1) = 0.0790 ohm."""
        r = k.equivalent_radius_from_mass(200.0, 2.0, 2750.0)
        assert r == pytest.approx(0.10759, abs=1e-5)
        assert k.long_slender_standoff(0.30, 2.0, r) == pytest.approx(0.0790, abs=1e-4)

    def test_long_slender_requires_l_ge_4r(self):
        with pytest.raises(ValueError, match="L >= 4 r"):
            k.long_slender_standoff(0.30, 0.30, 0.10)

    def test_short_slender_standoff_formula(self):
        """L = 0.30, r = 0.10 (L < 4r), rho = 0.30.

        r/(2L) = 1/6; sqrt(1 + 1/36) = 1.013794;
        ln((6)(2.013794)) = ln(12.08276) = 2.491754;
        bracket = 2.491754 + 0.166667 - 1.013794 = 1.644627;
        R = 0.30 / (2 pi 0.30) * 1.644627 = 0.159155 * 1.644627 = 0.26175 ohm.
        """
        assert k.short_slender_standoff(0.30, 0.30, 0.10) == pytest.approx(0.26175, abs=1e-5)

    def test_short_slender_requires_l_lt_4r(self):
        with pytest.raises(ValueError, match="L < 4 r"):
            k.short_slender_standoff(0.30, 2.0, 0.10)

    def test_slender_dispatch_matches_forms(self):
        assert k.slender_standoff(0.30, 2.0, 0.10) == k.long_slender_standoff(0.30, 2.0, 0.10)
        assert k.slender_standoff(0.30, 0.30, 0.10) == k.short_slender_standoff(0.30, 0.30, 0.10)
        # Exactly L = 4r belongs to the long form.
        assert k.slender_standoff(0.30, 0.40, 0.10) == k.long_slender_standoff(0.30, 0.40, 0.10)

    def test_short_and_long_forms_are_close_at_the_boundary(self):
        """At L = 4r the two Table 10-7 forms differ by about 7 % (0.2116 vs 0.2260 ohm)."""
        r = 0.10
        long_form = k.long_slender_standoff(0.30, 4.0 * r, r)
        short_form = k.short_slender_standoff(0.30, 4.0 * r * 0.999999, r)
        assert long_form == pytest.approx(0.21159, abs=1e-4)
        assert short_form == pytest.approx(0.22604, abs=1e-4)
        assert short_form == pytest.approx(long_form, rel=0.10)

    def test_long_flush(self):
        """rho/(2S): L 1.0, W 0.16, t 0.05 -> S 0.58, R = 0.30/1.16 = 0.25862."""
        assert k.long_flush(0.30, 1.0, 0.16, 0.05) == pytest.approx(0.258621, abs=1e-6)

    def test_long_flush_validity(self):
        with pytest.raises(ValueError, match="length >= 4 width"):
            k.long_flush(0.30, 0.5, 0.16, 0.05)
        with pytest.raises(ValueError, match="thickness"):
            k.long_flush(0.30, 1.0, 0.16, 0.30)

    def test_short_flush_or_bracelet(self):
        """0.315 * 0.30 / sqrt(0.38067) = 0.15316 ohm (review A3 bracelet)."""
        assert k.short_flush_or_bracelet(0.30, 0.38067) == pytest.approx(0.15316, abs=1e-5)
        with pytest.raises(ValueError, match="exposed_area_m2"):
            k.short_flush_or_bracelet(0.30, 0.0)

    def test_resistance_scales_with_resistivity(self):
        for fn, args in (
            (k.long_slender_standoff, (2.0, 0.1)),
            (k.short_slender_standoff, (0.3, 0.1)),
            (k.long_flush, (1.0, 0.16, 0.05)),
            (k.short_flush_or_bracelet, (0.4,)),
        ):
            assert fn(0.60, *args) == pytest.approx(2.0 * fn(0.30, *args), rel=1e-12)

    def test_equivalent_radius_from_periphery(self):
        """Table 10-7 note 2: r = c / (2 pi); a 0.5 m periphery gives 0.07958 m."""
        assert k.equivalent_radius_from_periphery(0.5) == pytest.approx(0.5 / (2 * math.pi))
        with pytest.raises(ValueError, match="periphery_m"):
            k.equivalent_radius_from_periphery(0.0)

    def test_equivalent_radius_from_mass_rejects_zero_length(self):
        with pytest.raises(ValueError, match="L"):
            k.equivalent_radius_from_mass(200.0, 0.0)


class TestProximityFactor:
    @pytest.mark.parametrize("distance, factor", [(0.30, 1.0), (1.0, 1.0), (0.15, 1.3), (0.25, 1.3)])
    def test_table_10_7_note_1(self, distance, factor):
        assert k.resistance_proximity_factor(distance) == factor

    def test_below_150_mm_raises(self):
        with pytest.raises(ValueError, match="0.15 m"):
            k.resistance_proximity_factor(0.10)
        with pytest.raises(ValueError, match="distance_m"):
            k.resistance_proximity_factor(-0.1)


# Whole-number ratios at floating-point boundaries (lookup PR review, round 2).
def test_counts_do_not_add_an_anode_for_rounding():
    from digitalmodel.cathodic_protection import _kernels as k

    # 10000 m2 x 0.07 A/m2 = 700 A; 700 x 30 x 8760 / (2000 x 0.9) = 102,200 kg = 511 x 200 kg.
    from digitalmodel.cathodic_protection.anode_sizing import (
        calculate_anode_mass, calculate_current_demand)

    i = calculate_current_demand(10000.0, 1.0, 70.0)
    m = calculate_anode_mass(i, 30.0, 0.9, 2000.0)
    assert m / 200.0 == 511.00000000000006  # binary arithmetic, as the sizing module computes it
    assert k.anode_count(m, 200.0) == 511
    assert 100 * 0.14 == 14.000000000000002
    assert k.anodes_for_current(100 * 0.14, 1.0) == 14
    assert k.anode_count(102200.0, 200.0) == 511 and k.anodes_for_current(14.0, 1.0) == 14
    assert k.anode_count(0.0, 200.0) == 0


def test_counts_round_up_a_ratio_genuinely_above():
    from digitalmodel.cathodic_protection import _kernels as k

    assert k.anodes_for_current(14.0 * (1 + 2e-9), 1.0) == 15
    assert k.anodes_for_current(14.0 * (1 + 1e-11), 1.0) == 15  # above 1e-12: rounds up
    assert k.anode_count(373544481.3735 * 0.002, 0.002) == 373544482  # 0.37 short is not rounding
    assert k.anodes_for_current(14.000001, 1.0) == 15
    assert k.anode_count(511.5 * 200.0, 200.0) == 512
    assert k.anode_count(0.1, 200.0) == 1
    assert k.anode_count(102201.0, 200.0, round_to_even=True) == 512


def test_counts_refuse_non_finite_and_accept_numpy():
    import numpy as np

    for count in (k.anode_count, k.anodes_for_current):
        for bad in (float("nan"), float("inf")):
            with pytest.raises(ValueError, match="finite"):
                count(bad, 1.0)
        assert count(np.float32(3.0), 1.0) == 3
        assert count(np.int32(7), 1.0) == 7


@pytest.fixture
def weak_promotion():
    """Exercise NumPy 2 scalar promotion on NumPy 1.24+ (NEP 50)."""
    import numpy as np

    if not hasattr(np, "_set_promotion_state"):
        yield
        return
    previous = np._get_promotion_state()
    try:
        np._set_promotion_state("weak")
        yield
    finally:
        np._set_promotion_state(previous)


def test_integer_exposure_preserves_anode_mass(weak_promotion):
    """Synthetic 35 A for 20 years. B401 Eq. 2 attribution assumed."""
    import numpy as np

    current = np.uint8(35)
    mass = k.anode_mass(current, 20, 2000, 0.9)
    assert mass == pytest.approx(35 * 20 * 8760 / 1800)
    assert k.anode_count(mass, 200) == 18
    assert k.mass_consumed(current, 20, 2000) == pytest.approx(3066)


def test_integer_length_preserves_metallic_drop(weak_promotion):
    """Synthetic 0.0034 A/m over 1 km. F103:2019 Eq. (15) attribution assumed."""
    import numpy as np

    drop = k.conservative_metallic_drop(5.361008609411212e-6, 0.0034, np.int16(1000))
    assert drop == pytest.approx(0.01822742927)


@pytest.mark.parametrize("kernel, args", [
    (k.anode_mass, (35, 20, 2000, 0.9)),
    (k.mass_consumed, (35, 20, 2000)),
    (k.conservative_metallic_drop, (5.361008609411212e-6, 0.0034, 1000)),
])
def test_exposure_and_drop_require_real_scalars(kernel, args):
    import numpy as np

    for index in range(len(args)):
        for value in (True, np.bool_(True), np.ma.masked, np.nan, None, "1 A",
                      np.timedelta64(1, "D"), np.datetime64("2026-01-01"), np.complex128(1j)):
            with pytest.raises((TypeError, ValueError)):
                kernel(*args[:index], value, *args[index + 1:])
