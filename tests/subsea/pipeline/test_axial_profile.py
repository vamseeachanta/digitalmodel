"""
Tests for global_buckling.axial_profile (issue #4896).

Every expected value is worked by hand in the comment beside it; none is
taken from the module.  Sign convention: compression positive.
"""
import math

import pytest

from digitalmodel.subsea.pipeline.global_buckling import (
    PipeSection,
    SoilResistance,
    anchor_length,
    effective_driving_force,
    feed_in_per_buckle,
    friction_force_per_length,
    is_short_line,
    virtual_anchor_spacing,
)

# Hand case: W = 900 N/m, mu_a = 0.5  ->  f_a = 450 N/m
#            S_fr = 2.0e6 N, P_b = 0.8e6 N, E = 207e9 Pa, A = 0.01 m^2
F_A = 450.0
S_FR = 2.0e6
P_B = 0.8e6
E = 207e9
AREA = 0.01


class TestFrictionForcePerLength:
    def test_hand_value(self):
        # 0.5 * 900 = 450 N/m
        assert friction_force_per_length(900.0, 0.5) == pytest.approx(450.0, rel=1e-12)

    def test_matches_soil_resistance(self):
        soil = SoilResistance(axial_friction=0.5, lateral_friction=0.7)
        assert friction_force_per_length(900.0, 0.5) == pytest.approx(
            soil.axial_resistance_N_m(900.0), rel=1e-12
        )

    @pytest.mark.parametrize("mu", [0.0, -0.3, math.nan])
    def test_refuses_zero_or_negative_friction(self, mu):
        with pytest.raises(ValueError, match="axial_friction"):
            friction_force_per_length(900.0, mu)

    @pytest.mark.parametrize("w", [0.0, -900.0, math.inf])
    def test_refuses_non_positive_weight(self, w):
        with pytest.raises(ValueError, match="submerged_weight_N_m"):
            friction_force_per_length(w, 0.5)


class TestAnchorLength:
    def test_hand_value_free_end(self):
        # 2.0e6 / 450 = 4444.444 m
        assert anchor_length(S_FR, F_A) == pytest.approx(4444.4444444, rel=1e-9)

    def test_hand_value_with_end_tension(self):
        # (2.0e6 + 0.5e6) / 450 = 5555.556 m
        assert anchor_length(S_FR, F_A, end_tension_N=0.5e6) == pytest.approx(
            5555.5555556, rel=1e-9
        )

    def test_force_balance_at_anchor(self):
        # S(L_a) = -T + f_a L_a must equal S_fr
        t = 0.3e6
        la = anchor_length(S_FR, F_A, end_tension_N=t)
        assert -t + F_A * la == pytest.approx(S_FR, rel=1e-12)

    def test_agrees_with_effective_driving_force(self):
        # S_fr = E A alpha dT = 207e9 * 0.01 * 1.17e-5 * 80 = 1,937,520 N
        # L_a  = 1,937,520 / 450 = 4305.6 m
        pipe = PipeSection(
            e_modulus_pa=E,
            area_m2=AREA,
            inertia_m4=1e-4,
            outer_radius_m=0.16,
            submerged_weight_N_m=900.0,
        )
        s_fr = effective_driving_force(pipe, temperature_rise_K=80.0)
        assert s_fr == pytest.approx(1_937_520.0, rel=1e-9)
        assert anchor_length(s_fr, F_A) == pytest.approx(4305.6, rel=1e-9)

    @pytest.mark.parametrize("f_a", [0.0, -1.0])
    def test_refuses_zero_or_negative_friction(self, f_a):
        with pytest.raises(ValueError, match="friction_N_m"):
            anchor_length(S_FR, f_a)

    def test_refuses_negative_end_tension(self):
        with pytest.raises(ValueError, match="end_tension_N"):
            anchor_length(S_FR, F_A, end_tension_N=-1.0)


class TestShortLine:
    # Boundary with zero end tension: f_a L / 2 = S_fr  ->  L = 2 * 2.0e6 / 450
    L_BOUNDARY = 2.0 * S_FR / F_A  # 8888.889 m

    def test_boundary_is_long(self):
        assert F_A * self.L_BOUNDARY / 2.0 == S_FR
        assert is_short_line(S_FR, F_A, self.L_BOUNDARY) is False

    def test_just_below_boundary_is_short(self):
        assert is_short_line(S_FR, F_A, self.L_BOUNDARY * (1 - 1e-9)) is True

    def test_just_above_boundary_is_long(self):
        assert is_short_line(S_FR, F_A, self.L_BOUNDARY * (1 + 1e-9)) is False

    def test_hand_cases(self):
        # 5 km: f_a L / 2 = 1.125e6 < 2.0e6  -> short
        assert is_short_line(S_FR, F_A, 5000.0) is True
        # 20 km: f_a L / 2 = 4.5e6 > 2.0e6  -> long
        assert is_short_line(S_FR, F_A, 20000.0) is False

    def test_end_tension_lengthens_short_range(self):
        # Boundary with T1 = 0.5e6, T2 = 0: L = (2*2.0e6 + 0.5e6) / 450 = 10000 m
        assert is_short_line(S_FR, F_A, 9999.0, end_tensions_N=(0.5e6, 0.0)) is True
        assert is_short_line(S_FR, F_A, 10000.0, end_tensions_N=(0.5e6, 0.0)) is False
        # The same 9999 m line is long with no end tension.
        assert is_short_line(S_FR, F_A, 9999.0) is False

    def test_symmetric_in_end_tensions(self):
        for length in (9000.0, 9999.0, 10001.0):
            assert is_short_line(
                S_FR, F_A, length, end_tensions_N=(0.5e6, 0.1e6)
            ) == is_short_line(S_FR, F_A, length, end_tensions_N=(0.1e6, 0.5e6))

    @pytest.mark.parametrize("f_a", [0.0, -450.0])
    def test_refuses_zero_or_negative_friction(self, f_a):
        with pytest.raises(ValueError, match="friction_N_m"):
            is_short_line(S_FR, f_a, 5000.0)

    def test_refuses_bad_length_and_tensions(self):
        with pytest.raises(ValueError, match="length_m"):
            is_short_line(S_FR, F_A, 0.0)
        with pytest.raises(ValueError, match="two values"):
            is_short_line(S_FR, F_A, 5000.0, end_tensions_N=(0.0,))


class TestVirtualAnchorSpacing:
    def test_hand_value(self):
        # 2 (2.0e6 - 0.8e6) / 450 = 5333.333 m
        assert virtual_anchor_spacing(S_FR, P_B, F_A) == pytest.approx(
            5333.3333333, rel=1e-9
        )

    def test_equals_two_anchor_lengths_of_the_force_drop(self):
        assert virtual_anchor_spacing(S_FR, P_B, F_A) == pytest.approx(
            2.0 * anchor_length(S_FR - P_B, F_A), rel=1e-12
        )

    def test_goes_to_zero_as_post_buckle_force_reaches_restrained(self):
        spacings = [
            virtual_anchor_spacing(S_FR, S_FR * (1 - eps), F_A)
            for eps in (1e-1, 1e-3, 1e-6, 1e-9)
        ]
        assert all(b < a for a, b in zip(spacings, spacings[1:]))
        assert spacings[-1] == pytest.approx(2.0 * S_FR * 1e-9 / F_A, rel=1e-6)
        assert virtual_anchor_spacing(S_FR, S_FR, F_A) == 0.0

    def test_refuses_post_buckle_above_restrained(self):
        with pytest.raises(ValueError, match="must not exceed"):
            virtual_anchor_spacing(S_FR, S_FR * 1.001, F_A)

    @pytest.mark.parametrize("f_a", [0.0, -450.0])
    def test_refuses_zero_or_negative_friction(self, f_a):
        with pytest.raises(ValueError, match="friction_N_m"):
            virtual_anchor_spacing(S_FR, P_B, f_a)

    def test_refuses_negative_forces(self):
        with pytest.raises(ValueError, match="post_buckle_force_N"):
            virtual_anchor_spacing(S_FR, -1.0, F_A)
        with pytest.raises(ValueError, match="restrained_force_N"):
            virtual_anchor_spacing(-1.0, 0.0, F_A)


class TestFeedInPerBuckle:
    def test_hand_value(self):
        # (1.2e6)^2 / (450 * 207e9 * 0.01) = 1.44e12 / 9.315e11 = 1.545894 m
        assert feed_in_per_buckle(S_FR, P_B, F_A, E, AREA) == pytest.approx(
            1.44e12 / 9.315e11, rel=1e-12
        )
        assert feed_in_per_buckle(S_FR, P_B, F_A, E, AREA) == pytest.approx(
            1.545894, abs=1e-6
        )

    def test_matches_numeric_integral_of_strain_relief(self):
        # Integrate (S_fr - S(x)) / EA over one VAS with the trapezium rule.
        vas = virtual_anchor_spacing(S_FR, P_B, F_A)
        half = vas / 2.0
        n = 20_000
        dx = vas / n
        total = 0.0
        for i in range(n + 1):
            x = i * dx
            relief = max(0.0, (S_FR - P_B) - F_A * abs(x - half))
            weight = 0.5 if i in (0, n) else 1.0
            total += weight * relief / (E * AREA) * dx
        assert feed_in_per_buckle(S_FR, P_B, F_A, E, AREA) == pytest.approx(
            total, rel=1e-6
        )

    def test_zero_when_no_force_drop(self):
        assert feed_in_per_buckle(S_FR, S_FR, F_A, E, AREA) == 0.0

    def test_refuses_bad_inputs(self):
        with pytest.raises(ValueError, match="must not exceed"):
            feed_in_per_buckle(S_FR, 2.5e6, F_A, E, AREA)
        with pytest.raises(ValueError, match="friction_N_m"):
            feed_in_per_buckle(S_FR, P_B, 0.0, E, AREA)
        with pytest.raises(ValueError, match="e_modulus_pa"):
            feed_in_per_buckle(S_FR, P_B, F_A, 0.0, AREA)
        with pytest.raises(ValueError, match="area_m2"):
            feed_in_per_buckle(S_FR, P_B, F_A, E, -0.01)
