"""
Input and result checks for global_buckling (issues #6352, #6353, #6354).

Hand case for #6353, the fully restrained effective axial force of
DNV-RP-F110 (method only; values worked here, compression positive):

    S_fr = E A_s alpha dT + dp_i A_i (1 - 2 nu) - H

    OD = 0.3239 m, t = 0.0159 m  ->  ID = 0.2921 m
    OD^2 = 0.10491121 m^2, ID^2 = 0.08532241 m^2
    A_s = pi/4 (OD^2 - ID^2) = pi/4 x 0.01958880 = 0.015385008 m^2
    A_i = pi/4 ID^2          = pi/4 x 0.08532241 = 0.067012064 m^2
    E A_s alpha dT = 207e9 x 0.015385008 x 1.17e-5 x 50 = 1 863 047 N
    dp A_i (1 - 2 nu) = 1e7 x 0.067012064 x 0.4        =   268 048 N
    S_fr (H = 0)                                        = 2 131 096 N
"""
import math

import pytest

from digitalmodel.subsea.pipeline.global_buckling import (
    PipeSection,
    anchor_length,
    effective_driving_force,
    feed_in_per_buckle,
    friction_force_per_length,
    is_short_line,
    virtual_anchor_spacing,
)

A_S_HAND = 0.015385008
A_I_HAND = 0.067012064
THERMAL_HAND = 207e9 * A_S_HAND * 1.17e-5 * 50.0  # 1 863 047 N
PRESSURE_HAND = 1e7 * A_I_HAND * 0.4  # 268 048 N
S_FR_HAND = THERMAL_HAND + PRESSURE_HAND  # 2 131 096 N


@pytest.fixture
def pipe() -> PipeSection:
    return PipeSection.from_dimensions(
        e_modulus_pa=207e9, od_m=0.3239, wt_m=0.0159, submerged_weight_N_m=900.0
    )


# ----------------------------------------------------------------------
# #6353: internal pressure with the bore area left out
# ----------------------------------------------------------------------


class TestDrivingForceBoreArea:
    def test_hand_values(self):
        assert THERMAL_HAND == pytest.approx(1_863_047.0, abs=1.0)
        assert PRESSURE_HAND == pytest.approx(268_048.0, abs=1.0)

    def test_omitted_area_is_the_bore_of_the_section(self, pipe):
        # Before: 1 863 047 N, the 10 MPa dropped. After: 2 131 096 N.
        force = effective_driving_force(
            pipe, temperature_rise_K=50.0, internal_pressure_pa=1e7
        )
        assert force == pytest.approx(S_FR_HAND, rel=1e-7)

    def test_given_bore_area_matches_omitted(self, pipe):
        given = effective_driving_force(
            pipe,
            temperature_rise_K=50.0,
            internal_pressure_pa=1e7,
            internal_area_m2=math.pi / 4.0 * (0.3239 - 2 * 0.0159) ** 2,
        )
        assert given == pytest.approx(S_FR_HAND, rel=1e-7)

    def test_thermal_only_unchanged(self, pipe):
        force = effective_driving_force(pipe, temperature_rise_K=50.0)
        assert force == pytest.approx(THERMAL_HAND, rel=1e-7)

    def test_rounded_published_area_below_the_bore_is_accepted(self, pipe):
        # 0.06700 m^2, the rounded bore used in the module's docs example.
        force = effective_driving_force(
            pipe, temperature_rise_K=50.0, internal_pressure_pa=1e7,
            internal_area_m2=0.06700,
        )
        assert force == pytest.approx(THERMAL_HAND + 1e7 * 0.06700 * 0.4, rel=1e-7)

    def test_area_larger_than_the_pipe_is_refused(self, pipe):
        # Before: 41 863 047 N for a 10 m^2 bore in a 0.0824 m^2 pipe.
        with pytest.raises(ValueError, match="exceeds the bore"):
            effective_driving_force(
                pipe, temperature_rise_K=50.0, internal_pressure_pa=1e7,
                internal_area_m2=10.0,
            )

    def test_zero_area_with_pressure_is_refused(self, pipe):
        with pytest.raises(ValueError, match="internal_area_m2 is zero"):
            effective_driving_force(
                pipe, temperature_rise_K=50.0, internal_pressure_pa=1e7,
                internal_area_m2=0.0,
            )

    def test_zero_area_without_pressure_is_accepted(self, pipe):
        force = effective_driving_force(
            pipe, temperature_rise_K=50.0, internal_area_m2=0.0
        )
        assert force == pytest.approx(THERMAL_HAND, rel=1e-7)


# ----------------------------------------------------------------------
# #6354: finite positive inputs that give inf or a refused zero
# ----------------------------------------------------------------------


class TestProfileResultsAreRepresentable:
    def test_anchor_length_overflow(self):
        with pytest.raises(ValueError, match="anchor_length must be finite"):
            anchor_length(1e300, 1e-300)

    def test_anchor_length_underflow(self):
        with pytest.raises(ValueError, match="underflowed"):
            anchor_length(1e-300, 1e300)

    def test_anchor_length_force_plus_tension_overflow(self):
        with pytest.raises(ValueError, match="anchor_length must be finite"):
            anchor_length(1.5e308, 1.0, 1.5e308)

    def test_feed_in_overflow(self):
        with pytest.raises(ValueError, match="feed_in_per_buckle must be finite"):
            feed_in_per_buckle(1e300, 0.0, 1e-10, 1.0, 1.0)

    def test_feed_in_underflow(self):
        with pytest.raises(ValueError, match="underflowed"):
            feed_in_per_buckle(1e-200, 0.0, 1e100, 1e100, 1e100)

    def test_virtual_anchor_spacing_overflow(self):
        with pytest.raises(ValueError, match="virtual_anchor_spacing must be finite"):
            virtual_anchor_spacing(1e300, 0.0, 1e-10)

    def test_friction_underflow_to_refused_zero(self):
        with pytest.raises(ValueError, match="underflowed"):
            friction_force_per_length(1e-200, 1e-200)

    def test_friction_overflow(self):
        with pytest.raises(ValueError, match="must be finite"):
            friction_force_per_length(1e200, 1e200)

    def test_engineering_values_unchanged(self):
        # 2.0e6 / 450 = 4444.44 m; 1.2e6^2 / (450 x 207e9 x 0.01) = 1.5459 m
        assert anchor_length(2.0e6, 450.0) == pytest.approx(4444.444444, rel=1e-9)
        assert feed_in_per_buckle(2.0e6, 0.8e6, 450.0, 207e9, 0.01) == pytest.approx(
            1.44e12 / 9.315e11, rel=1e-12
        )
        assert feed_in_per_buckle(2.0e6, 2.0e6, 450.0, 207e9, 0.01) == 0.0
        assert anchor_length(0.0, 450.0) == 0.0


# ----------------------------------------------------------------------
# #6352: booleans read as 1
# ----------------------------------------------------------------------

_DIMS = dict(e_modulus_pa=207e9, od_m=0.3239, wt_m=0.0159, submerged_weight_N_m=900.0)


class TestBooleansRefused:
    def test_restrained_thermal_force(self, pipe):
        with pytest.raises(TypeError):
            pipe.fully_restrained_thermal_force(True)

    def test_driving_force_temperature(self, pipe):
        with pytest.raises(TypeError):
            effective_driving_force(pipe, temperature_rise_K=True)

    @pytest.mark.parametrize(
        "name",
        ["e_modulus_pa", "od_m", "wt_m", "submerged_weight_N_m", "thermal_expansion_per_K"],
    )
    def test_from_dimensions(self, name):
        with pytest.raises(TypeError):
            PipeSection.from_dimensions(**{**_DIMS, name: True})

    @pytest.mark.parametrize(
        "name",
        ["e_modulus_pa", "area_m2", "inertia_m4", "outer_radius_m",
         "submerged_weight_N_m", "thermal_expansion_per_K"],
    )
    def test_section_fields(self, name):
        fields = dict(
            e_modulus_pa=207e9, area_m2=0.0154, inertia_m4=1.9e-4,
            outer_radius_m=0.162, submerged_weight_N_m=900.0,
        )
        with pytest.raises(TypeError):
            PipeSection(**{**fields, name: True})

    def test_profile_functions(self):
        with pytest.raises(TypeError):
            friction_force_per_length(900.0, True)
        with pytest.raises(TypeError):
            anchor_length(True, 450.0)
        with pytest.raises(TypeError):
            feed_in_per_buckle(1e6, True, 450.0, 207e9, 0.015)
        with pytest.raises(TypeError):
            is_short_line(1e6, 450.0, True)
        with pytest.raises(TypeError):
            virtual_anchor_spacing(1e6, 0.0, True)
