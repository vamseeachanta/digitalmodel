"""Tests for splash zone assessment per DNV-RP-H103 §4.

Expected values independently calculated from published equations.
"""
from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.splash_zone import (
    slamming_force,
    splash_zone_assessment,
    varying_buoyancy_force,
)
from digitalmodel.marine_ops.installation.models import (
    InstallationCase,
    InstallationCriteria,
    Structure,
)


class TestSlammingForce:
    """DNV-RP-H103 §4.3.4: F_slam = 0.5 * rho * C_s * A_p * v^2."""

    def test_zero_velocity_gives_zero(self, structure):
        assert slamming_force(structure, 0.0) == pytest.approx(0.0)

    def test_known_value(self, structure):
        """F = 0.5 * 1025 * 5.0 * 24.0 * 0.5^2 = 15375.0 N."""
        result = slamming_force(structure, 0.5)
        expected = 0.5 * 1025.0 * 5.0 * (6.0 * 4.0) * 0.5**2
        assert result == pytest.approx(expected, rel=1e-6)

    def test_scales_with_velocity_squared(self, structure):
        f1 = slamming_force(structure, 1.0)
        f2 = slamming_force(structure, 2.0)
        assert f2 / f1 == pytest.approx(4.0, rel=1e-6)

    def test_with_wave_velocity(self, structure):
        """Relative velocity = lowering + wave particle velocity."""
        f_no_wave = slamming_force(structure, 0.5, wave_particle_velocity_m_s=0.0)
        f_wave = slamming_force(structure, 0.5, wave_particle_velocity_m_s=0.3)
        # v_rel = 0.5+0.3 = 0.8 vs 0.5, so force increases
        assert f_wave > f_no_wave

    def test_custom_density(self, structure):
        f_default = slamming_force(structure, 1.0, rho_w=1025.0)
        f_fresh = slamming_force(structure, 1.0, rho_w=1000.0)
        assert f_default > f_fresh

    def test_custom_slamming_coefficient(self):
        """Higher C_s gives higher slamming force."""
        s_low = Structure(name="Low", length_m=4.0, width_m=4.0, height_m=2.0, mass_air_kg=10000.0, C_s=3.0)
        s_high = Structure(name="High", length_m=4.0, width_m=4.0, height_m=2.0, mass_air_kg=10000.0, C_s=7.0)
        assert slamming_force(s_high, 1.0) > slamming_force(s_low, 1.0)


class TestVaryingBuoyancy:
    """DNV-RP-H103 §4.4: F_var = rho * g * A_wp * zeta_a."""

    def test_zero_wave_gives_zero(self, structure):
        assert varying_buoyancy_force(structure, 0.0) == pytest.approx(0.0)

    def test_known_value(self, structure):
        """F = 1025 * 9.80665 * 24.0 * 0.75 = 181,033 N (approx)."""
        zeta_a = 0.75  # 1.5m Hs / 2
        result = varying_buoyancy_force(structure, zeta_a)
        expected = 1025.0 * 9.80665 * (6.0 * 4.0) * 0.75
        assert result == pytest.approx(expected, rel=1e-6)

    def test_linear_with_amplitude(self, structure):
        f1 = varying_buoyancy_force(structure, 0.5)
        f2 = varying_buoyancy_force(structure, 1.0)
        assert f2 / f1 == pytest.approx(2.0, rel=1e-6)

    # Input checks (#6011): a negative or NaN amplitude gave a negative or
    # NaN force, which raised the splash-zone minimum hook load.
    @pytest.mark.parametrize(
        "zeta_a", [float("nan"), float("inf"), -float("inf"), -1.0, -1e-9]
    )
    def test_refuses_bad_amplitude(self, structure, zeta_a):
        with pytest.raises(ValueError, match="wave_amplitude_m"):
            varying_buoyancy_force(structure, zeta_a)

    @pytest.mark.parametrize("rho", [0.0, -1025.0, float("nan"), float("inf")])
    def test_refuses_bad_density(self, structure, rho):
        with pytest.raises(ValueError, match="rho_w"):
            varying_buoyancy_force(structure, 0.75, rho_w=rho)

    def test_accepts_numpy_scalars(self, structure):
        expected = 1025.0 * 9.80665 * (6.0 * 4.0) * 1.0
        assert varying_buoyancy_force(structure, np.int32(1)) == pytest.approx(expected)
        assert varying_buoyancy_force(
            structure, np.float32(1.0), rho_w=np.int64(1025)
        ) == pytest.approx(expected, rel=1e-6)
        with pytest.raises(ValueError, match="wave_amplitude_m"):
            varying_buoyancy_force(structure, np.int32(-1))
        with pytest.raises(ValueError, match="wave_amplitude_m"):
            varying_buoyancy_force(structure, np.float64("nan"))


class TestSplashZoneAssessment:
    """Complete splash zone assessment."""

    def test_result_has_all_fields(self, installation_case):
        result = splash_zone_assessment(installation_case, crane_tip_velocity_m_s=0.3)
        assert result.slamming_force_N > 0
        assert result.varying_buoyancy_N > 0
        assert result.total_hydrodynamic_force_N > 0
        assert result.daf > 0
        assert isinstance(result.details, dict)

    def test_max_load_greater_than_min_load(self, installation_case):
        result = splash_zone_assessment(installation_case, crane_tip_velocity_m_s=0.3)
        assert result.max_crane_load_N > result.min_crane_load_N

    def test_daf_increases_with_sea_state(self, structure, vessel, criteria):
        """Larger Hs → larger DAF."""
        case_calm = InstallationCase(
            structure=structure, vessel=vessel, criteria=criteria,
            wave_hs_m=0.5, wave_tp_s=6.0,
        )
        case_rough = InstallationCase(
            structure=structure, vessel=vessel, criteria=criteria,
            wave_hs_m=3.0, wave_tp_s=10.0,
        )
        r_calm = splash_zone_assessment(case_calm, crane_tip_velocity_m_s=0.1)
        r_rough = splash_zone_assessment(case_rough, crane_tip_velocity_m_s=0.8)
        assert r_rough.daf > r_calm.daf

    def test_snap_risk_flagged(self, installation_case):
        """Light structures with large varying buoyancy can have snap risk."""
        result = splash_zone_assessment(installation_case, crane_tip_velocity_m_s=0.3)
        # The test structure is very buoyant (72m3 volume, only 25te)
        # so snap risk is likely
        assert "snap_risk" in result.details

    def test_total_hydro_is_sum(self, installation_case):
        result = splash_zone_assessment(installation_case, crane_tip_velocity_m_s=0.3)
        assert result.total_hydrodynamic_force_N == pytest.approx(
            result.slamming_force_N + result.varying_buoyancy_N, rel=1e-10
        )


def _box_case(
    hs: float = 2.0, tp: float = 8.0, height: float = 2.0, mass: float = 100000.0
) -> InstallationCase:
    """10 x 5 x h m box (h = 2 m default), 100 t in air by default, Cs = 5, Aw = Ap = 50 m2."""
    box = Structure("box", 10.0, 5.0, height, mass)
    return InstallationCase(box, None, InstallationCriteria(), hs, tp)


class TestDnvSimplifiedMethodKinematics:
    """DNV-RP-H103 (2011/2014) 4.3 simplified-method wave kinematics (#6307).

    Values only: zeta_a = 0.9 Hs (4.3.4.3); vw = zeta_a 2 pi / Tz at d = 0
    (4.3.4.4); vct = 1.8 x significant tip velocity (3.6 sigma / 2 sigma);
    vs = vc + sqrt(vct^2 + vw^2) (4.3.5.2); dV = Aw sqrt(zeta_a^2 + eta_ct^2)
    (4.3.6.2), bounded by Aw h / 2; Tp = 1.4049 Tz for PM (DNV-RP-C205,
    October 2010, 3.5.5.4). rho g = 1025 x 9.80665 = 10051.81625 N/m3.
    """

    def test_varying_buoyancy_hs2_unbounded(self):
        """4 m tall box, so h / 2 = 2.0 m >= zeta_a = 0.9 x 2.0 = 1.8 m:
        dV = 50 x 1.8 = 90 m3; F = 10051.81625 x 90 = 904663.4625 N.

        Before #6307 the module used Hs/2 and gave 502590.8 N (56 %).
        """
        r = splash_zone_assessment(_box_case(height=4.0, mass=300000.0), 0.0)
        assert r.details["wave_amplitude_m"] == pytest.approx(1.8, rel=1e-12)
        assert r.details["displaced_volume_bounded_by_height"] is False
        assert r.varying_buoyancy_N == pytest.approx(904663.4625, rel=1e-9)

    def test_varying_buoyancy_bounded_by_height(self):
        """2 m tall box: dV cannot exceed 50 x 2 / 2 = 50 m3, so
        F = 10051.81625 x 50 = 502590.8125 N, not 904663.4625 N (#6326)."""
        r = splash_zone_assessment(_box_case(), crane_tip_velocity_m_s=0.0)
        assert r.details["displaced_volume_amplitude_unbounded_m"] == pytest.approx(1.8)
        assert r.details["displaced_volume_amplitude_m"] == pytest.approx(1.0)
        assert r.details["displaced_volume_bounded_by_height"] is True
        assert r.varying_buoyancy_N == pytest.approx(502590.8125, rel=1e-9)

    def test_min_load_never_below_fully_immersed_weight(self):
        """120 t, 2 m box, Hs 2 m, Tp 8 s, significant vct 0.5 m/s.
        W = 120000 x 9.80665 = 1176798 N; fully immersed W - 10051.81625 x 100
        = 171616.375 N. Unbounded dV gave 674207.1875 - 904663.4625
        = -230456.275 N and a false snap risk."""
        r = splash_zone_assessment(_box_case(mass=120000.0), 0.5)
        assert r.min_crane_load_N == pytest.approx(171616.375, rel=1e-9)
        assert r.details["snap_risk"] is False
        # Max: half immersed + varying buoyancy is the weight in air, plus slamming.
        assert r.max_crane_load_N == pytest.approx(1176798.0 + 756895.889, rel=1e-9)

    def test_slamming_hs2(self):
        """Tz = 8 / 1.4049 = 5.694355 s; vw = 1.8 x 2 pi / 5.694355 = 1.986131 m/s;
        vct = 1.8 x 0.5 = 0.9 m/s; vs = 0.25 + sqrt(0.9^2 + 1.986131^2) = 2.430531 m/s;
        F = 0.5 x 1025 x 5 x 50 x 2.430531^2 = 756895.889 N.

        Before #6307 the module used a linear sum 1.5354 m/s and gave 302048 N (45 %).
        """
        r = splash_zone_assessment(_box_case(), crane_tip_velocity_m_s=0.5)
        assert r.details["wave_particle_velocity_m_s"] == pytest.approx(1.986131, rel=1e-6)
        assert r.details["crane_tip_characteristic_velocity_m_s"] == pytest.approx(0.9)
        assert r.details["total_relative_velocity_m_s"] == pytest.approx(2.430531, rel=1e-6)
        assert r.slamming_force_N == pytest.approx(756895.889, rel=1e-9)

    def test_significant_velocity_converted_to_characteristic(self):
        """Pins the convention (#6326): the input is significant (2 sigma).
        sigma = 0.25 m/s: significant 0.50 m/s gives vct = 0.90 m/s
        (3.6 sigma), so the result equals the hand value for vct = 0.90 m/s,
        not 676662.056 N for vct = 0.50 m/s."""
        r = splash_zone_assessment(_box_case(), crane_tip_velocity_m_s=2 * 0.25)
        vw = 0.9 * 2.0 * 2 * np.pi / (8.0 / 1.4049)
        vs = 0.25 + np.hypot(3.6 * 0.25, vw)
        assert r.slamming_force_N == pytest.approx(0.5 * 1025 * 5 * 50 * vs**2, rel=1e-12)
        assert r.slamming_force_N != pytest.approx(676662.056, rel=1e-3)

    def test_crane_tip_amplitude_in_displaced_volume(self):
        """6 m tall box (h / 2 = 3 m). eta_ct = 2.4 m with zeta_a = 1.8 m:
        dV = 50 x sqrt(1.8^2 + 2.4^2) = 50 x 3.0 = 150 m3;
        F = 10051.81625 x 150 = 1507772.4375 N."""
        r = splash_zone_assessment(
            _box_case(height=6.0, mass=400000.0),
            crane_tip_velocity_m_s=0.0,
            crane_tip_amplitude_m=2.4,
        )
        assert r.varying_buoyancy_N == pytest.approx(1507772.4375, rel=1e-9)

    def test_calm_water(self):
        """Hs = 0: vs = 0.25 + 1.8 x 0.5 = 1.15 m/s;
        F = 0.5 x 1025 x 5 x 50 x 1.15^2 = 169445.3125 N."""
        r = splash_zone_assessment(_box_case(hs=0.0), crane_tip_velocity_m_s=0.5)
        assert r.slamming_force_N == pytest.approx(169445.3125, rel=1e-12)
        assert r.varying_buoyancy_N == pytest.approx(0.0, abs=1e-9)

    def test_numpy_integer_inputs(self):
        """np.int32 / np.int64 inputs give the same result as floats."""
        r_f = splash_zone_assessment(_box_case(hs=2.0, tp=8.0), 1.0, 0.0, 1.0)
        r_i = splash_zone_assessment(
            _box_case(hs=np.int32(2), tp=np.int64(8)),
            np.int32(1),
            np.int32(0),
            np.int32(1),
        )
        assert r_i.slamming_force_N == pytest.approx(r_f.slamming_force_N, rel=1e-12)
        assert r_i.varying_buoyancy_N == pytest.approx(r_f.varying_buoyancy_N, rel=1e-12)
        assert r_i.min_crane_load_N == pytest.approx(r_f.min_crane_load_N, rel=1e-12)

    def test_load_sums_labelled_as_estimates(self):
        """The hook loads are additive estimates without drag and mass (#6326)."""
        r = splash_zone_assessment(_box_case(), crane_tip_velocity_m_s=0.5)
        assert "drag and mass forces not included" in r.details["load_combination"]


class TestSplashZoneInputChecks:
    """A wave period must be finite and > 0 (#6308, input rule #5364)."""

    @pytest.mark.parametrize("tp", [0.0, -8.0, float("nan"), float("inf")])
    def test_refuses_bad_tp(self, tp):
        with pytest.raises(ValueError, match="wave_tp_s"):
            splash_zone_assessment(_box_case(tp=tp), crane_tip_velocity_m_s=0.5)

    def test_refuses_negative_hs(self):
        with pytest.raises(ValueError, match="wave_hs_m"):
            splash_zone_assessment(_box_case(hs=-1.0), crane_tip_velocity_m_s=0.5)

    @pytest.mark.parametrize("v", [-0.1, float("nan"), float("inf"), np.float64("nan")])
    def test_refuses_bad_crane_tip_velocity(self, v):
        with pytest.raises(ValueError, match="crane_tip_velocity_m_s"):
            splash_zone_assessment(_box_case(), crane_tip_velocity_m_s=v)

    @pytest.mark.parametrize("v", [float("nan"), float("inf")])
    def test_refuses_bad_lowering_velocity(self, v):
        with pytest.raises(ValueError, match="lowering_velocity_m_s"):
            splash_zone_assessment(_box_case(), 0.5, lowering_velocity_m_s=v)

    def test_refuses_nan_hs(self):
        with pytest.raises(ValueError, match="wave_hs_m"):
            splash_zone_assessment(_box_case(hs=float("nan")), crane_tip_velocity_m_s=0.5)

    @pytest.mark.parametrize("eta", [-0.1, float("nan")])
    def test_refuses_bad_crane_tip_amplitude(self, eta):
        with pytest.raises(ValueError, match="crane_tip_amplitude_m"):
            splash_zone_assessment(
                _box_case(), crane_tip_velocity_m_s=0.5, crane_tip_amplitude_m=eta
            )
