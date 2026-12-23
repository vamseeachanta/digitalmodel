"""Known-answer tests for the EPP reeling cycle (#5870, second slice).

Comparators:
- outer-fibre plastic strain by hand: reel on gives ``kappa_r r_o - eps_y``;
  a reverse bend adds ``(kappa_r - kappa_s) r_o - 2 eps_y`` (closed-form);
- reverse bending is elastic for a curvature change up to ``2 kappa_y``
  (EPP Bauschinger range at section level, closed-form);
- Masing's rule from the monotonic curve ``epp_moment`` (Gauss ring
  integral, first slice) against the fibre-state model, an independent
  numerical route that does not use Masing or the ring formula.
"""

from __future__ import annotations


import numpy as np
import pytest

from digitalmodel.pipelay.moment_curvature import (
    TubeSection,
    epp_moment,
    springback_residual_curvature,
)
from digitalmodel.pipelay.reeling_cycle import (
    FibreSection,
    masing_reverse_moment,
    straightener_curvature_for_zero_residual,
)

# Illustrative section, not a project case (same as test_moment_curvature):
# D/t = 20, E = 207 GPa, sigma_y = 450 MPa, reel radius 8 m.
D, T, E, SY = 0.2731, 0.013655, 207e9, 450e6
KR = 1.0 / 8.0


def _sec() -> TubeSection:
    return TubeSection(D, T, E, SY)


class TestFibreMonotonic:
    @pytest.mark.parametrize("ratio", [0.5, 1.5, 3.0, 7.85])
    def test_matches_ring_integral(self, ratio):
        sec = _sec()
        k = ratio * sec.yield_curvature_1_per_m
        row = FibreSection(sec).bend_to(k)
        assert row["moment_nm"] == pytest.approx(epp_moment(sec, k), rel=2e-4)

    def test_outer_fibre_plastic_strain_by_hand(self):
        sec = _sec()
        row = FibreSection(sec).bend_to(KR)
        # 0.125 * 0.13655 - 450/207000 = 0.01706875 - 0.00217391 = 0.01489484
        assert row["outer_fibre_plastic_strain"] == pytest.approx(0.0148948, abs=1e-7)
        assert row["outer_fibre_accumulated_plastic_strain"] == pytest.approx(
            KR * D / 2 - SY / E, rel=1e-12
        )

    def test_unload_matches_springback(self):
        sec = _sec()
        fs = FibreSection(sec)
        fs.bend_to(KR)
        res = fs.unload()["curvature_1_per_m"]
        assert res == pytest.approx(springback_residual_curvature(sec, KR), rel=1e-3)


class TestReverseBending:
    def test_elastic_range_is_twice_yield_curvature(self):
        sec = _sec()
        fs = FibreSection(sec)
        m_peak = fs.bend_to(KR)["moment_nm"]
        dk = 1.999 * sec.yield_curvature_1_per_m
        row = fs.bend_to(KR - dk)
        assert row["moment_nm"] == pytest.approx(
            m_peak - fs.bending_stiffness_nm2 * dk, rel=1e-12
        )
        assert row["outer_fibre_accumulated_plastic_strain"] == pytest.approx(
            KR * D / 2 - SY / E, rel=1e-12
        )

    @pytest.mark.parametrize("ks_ratio", [5.0, 2.0, 0.0, -3.0, -7.85])
    def test_fibre_model_follows_masing(self, ks_ratio):
        sec = _sec()
        ks = ks_ratio * sec.yield_curvature_1_per_m
        fs = FibreSection(sec)
        fs.bend_to(KR)
        fs.unload()  # release on the reel; the path stays monotone from KR
        row = fs.bend_to(ks)
        assert row["moment_nm"] == pytest.approx(
            masing_reverse_moment(sec, KR, ks), abs=2e-4 * sec.plastic_moment_nm
        )

    @pytest.mark.parametrize("sign", [1.0, -1.0])
    @pytest.mark.parametrize(
        "kp_ratio, k_ratio",
        [
            (1.5, -5.0),  # review case: reversal runs past -kp
            (7.85, -8.5),  # near the reel peak, reversal past -kp
            (1.5, 4.0),  # no reversal: loading continues past the peak
            (0.5, -3.0),  # elastic peak, plastic reverse bend
            (0.0, -2.5),  # virgin section
        ],
    )
    def test_reverse_curve_returns_to_backbone(self, sign, kp_ratio, k_ratio):
        # Outside |k| <= |kp| the EPP fibres are in their virgin state for k,
        # so the moment is the monotonic curve and never exceeds M_p.
        sec = _sec()
        ky = sec.yield_curvature_1_per_m
        kp, k = sign * kp_ratio * ky, sign * k_ratio * ky
        m = masing_reverse_moment(sec, kp, k)
        ref = FibreSection(sec).history([kp, k])[-1]["moment_nm"]
        assert abs(m) <= sec.plastic_moment_nm
        assert m == pytest.approx(epp_moment(sec, k), rel=1e-12)
        assert m == pytest.approx(ref, abs=2e-4 * sec.plastic_moment_nm)

    def test_reverse_curve_continuous_at_opposite_peak(self):
        sec = _sec()
        kp = 1.5 * sec.yield_curvature_1_per_m
        inside = masing_reverse_moment(sec, kp, -kp * (1 - 1e-9))
        assert inside == pytest.approx(epp_moment(sec, -kp), rel=1e-6)

    def test_reverse_curve_accepts_numpy_scalars(self):
        sec = _sec()
        ky = sec.yield_curvature_1_per_m
        m = masing_reverse_moment(sec, np.float32(1.5 * ky), np.int32(-1))
        assert isinstance(m, float)
        assert m == pytest.approx(epp_moment(sec, -1.0), rel=1e-12)

    def test_accumulated_strain_after_reverse_bend_by_hand(self):
        sec = _sec()
        ks = -0.05
        fs = FibreSection(sec)
        fs.bend_to(KR)
        row = fs.bend_to(ks)
        ro, ey = D / 2, SY / E
        expected = (KR * ro - ey) + ((KR - ks) * ro - 2 * ey)
        assert row["outer_fibre_accumulated_plastic_strain"] == pytest.approx(
            expected, rel=1e-12
        )
        assert row["outer_fibre_plastic_strain"] == pytest.approx(
            ks * ro + ey, rel=1e-12
        )


class TestStraightener:
    def test_zero_residual_setting_checked_by_fibre_model(self):
        sec = _sec()
        ks = straightener_curvature_for_zero_residual(sec, KR)
        assert -KR < ks < 0.0  # reverse bend, smaller than the reel bend
        fs = FibreSection(sec)
        fs.history([KR, ks])
        res = fs.unload()["curvature_1_per_m"]
        assert abs(res) < 1e-3 * sec.yield_curvature_1_per_m

    def test_residual_falls_with_deeper_reverse_bend(self):
        sec = _sec()
        out = []
        for ks in np.linspace(0.0, -0.08, 5):
            fs = FibreSection(sec)
            fs.history([KR, ks])
            out.append(fs.unload()["curvature_1_per_m"])
        assert all(b < a for a, b in zip(out, out[1:]))

    def test_elastic_reel_needs_no_straightening(self):
        sec = _sec()
        k = 0.9 * sec.yield_curvature_1_per_m
        assert straightener_curvature_for_zero_residual(sec, k) == 0.0

    def test_odd_in_reel_curvature(self):
        sec = _sec()
        assert straightener_curvature_for_zero_residual(sec, -KR) == pytest.approx(
            -straightener_curvature_for_zero_residual(sec, KR), rel=1e-9
        )


class TestUnusualInputs:
    @pytest.mark.parametrize("bad", [float("nan"), float("inf")])
    def test_non_finite_curvature_rejected(self, bad):
        sec = _sec()
        with pytest.raises(ValueError):
            FibreSection(sec).bend_to(bad)
        with pytest.raises(ValueError):
            straightener_curvature_for_zero_residual(sec, bad)
        with pytest.raises(ValueError):
            masing_reverse_moment(sec, KR, bad)

    def test_numpy_scalar_types(self):
        sec = _sec()
        fs = FibreSection(sec, n_radial=np.int32(16), n_theta=np.int64(720))
        rows = fs.history([np.int32(0), np.float32(KR)])
        assert isinstance(rows[-1]["moment_nm"], float)
        assert straightener_curvature_for_zero_residual(
            sec, np.float32(KR)
        ) == pytest.approx(straightener_curvature_for_zero_residual(sec, KR), rel=1e-6)

    def test_empty_history_and_bad_grid_rejected(self):
        sec = _sec()
        with pytest.raises(ValueError):
            FibreSection(sec).history([])
        with pytest.raises(ValueError):
            FibreSection(sec, n_radial=0)


class TestStraightenerSensitivity:
    """Residual curvature against the straightener setting (#5870, third slice).

    Comparators: the fibre-state model (independent of Masing); the closed form
    of the elastic reverse range, where the residual equals the springback
    residual ``kappa_r - M(kappa_r) / EI``; zero at the zero-residual setting.
    """

    @pytest.mark.parametrize("ks", [KR, 0.05, 0.0, -0.01, -0.021, -0.04, -KR, -0.2])
    def test_matches_fibre_model(self, ks):
        from digitalmodel.pipelay.reeling_cycle import residual_curvature_after_straightener

        sec = _sec()
        fs = FibreSection(sec)
        fs.history([KR, ks])
        ref = fs.unload()["curvature_1_per_m"]
        got = residual_curvature_after_straightener(sec, KR, ks)
        assert got == pytest.approx(ref, abs=2e-4 * sec.yield_curvature_1_per_m)

    def test_elastic_reverse_range_keeps_springback_residual(self):
        from digitalmodel.pipelay.reeling_cycle import residual_curvature_after_straightener

        sec = _sec()
        spring = springback_residual_curvature(sec, KR)
        # Reverse bend smaller than 2 kappa_y is elastic: no straightening.
        ks = KR - 1.9 * sec.yield_curvature_1_per_m
        got = residual_curvature_after_straightener(sec, KR, ks)
        assert got == pytest.approx(spring, rel=1e-9)

    def test_zero_at_zero_residual_setting(self):
        from digitalmodel.pipelay.reeling_cycle import residual_curvature_after_straightener

        sec = _sec()
        ks0 = straightener_curvature_for_zero_residual(sec, KR)
        assert residual_curvature_after_straightener(sec, KR, ks0) == pytest.approx(
            0.0, abs=1e-10
        )

    def test_table_and_equivalent_efficiency(self):
        from digitalmodel.pipelay.reeling_cycle import straightener_sensitivity

        sec = _sec()
        ks0 = straightener_curvature_for_zero_residual(sec, KR)
        rows = straightener_sensitivity(sec, KR, [np.int32(0), np.float32(ks0), ks0])
        assert [set(r) for r in rows] == [
            {"straightener_curvature_1_per_m", "residual_curvature_1_per_m",
             "equivalent_efficiency"}
        ] * 3
        # Straighten to zero curvature: residual 0.0208 1/m (Table 2), so the
        # equivalent efficiency is 1 - 0.0208 / 0.125 = 0.834, not 0.95.
        assert rows[0]["residual_curvature_1_per_m"] == pytest.approx(0.0208, abs=5e-5)
        assert rows[0]["equivalent_efficiency"] == pytest.approx(
            1.0 - rows[0]["residual_curvature_1_per_m"] / KR, rel=1e-12
        )
        assert rows[0]["equivalent_efficiency"] == pytest.approx(0.834, abs=1e-3)
        assert rows[2]["equivalent_efficiency"] == pytest.approx(1.0, abs=1e-9)
        assert isinstance(rows[1]["residual_curvature_1_per_m"], float)

    def test_steep_near_zero_residual_setting(self):
        from digitalmodel.pipelay.reeling_cycle import residual_curvature_after_straightener

        sec = _sec()
        ks0 = straightener_curvature_for_zero_residual(sec, KR)
        d = 0.01 * abs(ks0)  # 1 % change in straightener curvature
        spread = residual_curvature_after_straightener(
            sec, KR, ks0 + d
        ) - residual_curvature_after_straightener(sec, KR, ks0 - d)
        # Slope 1 - M'/EI: only the elastic core stiffens the reverse-plastic
        # section, so a setting error passes almost fully into the residual.
        assert 0.95 < spread / (2.0 * d) < 1.0

    @pytest.mark.parametrize("bad", [float("nan"), float("inf")])
    def test_non_finite_rejected(self, bad):
        from digitalmodel.pipelay.reeling_cycle import (
            residual_curvature_after_straightener,
            straightener_sensitivity,
        )

        sec = _sec()
        with pytest.raises(ValueError):
            residual_curvature_after_straightener(sec, KR, bad)
        with pytest.raises(ValueError):
            residual_curvature_after_straightener(sec, bad, 0.0)
        with pytest.raises(ValueError):
            straightener_sensitivity(sec, KR, [0.0, bad])

    def test_empty_and_zero_reel_rejected(self):
        from digitalmodel.pipelay.reeling_cycle import straightener_sensitivity

        sec = _sec()
        with pytest.raises(ValueError):
            straightener_sensitivity(sec, KR, [])
        with pytest.raises(ValueError):
            straightener_sensitivity(sec, 0.0, [0.0])
