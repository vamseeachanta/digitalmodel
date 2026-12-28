"""Known-answer tests for the reeling cycle by stage (#5870, fourth slice).

Comparators:
- hand checks: elastic limit ``kappa_y = 2 sigma_y / (E D)`` and
  ``M_y = sigma_y I / r_o``; reel strain ``D / (2 R)``; thin-walled plastic
  moment ``4 R_m^2 t sigma_y`` and the exact identity
  ``sigma_y (D^3 - D_i^3) / 6 = 4 R_m^2 t sigma_y + sigma_y t^3 / 3``
  (closed-form);
- outer-fibre plastic strain at each stage by hand for the bilinear
  kinematic material (closed-form);
- Masing's rule with memory (closed-form route) against the kinematic
  fibre-state model, an independent numerical route;
- EPP limit (``h = 0``) against the merged second-slice EPP routes.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.pipelay.moment_curvature import TubeSection, epp_moment
from digitalmodel.pipelay.reeling_cycle import (
    FibreSection,
    straightener_curvature_for_zero_residual,
)
from digitalmodel.pipelay.reeling_stages import (
    KinematicFibreSection,
    bilinear_moment,
    masing_moment_history,
    outer_fibre_strain_history,
    reeling_cycle_report,
    reeling_stage_curvatures,
    reeling_strain,
    straightener_curvature_for_zero_residual_cycle,
    thin_tube_plastic_moment,
)

# Illustrative section, not a project case (same as test_moment_curvature):
# D/t = 20, E = 207 GPa, sigma_y = 450 MPa, reel radius 8 m, aligner 10 m.
D, T, E, SY = 0.2731, 0.013655, 207e9, 450e6
R_REEL, R_AL = 8.0, 10.0
EPS_Y = SY / E  # 0.00217391


def _sec() -> TubeSection:
    return TubeSection(D, T, E, SY)


class TestHandChecks:
    def test_elastic_limit(self):
        sec = _sec()
        # 2 * 450e6 / (207e9 * 0.2731) = 0.0159203 1/m
        assert sec.yield_curvature_1_per_m == pytest.approx(0.0159203, rel=1e-5)
        i = math.pi * (D**4 - (D - 2 * T) ** 4) / 64.0
        assert sec.yield_moment_nm == pytest.approx(SY * i / (D / 2), rel=1e-12)
        # Elastic below kappa_y: M = E I kappa for any hardening ratio.
        k = 0.9 * sec.yield_curvature_1_per_m
        for h in (0.0, 0.02):
            assert bilinear_moment(sec, k, h) == pytest.approx(E * i * k, rel=1e-9)

    def test_reel_strain(self):
        # 0.2731 / (2 * 8) = 0.01706875
        assert reeling_strain(D, R_REEL) == pytest.approx(0.01706875, rel=1e-12)
        assert reeling_strain(D, R_AL) == pytest.approx(0.013655, rel=1e-12)

    def test_thin_wall_plastic_moment(self):
        sec = _sec()
        rm = (D - T) / 2.0
        thin = thin_tube_plastic_moment(rm, T, SY)
        # 4 * 0.1297225^2 * 0.013655 * 450e6 = 413613.6 N m
        assert thin == pytest.approx(413613.6, rel=1e-6)
        assert sec.plastic_moment_nm == pytest.approx(
            thin + SY * T**3 / 3.0, rel=1e-12
        )
        # Thin-wall error is t^2 / (12 R_m^2) = 0.09 % at D/t = 20.
        assert sec.plastic_moment_nm / thin - 1.0 == pytest.approx(
            T**2 / (12 * rm**2), rel=1e-9
        )

    def test_epp_moment_approaches_plastic_moment(self):
        sec = _sec()
        k = 200 * sec.yield_curvature_1_per_m
        assert epp_moment(sec, k) == pytest.approx(sec.plastic_moment_nm, rel=1e-4)


class TestBilinear:
    @pytest.mark.parametrize("h", [0.0, 0.01, 0.05])
    @pytest.mark.parametrize("ratio", [0.5, 2.0, 7.85])
    def test_monotonic_matches_fibre(self, h, ratio):
        sec = _sec()
        k = ratio * sec.yield_curvature_1_per_m
        row = KinematicFibreSection(sec, h).bend_to(k)
        assert row["moment_nm"] == pytest.approx(bilinear_moment(sec, k, h), rel=2e-4)

    def test_zero_hardening_equals_epp_fibre(self):
        sec = _sec()
        a, b = KinematicFibreSection(sec, 0.0), FibreSection(sec)
        for k in (0.125, 0.0, 0.1, -0.02):
            ra, rb = a.bend_to(k), b.bend_to(k)
            assert ra["moment_nm"] == pytest.approx(rb["moment_nm"], rel=1e-12)

    def test_outer_fibre_plastic_strain_by_hand(self):
        # Linear hardening: eps_p = (eps - eps_y)(1 - h) on first loading.
        sec = _sec()
        h = 0.02
        row = outer_fibre_strain_history(sec, [1 / R_REEL], h)[0]
        assert row["plastic_strain"] == pytest.approx(
            (0.01706875 - EPS_Y) * (1 - h), rel=1e-12
        )
        # Stress: sigma_y + E_t (eps - eps_y)
        assert row["stress_pa"] == pytest.approx(
            SY + h * E * (0.01706875 - EPS_Y), rel=1e-12
        )

    def test_reverse_yield_after_two_sigma_y(self):
        # Kinematic hardening: the elastic range is 2 sigma_y wide.
        sec = _sec()
        h = 0.02
        k1 = 1 / R_REEL
        rows = outer_fibre_strain_history(sec, [k1, k1 - 2 * EPS_Y / (D / 2)], h)
        assert rows[1]["plastic_strain"] == pytest.approx(rows[0]["plastic_strain"])
        assert rows[1]["stress_pa"] - rows[0]["stress_pa"] == pytest.approx(-2 * SY)

    @pytest.mark.parametrize("bad", [-0.1, 1.0, float("nan")])
    def test_bad_ratio(self, bad):
        with pytest.raises(ValueError):
            bilinear_moment(_sec(), 0.1, bad)


class TestMasingMemory:
    @pytest.mark.parametrize("h", [0.0, 0.02])
    def test_cycle_matches_fibre(self, h):
        sec = _sec()
        hist = [0.125, 0.0, 0.1, -0.021, 0.03, -0.05, 0.11, -0.13]
        closed = masing_moment_history(sec, hist, h)
        fs = KinematicFibreSection(sec, h)
        for k, m in zip(hist, closed):
            assert fs.bend_to(k)["moment_nm"] == pytest.approx(
                m, rel=3e-4, abs=3e-4 * sec.yield_moment_nm
            )

    def test_inner_loop_closes(self):
        # 0.125 -> 0 -> 0.1 -> -0.02: the 0 -> 0.1 loop closes at 0 and the
        # path continues on the branch from the reel peak.
        sec = _sec()
        a = masing_moment_history(sec, [0.125, 0.0, 0.1, -0.02])[-1]
        b = masing_moment_history(sec, [0.125, -0.02])[-1]
        assert a == pytest.approx(b, rel=1e-12)

    def test_empty(self):
        with pytest.raises(ValueError):
            masing_moment_history(_sec(), [])


class TestCycleReport:
    def test_stage_curvatures(self):
        c = reeling_stage_curvatures(R_REEL, R_AL, -0.02)
        assert c == {"reel_on": 0.125, "reel_off": 0.0, "aligner": 0.1, "straightener": -0.02}
        c = reeling_stage_curvatures(R_REEL, R_AL, 0.02, aligner_same_sense=False)
        assert c["aligner"] == -0.1

    def test_epp_stage_strains_by_hand(self):
        sec = _sec()
        rep = reeling_cycle_report(sec, R_REEL, R_AL, 0.0)
        st = {r["stage"]: r for r in rep["stages"]}
        ks = rep["straightener_curvature_1_per_m"]
        ro = D / 2
        assert st["reel_on"]["outer_fibre_nominal_strain"] == pytest.approx(0.01706875)
        assert st["aligner"]["outer_fibre_nominal_strain"] == pytest.approx(0.013655)
        # Each reversal of outer-fibre strain change de adds |de| - 2 eps_y.
        a1 = 0.01706875 - EPS_Y
        a2 = a1 + 0.01706875 - 2 * EPS_Y
        a3 = a2 + 0.013655 - 2 * EPS_Y
        a4 = a3 + (0.1 - ks) * ro - 2 * EPS_Y
        got = [st[s]["outer_fibre_accumulated_plastic_strain"] for s in
               ("reel_on", "reel_off", "aligner", "straightener")]
        assert got == pytest.approx([a1, a2, a3, a4], rel=1e-12)
        # Hand values: 0.014895, 0.027616, 0.036923, 0.049096
        assert got == pytest.approx([0.014895, 0.027616, 0.036923, 0.049096], abs=1e-6)

    def test_zero_residual_and_fibre_release(self):
        sec = _sec()
        h = 0.02
        rep = reeling_cycle_report(sec, R_REEL, R_AL, h)
        assert rep["residual_curvature_1_per_m"] == pytest.approx(0.0, abs=1e-12)
        fs = KinematicFibreSection(sec, h)
        for r in rep["stages"]:
            row = fs.bend_to(r["curvature_1_per_m"])
            assert row["moment_nm"] == pytest.approx(r["moment_nm"], rel=3e-4)
            assert row["outer_fibre_accumulated_plastic_strain"] == pytest.approx(
                r["outer_fibre_accumulated_plastic_strain"], rel=1e-9
            )
        # Fibre-grid residual within 1e-5 of the reel curvature.
        assert abs(fs.release()["curvature_1_per_m"]) < 1e-5 * 0.125

    def test_aligner_does_not_change_straightener_setting(self):
        # Inner loop (reel off -> aligner) closes on the straightener bend,
        # so the setting equals the reel-plus-straightener setting.
        sec = _sec()
        a = straightener_curvature_for_zero_residual_cycle(sec, R_REEL, R_AL)
        b = straightener_curvature_for_zero_residual(sec, 1 / R_REEL)
        assert a == pytest.approx(b, rel=1e-9)
        assert a == pytest.approx(-0.020985, abs=1e-6)

    def test_linear_kinematic_hardening_leaves_setting_unchanged(self):
        # M = h E I kappa + (1 - h) M_epp: the linear part leaves no residual,
        # so the zero-residual setting is independent of h.
        sec = _sec()
        k0 = straightener_curvature_for_zero_residual_cycle(sec, R_REEL, R_AL, 0.0)
        for h in (0.01, 0.05):
            kh = straightener_curvature_for_zero_residual_cycle(sec, R_REEL, R_AL, h)
            assert kh == pytest.approx(k0, rel=1e-9)

    def test_residual_when_straightened_to_zero(self):
        sec = _sec()
        r0 = reeling_cycle_report(sec, R_REEL, R_AL, 0.0, straightener_curvature_1_per_m=0.0)
        # EPP value matches the merged third slice (Table 3): 0.02085 1/m.
        assert r0["residual_curvature_1_per_m"] == pytest.approx(0.020846, abs=2e-6)
        r2 = reeling_cycle_report(sec, R_REEL, R_AL, 0.02, straightener_curvature_1_per_m=0.0)
        # Residual is (1 - h) times the EPP residual: 0.98 * 0.020846.
        assert r2["residual_curvature_1_per_m"] == pytest.approx(
            0.98 * r0["residual_curvature_1_per_m"], rel=1e-9
        )

    def test_threshold_comparison(self):
        sec = _sec()
        rep = reeling_cycle_report(
            sec, R_REEL, R_AL, 0.0,
            nominal_strain_threshold=0.02, accumulated_plastic_strain_threshold=0.04,
        )
        st = {r["stage"]: r for r in rep["stages"]}
        assert st["reel_on"]["nominal_strain_check"]["utilisation"] == pytest.approx(
            0.01706875 / 0.02
        )
        assert st["reel_on"]["nominal_strain_check"]["exceeds"] is False
        assert st["aligner"]["accumulated_plastic_strain_check"]["exceeds"] is False
        assert st["straightener"]["accumulated_plastic_strain_check"]["exceeds"] is True
        bare = reeling_cycle_report(sec, R_REEL, R_AL, 0.0)
        assert bare["stages"][0]["nominal_strain_check"] is None

    def test_aligner_opposite_sense(self):
        sec = _sec()
        rep = reeling_cycle_report(sec, R_REEL, R_AL, 0.01, aligner_same_sense=False)
        assert rep["residual_curvature_1_per_m"] == pytest.approx(0.0, abs=1e-12)
        fs = KinematicFibreSection(sec, 0.01)
        for r in rep["stages"]:
            fs.bend_to(r["curvature_1_per_m"])
        assert abs(fs.release()["curvature_1_per_m"]) < 1e-5 * 0.125
        assert np.isfinite(rep["equivalent_straightener_efficiency"])


class TestSolverTrialPoints:
    """Second-reader round 2, point 1: a trial point of the solver may yield
    on release while the solution and the requested setting do not.

    Tight reel (R 4 m, kappa 0.25 1/m), aligner 10 m, h = 0.05. The first
    trial, kappa = -0.25 1/m, is back on the monotonic curve at
    M/M_y = -2.055106, whose release would exceed 2 kappa_y. The aligner loop
    closes at zero, so for -0.25 <= kappa <= 0 the moment is
    M(kappa) = B(0.25) + 2 B((kappa - 0.25) / 2) with B the monotonic bilinear
    moment (Masing rule 2 from the reel-on reversal).
    """

    H = 0.05

    def _closed_form(self, sec, k):
        b = lambda x: bilinear_moment(sec, x, self.H)  # noqa: E731
        return b(0.25) + 2.0 * b((k - 0.25) / 2.0)

    def test_zero_residual_setting_found(self):
        from scipy.optimize import brentq

        sec = _sec()
        ei = sec.youngs_modulus_pa * sec.second_moment_m4
        k_hand = brentq(
            lambda k: ei * k - self._closed_form(sec, k), -0.25, 0.0, xtol=1e-16
        )
        assert k_hand == pytest.approx(-0.021205253, abs=1e-9)
        rep = reeling_cycle_report(sec, 4, 10, hardening_ratio=self.H)
        ks = rep["straightener_curvature_1_per_m"]
        assert ks == pytest.approx(k_hand, rel=1e-9)
        assert rep["stages"][-1]["moment_ratio"] == pytest.approx(-1.331966, abs=1e-6)
        assert rep["residual_curvature_1_per_m"] == pytest.approx(0.0, abs=1e-12)
        fs = KinematicFibreSection(sec, self.H)
        for r in rep["stages"]:
            fs.bend_to(r["curvature_1_per_m"])
        assert abs(fs.release()["curvature_1_per_m"]) < 1e-5 * 0.25

    def test_explicit_zero_setting(self):
        sec = _sec()
        ei = sec.youngs_modulus_pa * sec.second_moment_m4
        rep = reeling_cycle_report(
            sec, 4, 10, hardening_ratio=self.H, straightener_curvature_1_per_m=0.0
        )
        m0 = self._closed_form(sec, 0.0)
        assert m0 == pytest.approx(-391229.68, abs=0.01)
        assert rep["stages"][-1]["moment_nm"] == pytest.approx(m0, rel=1e-12)
        assert rep["residual_curvature_1_per_m"] == pytest.approx(-m0 / ei, rel=1e-12)
        assert rep["residual_curvature_1_per_m"] == pytest.approx(0.020126700, abs=1e-9)
        assert rep["residual_curvature_1_per_m"] < 2.0 * sec.yield_curvature_1_per_m

    def test_requested_setting_that_yields_on_release_is_refused(self):
        sec = _sec()
        # Straightener back to the reel curvature: M = B(0.25) = 2.055 M_y,
        # the release would need 2.055 kappa_y > 2 kappa_y.
        with pytest.raises(ValueError, match="release is not elastic"):
            reeling_cycle_report(
                sec, 4, 10, hardening_ratio=self.H, straightener_curvature_1_per_m=0.25
            )

    def test_outer_fibre_reverse_yield_on_release_is_refused(self):
        """Second-reader round 3: near the elastic limit only the outer
        6.7 micrometres yield; the moment left (about -5.5e-5 N m) is inside
        the moment tolerance, so the outer-fibre plastic strain decides.

        Straightener -0.23253 1/m gives M/M_y = -2.000098; the elastic release
        moves 0.0318421048 1/m > 2 kappa_y = 0.0318405426 1/m. Outer-fibre
        excess stress E r_o (0.0318421048 - 0.0318405426) = 44.16 kPa, plastic
        increment 0.95 x 44159 / 207e9 = 2.027e-7.
        """
        sec = _sec()
        hist = [0.25, 0.0, 0.1, -0.23253]
        m = masing_moment_history(sec, hist, self.H)[-1]
        ei = sec.youngs_modulus_pa * sec.second_moment_m4
        assert m / sec.yield_moment_nm == pytest.approx(-2.000098131, abs=1e-9)
        assert -m / ei - 2.0 * sec.yield_curvature_1_per_m == pytest.approx(
            1.5623e-6, rel=1e-3
        )
        with pytest.raises(ValueError, match="outer-fibre reverse yield"):
            reeling_cycle_report(
                sec, 4, 10, self.H, straightener_curvature_1_per_m=-0.23253
            )
        with pytest.raises(ValueError, match="outer-fibre reverse yield"):
            reeling_cycle_report(
                sec, np.int32(4), np.int32(10), self.H,
                straightener_curvature_1_per_m=-0.23253,
            )

    def test_release_just_inside_elastic_limit_is_accepted(self):
        sec = _sec()
        # -0.2324 1/m: |M| < 2 M_y, release below 2 kappa_y, no plastic strain.
        rep = reeling_cycle_report(
            sec, 4, 10, self.H, straightener_curvature_1_per_m=-0.2324
        )
        assert abs(rep["residual_curvature_1_per_m"] - (-0.2324)) < (
            2.0 * sec.yield_curvature_1_per_m
        )

    def test_elastic_cycle_needs_no_straightening(self):
        sec = _sec()
        r_elastic = 1.0 / (0.9 * sec.yield_curvature_1_per_m)
        assert straightener_curvature_for_zero_residual_cycle(
            sec, r_elastic, 2.0 * r_elastic, 0.02
        ) == 0.0
        rep = reeling_cycle_report(sec, r_elastic, 2.0 * r_elastic, 0.02)
        assert rep["residual_curvature_1_per_m"] == pytest.approx(0.0, abs=1e-15)

    def test_numpy_integer_and_nan_inputs(self):
        sec = _sec()
        a = reeling_cycle_report(
            sec, np.int32(4), np.int32(10), hardening_ratio=self.H,
            straightener_curvature_1_per_m=np.int32(0),
        )
        b = reeling_cycle_report(
            sec, 4, 10, hardening_ratio=self.H, straightener_curvature_1_per_m=0.0
        )
        assert a["residual_curvature_1_per_m"] == b["residual_curvature_1_per_m"]
        with pytest.raises(ValueError, match="finite"):
            reeling_cycle_report(
                sec, 4, 10, hardening_ratio=self.H,
                straightener_curvature_1_per_m=float("nan"),
            )
        with pytest.raises(ValueError, match="finite"):
            reeling_cycle_report(sec, float("nan"), 10, hardening_ratio=self.H)


SECTION = TubeSection(.30, .02, 200e9, 400e6)


def test_unsigned_yield_keeps_elastic_moment():
    section = TubeSection(.30, .02, 200e9, np.uint32(400000000))
    state = FibreSection(section).bend_to(.005)
    expected = 200e9 * .005 * math.pi * (.30**4 - .26**4) / 64
    assert state["moment_nm"] == pytest.approx(expected, rel=3e-5)
    assert state["max_accumulated_plastic_strain"] == 0


def test_single_precision_diameter_matches_scalar():
    section = TubeSection(np.float32(.3), .02, 200e9, 400e6)
    assert type(section.outer_diameter_m) is float
    report = reeling_cycle_report(section, 10, 12)
    assert report["straightener_curvature_1_per_m"] == pytest.approx(-.01783144552)


def test_aligner_direction_requires_boolean():
    with pytest.raises(TypeError, match="aligner"):
        reeling_cycle_report(SECTION, 10, 12, 0, 0, "False")
    report = reeling_cycle_report(SECTION, 10, 12, 0, 0, np.bool_(False),
                                  accumulated_plastic_strain_threshold=.043)
    check = report["stages"][-1]["accumulated_plastic_strain_check"]
    assert check["utilisation"] == pytest.approx((.013 + .011 + .0125 + .0085) / .043)
    assert check["exceeds"]


def test_boolean_modulus_and_threshold():
    with pytest.raises(TypeError):
        TubeSection(.30, .02, True, 400e6)
    with pytest.raises(TypeError):
        reeling_cycle_report(SECTION, 10, 12, nominal_strain_threshold=True)
