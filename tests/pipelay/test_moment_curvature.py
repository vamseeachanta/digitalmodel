"""Known-answer tests for the EPP tube moment-curvature (#5870, first slice).

Comparators (class ``closed-form`` unless noted):
- thin-ring limits: M/M_y = 1 at first yield and 4/pi fully plastic;
- elastic range: M = E I kappa with I = pi (D^4 - D_i^4) / 64;
- plastic limit: M_p = sigma_y (D^3 - D_i^3) / 6 (tube plastic modulus);
- an independent fibre-grid integration of sigma(kappa y) y over the annulus,
  which does not use the ring formula under test (numerical cross-check).
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.pipelay.moment_curvature import (
    TubeSection,
    epp_moment,
    moment_curvature_table,
    springback_residual_curvature,
    thin_ring_moment_ratio,
)

# Illustrative section, not a project case: D/t = 20, E = 207 GPa,
# sigma_y = 450 MPa (inputs chosen for the test, no material grade asserted).
D, T, E, SY = 0.2731, 0.013655, 207e9, 450e6


def _section(t: float = T) -> TubeSection:
    return TubeSection(D, t, E, SY)


def _fibre_grid_moment(sec: TubeSection, kappa: float, nr=400, nt=1600) -> float:
    """Midpoint fibre integration of the EPP stress over the annulus."""
    ri, ro = sec.inner_radius_m, sec.outer_radius_m
    dr = (ro - ri) / nr
    dt = 2.0 * math.pi / nt
    r = ri + (np.arange(nr) + 0.5) * dr
    th = (np.arange(nt) + 0.5) * dt
    rr, tt = np.meshgrid(r, th, indexing="ij")
    y = rr * np.sin(tt)
    sigma = np.clip(
        sec.youngs_modulus_pa * kappa * y, -sec.yield_stress_pa, sec.yield_stress_pa
    )
    return float(np.sum(sigma * y * rr) * dr * dt)


class TestThinRing:
    def test_elastic_branch_is_linear(self):
        assert thin_ring_moment_ratio(0.5) == pytest.approx(0.5, abs=0)
        assert thin_ring_moment_ratio(1.0) == pytest.approx(1.0, abs=1e-15)

    def test_known_value_phi_2(self):
        # alpha = asin(1/2) = pi/6: (2/pi)(2*pi/6 + cos(pi/6)) = 2/3 + sqrt(3)/pi
        expected = 2.0 / 3.0 + math.sqrt(3.0) / math.pi
        assert thin_ring_moment_ratio(2.0) == pytest.approx(expected, rel=1e-14)
        assert expected == pytest.approx(1.217996, abs=1e-6)

    def test_fully_plastic_limit_is_4_over_pi(self):
        assert thin_ring_moment_ratio(1e7) == pytest.approx(4.0 / math.pi, rel=1e-7)

    def test_odd_and_monotonic(self):
        phis = np.linspace(0.0, 20.0, 401)
        m = [thin_ring_moment_ratio(p) for p in phis]
        assert all(b >= a for a, b in zip(m, m[1:]))
        assert thin_ring_moment_ratio(-3.0) == pytest.approx(
            -thin_ring_moment_ratio(3.0)
        )

    def test_rejects_non_finite(self):
        with pytest.raises(ValueError):
            thin_ring_moment_ratio(float("nan"))


class TestTubeSection:
    def test_section_properties(self):
        sec = _section()
        di = D - 2 * T
        assert sec.second_moment_m4 == pytest.approx(
            math.pi * (D**4 - di**4) / 64.0, rel=1e-14
        )
        assert sec.plastic_moment_nm == pytest.approx(
            SY * (D**3 - di**3) / 6.0, rel=1e-14
        )
        assert sec.yield_curvature_1_per_m == pytest.approx(
            2.0 * SY / (E * D), rel=1e-14
        )

    @pytest.mark.parametrize(
        "kwargs",
        [
            dict(outer_diameter_m=0.0),
            dict(wall_thickness_m=-0.01),
            dict(wall_thickness_m=0.2),
            dict(youngs_modulus_pa=float("inf")),
            dict(yield_stress_pa=float("nan")),
        ],
    )
    def test_rejects_invalid_inputs(self, kwargs):
        base = dict(
            outer_diameter_m=D,
            wall_thickness_m=T,
            youngs_modulus_pa=E,
            yield_stress_pa=SY,
        )
        base.update(kwargs)
        with pytest.raises(ValueError):
            TubeSection(**base)


class TestThickTubeMoment:
    def test_elastic_range_equals_EI_kappa(self):
        sec = _section()
        for ratio in (0.1, 0.5, 1.0):
            kappa = ratio * sec.yield_curvature_1_per_m
            assert epp_moment(sec, kappa) == pytest.approx(
                E * sec.second_moment_m4 * kappa, rel=1e-12
            )

    def test_plastic_limit_equals_plastic_modulus(self):
        sec = _section()
        m = epp_moment(sec, 1e5 * sec.yield_curvature_1_per_m)
        assert m == pytest.approx(sec.plastic_moment_nm, rel=1e-6)

    def test_solid_bar_shape_factor(self):
        # Solid circle: M_p / M_y = (D^3/6) / (pi D^3/32) = 16 / (3 pi).
        sec = TubeSection(0.1, 0.05, E, SY)
        assert sec.plastic_moment_nm / sec.yield_moment_nm == pytest.approx(
            16.0 / (3.0 * math.pi), rel=1e-12
        )
        m = epp_moment(sec, 1e5 * sec.yield_curvature_1_per_m)
        assert m / sec.yield_moment_nm == pytest.approx(
            16.0 / (3.0 * math.pi), rel=1e-5
        )

    def test_thin_wall_approaches_ring_formula(self):
        sec = _section(t=D / 2000.0)
        for phi in (1.5, 2.0, 5.0):
            m = epp_moment(sec, phi * sec.yield_curvature_1_per_m) / sec.yield_moment_nm
            assert m == pytest.approx(thin_ring_moment_ratio(phi), rel=2e-3)

    @pytest.mark.parametrize("ratio", [0.7, 1.2, 1.5, 3.0, 8.0])
    def test_matches_independent_fibre_grid(self, ratio):
        sec = _section()
        kappa = ratio * sec.yield_curvature_1_per_m
        assert epp_moment(sec, kappa) == pytest.approx(
            _fibre_grid_moment(sec, kappa), rel=1e-4
        )

    def test_odd_in_curvature(self):
        sec = _section()
        k = 2.5 * sec.yield_curvature_1_per_m
        assert epp_moment(sec, -k) == pytest.approx(-epp_moment(sec, k), rel=1e-14)
        assert epp_moment(sec, 0.0) == 0.0


class TestSpringback:
    def test_no_residual_below_yield(self):
        sec = _section()
        k = 0.9 * sec.yield_curvature_1_per_m
        assert springback_residual_curvature(sec, k) == pytest.approx(
            0.0, abs=1e-12 * k
        )

    def test_thin_ring_residual_closed_form(self):
        # Thin ring: kappa_res / kappa_y = phi - M/M_y (elastic unloading).
        sec = _section(t=D / 2000.0)
        phi = 4.0
        res = springback_residual_curvature(sec, phi * sec.yield_curvature_1_per_m)
        expected = phi - thin_ring_moment_ratio(phi)
        assert res / sec.yield_curvature_1_per_m == pytest.approx(expected, rel=2e-3)

    def test_reel_curvature_example(self):
        # Reel of radius 8 m (the reel-lay template radius): kappa = 1/8 1/m.
        sec = _section()
        kappa = 1.0 / 8.0
        res = springback_residual_curvature(sec, kappa)
        m = epp_moment(sec, kappa)
        assert res == pytest.approx(kappa - m / (E * sec.second_moment_m4), rel=1e-14)
        assert 0.0 < res < kappa
        assert sec.yield_moment_nm < m < sec.plastic_moment_nm

    def test_table_rows(self):
        sec = _section()
        rows = moment_curvature_table(sec, [0.5, 1.0, 2.0, 4.0])
        assert [r["curvature_ratio"] for r in rows] == [0.5, 1.0, 2.0, 4.0]
        assert rows[0]["moment_ratio"] == pytest.approx(0.5, rel=1e-12)
        assert rows[1]["moment_ratio"] == pytest.approx(1.0, rel=1e-12)
        assert rows[1]["residual_curvature_ratio"] == pytest.approx(0.0, abs=1e-10)
        assert all(
            b["moment_ratio"] > a["moment_ratio"] for a, b in zip(rows, rows[1:])
        )


@pytest.mark.parametrize("bad", ["10", [True], ["10"]])
def test_numeric_curvature_ratios_only(bad):
    section = TubeSection(.30, .02, 200e9, 400e6)
    with pytest.raises(TypeError):
        moment_curvature_table(section, bad)
    row, = moment_curvature_table(section, [10])
    assert row["curvature_1_per_m"] == pytest.approx(10 * .002 / .15)
    assert row["moment_nm"] == pytest.approx(627064.58)
