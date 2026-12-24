# ABOUTME: Hand-value tests for the burst-side API ellipse factor (#6276) and the closed VME envelopes (#6275)
# ABOUTME: Expected values come from the von Mises ellipse r^2 + q^2 - r q = 1 worked by hand below

"""Closed-branch tests for ``well.tubulars.design_envelope``.

All expected numbers are worked by hand from the von Mises criterion already
implemented in ``compute_vme_stress`` (no torsion):

    sigma_a^2 + sigma_t^2 - sigma_a * sigma_t = S^2

In normalised form, r = sigma_a / S and q = sigma_t / S, the two roots are

    q_burst    = (r + sqrt(4 - 3 r^2)) / 2 =  sqrt(1 - 0.75 r^2) + 0.5 r
    q_collapse = (r - sqrt(4 - 3 r^2)) / 2 = -(sqrt(1 - 0.75 r^2) - 0.5 r)

Worked constants used below:

    sqrt(1 - 0.75 * 0.5^2) = sqrt(0.8125)        = 0.9013878188659973
    burst-side factor at r = +0.5:  0.90138782 + 0.25 = 1.1513878188659973
    burst-side factor at r = -0.5:  0.90138782 - 0.25 = 0.6513878188659973
    (the collapse-side factor is the mirror: r -> -r)

Geometry: 7 in OD, 6.276 in ID, 80,000 psi yield, burst rating 5,180 psi,
collapse rating 5,550 psi (the module's existing 7 in 26 lb/ft L-80 case).
    t = (7 - 6.276) / 2 = 0.362 in,  D_mean = (7 + 6.276) / 2 = 6.638 in
    dp per psi of hoop stress = 2 t / D_mean = 0.724 / 6.638 = 0.10906899668574872
    S * 2t/D_mean = 80,000 * 0.10906899668574872 = 8,725.519734859898 psi
"""

import math

import numpy as np
import pytest

from digitalmodel.well.tubulars.design_envelope import (
    AnisotropicVmeEnvelope,
    ApiEllipseEnvelope,
    IsotropicVmeEnvelope,
    TubularGeometry,
    compute_vme_stress,
    design_envelope_points,
)

SQRT_08125 = 0.9013878188659973
F_HIGH = 1.1513878188659974  # sqrt(0.8125) + 0.25
F_LOW = 0.6513878188659973   # sqrt(0.8125) - 0.25
DP_PER_HOOP = 0.724 / 6.638  # 2 t / D_mean [-]
S_DP = 8_725.519734859898    # 80,000 psi * 2 t / D_mean [psi]
REL = 1e-12


def geom(**overrides) -> TubularGeometry:
    values = dict(od_in=7.0, id_in=6.276, smys_psi=80_000.0,
                  burst_rating_psi=5_180.0, collapse_rating_psi=5_550.0)
    values.update(overrides)
    return TubularGeometry(**values)


def test_worked_constants():
    assert math.sqrt(0.8125) == pytest.approx(SQRT_08125, rel=REL)
    assert 80_000.0 * DP_PER_HOOP == pytest.approx(S_DP, rel=REL)


# ---------------------------------------------------------------------------
# #6276: API ellipse burst branch uses the burst-side root
# ---------------------------------------------------------------------------

class TestApiEllipseBurstSideFactor:
    @pytest.mark.parametrize("r, burst, collapse", [
        (0.5, F_HIGH, F_LOW),     # tension raises burst, lowers collapse
        (-0.5, F_LOW, F_HIGH),    # compression lowers burst, raises collapse
        (0.0, 1.0, 1.0),
        # r = -1/sqrt(3): sqrt(1 - 0.25) = 0.8660254; -/+ 0.5 r = 0.2886751
        (-1.0 / math.sqrt(3.0), 0.5773502691896257, 1.1547005383792515),
        (1.0, 1.0, 0.0),          # sqrt(0.25) +/- 0.5
        (-1.0, 0.0, 1.0),
    ])
    def test_factors_by_hand(self, r, burst, collapse):
        assert ApiEllipseEnvelope._burst_factor(r) == pytest.approx(burst, rel=REL, abs=1e-15)
        assert ApiEllipseEnvelope._collapse_factor(r) == pytest.approx(collapse, rel=REL, abs=1e-15)

    def test_factors_accept_numpy_scalars(self):
        for r in (np.float64(0.5), np.float32(0.5)):
            value = ApiEllipseEnvelope._burst_factor(r)
            assert type(value) is float
            assert value == pytest.approx(F_HIGH, rel=1e-7)
        assert ApiEllipseEnvelope._burst_factor(np.int64(0)) == 1.0

    def test_envelope_points_at_half_yield(self):
        # n_points = 10: burst branch at F/F_y = -1, -0.5, 0, 0.5, 1 (rows 0-4),
        # collapse branch at F/F_y = 1, 0.5, 0, -0.5, -1 (rows 5-9).
        pts = ApiEllipseEnvelope(geom(), design_factor=1.0).compute(n_points=10)
        fy = 80_000.0 * math.pi / 4.0 * (7.0**2 - 6.276**2)
        np.testing.assert_allclose(
            pts[:, 0] / fy, [-1, -0.5, 0, 0.5, 1, 1, 0.5, 0, -0.5, -1], rtol=0, atol=1e-12)
        # burst: 5,180 x factor
        assert pts[1, 1] == pytest.approx(3_374.188901725866, rel=REL)   # r = -0.5: 5,180 x 0.65138782
        assert pts[2, 1] == pytest.approx(5_180.0, rel=REL)              # r = 0
        assert pts[3, 1] == pytest.approx(5_964.188901725866, rel=REL)   # r = +0.5: 5,180 x 1.15138782
        assert pts[4, 1] == pytest.approx(5_180.0, rel=REL)              # r = +1: factor 1
        assert pts[0, 1] == pytest.approx(0.0, abs=1e-9)                 # r = -1: factor 0
        # collapse: -5,550 x factor
        assert pts[5, 1] == pytest.approx(0.0, abs=1e-9)                 # r = +1
        assert pts[6, 1] == pytest.approx(-3_615.202394706285, rel=REL)  # r = +0.5
        assert pts[7, 1] == pytest.approx(-5_550.0, rel=REL)             # r = 0
        assert pts[8, 1] == pytest.approx(-6_390.202394706285, rel=REL)  # r = -0.5
        assert pts[9, 1] == pytest.approx(-5_550.0, rel=REL)             # r = -1

    def test_design_factor_divides_ratings(self):
        pts = ApiEllipseEnvelope(geom(), design_factor=1.25).compute(n_points=10)
        assert pts[3, 1] == pytest.approx(5_964.188901725866 / 1.25, rel=REL)
        assert pts[8, 1] == pytest.approx(-6_390.202394706285 / 1.25, rel=REL)

    def test_zero_burst_rating_gives_zero_burst_branch(self):
        pts = ApiEllipseEnvelope(geom(burst_rating_psi=0.0), 1.0).compute(n_points=10)
        assert np.all(pts[:5, 1] == 0.0)
        assert pts[7, 1] == pytest.approx(-5_550.0, rel=REL)


# ---------------------------------------------------------------------------
# #6275: VME envelopes carry both hoop roots at every axial stress
# ---------------------------------------------------------------------------

# Odd n: rows 0..h-1 burst on grid -1 -> +1, rows h..2h-1 collapse on the
# same grid reversed, last row repeats row 0 (h = n // 2).
R_11 = [-1, -0.5, 0, 0.5, 1, 1, 0.5, 0, -0.5, -1, -1]


def _paired(pts):
    """Return (burst, collapse) rows paired by axial value, one grid for both."""
    h = len(pts) // 2
    burst, collapse = pts[:h], pts[h:2 * h][::-1]
    np.testing.assert_allclose(collapse[:, 0], burst[:, 0], rtol=0, atol=1e-6)
    if len(pts) % 2:
        np.testing.assert_array_equal(pts[-1], pts[0])
    return burst, collapse


class TestIsotropicVmeClosed:
    def test_both_roots_by_hand_at_half_yield(self):
        pts = IsotropicVmeEnvelope(geom(), design_factor=1.0).compute(n_points=10)
        area = math.pi / 4.0 * (7.0**2 - 6.276**2)
        np.testing.assert_allclose(
            pts[:, 0] / (80_000.0 * area), [-1, -0.5, 0, 0.5, 1, 1, 0.5, 0, -0.5, -1],
            rtol=0, atol=1e-12)
        # q = (r +/- sqrt(4 - 3 r^2)) / 2 ; dp = q x 8,725.5197 psi
        expected = [
            0.0,                 # r = -1, burst root (-1 + 1) / 2 = 0
            F_LOW * S_DP,        # r = -0.5, (-0.5 + 1.80277564) / 2 = 0.65138782
            S_DP,                # r = 0, q = 1
            F_HIGH * S_DP,       # r = +0.5, (0.5 + 1.80277564) / 2 = 1.15138782
            S_DP,                # r = +1, (1 + 1) / 2 = 1
            0.0,                 # r = +1, collapse root (1 - 1) / 2 = 0
            -F_LOW * S_DP,       # r = +0.5, (0.5 - 1.80277564) / 2 = -0.65138782
            -S_DP,               # r = 0
            -F_HIGH * S_DP,      # r = -0.5, (-0.5 - 1.80277564) / 2 = -1.15138782
            -S_DP,               # r = -1, (-1 - 1) / 2 = -1
        ]
        np.testing.assert_allclose(pts[:, 1], expected, rtol=1e-12, atol=1e-9)
        assert F_HIGH * S_DP == pytest.approx(10_046.457135992554, rel=REL)
        assert F_LOW * S_DP == pytest.approx(5_683.697268562603, rel=REL)

    def test_tension_and_compression_each_carry_burst_and_collapse(self):
        pts = IsotropicVmeEnvelope(geom(), design_factor=1.0).compute(n_points=11)
        axial, dp = pts[:, 0], pts[:, 1]
        for side in (axial < 0, axial > 0):
            assert np.any(side & (dp > 0)) and np.any(side & (dp < 0))

    @pytest.mark.parametrize("n_points", [10, 11, 80, 202])
    def test_every_point_on_vme_limit_and_each_axial_has_two_roots(self, n_points):
        df = 1.2
        pts = IsotropicVmeEnvelope(geom(), design_factor=df).compute(n_points=n_points)
        area = math.pi / 4.0 * (7.0**2 - 6.276**2)
        for f, dp in pts:
            vme = compute_vme_stress(f / area, dp / DP_PER_HOOP)
            assert vme == pytest.approx(80_000.0 / df, rel=1e-9)
        burst, collapse = _paired(pts)
        assert np.all(burst[:, 1] >= 0.0)
        assert np.all(collapse[:, 1] <= 0.0)

    def test_odd_count_pairs_both_limits_by_hand(self):
        # Review round 2: at 11 points the old split put 6 burst rows on
        # [-1, -0.6, -0.2, 0.2, 0.6, 1] and 5 collapse rows on
        # [1, 0.5, 0, -0.5, -1]; zero force had -7,271.266 psi and no burst row.
        df = 1.2
        pts = IsotropicVmeEnvelope(geom(), design_factor=df).compute(n_points=11)
        fy = 80_000.0 / df * math.pi / 4.0 * (7.0**2 - 6.276**2)   # 503,273.928 lbf
        assert fy == pytest.approx(503_273.927767, rel=1e-11)
        np.testing.assert_allclose(pts[:, 0] / fy, R_11, rtol=0, atol=1e-12)
        s = S_DP / df   # 7,271.266446 psi
        assert s == pytest.approx(7_271.266446, rel=1e-10)
        expected = [0.0, F_LOW * s, s, F_HIGH * s, s,
                    0.0, -F_LOW * s, -s, -F_HIGH * s, -s, 0.0]
        np.testing.assert_allclose(pts[:, 1], expected, rtol=1e-12, atol=1e-9)
        zero = np.abs(pts[:, 0]) < 1.0
        assert sorted(pts[zero, 1]) == pytest.approx([-s, s], rel=1e-12)

    @pytest.mark.parametrize("cls", ["iso", "aniso", "api"])
    @pytest.mark.parametrize("n_points", [5, 11, 81, 203])
    def test_odd_counts_pair_forces_for_every_envelope(self, cls, n_points):
        make = {"iso": lambda: IsotropicVmeEnvelope(geom(), 1.2),
                "aniso": lambda: AnisotropicVmeEnvelope(geom(), 1.05, 1.2),
                "api": lambda: ApiEllipseEnvelope(geom(), 1.2)}[cls]
        pts = make().compute(n_points=n_points)
        assert pts.shape == (n_points, 2)
        burst, collapse = _paired(pts)
        assert np.all(burst[:, 1] >= 0.0) and np.all(collapse[:, 1] <= 0.0)

    def test_closed_traversal_order(self):
        pts = IsotropicVmeEnvelope(geom(), design_factor=1.0).compute(n_points=10)
        assert np.all(np.diff(pts[:5, 0]) > 0)   # burst: compression -> tension
        assert np.all(np.diff(pts[5:, 0]) < 0)   # collapse: tension -> compression
        assert pts[4, 0] == pytest.approx(pts[5, 0], rel=REL)
        assert pts[0, 0] == pytest.approx(pts[-1, 0], rel=REL)

    def test_design_envelope_points_isotropic_is_closed(self):
        pts = design_envelope_points(geom(), n_points=10)["vme_isotropic"]
        assert pts[3, 1] == pytest.approx(F_HIGH * S_DP, rel=REL)
        assert pts[8, 1] == pytest.approx(-F_HIGH * S_DP, rel=REL)


class TestAnisotropicVmeClosed:
    def test_both_roots_by_hand(self):
        # Same normalised ellipse with q = sigma_t / Y_t, Y_t = 1.05 Y_a.
        pts = AnisotropicVmeEnvelope(geom(), yield_hoop_ratio=1.05,
                                     design_factor=1.0).compute(n_points=10)
        yt_dp = 1.05 * S_DP
        assert pts[3, 1] == pytest.approx(F_HIGH * yt_dp, rel=REL)    # 10,548.78 psi
        assert pts[3, 1] == pytest.approx(10_548.779992792182, rel=REL)
        assert pts[1, 1] == pytest.approx(F_LOW * yt_dp, rel=REL)
        assert pts[6, 1] == pytest.approx(-F_LOW * yt_dp, rel=REL)
        assert pts[8, 1] == pytest.approx(-F_HIGH * yt_dp, rel=REL)
        assert pts[7, 1] == pytest.approx(-yt_dp, rel=REL)

    @pytest.mark.parametrize("n_points", [10, 11, 80, 202])
    def test_every_point_on_anisotropic_limit(self, n_points):
        # (sa/Ya)^2 + (st/Yt)^2 - sa st/(Ya Yt) = 1, Ya = 80,000/DF, Yt = 1.05 Ya,
        # on both branches.
        df, ratio = 1.2, 1.05
        pts = AnisotropicVmeEnvelope(geom(), ratio, df).compute(n_points=n_points)
        area = math.pi / 4.0 * (7.0**2 - 6.276**2)
        ya = 80_000.0 / df
        yt = ratio * ya
        sa = pts[:, 0] / area
        st = pts[:, 1] / DP_PER_HOOP
        lhs = (sa / ya) ** 2 + (st / yt) ** 2 - sa * st / (ya * yt)
        np.testing.assert_allclose(lhs, 1.0, rtol=0, atol=1e-12)
        burst, collapse = _paired(pts)
        assert np.all(burst[:, 1] >= 0.0) and np.all(collapse[:, 1] <= 0.0)

    def test_isotropic_identity_does_not_hold_for_ratio_above_one(self):
        # Row 2 of compute(10): sa = 0 and st = Yt = 84,000 psi, so the
        # single-yield identity gives 84,000^2 = 1.1025 x 80,000^2, not S^2.
        pts = AnisotropicVmeEnvelope(geom(), 1.05, 1.0).compute(n_points=10)
        sa = pts[2, 0] / (math.pi / 4.0 * (7.0**2 - 6.276**2))
        st = pts[2, 1] / DP_PER_HOOP
        assert sa == pytest.approx(0.0, abs=1e-9)
        assert st == pytest.approx(84_000.0, rel=1e-12)
        assert (sa**2 + st**2 - sa * st) / 80_000.0**2 == pytest.approx(1.1025, rel=1e-12)

    def test_ratio_one_matches_isotropic(self):
        iso = IsotropicVmeEnvelope(geom(), 1.1).compute(n_points=12)
        aniso = AnisotropicVmeEnvelope(geom(), 1.0, 1.1).compute(n_points=12)
        np.testing.assert_allclose(aniso, iso, rtol=1e-12, atol=1e-9)

    def test_tension_and_compression_each_carry_burst_and_collapse(self):
        pts = AnisotropicVmeEnvelope(geom(), 1.05, 1.0).compute(n_points=11)
        axial, dp = pts[:, 0], pts[:, 1]
        for side in (axial < 0, axial > 0):
            assert np.any(side & (dp > 0)) and np.any(side & (dp < 0))


# ---------------------------------------------------------------------------
# Unusual inputs: NaN, zero, NumPy number types
# ---------------------------------------------------------------------------

class TestUnusualInputs:
    @pytest.mark.parametrize("field", ["od_in", "id_in", "smys_psi",
                                       "burst_rating_psi", "collapse_rating_psi"])
    def test_nan_geometry_rejected(self, field):
        with pytest.raises(ValueError, match=field):
            geom(**{field: float("nan")})

    @pytest.mark.parametrize("cls", [IsotropicVmeEnvelope, ApiEllipseEnvelope])
    @pytest.mark.parametrize("df", [float("nan"), 0.0, -1.0, float("inf")])
    def test_bad_design_factor_rejected(self, cls, df):
        with pytest.raises(ValueError, match="design_factor must be positive"):
            cls(geom(), design_factor=df)

    @pytest.mark.parametrize("ratio", [float("nan"), 0.0, float("inf")])
    def test_bad_yield_hoop_ratio_rejected(self, ratio):
        with pytest.raises(ValueError, match="yield_hoop_ratio must be positive"):
            AnisotropicVmeEnvelope(geom(), yield_hoop_ratio=ratio, design_factor=1.0)

    def test_negative_rating_rejected(self):
        with pytest.raises(ValueError, match="collapse_rating_psi"):
            geom(collapse_rating_psi=-1.0)

    @pytest.mark.parametrize("n_points", [
        0, 3, 2.5, True, np.timedelta64(10), np.timedelta64(5, "s"),
        np.timedelta64("NaT"),
    ])
    @pytest.mark.parametrize("cls", [IsotropicVmeEnvelope, ApiEllipseEnvelope])
    def test_bad_n_points_rejected(self, cls, n_points):
        with pytest.raises(ValueError, match="n_points"):
            cls(geom(), 1.0).compute(n_points=n_points)

    def test_int32_inputs_match_python(self):
        ref = design_envelope_points(geom(), design_factor=1.2, n_points=11,
                                     yield_hoop_ratio=1.05)
        g32 = TubularGeometry(
            od_in=np.float64(7.0), id_in=np.float64(6.276), smys_psi=np.int32(80_000),
            burst_rating_psi=np.int32(5_180), collapse_rating_psi=np.int32(5_550),
        )
        got = design_envelope_points(g32, design_factor=np.float64(1.2),
                                     n_points=np.int32(11), yield_hoop_ratio=np.float64(1.05))
        for key in ref:
            assert got[key].shape == (11, 2) and got[key].dtype == np.float64
            np.testing.assert_allclose(got[key], ref[key], rtol=1e-12, atol=1e-9)

    def test_numpy_scalar_inputs_match_python_floats(self):
        ref = design_envelope_points(geom(), design_factor=1.2, n_points=10,
                                     yield_hoop_ratio=1.05)
        np_geom = TubularGeometry(
            od_in=np.float64(7.0), id_in=np.float64(6.276), smys_psi=np.int64(80_000),
            burst_rating_psi=np.float64(5_180.0), collapse_rating_psi=np.int64(5_550),
        )
        got = design_envelope_points(np_geom, design_factor=np.float64(1.2),
                                     n_points=np.int64(10), yield_hoop_ratio=np.float64(1.05))
        assert got.keys() == ref.keys()
        for key in ref:
            assert got[key].dtype == np.float64
            np.testing.assert_allclose(got[key], ref[key], rtol=1e-12, atol=1e-9)
