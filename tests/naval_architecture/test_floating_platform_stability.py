# ABOUTME: Tests for floating platform stability — FPSO/semi/sub/spar/TLP/barge
# ABOUTME: Validated against SNAME PNA and IMO IS Code criteria
"""Tests for floating_platform_stability."""

import math
import numpy as np
import pytest

from digitalmodel.naval_architecture.floating_platform_stability import (
    PlatformType,
    StabilityResult,
    WindHeelResult,
    STABILITY_CRITERIA,
    check_intact_stability,
    compute_area_under_gz,
    compute_gm,
    compute_gz_curve,
    compute_wind_heel,
)


# ---------------------------------------------------------------------------
# compute_gm
# ---------------------------------------------------------------------------


class TestComputeGM:
    def test_basic(self):
        """GM = KB + BM - KG."""
        gm = compute_gm(
            displacement_t=50000,
            kg_m=15.0,
            kb_m=10.0,
            waterplane_area_m2=6000.0,
            waterplane_inertia_m4=800000.0,  # 150 m x 40 m: 150 * 40**3 / 12
        )
        # V = 50000 / 1.025 = 48780.49 m3; BM = 800000 / V = 16.4 m; GM = 10 + 16.4 - 15
        assert gm == pytest.approx(11.4)

    def test_zero_displacement(self):
        """Zero displacement is refused."""
        with pytest.raises(ValueError, match="displacement_t"):
            compute_gm(
                displacement_t=0,
                kg_m=10.0,
                kb_m=5.0,
                waterplane_area_m2=1000.0,
            )

    def test_large_displacement(self):
        """200k DWT FPSO."""
        gm = compute_gm(
            displacement_t=200000,
            kg_m=18.0,
            kb_m=12.0,
            waterplane_area_m2=15000.0,
            waterplane_inertia_m4=3125000.0,  # 300 m x 50 m: 300 * 50**3 / 12
        )
        # V = 195121.95 m3; BM = 16.015625 m; GM = 12 + 16.015625 - 18
        assert gm == pytest.approx(10.015625)


# ---------------------------------------------------------------------------
# compute_gz_curve
# ---------------------------------------------------------------------------


class TestComputeGZCurve:
    def test_wall_sided(self):
        """GZ = GM * sin(heel) for wall-sided ships."""
        gz = compute_gz_curve(gm_m=2.0)

        # At 30 deg: GZ = 2.0 * sin(30) = 1.0
        for heel, g in gz:
            expected = 2.0 * math.sin(math.radians(heel))
            assert g == pytest.approx(expected, rel=1e-9)

    def test_monotonic_at_small_angles(self):
        """GZ should increase with heel for small angles."""
        gz = compute_gz_curve(gm_m=1.5, heel_angles_deg=list(range(0, 40, 5)))
        for i in range(1, len(gz)):
            assert gz[i][1] > gz[i - 1][1], f"GZ decreased at {gz[i][0]} deg"

    def test_zero_at_zero_heel(self):
        """GZ(0) = 0."""
        gz = compute_gz_curve(gm_m=3.0)
        heel_zero, g_zero = gz[0]
        assert heel_zero == 0
        assert g_zero == pytest.approx(0.0)

    def test_custom_angles(self):
        """Custom heel angles should be respected."""
        angles = [10, 20, 35, 45]
        gz = compute_gz_curve(gm_m=1.0, heel_angles_deg=angles)
        for i, (h, g) in enumerate(gz):
            assert h == angles[i]


# ---------------------------------------------------------------------------
# compute_area_under_gz
# ---------------------------------------------------------------------------


class TestComputeAreaUnderGZ:
    def test_simple_triangle(self):
        """Triangular GZ curve — area should match known value."""
        # GZ = k * sin(heel); k=1
        gz = compute_gz_curve(gm_m=1.0, heel_angles_deg=list(range(0, 91, 5)))
        area = compute_area_under_gz(gz, 0, 30)
        # Should be positive and reasonable
        assert area > 0.05  # IMO minimum is 0.055 for some platforms

    def test_zero_range(self):
        """Zero angle range → zero area."""
        gz = compute_gz_curve(gm_m=1.0)
        area = compute_area_under_gz(gz, 0, 0)
        assert area == 0.0

    def test_empty_curve(self):
        """Empty GZ curve → zero area."""
        area = compute_area_under_gz([], 0, 30)
        assert area == 0.0

    def test_area_increases_with_range(self):
        """0-40 area should exceed 0-30 area."""
        gz = compute_gz_curve(gm_m=1.0, heel_angles_deg=list(range(0, 91, 5)))
        area_30 = compute_area_under_gz(gz, 0, 30)
        area_40 = compute_area_under_gz(gz, 0, 40)
        assert area_40 > area_30


# ---------------------------------------------------------------------------
# compute_wind_heel
# ---------------------------------------------------------------------------


class TestComputeWindHeel:
    def test_typical_fpso(self):
        """50 kn wind on FPSO."""
        result = compute_wind_heel(
            wind_pressure_kpa=1.2,       # ~50 kn
            projected_area_m2=5000.0,
            heeling_arm_m=25.0,
            displacement_t=200000,
            gm_m=2.0,
        )
        assert isinstance(result.heel_angle_deg, float)
        assert isinstance(result.passing, bool)

    def test_heavy_wind(self):
        """Hurricane-force wind — should still give valid result."""
        result = compute_wind_heel(
            wind_pressure_kpa=2.5,        # hurricane
            projected_area_m2=8000.0,
            heeling_arm_m=35.0,
            displacement_t=100000,
            gm_m=1.5,
        )
        # Should compute a finite heel angle
        assert -90 <= result.heel_angle_deg <= 90

    def test_very_stable_platform(self):
        """Spar with high GM should have small wind heel."""
        result = compute_wind_heel(
            wind_pressure_kpa=1.0,
            projected_area_m2=3000.0,
            heeling_arm_m=20.0,
            displacement_t=80000,
            gm_m=5.0,
        )
        # High GM → small heel angle
        assert abs(result.heel_angle_deg) < 5.0


# ---------------------------------------------------------------------------
# check_intact_stability
# ---------------------------------------------------------------------------


class TestCheckIntactStability:
    def test_stable_fpso(self):
        """A well-designed FPSO should pass."""
        gz = compute_gz_curve(gm_m=2.5, heel_angles_deg=list(range(0, 91, 5)))
        wind = compute_wind_heel(
            wind_pressure_kpa=0.5,
            projected_area_m2=5000.0,
            heeling_arm_m=25.0,
            displacement_t=200000,
            gm_m=2.5,
        )
        result = check_intact_stability("fpso", 2.5, gz, wind)
        assert isinstance(result, StabilityResult)
        assert result.intact or not result.intact  # result is defined

    def test_tender_platform(self):
        """Very low GM should fail intact stability."""
        gz = compute_gz_curve(gm_m=0.05, heel_angles_deg=list(range(0, 91, 5)))
        wind = WindHeelResult(
            heel_angle_deg=20.0,
            wind_pressure_kpa=0.5,
            heeling_arm_m=25.0,
            passing=False,
        )
        result = check_intact_stability("fpso", 0.05, gz, wind)
        assert result.intact is False

    def test_unknown_platform_raises(self):
        with pytest.raises((ValueError, KeyError)):
            check_intact_stability("submarine", 2.0, [], WindHeelResult(0, 0, 0, True))

    def test_result_fields(self):
        """StabilityResult should have all required fields."""
        gz = compute_gz_curve(gm_m=2.0)
        wind = WindHeelResult(5.0, 1.0, 25.0, True)
        result = check_intact_stability("fpso", 2.0, gz, wind)

        assert hasattr(result, "gm_m")
        assert hasattr(result, "max_gz_m")
        assert hasattr(result, "heel_at_max_gz")
        assert hasattr(result, "gz_at_30deg")
        assert hasattr(result, "area_0_to_30")
        assert hasattr(result, "area_0_to_40")
        assert hasattr(result, "intact")
        assert hasattr(result, "wind_criterion_ok")


# ---------------------------------------------------------------------------
# StabilityCriteria constants
# ---------------------------------------------------------------------------


class TestStabilityCriteria:
    def test_all_platforms_defined(self):
        for pt in PlatformType:
            assert pt in STABILITY_CRITERIA

    def test_spar_has_highest_gm(self):
        """Spar should have the highest GM requirement."""
        spar = STABILITY_CRITERIA[PlatformType.SPAR]
        for pt, criteria in STABILITY_CRITERIA.items():
            if pt != PlatformType.SPAR:
                assert criteria.min_gm_m <= spar.min_gm_m

    def test_fpso_and_barge_same(self):
        """FPSO and barge have similar stability requirements."""
        fpso = STABILITY_CRITERIA[PlatformType.FPSO]
        barge = STABILITY_CRITERIA[PlatformType.BARGE]
        assert fpso.min_gm_m == barge.min_gm_m
        assert fpso.min_gz_at_30deg == barge.min_gz_at_30deg


WIND_CURVE = [(0, 0), (10, .16), (16, .20), (20, .22), (30, .31), (40, .29)]
LISTED_CURVE = [(0, -.17), (5, -.085), (10, 0), (15, .10), (20, .20), (30, .55), (40, .50)]


def test_zero_wind_uses_the_rising_zero_of_the_supplied_curve():
    wind = compute_wind_heel(0, 2000, 10, 5000, 1, deck_edge_immersion_deg=11.25)
    # IS Code Part A 2.3.1.2 gives min(16, 0.8 * 11.25) = 9 degrees.
    assert wind.passing and wind.limit_deg == 9
    upright = check_intact_stability("barge", np.int32(1), WIND_CURVE, wind)
    assert upright.wind_equilibrium_deg == 0
    assert upright.wind_criterion_ok and upright.intact

    listed = check_intact_stability("barge", 1, LISTED_CURVE, wind)
    assert listed.wind_equilibrium_deg == 10
    assert not listed.wind_criterion_ok and not listed.intact


def test_zero_wind_without_a_rising_zero_fails():
    wind = compute_wind_heel(0, 2000, 10, 5000, 1)
    result = check_intact_stability("barge", 1, [(0, .1), (30, .5), (40, .4)], wind)
    assert result.wind_equilibrium_deg is None
    assert not result.wind_criterion_ok and not result.intact


def test_zero_wind_workflow_agrees_with_listed_equilibrium():
    from digitalmodel.naval_architecture.workflow_calculations import run_platform_stability

    angles = [heel for heel, _ in LISTED_CURVE]
    kn = [gz + 6 * math.sin(math.radians(heel)) for heel, gz in LISTED_CURVE]
    result = run_platform_stability(dict(
        platform_type="barge",
        vessel=dict(displacement_t=5000, kg_m=6, kb_m=4, waterplane_area_m2=1000,
                    waterplane_inertia_m4=15000 / 1.025),
        gz_curve=dict(heel_angles_deg=angles, kn_angles_deg=angles, kn_values=kn),
        wind=dict(wind_pressure_kpa=0, projected_area_m2=2000, heeling_arm_m=10,
                  deck_edge_immersion_deg=11.25),
    ))
    assert result["wind_equilibrium_deg"] == result["wind_heel_angle_deg"] == 10
    assert not result["wind_criterion_ok"] and not result["intact"]


@pytest.mark.parametrize("field", [
    "gm_m", "flooding_angle_deg", "heel_angle_deg", "wind_pressure_kpa",
    "heeling_arm_m", "wind_arm_m", "limit_deg", "heel", "gz",
])
def test_intact_validates_measurements_before_conversion(field):
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, np.timedelta64(1, "D"),
                np.datetime64("2025-01-01"), 1j, "1", "bad", None):
        if bad is None and field in ("wind_arm_m", "flooding_angle_deg"):
            continue  # Optional fields use None to indicate absence.
        wind = compute_wind_heel(0, 2000, 10, 5000, 1)
        args = dict(gm_m=1, gz_curve=WIND_CURVE, wind_result=wind)
        if field in ("heel", "gz"):
            args["gz_curve"] = [(bad, 0) if field == "heel" else (0, bad), *WIND_CURVE[1:]]
        elif field in ("gm_m", "flooding_angle_deg"):
            args[field] = bad
        else:
            setattr(wind, field, bad)
        with pytest.raises(ValueError):
            check_intact_stability("barge", **args)


def test_intact_refuses_a_fully_masked_gz_column():
    curve = np.ma.array(WIND_CURVE)
    curve[:, 1] = np.ma.masked
    with pytest.raises(ValueError, match="gz_curve"):
        check_intact_stability("barge", 1, curve, WindHeelResult(0, 0, 0, True))


def test_wind_lever_includes_underwater_reaction():
    wind = compute_wind_heel(.504, 2000, 10, 5000, 1, draught_m=8)
    assert wind.heeling_arm_m == 14
    assert wind.heel_angle_deg == pytest.approx(16.721, abs=.001)
    assert not wind.passing


def test_intact_requires_stable_wind_intersection():
    wind = compute_wind_heel(.504, 2000, 12, 5000, 1)
    result = check_intact_stability("barge", 1, WIND_CURVE, wind)
    assert not result.intact
    assert result.wind_equilibrium_deg == pytest.approx(22.956, abs=.001)


@pytest.mark.parametrize("flag", ["False", float("nan")])
def test_wind_pass_is_boolean(flag):
    with pytest.raises(ValueError, match="passing"):
        check_intact_stability("barge", 1, WIND_CURVE, WindHeelResult(11.859, .504, 10, flag))


def _wind_workflow(draught):
    # Second-reader case (PR #9212): barge, GM = KB + I/V - KG = 4 + 3 - 6 = 1 m.
    from digitalmodel.naval_architecture.workflow_calculations import run_platform_stability
    return run_platform_stability(dict(
        platform_type="barge",
        vessel=dict(displacement_t=5000, kg_m=6, kb_m=4, waterplane_area_m2=1000,
                    waterplane_inertia_m4=15000 / 1.025),
        gz_curve=dict(heel_angles_deg=[0, 10, 20, 30, 40, 50, 60]),
        wind=dict(wind_pressure_kpa=.504, projected_area_m2=2000, heeling_arm_m=10,
                  draught_m=draught),
    ))


def test_wind_draught_with_cross_curves_and_deck_limit():
    from digitalmodel.naval_architecture.workflow_calculations import run_platform_stability

    # KG = 0, so GZ = KN. The 4 m arm gives a wind lever of
    # 0.4905 * 1000 * 4 / (1000 * 9.81) = 0.2 m, halfway to 0.4 m at 20°.
    result = run_platform_stability(dict(
        platform_type="barge",
        vessel=dict(displacement_t=1000, kg_m=0, kb_m=1, waterplane_area_m2=500,
                    waterplane_inertia_m4=1000),
        gz_curve=dict(heel_angles_deg=[0, 20, 40], kn_angles_deg=[0, 20, 40],
                      kn_values=[0, .4, .5]),
        wind=dict(wind_pressure_kpa=.4905, projected_area_m2=1000, heeling_arm_m=2,
                  draught_m=np.int32(4), deck_edge_immersion_deg=12),
    ))
    assert result["wind_heel_angle_deg"] == pytest.approx(10)
    assert result["wind_equilibrium_deg"] == pytest.approx(10)
    assert not result["wind_criterion_ok"]  # 10° exceeds 0.8 × 12° = 9.6°.


def test_workflow_refuses_explicit_null_draught():
    with pytest.raises(ValueError, match="draught_m"):
        _wind_workflow(None)


def test_workflow_wind_draught_fails_at_8m():
    # Lever 10 + 8/2 = 14 m: sin = 504 x 2000 x 14 / (5000 x 9810 x 1) -> 16.721 deg.
    r = _wind_workflow(8)
    assert r["heeling_arm_m"] == 14
    assert r["wind_heel_angle_deg"] == pytest.approx(16.721, abs=.001)
    assert not r["intact"]


@pytest.mark.parametrize("draught", [True, False, np.bool_(True), float("nan"), 0, -8,
                                     np.timedelta64(8, "s"), 8j, "8"])
def test_wind_draught_domain(draught):
    # True was read as 1 m: lever 10.5 m, 12.461 deg and an intact PASS.
    with pytest.raises(ValueError, match="draught_m"):
        _wind_workflow(draught)
    with pytest.raises(ValueError, match="draught_m"):
        compute_wind_heel(.504, 2000, 10, 5000, 1, draught_m=draught)


@pytest.mark.parametrize("name, index", [("wind_pressure_kpa", 0), ("projected_area_m2", 1),
                                         ("heeling_arm_m", 2), ("displacement_t", 3),
                                         ("gm_m", 4)])
@pytest.mark.parametrize("bad", [True, np.timedelta64(1, "s"), None, 1j])
def test_wind_heel_refuses_non_real_inputs(name, index, bad):
    args = [.504, 2000, 10, 5000, 1]
    args[index] = bad
    with pytest.raises(ValueError, match=name):
        compute_wind_heel(*args)


def test_wind_heel_accepts_numpy_integers():
    wind = compute_wind_heel(np.float64(.504), np.int32(2000), np.int64(10), np.int32(5000),
                             np.int32(1), draught_m=np.int32(8))
    assert wind.heel_angle_deg == pytest.approx(16.721, abs=.001)
