"""Tests for pipeline pressure containment module (WRK-355).

TDD: tests written before implementation per mandatory TDD policy.

Covers:
- DNV-ST-F101: wall thickness sizing, system pressure test, MAOP, burst resistance,
  collapse check, propagating buckle check, combined loading check
- API RP 1111: external collapse, propagating buckle, internal pressure (burst),
  combined loading
- Config-driven YAML wall thickness sizing workflow
- Material library: X52, X60, X65, X70
- All pressures in MPa; dimensions in metres (SI throughout)
"""
from __future__ import annotations

import math
import os
import re
import textwrap
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.subsea.pipeline.pipeline_pressure import (
    # Constants
    GAMMA_SC,
    GAMMA_SC_BUCKLING,
    GAMMA_M,
    GAMMA_INC,
    ALPHA_U,
    DF_COLLAPSE,
    FP_ARRESTOR,
    MATERIAL_LIBRARY,
    # Data classes
    PipeGeometry,
    PipeMaterial,
    # DNV-ST-F101 functions
    dnv_wall_thickness,
    dnv_burst_resistance,
    dnv_pressure_containment_check,
    dnv_system_pressure_test,
    dnv_maop,
    dnv_containment_resistance_factor,
    api_arrestor_limit,
    dnv_collapse_pressure,
    dnv_external_collapse_check,
    dnv_propagating_buckle_pressure,
    dnv_propagating_buckle_check,
    dnv_combined_loading_check,
    # API RP 1111 functions
    api_water_pressure,
    api_elastic_collapse_pressure,
    api_collapse_pressure,
    api_external_collapse_check,
    api_propagating_buckle_pressure,
    api_propagating_buckle_check,
    api_internal_pressure_check,
    api_burst_pressure,
    api_combined_loading_check,
    api_combined_loading_internal_check,
    # Config-driven workflow
    WallThicknessSizingWorkflow,
    run_sizing_from_yaml,
)


# ---------------------------------------------------------------------------
# Shared fixtures
# ---------------------------------------------------------------------------

@pytest.fixture
def x65() -> PipeMaterial:
    """X65 material — SMYS 448 MPa, SMTS 531 MPa."""
    return PipeMaterial(name="X65", SMYS=448.0, SMTS=531.0)


@pytest.fixture
def x52() -> PipeMaterial:
    """X52 material — SMYS 358 MPa, SMTS 455 MPa."""
    return PipeMaterial(name="X52", SMYS=358.0, SMTS=455.0)


@pytest.fixture
def std_geom() -> PipeGeometry:
    """12-inch schedule 80 equivalent: OD=0.3239 m, WT=0.01905 m."""
    return PipeGeometry(OD=0.3239, WT=0.01905)


def _hand_f_cb(mat: PipeMaterial, temp_derating: float = 0.0) -> float:
    """f_cb = min(f_y, f_u / 1.15), f_y and f_u de-rated and multiplied by alpha_U = 0.96."""
    return min((mat.SMYS - temp_derating) * 0.96, (mat.SMTS - temp_derating) * 0.96 / 1.15)


def _hand_burst(t1: float, D: float, mat: PipeMaterial, temp_derating: float = 0.0) -> float:
    """DNV-ST-F101 Section 5 burst form (issue #4636 item 1), written out independently."""
    return 2.0 * t1 / (D - t1) * _hand_f_cb(mat, temp_derating) * 2.0 / math.sqrt(3.0)


def _hand_bare_wall(p_req: float, D: float, mat: PipeMaterial) -> float:
    """t1 that gives _hand_burst(t1) == p_req: t1 = p_req D / (4 f_cb / sqrt(3) + p_req)."""
    return p_req * D / (4.0 * _hand_f_cb(mat) / math.sqrt(3.0) + p_req)


# ---------------------------------------------------------------------------
# Module-level constants
# ---------------------------------------------------------------------------

class TestModuleConstants:
    """Published design constants are fixed."""

    def test_gamma_sc_has_three_safety_classes(self):
        assert set(GAMMA_SC.keys()) == {"low", "normal", "high"}

    def test_gamma_sc_low(self):
        assert GAMMA_SC["low"] == pytest.approx(1.046, abs=1e-6)

    def test_gamma_sc_normal(self):
        assert GAMMA_SC["normal"] == pytest.approx(1.138, abs=1e-6)

    def test_gamma_sc_high(self):
        assert GAMMA_SC["high"] == pytest.approx(1.308, abs=1e-6)

    def test_gamma_sc_buckling_row(self):
        """DNV-OS-F101 (2000/2005) Table 5-5, row "Other": 1.04, 1.14, 1.26 (#5713)."""
        assert GAMMA_SC_BUCKLING == {"low": 1.04, "normal": 1.14, "high": 1.26}

    def test_gamma_m(self):
        """Material resistance factor per DNV-ST-F101."""
        assert GAMMA_M == pytest.approx(1.15, abs=1e-9)

    def test_gamma_inc(self):
        """Incidental-to-design pressure ratio."""
        assert GAMMA_INC == pytest.approx(1.1, abs=1e-9)

    def test_alpha_u(self):
        """Material strength factor (usage factor)."""
        assert ALPHA_U == pytest.approx(0.96, abs=1e-9)

    def test_df_collapse(self):
        """API RP 1111 collapse design factor."""
        assert DF_COLLAPSE == pytest.approx(0.7, abs=1e-9)

    def test_propagation_design_factor(self):
        """API RP 1111 f_p: 0.80 (2009 Eq. (18); 1999 Eq. (9)). The unsourced 1.3 divisor is gone (#5704)."""
        assert FP_ARRESTOR == pytest.approx(0.80, abs=1e-9)
        import digitalmodel.subsea.pipeline.pipeline_pressure as pp
        assert not hasattr(pp, "DF_PROPAGATION")


# ---------------------------------------------------------------------------
# Material library
# ---------------------------------------------------------------------------

class TestMaterialLibrary:
    """MATERIAL_LIBRARY contains standard grades."""

    def test_x52_present(self):
        assert "X52" in MATERIAL_LIBRARY

    def test_x60_present(self):
        assert "X60" in MATERIAL_LIBRARY

    def test_x65_present(self):
        assert "X65" in MATERIAL_LIBRARY

    def test_x70_present(self):
        assert "X70" in MATERIAL_LIBRARY

    def test_canonical_strengths(self):
        # Yield and PSL2 tensile strengths in MPa from materials.grades.
        assert MATERIAL_LIBRARY == {
            "X52": PipeMaterial("X52", 360.0, 460.0),
            "X60": PipeMaterial("X60", 415.0, 520.0),
            "X65": PipeMaterial("X65", 450.0, 535.0),
            "X70": PipeMaterial("X70", 485.0, 570.0),
        }

    def test_sizing_yaml_lists_current_material_strengths(self):
        root = Path(__file__).resolve().parents[3]
        config = root / "config/input/pipeline_pressure_containment.yaml"
        rows = re.findall(
            r"#\s+(X\d+):\s+SMYS=(\d+)\s+SMTS=(\d+)",
            config.read_text(encoding="utf-8"),
        )
        assert {name: (int(y), int(t)) for name, y, t in rows} == {
            name: (mat.SMYS, mat.SMTS) for name, mat in MATERIAL_LIBRARY.items()
        }

    def test_x65_smts_gte_smys(self):
        m = MATERIAL_LIBRARY["X65"]
        assert m.SMTS >= m.SMYS

    def test_x70_smys_gt_x65_smys(self):
        assert MATERIAL_LIBRARY["X70"].SMYS > MATERIAL_LIBRARY["X65"].SMYS


# ---------------------------------------------------------------------------
# PipeGeometry dataclass
# ---------------------------------------------------------------------------

class TestPipeGeometry:
    """Geometry dataclass construction and validation."""

    def test_valid_geometry_created(self):
        geom = PipeGeometry(OD=0.3239, WT=0.01905)
        assert geom.OD == pytest.approx(0.3239)
        assert geom.WT == pytest.approx(0.01905)

    def test_od_must_be_positive(self):
        with pytest.raises(ValueError, match="OD"):
            PipeGeometry(OD=0.0, WT=0.01905)

    def test_wt_must_be_positive(self):
        with pytest.raises(ValueError, match="WT"):
            PipeGeometry(OD=0.3239, WT=0.0)

    def test_wt_less_than_od_over_2(self):
        """WT cannot equal or exceed the pipe radius."""
        with pytest.raises(ValueError):
            PipeGeometry(OD=0.3239, WT=0.3239)

    def test_d_over_t_property(self):
        geom = PipeGeometry(OD=0.3239, WT=0.01905)
        assert geom.D_over_t == pytest.approx(0.3239 / 0.01905, rel=1e-6)


# ---------------------------------------------------------------------------
# PipeMaterial dataclass
# ---------------------------------------------------------------------------

class TestPipeMaterial:
    """Material dataclass construction and validation."""

    def test_valid_material_created(self):
        mat = PipeMaterial(name="X65", SMYS=448.0, SMTS=531.0)
        assert mat.SMYS == pytest.approx(448.0)
        assert mat.SMTS == pytest.approx(531.0)

    def test_smys_must_be_positive(self):
        with pytest.raises(ValueError, match="SMYS"):
            PipeMaterial(name="bad", SMYS=0.0, SMTS=500.0)

    def test_smts_must_be_gte_smys(self):
        with pytest.raises(ValueError, match="SMTS"):
            PipeMaterial(name="bad", SMYS=500.0, SMTS=400.0)


# ---------------------------------------------------------------------------
# DNV-ST-F101: wall thickness sizing
# ---------------------------------------------------------------------------

class TestDnvWallThickness:
    """Minimum required wall thickness per DNV-ST-F101 pressure containment limit state.

    p_req  = (gamma_inc * p_d - p_e) * gamma_m * gamma_SC
    t_bare = p_req * D / (4 / sqrt(3) * f_cb + p_req), the inverse of the burst form
    t_min  = (t_bare + t_corr) / (1 - fab_tol_pct/100)
    """

    def test_returns_positive_thickness(self, x65):
        t_min = dnv_wall_thickness(
            p_d=20.0, p_e=0.0, D=0.3239, mat=x65, safety_class="normal"
        )
        assert t_min > 0.0

    def test_formula_no_allowances(self, x65):
        """Bare formula without corrosion or fabrication tolerance.

        t_bare = p_req * D / (4 / sqrt(3) * f_cb + p_req),
        p_req = (gamma_inc * p_d - p_e) * gamma_m * gamma_SC
        """
        p_d = 20.0
        p_e = 0.0
        D = 0.3239
        gsc = GAMMA_SC["normal"]

        expected = _hand_bare_wall((p_d * GAMMA_INC - p_e) * GAMMA_M * gsc, D, x65)
        result = dnv_wall_thickness(
            p_d=p_d, p_e=p_e, D=D, mat=x65, safety_class="normal",
            t_corr=0.0, fab_tol_pct=0.0,
        )
        assert result == pytest.approx(expected, rel=1e-6)

    def test_corrosion_allowance_increases_t_min(self, x65):
        base = dnv_wall_thickness(
            p_d=20.0, p_e=0.0, D=0.3239, mat=x65,
            safety_class="normal", t_corr=0.0, fab_tol_pct=0.0,
        )
        with_corr = dnv_wall_thickness(
            p_d=20.0, p_e=0.0, D=0.3239, mat=x65,
            safety_class="normal", t_corr=0.003, fab_tol_pct=0.0,
        )
        assert with_corr > base

    def test_fabrication_tolerance_increases_t_min(self, x65):
        base = dnv_wall_thickness(
            p_d=20.0, p_e=0.0, D=0.3239, mat=x65,
            safety_class="normal", t_corr=0.0, fab_tol_pct=0.0,
        )
        with_tol = dnv_wall_thickness(
            p_d=20.0, p_e=0.0, D=0.3239, mat=x65,
            safety_class="normal", t_corr=0.0, fab_tol_pct=12.5,
        )
        assert with_tol > base

    def test_high_safety_class_gives_thicker_wall(self, x65):
        t_normal = dnv_wall_thickness(
            p_d=20.0, p_e=0.0, D=0.3239, mat=x65, safety_class="normal"
        )
        t_high = dnv_wall_thickness(
            p_d=20.0, p_e=0.0, D=0.3239, mat=x65, safety_class="high"
        )
        assert t_high > t_normal

    def test_external_pressure_reduces_t_min(self, x65):
        t_no_ext = dnv_wall_thickness(
            p_d=20.0, p_e=0.0, D=0.3239, mat=x65, safety_class="normal"
        )
        t_with_ext = dnv_wall_thickness(
            p_d=20.0, p_e=2.0, D=0.3239, mat=x65, safety_class="normal"
        )
        assert t_with_ext < t_no_ext

    @pytest.mark.parametrize("t_corr", [0.0, 0.004])
    def test_external_overpressure_needs_no_burst_wall(self, x65, t_corr):
        # With zero mill tolerance, only the corrosion allowance remains.
        result = dnv_wall_thickness(
            p_d=2.0, p_e=10.0, D=0.5, mat=x65, t_corr=t_corr, fab_tol_pct=0.0,
        )
        assert result == pytest.approx(t_corr)

    @pytest.mark.parametrize("value", [-0.004, float("nan"), float("inf"),
                                       -float("inf"), "", [], None])
    def test_sizing_rejects_invalid_corrosion_allowance(self, x65, value):
        with pytest.raises(ValueError, match="t_corr"):
            dnv_wall_thickness(20.0, 0.0, 0.5, x65, t_corr=value)

    @pytest.mark.parametrize("value", [-12.5, 100.0, 101.0, float("nan"),
                                       float("inf"), -float("inf"), "", [], None])
    def test_sizing_rejects_invalid_fabrication_tolerance(self, x65, value):
        with pytest.raises(ValueError, match="fab_tol_pct"):
            dnv_wall_thickness(20.0, 0.0, 0.5, x65, fab_tol_pct=value)

    @pytest.mark.parametrize("t_corr", [0.0, 0.004])
    @pytest.mark.parametrize("tolerance", [0.0, 12.5, 50.0])
    def test_sizing_allowance_boundaries_match_closed_form(
        self, x65, t_corr, tolerance,
    ):
        # Substitute directly into the existing sizing equation, with no calls
        # to another sizing or resistance function for the reference value.
        bare = _hand_bare_wall(20.0 * GAMMA_INC * GAMMA_M * GAMMA_SC["normal"], 0.5, x65)
        expected = (bare + t_corr) / (1.0 - tolerance / 100.0)
        result = dnv_wall_thickness(
            20.0, 0.0, 0.5, x65, t_corr=t_corr, fab_tol_pct=tolerance,
        )
        assert result == pytest.approx(expected)

    @pytest.mark.parametrize("t_corr", [0.0, 0.004])
    def test_tolerance_just_below_100_refuses_wall_beyond_half_diameter(self, x65, t_corr):
        # #6172: the closed form gives t_min ~ 1e14 m here, far beyond D/2 = 0.25 m.
        with pytest.raises(ValueError, match="D/2"):
            dnv_wall_thickness(
                20.0, 0.0, 0.5, x65, t_corr=t_corr,
                fab_tol_pct=math.nextafter(100.0, 0.0),
            )

    @pytest.mark.parametrize("pressure", [0.0, 10.0])
    def test_zero_net_pressure_returns_only_allowance(self, x65, pressure):
        # Net pressure p_li - p_e = gamma_inc * p_d - p_e is zero here.
        assert dnv_wall_thickness(
            pressure, pressure * GAMMA_INC, 0.5, x65, t_corr=0.004, fab_tol_pct=12.5,
        ) == pytest.approx(0.004 / (1.0 - 0.125))

    @pytest.mark.parametrize("p_d, p_e", [(10.0, 10.5), (20.0, 5.0275)])
    def test_external_pressure_credited_once_per_eq_5_6(self, x65, p_d, p_e):
        # DNV-ST-F101 Eq. 5.6: p_li - p_e <= p_b(t1) / (gamma_m * gamma_SC),
        # p_li = gamma_inc * p_d. p_e is not multiplied by gamma_inc.
        bare = _hand_bare_wall((GAMMA_INC * p_d - p_e) * GAMMA_M * GAMMA_SC["normal"], 0.5, x65)
        result = dnv_wall_thickness(p_d, p_e, 0.5, x65, t_corr=0.0, fab_tol_pct=0.0)
        assert bare > 0.0
        assert result == pytest.approx(bare)

    @pytest.mark.parametrize("t_corr, tolerance", [(0.001, 12.5), (0.004, 8.0)])
    def test_sized_wall_leaves_bare_wall_after_allowances(self, x65, t_corr, tolerance):
        # t1 = t * (1 - tol) - t_corr (dnv_burst_resistance definition) must
        # recover the bare pressure-containment wall exactly.
        bare = dnv_wall_thickness(20.0, 5.0, 0.3239, x65, t_corr=0.0, fab_tol_pct=0.0)
        t_nom = dnv_wall_thickness(
            20.0, 5.0, 0.3239, x65, t_corr=t_corr, fab_tol_pct=tolerance,
        )
        t1 = t_nom * (1.0 - tolerance / 100.0) - t_corr
        assert t1 == pytest.approx(bare)

    @pytest.mark.parametrize("safety_class", ["low", "normal", "high"])
    def test_sized_wall_burst_meets_eq_5_6_demand(self, x65, safety_class):
        # Round trip (#4636): the burst resistance of the sized wall equals the
        # factored demand (gamma_inc p_d - p_e) gamma_m gamma_SC.
        t_nom = dnv_wall_thickness(20.0, 3.0, 0.3239, x65, safety_class=safety_class,
                                   t_corr=0.002, fab_tol_pct=12.5)
        demand = (20.0 * GAMMA_INC - 3.0) * GAMMA_M * dnv_containment_resistance_factor(safety_class)
        p_b = dnv_burst_resistance(0.3239, t_nom, x65, t_fab_neg=12.5, t_corr=0.002)
        assert p_b == pytest.approx(demand, rel=1e-12)

    def test_invalid_safety_class_raises(self, x65):
        with pytest.raises(ValueError):
            dnv_wall_thickness(
                p_d=20.0, p_e=0.0, D=0.3239, mat=x65, safety_class="ultra"
            )

    def test_combined_allowances_formula(self, x65):
        """With corrosion and fabrication: t_req = (t_bare + t_corr) / (1 - fab_fraction)."""
        p_d, p_e, D = 15.0, 1.0, 0.508
        t_corr = 0.003
        fab_tol_pct = 12.5

        t_bare = dnv_wall_thickness(
            p_d=p_d, p_e=p_e, D=D, mat=x65,
            safety_class="normal", t_corr=0.0, fab_tol_pct=0.0,
        )
        result = dnv_wall_thickness(
            p_d=p_d, p_e=p_e, D=D, mat=x65,
            safety_class="normal", t_corr=t_corr, fab_tol_pct=fab_tol_pct,
        )
        # t_min_nominal = (t_bare + t_corr) / (1 - fab_tol_pct/100)
        expected = (t_bare + t_corr) / (1.0 - fab_tol_pct / 100.0)
        assert result == pytest.approx(expected, rel=1e-5)

    # --- #6173: pressure and diameter inputs -------------------------------

    @pytest.mark.parametrize(
        "p_d, p_e, D, name",
        [
            (math.nan, 0.0, 0.5, "p_d"),
            (-5.0, 0.0, 0.5, "p_d"),
            (math.inf, 0.0, 0.5, "p_d"),
            (10.0, math.nan, 0.5, "p_e"),
            (10.0, -5.0, 0.5, "p_e"),
            (10.0, 0.0, 0.0, "D"),
            (10.0, 0.0, -0.5, "D"),
            (10.0, 0.0, math.nan, "D"),
            (10.0, 0.0, math.inf, "D"),
            (True, 0.0, 0.5, "p_d"),
            (None, 0.0, 0.5, "p_d"),
            ("10", 0.0, 0.5, "p_d"),
        ],
    )
    def test_refuses_invalid_pressure_or_diameter(self, x65, p_d, p_e, D, name):
        with pytest.raises(ValueError, match=rf"^{name} "):
            dnv_wall_thickness(p_d, p_e, D, x65, "normal", t_corr=0.003, fab_tol_pct=12.5)

    def test_zero_design_pressure_gives_allowance_only_wall(self, x65):
        """Documented: p_d = 0 is allowed and returns the allowance-only wall."""
        t = dnv_wall_thickness(0.0, 0.0, 0.5, x65, "normal", t_corr=0.003, fab_tol_pct=12.5)
        assert t == pytest.approx(0.003 / 0.875, rel=1e-12)

    @pytest.mark.parametrize("kind", [np.int32, np.int64, np.float32, np.float64])
    def test_numpy_scalars_match_python_floats(self, x65, kind):
        expected = dnv_wall_thickness(10.0, 0.0, 0.5, x65, "normal", t_corr=0.003)
        result = dnv_wall_thickness(kind(10), kind(0), 0.5, x65, "normal", t_corr=0.003)
        assert result == pytest.approx(expected, rel=1e-12)
        assert result == pytest.approx(0.0115924531371973, rel=1e-12)

    # --- #6172: a required wall at or above D/2 is not a pipe --------------

    def test_refuses_wall_at_or_above_half_diameter_from_pressure(self):
        """Issue #6172 case 1: hand check t = 0.0300282 m > D/2 = 0.025 m."""
        mat = PipeMaterial("synthetic-155/155", 155.0, 155.0)  # test values, not grade data
        with pytest.raises(ValueError, match=r"D/2.*p_d=200\.0.*D=0\.05"):
            dnv_wall_thickness(200.0, 0.0, 0.05, mat, "high", t_corr=0.0, fab_tol_pct=12.5)

    def test_refuses_wall_at_or_above_half_diameter_from_corrosion(self):
        """Issue #6172 case 2: the corrosion allowance alone exceeds D/2."""
        mat = PipeMaterial("synthetic-245/300", 245.0, 300.0)  # test values, not grade data
        with pytest.raises(ValueError, match=r"D/2.*t_corr=0\.025"):
            dnv_wall_thickness(0.5, 0.0, 0.01, mat, "normal", t_corr=0.025, fab_tol_pct=0.0)

    def test_wall_just_below_half_diameter_is_returned(self, x65):
        """A thick but hollow wall is returned as a geometry only (no check claimed).

        p_d = 0 leaves no pressure wall, so the effective wall t - t_corr is 0 and
        dnv_pressure_containment_check refuses it; see the next test for a check.
        """
        D = 0.05
        t = dnv_wall_thickness(0.0, 0.0, D, x65, "normal", t_corr=0.0245, fab_tol_pct=0.0)
        assert t == pytest.approx(0.0245) and 2.0 * t < D

    def test_thick_wall_below_half_diameter_passes_its_own_check(self, x65):
        """#6209 read, point 2: a thick returned wall with a positive effective wall.

        Hand check, X65, p_d = 10 MPa, D = 0.05 m, t_corr = 0.024 m, no tolerance:
        q = 1.1 x 10 x 1.15 x 1.138 = 14.3957 MPa; f_cb = 0.96 x 448 = 430.08 MPa;
        t1 = 0.05 x 14.3957 / (14.3957 + 4 x 430.08 / sqrt(3)) = 0.000714339649504764 m;
        t = 0.024714339649504764 m, 2t = 0.0494287 m < D. The check at
        p_li = 11 MPa gives p_b = 14.3957, allowable 14.3957 / 1.3087 = 11.0, u = 1.
        """
        D, t_corr = 0.05, 0.024
        t = dnv_wall_thickness(10.0, 0.0, D, x65, "normal", t_corr=t_corr, fab_tol_pct=0.0)
        assert t == pytest.approx(0.024714339649504764, rel=1e-12)
        assert 2.0 * t < D and t - t_corr > 0.0
        result = dnv_pressure_containment_check(
            GAMMA_INC * 10.0, D, t, x65, "normal", t_corr=t_corr, t_fab_neg=0.0,
        )
        assert result["p_b"] == pytest.approx(14.3957, rel=1e-12)
        assert result["p_b_allowable"] == pytest.approx(11.0, rel=1e-12)
        assert result["utilization"] == pytest.approx(1.0, rel=1e-12)
        assert result["pass"] is True

    # --- #6209 read, point 1: overflow must not return NaN -----------------

    @pytest.mark.parametrize(
        "p_d, p_e, D",
        [
            (1.6e308, 0.0, 0.5),                      # review case: q overflows
            (np.float64(1.6e308), np.int64(0), 0.5),  # same, NumPy scalars
            (1.7e308, 1.7e308, 0.5),                  # 1.1 p_d overflows before p_e
            (1.6e308, 0.0, 1.0e300),                  # q and D both huge
        ],
    )
    def test_overflowing_pressure_is_refused_not_nan(self, x65, p_d, p_e, D):
        # In real arithmetic t1 -> D as q -> inf, so the wall is beyond D/2.
        with pytest.raises(ValueError, match=r"D/2.*p_d=1\.[67]e\+308"):
            dnv_wall_thickness(p_d, p_e, D, x65)

    def test_largest_int64_pressure_is_refused_with_finite_wall(self, x65):
        # q = 1.1 x 9.223e18 x 1.15 x 1.138 = 1.328e19 MPa; t1 = 0.5 / (1 + 993.2 / q)
        # = 0.5 m to 1e-16, so t = (0.5 + 0.001) / 0.875 = 0.5726 m > 0.25 m.
        with pytest.raises(ValueError, match=r"t_min=0\.5725714285714\d*"):
            dnv_wall_thickness(np.int64(np.iinfo(np.int64).max), np.int32(0), 0.5, x65)

    # --- #6260 read, point 1: a tiny positive demand must not give zero ----
    # q = 1e-306 x 1.1 x 1.15 x 1.138 = 1.43957e-306 MPa, k = 4/sqrt(3) x 430.08
    # = 993.227215092297 MPa; k/q = 6.9e308 overflows, so D/(1 + k/q) gave 0.
    # Decimal reference t1 = D q / (k + q) with the exact binary value of 1e-306.

    @pytest.mark.parametrize(
        "p_d, p_e, D, expected",
        [
            (1e-306, 0.0, 1.0, 1.4493863822148953e-309),               # review case
            (np.float64(1e-306), np.int32(0), np.int32(1), 1.4493863822148953e-309),
            (1e-306, 0.0, 1.0e300, 1.4493863822148954e-9),             # q tiny, D huge
        ],
    )
    def test_tiny_positive_demand_gives_positive_wall(self, x65, p_d, p_e, D, expected):
        t = dnv_wall_thickness(p_d, p_e, D, x65, "normal", 0.0, 0.0)
        assert t > 0.0
        assert t == pytest.approx(expected, rel=1e-14, abs=0.0)

    def test_tiny_positive_demand_wall_passes_the_check(self, x65):
        t = dnv_wall_thickness(1e-306, 0.0, 1.0, x65, "normal", 0.0, 0.0)
        result = dnv_pressure_containment_check(1.1e-306, 1.0, t, x65)
        assert result["pass"] is True
        assert result["utilization"] == pytest.approx(1.0, rel=1e-12)

    @pytest.mark.parametrize("D", [1.0, 1.0e-10])
    def test_positive_demand_wall_underflowing_to_zero_is_refused(self, x65, D):
        # p_d = 5e-324 (smallest subnormal): t1 = D q / (k + q) is below the
        # smallest float, so the wall would round to 0 for a positive demand.
        with pytest.raises(ValueError, match=r"t_min=0\.0 .*zero for a positive"):
            dnv_wall_thickness(5e-324, 0.0, D, x65, "normal", 0.0, 0.0)

    def test_ordinary_wall_matches_the_base_expression_bitwise(self, x65):
        # Restoring t1 = q D / (k + q) for finite q leaves main's results unchanged:
        # main gives 0.010911602384998696 m for this case (second reader's note).
        assert dnv_wall_thickness(12.0, 0.0, 0.5, x65) == 0.010911602384998696


# ---------------------------------------------------------------------------
# DNV-ST-F101: burst resistance
# ---------------------------------------------------------------------------

class TestDnvBurstResistance:
    """Pressure-containment burst resistance, DNV-ST-F101 Section 5 (#4636 item 1).

    p_b(t1) = 2 t1 / (D - t1) * f_cb * 2 / sqrt(3), f_cb = min(f_y, f_u / 1.15)
    """

    def test_returns_positive_value(self, std_geom, x65):
        p_b = dnv_burst_resistance(
            D=std_geom.OD, t_nom=std_geom.WT, mat=x65
        )
        assert p_b > 0.0

    def test_formula_no_deductions(self, x65):
        OD = 0.3239
        WT = 0.01905
        expected = _hand_burst(WT, OD, x65)

        result = dnv_burst_resistance(
            D=OD, t_nom=WT, mat=x65,
            t_fab_neg=0.0, t_corr=0.0, temp_derating=0.0,
        )
        assert result == pytest.approx(expected, rel=1e-6)

    def test_hand_value_x65_12_inch(self, x65):
        # f_cb = min(448 x 0.96, 531 x 0.96 / 1.15) = 430.08 MPa;
        # p_b = 2 x 0.01905 / (0.3239 - 0.01905) x 430.08 x 2 / sqrt(3) = 62.0665 MPa.
        # The previous form 2 (t/D) min(SMYS, 0.9 SMTS) gave 52.6977 MPa.
        assert dnv_burst_resistance(0.3239, 0.01905, x65) == pytest.approx(62.0665, rel=1e-5)

    def test_tensile_strength_governs_f_cb(self):
        # SMTS / 1.15 < SMYS: f_cb = 500 x 0.96 / 1.15 = 417.391 MPa.
        mat = PipeMaterial(name="high-Y/T", SMYS=450.0, SMTS=500.0)
        expected = 2.0 * 0.02 / (0.5 - 0.02) * (500.0 * 0.96 / 1.15) * 2.0 / math.sqrt(3.0)
        assert dnv_burst_resistance(0.5, 0.02, mat) == pytest.approx(expected, rel=1e-12)

    def test_allowances_and_derating_follow_t1_and_f_cb(self, x65):
        t1 = 0.01905 * (1.0 - 0.125) - 0.003
        expected = _hand_burst(t1, 0.3239, x65, temp_derating=30.0)
        result = dnv_burst_resistance(0.3239, 0.01905, x65, t_fab_neg=12.5,
                                      t_corr=0.003, temp_derating=30.0)
        assert result == pytest.approx(expected, rel=1e-12)

    def test_fabrication_tolerance_reduces_p_b(self, x65):
        p_no_tol = dnv_burst_resistance(
            D=0.3239, t_nom=0.01905, mat=x65, t_fab_neg=0.0
        )
        p_with_tol = dnv_burst_resistance(
            D=0.3239, t_nom=0.01905, mat=x65, t_fab_neg=12.5
        )
        assert p_with_tol < p_no_tol

    def test_corrosion_allowance_reduces_p_b(self, x65):
        p_no_corr = dnv_burst_resistance(
            D=0.3239, t_nom=0.01905, mat=x65, t_corr=0.0
        )
        p_with_corr = dnv_burst_resistance(
            D=0.3239, t_nom=0.01905, mat=x65, t_corr=0.003
        )
        assert p_with_corr < p_no_corr

    def test_temp_derating_reduces_p_b(self, x65):
        p_no_derating = dnv_burst_resistance(
            D=0.3239, t_nom=0.01905, mat=x65, temp_derating=0.0
        )
        p_with_derating = dnv_burst_resistance(
            D=0.3239, t_nom=0.01905, mat=x65, temp_derating=30.0
        )
        assert p_with_derating < p_no_derating


# ---------------------------------------------------------------------------
# DNV-ST-F101: pressure containment check
# ---------------------------------------------------------------------------

class TestDnvPressureContainmentCheck:
    """Local incidental pressure vs. burst resistance."""

    def test_pass_below_limit(self, x65):
        result = dnv_pressure_containment_check(
            p_li=10.0, D=0.3239, t_nom=0.01905, mat=x65, safety_class="normal"
        )
        assert result["pass"] is True

    def test_fail_above_limit(self, x65):
        result = dnv_pressure_containment_check(
            p_li=500.0, D=0.3239, t_nom=0.01905, mat=x65, safety_class="normal"
        )
        assert result["pass"] is False

    def test_utilization_at_unity_is_limit(self, x65):
        """When p_li equals the allowable pressure, utilization == 1.0."""
        D = 0.3239
        t_nom = 0.01905
        p_b = dnv_burst_resistance(D=D, t_nom=t_nom, mat=x65)
        p_b_allowable = p_b / (GAMMA_M * GAMMA_SC["normal"])
        result = dnv_pressure_containment_check(
            p_li=p_b_allowable, D=D, t_nom=t_nom, mat=x65, safety_class="normal"
        )
        assert result["utilization"] == pytest.approx(1.0, rel=1e-5)

    def test_result_contains_p_b_and_allowable(self, x65):
        result = dnv_pressure_containment_check(
            p_li=15.0, D=0.3239, t_nom=0.01905, mat=x65, safety_class="normal"
        )
        assert "p_b" in result
        assert "p_b_allowable" in result
        assert result["p_b"] > 0.0
        # DNV-OS-F101 (October 2013) Tables 5-2 and 5-3: 1.15 and 1.138.
        assert result["p_b_allowable"] == pytest.approx(
            result["p_b"] / (1.15 * 1.138), rel=1e-6
        )

    @pytest.mark.parametrize(
        "safety_class, allowable", [("low", 35.07), ("normal", 33.20), ("high", 28.88)],
    )
    def test_allowable_follows_safety_class(self, safety_class, allowable):
        """#5151: 508 mm x 22.2 mm X65, 1 mm wall tolerance, hand values of
        p_b(t1) / (gamma_m gamma_SC), DNV-OS-F101 (October 2013) Eq. 5.6 and 5.8.

        p_b = 2 * 21.2 / (508 - 21.2) * 0.96 * 450 * 2 / sqrt(3) = 43.448 MPa.
        Class low has the system pressure test: 43.448 / (1.15 x 1.046 x 1.03).
        """
        mat = PipeMaterial(name="X65", SMYS=450.0, SMTS=531.0)
        result = dnv_pressure_containment_check(
            p_li=30.0, D=0.508, t_nom=0.0222, mat=mat, safety_class=safety_class,
            t_fab_neg=100.0 / 22.2,
        )
        assert result["p_b"] == pytest.approx(43.448, abs=0.001)
        assert result["p_b_allowable"] == pytest.approx(allowable, abs=0.005)
        assert result["utilization"] == pytest.approx(30.0 / allowable, abs=0.001)
        assert result["pass"] is (allowable > 30.0)

    def test_external_pressure_is_credited_once(self, x65):
        """Eq. 5.6 limits p_li - p_e; a net external pressure uses no capacity."""
        args = dict(D=0.508, t_nom=0.0222, mat=x65)
        net = dnv_pressure_containment_check(p_li=20.0, **args)
        credited = dnv_pressure_containment_check(p_li=30.0, p_e=10.0, **args)
        assert credited["utilization"] == pytest.approx(net["utilization"])
        outside = dnv_pressure_containment_check(p_li=5.0, p_e=10.0, **args)
        assert outside["utilization"] == 0.0
        assert outside["pass"] is True

    @pytest.mark.parametrize("field, value", [
        ("p_li", float("nan")), ("p_li", float("inf")),
        ("p_e", float("nan")), ("p_e", float("inf")), ("p_e", -1.0),
    ])
    def test_rejects_invalid_pressure(self, x65, field, value):
        args = {"p_li": 20.0, "D": 0.508, "t_nom": 0.0222, "mat": x65, field: value}
        with pytest.raises(ValueError, match=field):
            dnv_pressure_containment_check(**args)


# ---------------------------------------------------------------------------
# DNV-ST-F101: system pressure test
# ---------------------------------------------------------------------------

class TestDnvSystemPressureTest:
    """System pressure test: p_test = alpha_spt x gamma_inc x p_d (#5791)."""

    def test_docstring_marks_factors_and_clauses_assumed(self):
        # Round-2 review point 1: the 1.155 p_d minimum rests on unverified
        # factors, so the public API must not present it as established.
        doc = " ".join(dnv_system_pressure_test.__doc__.split())
        assert "OS-F101 (October 2013)" in doc
        assert "ASSUMED, pending verification" in doc
        assert "not an established DNV minimum" in doc
        assert "ST-F101" not in doc

    def test_default_is_alpha_spt_times_incidental(self):
        """DNV-OS-F101 (2013) Table 5-9, normal (medium): 1.05 x 1.10 x 20 = 23.1 MPa."""
        p_test = dnv_system_pressure_test(p_d=20.0)
        assert p_test == pytest.approx(23.1, rel=1e-12)

    @pytest.mark.parametrize("safety_class, expected", [
        ("low", 1.03 * 1.10 * 20.0),   # 22.66 MPa
        ("normal", 23.1),
        ("high", 23.1),
    ])
    def test_alpha_spt_by_safety_class(self, safety_class, expected):
        assert dnv_system_pressure_test(20.0, safety_class=safety_class) == pytest.approx(
            expected, rel=1e-12
        )

    def test_unknown_safety_class_rejected(self):
        with pytest.raises(ValueError, match="safety_class"):
            dnv_system_pressure_test(20.0, safety_class="medium-high")

    def test_custom_factor(self):
        p_test = dnv_system_pressure_test(p_d=20.0, factor=1.5)
        assert p_test == pytest.approx(1.5 * 20.0, rel=1e-9)

    def test_positive_p_d_required(self):
        with pytest.raises(ValueError):
            dnv_system_pressure_test(p_d=0.0)

    def test_p_test_always_greater_than_p_d(self):
        p_d = 15.0
        assert dnv_system_pressure_test(p_d=p_d) > p_d

    def test_hoop_stress_at_test_pressure(self, x65):
        """Hoop stress at test pressure must be <= 0.96 * SMYS."""
        OD = 0.3239
        WT = 0.01905
        p_d = 15.0
        p_test = dnv_system_pressure_test(p_d=p_d)
        hoop_stress = p_test * OD / (2.0 * WT)
        assert hoop_stress <= ALPHA_U * x65.SMYS


# ---------------------------------------------------------------------------
# DNV-ST-F101: MAOP
# ---------------------------------------------------------------------------

class TestDnvMaop:
    """Maximum Allowable Operating Pressure."""

    def test_returns_positive_value(self, x65):
        maop_val = dnv_maop(
            D=0.3239, t_nom=0.01905, mat=x65, safety_class="normal"
        )
        assert maop_val > 0.0

    def test_formula_maop(self, x65):
        """MAOP = p_b / (gamma_inc * gamma_m * gamma_sc)."""
        D = 0.3239
        t_nom = 0.01905
        p_b = dnv_burst_resistance(D=D, t_nom=t_nom, mat=x65)
        gsc = GAMMA_SC["normal"]
        expected = p_b / (GAMMA_INC * GAMMA_M * gsc)
        result = dnv_maop(D=D, t_nom=t_nom, mat=x65, safety_class="normal")
        assert result == pytest.approx(expected, rel=1e-6)

    def test_low_class_includes_system_pressure_test(self):
        """DNV-OS-F101 (2013) Table 5-3 note 2: 1.046 x 1.03 = 1.07738 in class low.

        0.5 m x 0.02 m, 450/500 MPa: f_cb = 500 x 0.96 / 1.15 = 417.391 MPa,
        p_b = 2 x 0.02 / 0.48 x 417.391 x 2 / sqrt(3) = 40.1635 MPa,
        MAOP = 40.1635 / (1.1 x 1.15 x 1.07738) = 29.4695 MPa; 30.3535 without the test.
        """
        mat = PipeMaterial("x", 450.0, 500.0)
        assert dnv_maop(0.5, 0.02, mat, "low") == pytest.approx(29.4695, abs=1e-4)
        assert dnv_containment_resistance_factor("low") == pytest.approx(1.07738)
        assert dnv_containment_resistance_factor("normal") == GAMMA_SC["normal"]
        assert dnv_containment_resistance_factor("high") == GAMMA_SC["high"]

    @pytest.mark.parametrize("safety_class", ["low", "normal", "high"])
    def test_sized_wall_has_maop_equal_to_design_pressure(self, x65, safety_class):
        t_nom = dnv_wall_thickness(20.0, 0.0, 0.3239, x65, safety_class, 0.002, 12.5)
        maop = dnv_maop(0.3239, t_nom, x65, safety_class, t_fab_neg=12.5, t_corr=0.002)
        assert maop == pytest.approx(20.0)

    def test_high_safety_class_reduces_maop(self, x65):
        maop_normal = dnv_maop(
            D=0.3239, t_nom=0.01905, mat=x65, safety_class="normal"
        )
        maop_high = dnv_maop(
            D=0.3239, t_nom=0.01905, mat=x65, safety_class="high"
        )
        assert maop_high < maop_normal

    def test_thicker_wall_increases_maop(self, x65):
        maop_thin = dnv_maop(D=0.3239, t_nom=0.010, mat=x65, safety_class="normal")
        maop_thick = dnv_maop(D=0.3239, t_nom=0.025, mat=x65, safety_class="normal")
        assert maop_thick > maop_thin

    def test_invalid_safety_class_raises(self, x65):
        with pytest.raises(ValueError):
            dnv_maop(D=0.3239, t_nom=0.01905, mat=x65, safety_class="extreme")


# ---------------------------------------------------------------------------
# API RP 1111: water pressure at depth
# ---------------------------------------------------------------------------

class TestApiWaterPressure:
    """Hydrostatic pressure calculation."""

    def test_zero_depth_returns_zero(self):
        assert api_water_pressure(depth=0.0) == pytest.approx(0.0)

    def test_positive_depth_gives_positive_pressure(self):
        assert api_water_pressure(depth=500.0) > 0.0

    def test_formula_1000m(self):
        """p = rho * g * d / 1e6  at 1000 m depth, rho=1025 kg/m3, g=9.81 m/s2."""
        expected = 1025.0 * 9.81 * 1000.0 / 1e6
        assert api_water_pressure(depth=1000.0) == pytest.approx(expected, rel=1e-6)

    @pytest.mark.parametrize("depth", [-10.0, float("nan")])
    def test_invalid_depth_is_refused(self, depth):
        with pytest.raises(ValueError, match="depth"):
            api_water_pressure(depth=depth)

    def test_pressure_proportional_to_depth(self):
        p_500 = api_water_pressure(depth=500.0)
        p_1000 = api_water_pressure(depth=1000.0)
        assert p_1000 == pytest.approx(2.0 * p_500, rel=1e-6)


# ---------------------------------------------------------------------------
# API RP 1111: elastic collapse pressure
# ---------------------------------------------------------------------------

class TestApiElasticCollapseP:
    """Timoshenko ring formula: p_e = 2*E*(t/D)^3 / (1 - nu^2)."""

    def test_positive_value_returned(self):
        assert api_elastic_collapse_pressure(D=0.3239, t=0.01905) > 0.0

    def test_formula_exact(self):
        D, t = 0.3239, 0.01905
        E, nu = 207000.0, 0.3
        expected = 2.0 * E * (t / D) ** 3 / (1.0 - nu ** 2)
        assert api_elastic_collapse_pressure(D=D, t=t) == pytest.approx(expected, rel=1e-6)

    def test_increases_with_wall_thickness(self):
        p_thin = api_elastic_collapse_pressure(D=0.3239, t=0.010)
        p_thick = api_elastic_collapse_pressure(D=0.3239, t=0.025)
        assert p_thick > p_thin


# ---------------------------------------------------------------------------
# API RP 1111: collapse pressure (interaction equation)
# ---------------------------------------------------------------------------

class TestApiCollapsePressure:
    """Two-term collapse interaction: p_plastic * p_e / (p_plastic + p_e)."""

    def test_positive_value_returned(self, x65):
        assert api_collapse_pressure(D=0.3239, t=0.01905, SMYS=x65.SMYS) > 0.0

    def test_increases_with_wt(self, x65):
        p_thin = api_collapse_pressure(D=0.3239, t=0.010, SMYS=x65.SMYS)
        p_thick = api_collapse_pressure(D=0.3239, t=0.025, SMYS=x65.SMYS)
        assert p_thick > p_thin

    def test_p_c_less_than_both_components(self, x65):
        """Shell interaction: p_c < p_y and p_c < p_e."""
        D, t = 0.3239, 0.01905
        p_y = 2.0 * x65.SMYS * (t / D)
        p_e = api_elastic_collapse_pressure(D=D, t=t)
        p_c = api_collapse_pressure(D=D, t=t, SMYS=x65.SMYS)
        assert p_c < p_y
        assert p_c < p_e

    def test_ovality_reduces_collapse_resistance(self, x65):
        D, t = 0.3239, 0.01905
        # Test via the check function which applies ovality reduction factor g(delta)
        res_round = api_external_collapse_check(depth=100.0, D=D, t=t, SMYS=x65.SMYS, ovality=0.0)
        res_oval = api_external_collapse_check(depth=100.0, D=D, t=t, SMYS=x65.SMYS, ovality=0.02)
        assert res_oval["p_allowable"] < res_round["p_allowable"]


# ---------------------------------------------------------------------------
# API RP 1111: external collapse check
# ---------------------------------------------------------------------------

class TestApiExternalCollapseCheck:
    """p_water <= DF_COLLAPSE * p_c."""

    def test_pass_at_shallow_depth(self, x65):
        result = api_external_collapse_check(
            depth=100.0, D=0.3239, t=0.01905, SMYS=x65.SMYS
        )
        assert result["pass"] is True

    def test_fail_at_extreme_depth(self, x65):
        result = api_external_collapse_check(
            depth=10000.0, D=0.3239, t=0.005, SMYS=x65.SMYS
        )
        assert result["pass"] is False

    def test_result_keys_present(self, x65):
        result = api_external_collapse_check(
            depth=500.0, D=0.3239, t=0.01905, SMYS=x65.SMYS
        )
        for key in ("pass", "utilization", "p_water", "p_c", "p_allowable"):
            assert key in result

    def test_utilization_formula(self, x65):
        depth = 500.0
        D, t = 0.3239, 0.01905
        result = api_external_collapse_check(depth=depth, D=D, t=t, SMYS=x65.SMYS)
        expected_util = result["p_water"] / result["p_allowable"]
        assert result["utilization"] == pytest.approx(expected_util, rel=1e-6)

    def test_p_allowable_equals_df_times_pc(self, x65):
        result = api_external_collapse_check(
            depth=500.0, D=0.3239, t=0.01905, SMYS=x65.SMYS
        )
        assert result["p_allowable"] == pytest.approx(DF_COLLAPSE * result["p_c"], rel=1e-6)


# ---------------------------------------------------------------------------
# API RP 1111: propagating buckle pressure
# ---------------------------------------------------------------------------

class TestApiPropagatingBucklePressure:
    """p_p = 24 * SMYS * (t/D)^2.4."""

    def test_positive_value_returned(self, x65):
        assert api_propagating_buckle_pressure(D=0.3239, t=0.01905, SMYS=x65.SMYS) > 0.0

    def test_formula_exact(self, x65):
        D, t = 0.3239, 0.01905
        expected = 24.0 * x65.SMYS * (t / D) ** 2.4
        result = api_propagating_buckle_pressure(D=D, t=t, SMYS=x65.SMYS)
        assert result == pytest.approx(expected, rel=1e-6)

    def test_increases_with_wt(self, x65):
        p_thin = api_propagating_buckle_pressure(D=0.3239, t=0.010, SMYS=x65.SMYS)
        p_thick = api_propagating_buckle_pressure(D=0.3239, t=0.025, SMYS=x65.SMYS)
        assert p_thick > p_thin


# ---------------------------------------------------------------------------
# API RP 1111: propagating buckle check
# ---------------------------------------------------------------------------

class TestApiPropagatingBuckleCheck:
    """Passes only for p_water < f_p p_p with f_p = 0.80 (empty pipe).

    API RP 1111 (2009) Eq. (18) includes equality in the arrestor condition
    p_o - p_i >= f_p p_p, so a utilisation within 1e-9 relative of 1.0
    (``common.limits.within_limit``) is at the limit and is flagged.
    """

    def test_arrestor_limit_hand_value(self):
        """API RP 1111 (2009) Eq. (18): 0.80 x 4.52843 = 3.62275 MPa, 360.28 m of water."""
        limit = api_arrestor_limit(0.32385, 0.0127, 448.16)
        assert limit["design_factor"] == 0.80
        assert limit["pressure"] == pytest.approx(3.62275, abs=1e-5)
        assert limit["water_depth"] == pytest.approx(360.284, abs=1e-3)

    # Threshold for 12.75 in x 0.5 in, SMYS 448.16 MPa, empty pipe:
    # p_p = 24 x 448.16 x (0.5/12.75)^2.4 = 4.528432516 MPa;
    # depth = 0.80 p_p x 1e6 / (1025 x 9.81) = 360.284032 m (hand value).
    _THRESHOLD_DEPTH = 360.2840320061

    @pytest.mark.parametrize(
        "depth, passes",
        [
            (_THRESHOLD_DEPTH * (1.0 - 1e-6), True),   # just below
            (_THRESHOLD_DEPTH, False),                  # at: Eq. (18) includes equality
            (_THRESHOLD_DEPTH * (1.0 + 1e-6), False),  # just above
        ],
        ids=["below", "at", "above"],
    )
    def test_equality_at_arrestor_threshold_is_flagged(self, depth, passes):
        """API RP 1111 (2009) Eq. (18): arrestors come into question at p_o - p_i >= 0.80 p_p (#5713)."""
        result = api_propagating_buckle_check(depth=depth, D=0.32385, t=0.0127, SMYS=448.16)
        assert result["pass"] is passes
        assert result["arrestors_required"] is (not passes)

    def test_threshold_depth_matches_arrestor_limit(self):
        limit = api_arrestor_limit(0.32385, 0.0127, 448.16)
        assert limit["water_depth"] == pytest.approx(self._THRESHOLD_DEPTH, rel=1e-12)

    def test_pass_and_no_arrestors_at_shallow_depth(self, x65):
        result = api_propagating_buckle_check(
            depth=100.0, D=0.3239, t=0.01905, SMYS=x65.SMYS
        )
        assert result["pass"] is True
        assert result["arrestors_required"] is False

    def test_fail_and_arrestors_required_at_deep(self, x65):
        result = api_propagating_buckle_check(
            depth=8000.0, D=0.3239, t=0.008, SMYS=x65.SMYS
        )
        assert result["pass"] is False
        assert result["arrestors_required"] is True

    def test_result_keys_present(self, x65):
        result = api_propagating_buckle_check(
            depth=500.0, D=0.3239, t=0.01905, SMYS=x65.SMYS
        )
        for key in ("pass", "utilization", "p_water", "p_p", "p_p_allowable",
                    "arrestors_required"):
            assert key in result

    def test_p_p_allowable_equals_fp_times_pp(self, x65):
        result = api_propagating_buckle_check(
            depth=500.0, D=0.3239, t=0.01905, SMYS=x65.SMYS
        )
        assert result["p_p_allowable"] == pytest.approx(0.80 * result["p_p"], rel=1e-12)

    def test_check_matches_arrestor_limit(self):
        """Same hand case as test_arrestor_limit_hand_value: the check and Eq. (18) agree."""
        limit = api_arrestor_limit(0.32385, 0.0127, 448.16)
        result = api_propagating_buckle_check(depth=100.0, D=0.32385, t=0.0127, SMYS=448.16)
        assert result["p_p_allowable"] == pytest.approx(limit["pressure"], rel=1e-12)

    def test_pass_flag_consistent_with_utilization(self, x65):
        """Known outcome, then the strict rule with the 1e-9 tolerance (#5713).

        p_p = 24 x 448 x (19.05/323.9)^2.4 = 11.974322 MPa; limit 0.80 p_p
        = 9.579458 MPa; p_water = 1025 x 9.81 x 500 / 1e6 = 5.027625 MPa;
        utilisation 0.524834, a pass.
        """
        from digitalmodel.common.limits import within_limit

        result = api_propagating_buckle_check(
            depth=500.0, D=0.3239, t=0.01905, SMYS=x65.SMYS
        )
        assert result["utilization"] == pytest.approx(0.524834, abs=1e-6)
        assert result["pass"] is True
        assert result["arrestors_required"] is False
        strictly_below = not within_limit(1.0, result["utilization"])
        assert result["pass"] is strictly_below
        assert result["arrestors_required"] is (not strictly_below)

    def test_decision_change_at_350m(self):
        """350 m, 12.75 in x 0.5 in, SMYS 448.16 MPa: was 1.0103 (flag), now 0.9715 (pass).

        p_water = 1025 x 9.81 x 350 / 1e6 = 3.5193375 MPa; limit 0.80 x 4.528433
        = 3.622746 MPa. The old check used p_water x 1.3 / p_p = 1.0103.
        """
        result = api_propagating_buckle_check(depth=350.0, D=0.32385, t=0.0127, SMYS=448.16)
        assert result["utilization"] == pytest.approx(0.971456, abs=1e-6)
        assert result["pass"] is True
        assert result["arrestors_required"] is False


# ---------------------------------------------------------------------------
# Cross-code consistency
# ---------------------------------------------------------------------------

class TestCrossCodeConsistency:
    """Sanity-check relationships between DNV and API results."""

    def test_thicker_wall_satisfies_both_codes(self, x65):
        """A sufficiently thick-walled pipe passes both DNV pressure check
        and API collapse check at moderate depth."""
        D = 0.4064  # 16-inch
        t = 0.025
        SMYS = x65.SMYS
        depth = 300.0
        p_d = 15.0

        dnv_result = dnv_pressure_containment_check(
            p_li=p_d * GAMMA_INC, D=D, t_nom=t, mat=x65, safety_class="normal"
        )
        api_result = api_external_collapse_check(
            depth=depth, D=D, t=t, SMYS=SMYS
        )
        assert dnv_result["pass"] is True
        assert api_result["pass"] is True

    def test_wall_thickness_sizing_produces_passing_check(self, x65):
        """A pipe sized by dnv_wall_thickness should pass dnv_pressure_containment_check."""
        D = 0.3239
        p_d = 18.0
        p_e = 1.0

        t_min = dnv_wall_thickness(
            p_d=p_d, p_e=p_e, D=D, mat=x65, safety_class="normal",
            t_corr=0.003, fab_tol_pct=12.5,
        )
        # The sized wall, with the same allowances, sits exactly on the limit.
        result = dnv_pressure_containment_check(
            p_li=p_d * GAMMA_INC, p_e=p_e, D=D, t_nom=t_min, mat=x65,
            safety_class="normal", t_corr=0.003, t_fab_neg=12.5,
        )
        assert result["utilization"] == pytest.approx(1.0, rel=1e-9)
        assert result["pass"] is True


# ---------------------------------------------------------------------------
# DNV-ST-F101: collapse pressure
# ---------------------------------------------------------------------------

class TestDnvCollapseChecks:
    """DNV-ST-F101 external collapse and propagating buckle per Section 5.4.4."""

    def test_dnv_collapse_pressure_positive(self, x65):
        p_c = dnv_collapse_pressure(D=0.3239, t=0.01905, mat=x65)
        assert p_c > 0.0

    def test_dnv_collapse_pressure_increases_with_wt(self, x65):
        p_thin = dnv_collapse_pressure(D=0.3239, t=0.010, mat=x65)
        p_thick = dnv_collapse_pressure(D=0.3239, t=0.025, mat=x65)
        assert p_thick > p_thin

    def test_dnv_external_collapse_check_pass_shallow(self, x65):
        result = dnv_external_collapse_check(
            depth=100.0, D=0.3239, t=0.01905, mat=x65, safety_class="normal"
        )
        assert result["pass"] is True

    def test_dnv_external_collapse_check_fail_deep_thin(self, x65):
        result = dnv_external_collapse_check(
            depth=5000.0, D=0.3239, t=0.006, mat=x65, safety_class="normal"
        )
        assert result["pass"] is False

    def test_dnv_external_collapse_result_keys(self, x65):
        result = dnv_external_collapse_check(
            depth=500.0, D=0.3239, t=0.01905, mat=x65, safety_class="normal"
        )
        for key in ("pass", "utilization", "p_water", "p_c", "p_allowable"):
            assert key in result

    def test_dnv_propagating_buckle_pressure_positive(self, x65):
        p_pr = dnv_propagating_buckle_pressure(D=0.3239, t=0.01905, mat=x65)
        assert p_pr > 0.0

    def test_dnv_propagating_buckle_pressure_formula(self, x65):
        """p_pr = 35 f_y alpha_fab (t/D)^2.5, f_y = 0.96 SMYS, alpha_fab = 1.

        DNV-OS-F101 (October 2013) Sec. 5 D501, Eq. 5.16, with the Eq. 5.4
        strength basis (alpha_U = 0.96, no de-rating) of the other DNV members.
        """
        D, t = 0.3239, 0.01905
        expected = 35.0 * 0.96 * x65.SMYS * (t / D) ** 2.5
        result = dnv_propagating_buckle_pressure(D=D, t=t, mat=x65)
        assert result == pytest.approx(expected, rel=1e-6)

    def test_dnv_propagating_buckle_check_pass_shallow(self, x65):
        result = dnv_propagating_buckle_check(
            depth=100.0, D=0.3239, t=0.01905, mat=x65, safety_class="normal"
        )
        assert result["pass"] is True
        assert result["arrestors_required"] is False

    def test_dnv_propagating_buckle_check_fail_deep(self, x65):
        result = dnv_propagating_buckle_check(
            depth=8000.0, D=0.3239, t=0.008, mat=x65, safety_class="normal"
        )
        assert result["pass"] is False
        assert result["arrestors_required"] is True

    def test_dnv_propagating_buckle_result_keys(self, x65):
        result = dnv_propagating_buckle_check(
            depth=500.0, D=0.3239, t=0.01905, mat=x65, safety_class="normal"
        )
        for key in ("pass", "utilization", "p_water", "p_pr", "p_pr_allowable",
                    "arrestors_required"):
            assert key in result

    def test_dnv_propagating_allowable_formula(self, x65):
        """p_pr_allowable = p_pr / (gamma_m * gamma_sc): DNV-OS-F101 (2000/2005) D510; no gamma_inc (#5704)."""
        result = dnv_propagating_buckle_check(
            depth=500.0, D=0.3239, t=0.01905, mat=x65, safety_class="normal"
        )
        gsc = GAMMA_SC_BUCKLING["normal"]
        expected_allowable = result["p_pr"] / (GAMMA_M * gsc)
        assert result["p_pr_allowable"] == pytest.approx(expected_allowable, rel=1e-6)

    @pytest.mark.parametrize(
        "safety_class, expected",
        [("low", 0.476175), ("normal", 0.521961), ("high", 0.576904)],
    )
    def test_dnv_propagating_hand_values(self, x65, safety_class, expected):
        """Independent of production constants (#5713).

        D = 323.9 mm, t = 19.05 mm, SMYS 448 MPa, alpha_U 0.96, alpha_fab 1.0, no
        temperature de-rating: p_pr = 35 x 448 x 0.96 x (19.05/323.9)^2.5 = 12.627791 MPa.
        p_water = 1025 x 9.81 x 500 / 1e6 = 5.027625 MPa. Utilisation
        = p_water x 1.15 x gamma_SC / p_pr with gamma_SC from DNV-OS-F101 (2000/2005)
        Table 5-5, row "Other": 1.04, 1.14, 1.26. The containment row gave 0.521045
        for normal.
        """
        result = dnv_propagating_buckle_check(
            depth=500.0, D=0.3239, t=0.01905, mat=x65, safety_class=safety_class
        )
        assert result["p_pr"] == pytest.approx(12.627791, abs=1e-6)
        assert result["p_water"] == pytest.approx(5.027625, abs=1e-9)
        assert result["utilization"] == pytest.approx(expected, abs=1e-6)

    def test_dnv_propagating_959m_decision(self, x65):
        """At 959 m the buckling row (1.14) fails at 1.00112; the containment row (1.138) gave 0.99937."""
        result = dnv_propagating_buckle_check(
            depth=959.0, D=0.3239, t=0.01905, mat=x65, safety_class="normal"
        )
        assert result["utilization"] == pytest.approx(1.001122, abs=1e-6)
        assert result["pass"] is False
        assert result["arrestors_required"] is True

    def test_dnv_collapse_invalid_safety_class_raises(self, x65):
        with pytest.raises(ValueError):
            dnv_external_collapse_check(
                depth=500.0, D=0.3239, t=0.01905, mat=x65, safety_class="ultra"
            )


# ---------------------------------------------------------------------------
# DNV-ST-F101: combined loading check
# ---------------------------------------------------------------------------

class TestDnvCombinedLoadingCheck:
    """DNV-ST-F101 combined loading: moment + tension + pressure interaction."""

    def test_returns_dict_with_pass_key(self, x65):
        result = dnv_combined_loading_check(
            D=0.3239, t=0.01905, mat=x65,
            M_Sd=0.0, S_Sd=0.0, p_li=0.5, p_e=5.0,
            safety_class="normal",
        )
        assert "pass" in result
        assert "utilization" in result

    def test_zero_loads_passes(self, x65):
        """Zero bending and tension with modest pressure should pass."""
        result = dnv_combined_loading_check(
            D=0.3239, t=0.01905, mat=x65,
            M_Sd=0.0, S_Sd=0.0, p_li=0.5, p_e=5.0,
            safety_class="normal",
        )
        assert result["pass"] is True

    def test_extreme_moment_fails(self, x65):
        """An extreme bending moment should cause the check to fail."""
        result = dnv_combined_loading_check(
            D=0.3239, t=0.01905, mat=x65,
            M_Sd=1.0e9, S_Sd=0.0, p_li=0.5, p_e=5.0,
            safety_class="normal",
        )
        assert result["pass"] is False

    def test_result_contains_plastic_moment_and_tension(self, x65):
        result = dnv_combined_loading_check(
            D=0.3239, t=0.01905, mat=x65,
            M_Sd=100.0, S_Sd=500000.0, p_li=1.0, p_e=10.0,
            safety_class="normal",
        )
        assert result["M_p"] > 0.0
        assert result["S_p"] > 0.0

    def test_high_safety_class_more_conservative(self, x65):
        kwargs = dict(
            D=0.3239, t=0.01905, mat=x65,
            M_Sd=200.0, S_Sd=1000000.0, p_li=1.0, p_e=10.0,
        )
        u_normal = dnv_combined_loading_check(
            safety_class="normal", **kwargs
        )["utilization"]
        u_high = dnv_combined_loading_check(
            safety_class="high", **kwargs
        )["utilization"]
        assert u_high >= u_normal


# ---------------------------------------------------------------------------
# API RP 1111: internal pressure (burst) check
# ---------------------------------------------------------------------------

class TestApiInternalPressureCheck:
    """API RP 1111 Section 4.3.1 — internal pressure (burst) design check."""

    def test_returns_pass_for_low_pressure(self, x65):
        result = api_internal_pressure_check(
            p_i=5.0, p_e=0.0, D=0.3239, t=0.01905, mat=x65
        )
        assert result["pass"] is True

    def test_returns_fail_for_extreme_pressure(self, x65):
        result = api_internal_pressure_check(
            p_i=2000.0, p_e=0.0, D=0.3239, t=0.005, mat=x65
        )
        assert result["pass"] is False

    def test_result_keys_present(self, x65):
        result = api_internal_pressure_check(
            p_i=20.0, p_e=1.0, D=0.3239, t=0.01905, mat=x65
        )
        for key in ("pass", "utilization", "p_b", "p_allowable"):
            assert key in result

    def test_limit_depends_on_the_pressure_checked(self):
        """API RP 1111 (2009) Eq. (1) to (3), f_d = 0.90, p_b = 35.96547 MPa.

        Test 32.36892, design 0.80 x 32.36892 = 25.89514, incidental 29.13203 MPa.
        28 MPa passes as a test pressure and fails as a design pressure.
        """
        pipe = (0.32385, 0.0127, PipeMaterial("X65", 448.16, 530.9), 0.90)
        test = api_internal_pressure_check(28.0, 0.0, *pipe, "hydrostatic_test")
        design = api_internal_pressure_check(28.0, 0.0, *pipe, "design")
        incidental = api_internal_pressure_check(28.0, 0.0, *pipe, "incidental")
        assert test["p_allowable"] == pytest.approx(32.36892, abs=1e-5)
        assert design["p_allowable"] == pytest.approx(25.89514, abs=1e-5)
        assert incidental["p_allowable"] == pytest.approx(29.13203, abs=1e-5)
        assert (test["pass"], design["pass"], incidental["pass"]) == (True, False, True)

    @pytest.mark.parametrize("factor, basis, message", [
        (0.9, None, "go together"), (None, "design", "go together"),
        (0.9, "operating", "pressure_basis"), (1.2, "design", "df_burst"),
    ])
    def test_factor_and_pressure_basis_go_together(self, x65, factor, basis, message):
        with pytest.raises(ValueError, match=message):
            api_internal_pressure_check(
                20.0, 0.0, 0.32385, 0.0127, x65, df_burst=factor, pressure_basis=basis)

    def test_p_allowable_equals_fd_times_pb(self, x65):
        """p_allowable = DF_BURST * p_b (default factor 0.72 per API RP 1111)."""
        result = api_internal_pressure_check(
            p_i=20.0, p_e=1.0, D=0.3239, t=0.01905, mat=x65
        )
        assert result["p_allowable"] == pytest.approx(
            result["p_b"] * 0.72, rel=1e-6
        )

    def test_utilization_formula(self, x65):
        result = api_internal_pressure_check(
            p_i=20.0, p_e=2.0, D=0.3239, t=0.01905, mat=x65
        )
        expected_util = (20.0 - 2.0) / result["p_allowable"]
        assert result["utilization"] == pytest.approx(expected_util, rel=1e-5)

    def test_thick_wall_passes_at_high_pressure(self, x65):
        result = api_internal_pressure_check(
            p_i=30.0, p_e=0.0, D=0.3239, t=0.030, mat=x65
        )
        assert result["pass"] is True


# ---------------------------------------------------------------------------
# API RP 1111: combined loading check
# ---------------------------------------------------------------------------

class TestApiCombinedLoadingCheck:
    """Deprecated moment, tension and pressure interaction (not an API RP 1111 equation)."""

    def test_returns_dict_with_pass_key(self, x65):
        result = api_combined_loading_check(
            D=0.3239, t=0.01905, mat=x65,
            M_Sd=0.0, S_Sd=0.0, p_i=5.0, p_e=0.5,
        )
        assert "pass" in result
        assert "utilization" in result

    def test_zero_loads_passes(self, x65):
        result = api_combined_loading_check(
            D=0.3239, t=0.01905, mat=x65,
            M_Sd=0.0, S_Sd=0.0, p_i=5.0, p_e=0.5,
        )
        assert result["pass"] is True

    def test_extreme_moment_fails(self, x65):
        result = api_combined_loading_check(
            D=0.3239, t=0.01905, mat=x65,
            M_Sd=1.0e9, S_Sd=0.0, p_i=5.0, p_e=0.5,
        )
        assert result["pass"] is False

    def test_result_keys_present(self, x65):
        result = api_combined_loading_check(
            D=0.3239, t=0.01905, mat=x65,
            M_Sd=100.0, S_Sd=500000.0, p_i=10.0, p_e=1.0,
        )
        for key in ("pass", "utilization", "M_p", "S_p"):
            assert key in result

    @pytest.mark.parametrize(("fraction", "passes"), [(0.89, True), (0.91, False), (1.0, False)])
    def test_pressure_alone_stops_at_090_of_burst(self, x65, fraction, passes):
        """API RP 1111 (2009) Eq. (8) limits operational loads to 0.90 (#5100)."""
        pipe = dict(D=0.3239, t=0.01905, mat=x65)
        p_i = fraction * api_burst_pressure(**pipe)
        legacy = api_combined_loading_check(M_Sd=0.0, S_Sd=0.0, p_i=p_i, p_e=0.0, **pipe)
        code = api_combined_loading_internal_check(p_i=p_i, p_e=0.0, T_e=0.0, M=0.0, **pipe)
        assert legacy["utilization"] == pytest.approx(fraction / 0.90)
        assert code["utilization"] == pytest.approx(fraction / 0.90)
        assert legacy["pass"] is code["pass"] is passes

    def test_never_below_equation_8_with_tension(self, x65):
        pipe = dict(D=0.3239, t=0.01905, mat=x65)
        for tension in (-3.0e6, 1.0e6, 5.0e6):
            legacy = api_combined_loading_check(M_Sd=0.0, S_Sd=tension, p_i=30.0, p_e=0.0, **pipe)
            code = api_combined_loading_internal_check(p_i=30.0, p_e=0.0, T_e=tension, M=0.0, **pipe)
            assert legacy["utilization"] >= code["utilization"]

    @pytest.mark.parametrize("p_i", [0.0, float("nan")])
    def test_net_external_pressure_is_refused(self, x65, p_i):
        pipe = dict(D=0.3239, t=0.01905, mat=x65, p_i=p_i, p_e=10.0)
        with pytest.raises(ValueError, match="collapse check"):
            api_combined_loading_check(M_Sd=0.0, S_Sd=0.0, **pipe)
        with pytest.raises(ValueError, match="collapse check"):
            api_combined_loading_internal_check(T_e=0.0, M=0.0, **pipe)

    def test_warns_that_it_is_deprecated(self, x65):
        with pytest.warns(DeprecationWarning, match="not an API RP 1111 equation"):
            api_combined_loading_check(
                D=0.3239, t=0.01905, mat=x65, M_Sd=0.0, S_Sd=0.0, p_i=5.0, p_e=0.5,
            )


# ---------------------------------------------------------------------------
# Config-driven wall thickness sizing workflow (YAML input)
# ---------------------------------------------------------------------------

class TestWallThicknessSizingWorkflow:
    """WallThicknessSizingWorkflow and run_sizing_from_yaml."""

    @pytest.fixture
    def sizing_config(self):
        """Minimal YAML config for wall thickness sizing."""
        return {
            "pipeline": {
                "outer_diameter_m": 0.3239,
                "design_pressure_MPa": 20.0,
                "depth_m": 500.0,
                "material": "X65",
                "safety_class": "normal",
                "corrosion_allowance_m": 0.001,
                "fab_tol_pct": 12.5,
            }
        }

    def test_workflow_returns_result_dict(self, sizing_config):
        workflow = WallThicknessSizingWorkflow(sizing_config)
        result = workflow.run()
        assert isinstance(result, dict)

    def test_workflow_contains_t_min(self, sizing_config):
        workflow = WallThicknessSizingWorkflow(sizing_config)
        result = workflow.run()
        assert "t_min_m" in result
        assert result["t_min_m"] > 0.0

    def test_workflow_contains_checks(self, sizing_config):
        workflow = WallThicknessSizingWorkflow(sizing_config)
        result = workflow.run()
        assert "dnv_pressure_containment" in result
        assert "api_external_collapse" in result
        assert "api_propagating_buckle" in result
        assert "governing_mode" in result
        assert "t_min_collapse_m" in result

    @pytest.mark.parametrize(
        "depth, tolerance", [(500.0, 12.5), (50.0, 8.0)],
    )
    def test_workflow_checks_selected_wall_with_allowances(
        self, sizing_config, depth, tolerance,
    ):
        cfg = sizing_config["pipeline"]
        cfg.update(outer_diameter_m=0.5, depth_m=depth, corrosion_allowance_m=0.004,
                   fab_tol_pct=tolerance)
        result = WallThicknessSizingWorkflow(sizing_config).run()
        mat = MATERIAL_LIBRARY[cfg["material"]]
        effective_wall = result["t_min_m"] * (1.0 - tolerance / 100.0)
        effective_wall -= cfg["corrosion_allowance_m"]
        expected_burst = _hand_burst(effective_wall, cfg["outer_diameter_m"], mat)
        net = cfg["design_pressure_MPa"] * GAMMA_INC - api_water_pressure(depth=depth)
        expected_utilization = net * GAMMA_M * GAMMA_SC["normal"] / expected_burst
        reported = result["dnv_pressure_containment"]
        assert reported["p_b"] == pytest.approx(expected_burst)
        assert reported["utilization"] == pytest.approx(expected_utilization)
        if result["governing_mode"] == "burst":
            assert reported["utilization"] == pytest.approx(1.0)
        assert reported["pass"] is True

    @pytest.mark.parametrize("corrosion,tolerance", [(0.0, -12.5), (-0.004, 12.5)])
    def test_workflow_rejects_negative_allowance_steel_credit(
        self, sizing_config, corrosion, tolerance,
    ):
        cfg = sizing_config["pipeline"]
        # 30 MPa at 700 m: burst governs, so the bare wall sits on the
        # containment limit and a negative allowance would credit steel to it.
        cfg.update(outer_diameter_m=0.5, corrosion_allowance_m=0.0, fab_tol_pct=0.0,
                   design_pressure_MPa=30.0, depth_m=700.0)
        reference = WallThicknessSizingWorkflow(sizing_config).run()
        mat = MATERIAL_LIBRARY[cfg["material"]]
        wall = reference["t_min_m"]
        net = cfg["design_pressure_MPa"] * GAMMA_INC - api_water_pressure(depth=700.0)
        demand = net * GAMMA_M * GAMMA_SC["normal"]
        bare_utilization = demand / _hand_burst(wall, cfg["outer_diameter_m"], mat)
        assert reference["dnv_pressure_containment"]["utilization"] == pytest.approx(
            bare_utilization,
        )
        assert bare_utilization == pytest.approx(1.0)
        assert reference["dnv_pressure_containment"]["pass"] is True
        credited_wall = wall * (1.0 - tolerance / 100.0) - corrosion
        credited_utilization = demand / _hand_burst(credited_wall, cfg["outer_diameter_m"], mat)
        assert credited_utilization < 1.0
        cfg.update(corrosion_allowance_m=corrosion, fab_tol_pct=tolerance)
        with pytest.raises(ValueError, match="t_corr|corrosion_allowance_m|fab_tol_pct"):
            WallThicknessSizingWorkflow(sizing_config).run()

    @pytest.mark.parametrize("field,value", [
        *[("corrosion_allowance_m", value) for value in
          (-0.004, float("nan"), float("inf"), -float("inf"), "", [], None)],
        *[("fab_tol_pct", value) for value in
          (-12.5, 100.0, 101.0, float("nan"), float("inf"), -float("inf"), "", [], None)],
    ])
    def test_workflow_rejects_invalid_allowances_before_sizing(
        self, sizing_config, monkeypatch, field, value,
    ):
        def unexpected_sizing(**kwargs):
            pytest.fail("invalid allowances reached wall sizing")

        monkeypatch.setattr(
            "digitalmodel.subsea.pipeline.pipeline_pressure_workflow.dnv_wall_thickness",
            unexpected_sizing,
        )
        sizing_config["pipeline"][field] = value
        with pytest.raises(ValueError, match=field):
            WallThicknessSizingWorkflow(sizing_config).run()

    @pytest.mark.parametrize("corrosion,tolerance,pressure", [
        (0.0, 0.0, 20.0), (0.004, 0.0, 20.0), (0.0, 12.5, 20.0),
        ("0.004", "12.5", 20.0), (0.0, math.nextafter(100.0, 0.0), 2.0),
    ])
    def test_workflow_accepts_valid_allowance_boundaries(
        self, sizing_config, corrosion, tolerance, pressure,
    ):
        cfg = sizing_config["pipeline"]
        cfg.update(corrosion_allowance_m=corrosion, fab_tol_pct=tolerance,
                   design_pressure_MPa=pressure)
        result = WallThicknessSizingWorkflow(sizing_config).run()
        mat = MATERIAL_LIBRARY[cfg["material"]]
        effective_wall = result["t_min_m"] * (1.0 - float(tolerance) / 100.0)
        effective_wall -= float(corrosion)
        expected_burst = _hand_burst(effective_wall, cfg["outer_diameter_m"], mat)
        assert result["dnv_pressure_containment"]["p_b"] == pytest.approx(expected_burst)

    def test_workflow_resolves_material_from_library(self, sizing_config):
        workflow = WallThicknessSizingWorkflow(sizing_config)
        result = workflow.run()
        assert result["material_grade"] == "X65"

    def test_workflow_invalid_material_raises(self, sizing_config):
        sizing_config["pipeline"]["material"] = "X999"
        workflow = WallThicknessSizingWorkflow(sizing_config)
        with pytest.raises(KeyError):
            workflow.run()

    def test_run_sizing_from_yaml_string(self, sizing_config, tmp_path):
        """run_sizing_from_yaml loads a YAML file and returns results."""
        cfg_path = tmp_path / "sizing.yaml"
        cfg_path.write_text(yaml.dump(sizing_config))
        result = run_sizing_from_yaml(str(cfg_path))
        assert "t_min_m" in result
        assert result["t_min_m"] > 0.0

    def test_run_sizing_from_yaml_nonexistent_raises(self, tmp_path):
        with pytest.raises(FileNotFoundError):
            run_sizing_from_yaml(str(tmp_path / "missing.yaml"))

    def test_workflow_all_grades_produce_positive_t_min(self, sizing_config):
        """All four material library grades should yield valid wall thickness."""
        for grade in ("X52", "X60", "X65", "X70"):
            sizing_config["pipeline"]["material"] = grade
            workflow = WallThicknessSizingWorkflow(sizing_config)
            result = workflow.run()
            assert result["t_min_m"] > 0.0, f"t_min <= 0 for grade {grade}"

    def test_deeper_water_needs_thicker_wall(self, sizing_config):
        """At very deep water the collapse check governs and t_min_collapse increases."""
        shallow = dict(sizing_config["pipeline"])
        shallow["depth_m"] = 100.0
        deep = dict(sizing_config["pipeline"])
        deep["depth_m"] = 2000.0

        r_shallow = WallThicknessSizingWorkflow({"pipeline": shallow}).run()
        r_deep = WallThicknessSizingWorkflow({"pipeline": deep}).run()
        # Collapse-governed minimum increases with depth
        assert r_deep["t_min_collapse_m"] > r_shallow["t_min_collapse_m"]
        # Overall governing WT must be >= collapse minimum
        assert r_deep["t_min_m"] >= r_deep["t_min_collapse_m"]

    def test_governing_mode_burst_at_shallow_high_pressure(self, sizing_config):
        """High internal pressure at shallow depth makes burst the governing mode."""
        cfg = dict(sizing_config["pipeline"])
        cfg["depth_m"] = 50.0
        cfg["design_pressure_MPa"] = 30.0
        result = WallThicknessSizingWorkflow({"pipeline": cfg}).run()
        assert result["governing_mode"] == "burst"


# Fail-open audit 2026-12-22: p_i = -inf gave {"pass": True, "utilization": -inf};
# p_e = inf and p_i = -1e9 also passed.
_AUDIT_X65 = PipeMaterial(name="X65", SMYS=448.0, SMTS=531.0)


@pytest.mark.parametrize("p_i, p_e", [
    (float("-inf"), 0.0), (float("nan"), 0.0), (20.0, float("inf")),
    (20.0, float("nan")), (-1e9, 0.0), (20.0, -5.0),
])
def test_internal_pressure_check_refuses_invalid_pressure(p_i, p_e):
    with pytest.raises(ValueError, match="p_i|p_e"):
        api_internal_pressure_check(p_i, p_e, 0.3239, 0.0206, _AUDIT_X65)


@pytest.mark.parametrize("kwargs", [
    {"p_i": True, "p_e": 0.0},
    {"p_i": 20.0, "p_e": False},
    {"p_i": 20.0, "p_e": 0.0, "df_burst": True, "pressure_basis": "design"},
])
def test_internal_pressure_check_refuses_bool(kwargs):
    with pytest.raises(TypeError):
        api_internal_pressure_check(D=0.3239, t=0.0206, mat=_AUDIT_X65, **kwargs)


def test_internal_pressure_check_valid_case_unchanged():
    res = api_internal_pressure_check(20.0, 0.0, 0.3239, 0.0206, _AUDIT_X65)
    assert res["pass"] is True
    assert 0.0 < res["utilization"] < 1.0
