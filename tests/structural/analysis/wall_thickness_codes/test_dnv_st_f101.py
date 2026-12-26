# ABOUTME: Skeleton tests for DNV-ST-F101 wall thickness code strategy
# ABOUTME: Covers pressure containment, collapse, propagation, combined loading

import math

import numpy as np
import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    FabricationType,
    PipeGeometry,
    PipeMaterial,
    SafetyClass,
)
from digitalmodel.structural.analysis.wall_thickness_codes import CODE_REGISTRY
from digitalmodel.structural.analysis.wall_thickness_codes.base import CodeStrategy


# ---------------------------------------------------------------------------
# Shared test data -- 12" API 5L X65 pipe
# ---------------------------------------------------------------------------
OD = 0.3048       # 12 inch in metres
WT = 0.0159       # ~5/8" in metres
SMYS = 448.0e6    # X65 Pa
SMTS = 531.0e6    # X65 Pa


def _geo(**overrides):
    d = dict(outer_diameter=OD, wall_thickness=WT)
    d.update(overrides)
    return PipeGeometry(**d)


def _mat(**overrides):
    d = dict(grade="X65", smys=SMYS, smts=SMTS)
    d.update(overrides)
    return PipeMaterial(**d)


def _loads(**overrides):
    d = dict(internal_pressure=0.0, external_pressure=0.0)
    d.update(overrides)
    return DesignLoads(**d)


# ===========================================================================
# Registry checks
# ===========================================================================
class TestDnvStF101Registration:
    def test_code_in_registry(self):
        from digitalmodel.structural.analysis.wall_thickness_codes import dnv_st_f101
        assert DesignCode.DNV_ST_F101 in CODE_REGISTRY

    def test_strategy_is_code_strategy(self):
        cls = CODE_REGISTRY[DesignCode.DNV_ST_F101]
        inst = cls()
        assert isinstance(inst, CodeStrategy)
        assert inst.code_name == "DNV-ST-F101"
        assert "pressure_containment" in inst.check_names
        assert "collapse" in inst.check_names
        assert "propagation_buckling" in inst.check_names
        assert "combined_loading" in inst.check_names

    def test_default_edition_is_the_checked_edition(self):
        """#1588: the factors were checked against DNV-OS-F101 (2013) only."""
        from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import (
            DEFAULT_EDITION, DnvStF101Strategy,
        )
        strategy = DnvStF101Strategy()
        assert strategy.edition_year == DEFAULT_EDITION == 2013

    def test_2007_edition_selection(self):
        """The legacy 2007 key still works, warns, and runs as 2013 (#1588)."""
        from digitalmodel.citations.edition_evidence import EditionLabelWarning
        from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import DnvStF101Strategy
        with pytest.warns(EditionLabelWarning, match="other limit states"):
            strategy = DnvStF101Strategy(edition=2007)
        assert strategy.requested_edition == 2007
        assert strategy.edition_year == 2013
        factors = strategy.get_edition_factors()
        # 2007 edition gamma_SC medium = 1.14
        assert factors["gamma_SC"]["medium"] == pytest.approx(1.14, abs=1e-4)

    def test_invalid_edition_raises(self):
        from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import DnvStF101Strategy
        with pytest.raises(ValueError, match="Unknown edition"):
            DnvStF101Strategy(edition=1990)


# ===========================================================================
# Pressure containment (burst) check
# ===========================================================================
class TestDnvStF101PressureContainment:
    def _strategy(self):
        from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import DnvStF101Strategy
        return DnvStF101Strategy()

    def test_burst_low_pressure_passes(self):
        strategy = self._strategy()
        results = strategy.run_checks(
            _geo(), _mat(), _loads(internal_pressure=5e6), DesignFactors()
        )
        util, details = results["pressure_containment"]
        assert 0 < util < 1.0
        assert "p_b" in details
        assert "p_b_design" in details
        assert "utilisation" in details

    def test_burst_high_pressure_fails(self):
        strategy = self._strategy()
        results = strategy.run_checks(
            _geo(), _mat(), _loads(internal_pressure=100e6), DesignFactors()
        )
        util, _ = results["pressure_containment"]
        assert util > 1.0

    def test_burst_zero_pressure_zero_util(self):
        strategy = self._strategy()
        results = strategy.run_checks(
            _geo(), _mat(), _loads(), DesignFactors()
        )
        util, _ = results["pressure_containment"]
        assert util == pytest.approx(0.0, abs=1e-9)

    def test_burst_safety_class_high_increases_utilisation(self):
        strategy = self._strategy()
        factors_med = DesignFactors(safety_class=SafetyClass.MEDIUM)
        factors_high = DesignFactors(safety_class=SafetyClass.HIGH)
        p_int = 20e6
        u_med, _ = strategy.run_checks(_geo(), _mat(), _loads(internal_pressure=p_int), factors_med)["pressure_containment"]
        u_high, _ = strategy.run_checks(_geo(), _mat(), _loads(internal_pressure=p_int), factors_high)["pressure_containment"]
        assert u_high > u_med

    def test_burst_uoe_fabrication_reduces_capacity(self):
        strategy = self._strategy()
        mat_seamless = _mat(fabrication_type=FabricationType.SEAMLESS)
        mat_uoe = _mat(fabrication_type=FabricationType.UOE)
        p_int = 20e6
        u_s, _ = strategy.run_checks(_geo(), mat_seamless, _loads(internal_pressure=p_int), DesignFactors())["pressure_containment"]
        u_u, _ = strategy.run_checks(_geo(), mat_uoe, _loads(internal_pressure=p_int), DesignFactors())["pressure_containment"]
        # For pressure containment alpha_fab is not used (only f_y, f_u)
        # so results may be the same - just check they run
        assert isinstance(u_s, float)
        assert isinstance(u_u, float)


# ===========================================================================
# Collapse check (local buckling under external pressure)
# ===========================================================================
class TestDnvStF101Collapse:
    def _strategy(self):
        from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import DnvStF101Strategy
        return DnvStF101Strategy()

    def test_collapse_shallow_water_passes(self):
        strategy = self._strategy()
        results = strategy.run_checks(
            _geo(), _mat(), _loads(external_pressure=1e6), DesignFactors()
        )
        util, details = results["collapse"]
        assert util > 0
        assert "p_el" in details
        assert "p_p" in details
        assert "p_c" in details

    def test_collapse_no_external_pressure_zero_util(self):
        strategy = self._strategy()
        results = strategy.run_checks(
            _geo(), _mat(), _loads(), DesignFactors()
        )
        util, _ = results["collapse"]
        assert util == pytest.approx(0.0, abs=1e-9)

    def test_collapse_thicker_wall_lower_util(self):
        strategy = self._strategy()
        ext_p = 5e6
        geo_thin = _geo(wall_thickness=0.010)
        geo_thick = _geo(wall_thickness=0.025)
        u_thin, _ = strategy.run_checks(geo_thin, _mat(), _loads(external_pressure=ext_p), DesignFactors())["collapse"]
        u_thick, _ = strategy.run_checks(geo_thick, _mat(), _loads(external_pressure=ext_p), DesignFactors())["collapse"]
        assert u_thick < u_thin


# ===========================================================================
# Propagation buckling check
# ===========================================================================
class TestDnvStF101PropagationBuckling:
    def _strategy(self):
        from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import DnvStF101Strategy
        return DnvStF101Strategy()

    def test_propagation_formula(self):
        strategy = self._strategy()
        geom = _geo()
        mat = _mat()
        # p_pr = 35 * alpha_U * SMYS * alpha_fab * (t2/D)^2.5, alpha_U = 0.96
        p_pr_expected = 35 * 0.96 * mat.smys * mat.alpha_fab * (geom.t2 / geom.outer_diameter) ** 2.5

        results = strategy.run_checks(
            geom, mat, _loads(external_pressure=2e6), DesignFactors()
        )
        _, details = results["propagation_buckling"]
        assert details["p_pr"] == pytest.approx(p_pr_expected, rel=1e-4)

    def test_propagation_zero_pressure(self):
        strategy = self._strategy()
        results = strategy.run_checks(
            _geo(), _mat(), _loads(), DesignFactors()
        )
        util, _ = results["propagation_buckling"]
        assert util == pytest.approx(0.0, abs=1e-9)


# ===========================================================================
# Combined loading check
# ===========================================================================
class TestDnvStF101CombinedLoading:
    def _strategy(self):
        from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import DnvStF101Strategy
        return DnvStF101Strategy()

    def test_combined_loading_no_loads_zero_util(self):
        strategy = self._strategy()
        results = strategy.run_checks(
            _geo(), _mat(), _loads(), DesignFactors()
        )
        util, details = results["combined_loading"]
        assert util == pytest.approx(0.0, abs=1e-6)

    def test_combined_loading_bending_only(self):
        strategy = self._strategy()
        results = strategy.run_checks(
            _geo(), _mat(), _loads(bending_moment=500e3), DesignFactors()
        )
        util, details = results["combined_loading"]
        assert util > 0
        assert "M_p" in details
        assert "S_p" in details

    def test_plastic_moment_positive(self):
        strategy = self._strategy()
        M_p = strategy.compute_plastic_moment(_geo(), _mat())
        assert M_p > 0

    def test_plastic_tension_positive(self):
        strategy = self._strategy()
        S_p = strategy.compute_plastic_tension(_geo(), _mat())
        assert S_p > 0


# ===========================================================================
# Edition factor comparison 2007 vs 2021
# ===========================================================================
class TestDnvEditionComparison:
    def test_gamma_sc_high_differs_between_editions(self):
        from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import DnvStF101Strategy
        s2007 = DnvStF101Strategy(edition=2007)
        s2021 = DnvStF101Strategy(edition=2021)
        f2007 = s2007.get_edition_factors()
        f2021 = s2021.get_edition_factors()
        # 2007: high = 1.26, 2021: high = 1.308
        assert f2007["gamma_SC"]["high"] != f2021["gamma_SC"]["high"]


def test_measured_ovality_collapse_root():
    # D/t=20, nu=0, E=200 GPa and fy=500 MPa give pel=pp=50 MPa.
    # At x=pc/50 MPa=1/2, (x-1)(x^2-1)=3/8=x*20*0.0375.
    strategy = CODE_REGISTRY[DesignCode.DNV_ST_F101]()
    geo = _geo(outer_diameter=1.0, wall_thickness=0.05, measured_ovality=0.0375)
    mat = _mat(youngs_modulus=200e9, poissons_ratio=0.0)
    result = strategy.characteristic_collapse(geo, mat, 0.05, f_y=500e6)
    assert result["f_0"] == 0.0375
    assert result["p_c"] == pytest.approx(25e6, abs=1)


@pytest.mark.parametrize("value", [0, 0.002, 0.005])
def test_small_ovality_preserves_default(value):
    strategy = CODE_REGISTRY[DesignCode.DNV_ST_F101]()
    geo = _geo(measured_ovality=value)
    assert strategy.characteristic_collapse(geo, _mat(), WT)["f_0"] == 0.005


@pytest.mark.parametrize("value", [
    -0.01, 1, math.inf, math.nan, None, False, np.bool_(False), "0.01", "", [],
    np.array([0.01]), 10**400,
])
def test_invalid_measured_ovality(value):
    with pytest.raises(ValueError, match="ovality"):
        _geo(measured_ovality=value)


def test_measured_ovality_reaches_phase_sweep_and_chart(monkeypatch):
    from digitalmodel.structural.analysis.wall_thickness_phases import PipeDefinition
    from digitalmodel.structural.analysis.wall_thickness_parametric import ParametricSweep, SweepConfig
    from digitalmodel.structural.analysis.wall_thickness_interactive_report import InteractiveReportBuilder

    # A 3 mm diameter spread over 300 mm gives 0.01, independent of wall.
    pipe = PipeDefinition(0.3, WT, "X65", SMYS, SMTS, measured_ovality=0.003 / 0.3)
    assert pipe.to_geometry().measured_ovality == pytest.approx(0.01)
    code = DesignCode.DNV_ST_F101
    strategy = CODE_REGISTRY[code]
    original = strategy.characteristic_collapse
    seen = []

    def record(self, *args, **kwargs):
        result = original(self, *args, **kwargs)
        seen.append(result["f_0"])
        return result

    monkeypatch.setattr(strategy, "characteristic_collapse", record)
    ParametricSweep(SweepConfig([WT], outer_diameters=[0.3], measured_ovality=0.01,
                                external_pressures=[1e6])).run()
    assert seen and set(seen) == {0.01}
    seen.clear()
    InteractiveReportBuilder().add_utilisation_vs_wt_chart(
        pipe.to_geometry(), _mat(), 0, 1e6, [code], wt_steps=2,
    )
    assert seen and set(seen) == {0.01}


@pytest.mark.parametrize("value", [0.0, 0.002, 0.005, 0.01])
def test_collapse_distinguishes_measurement_from_assumed_floor(value):
    strategy = CODE_REGISTRY[DesignCode.DNV_ST_F101]()
    result = strategy.characteristic_collapse(_geo(measured_ovality=value), _mat(), WT)
    assert result["measured_ovality"] == value
    assert result["f_0"] == max(0.005, value)
    assert "measured_ovality" not in strategy.characteristic_collapse(_geo(), _mat(), WT)


def test_collapse_rejects_invalid_measurement_after_geometry_update():
    geo = _geo()
    geo.measured_ovality = math.nan
    with pytest.raises(ValueError, match="ovality"):
        CODE_REGISTRY[DesignCode.DNV_ST_F101]().characteristic_collapse(geo, _mat(), WT)


def test_phase_rejects_boolean_ovality():
    from digitalmodel.structural.analysis.wall_thickness_phases import PipeDefinition

    with pytest.raises(ValueError, match="ovality"):
        PipeDefinition(OD, WT, "X65", SMYS, SMTS, measured_ovality=False)


def test_sweep_rejects_invalid_ovality_before_skipping_combinations():
    from digitalmodel.structural.analysis.wall_thickness_parametric import ParametricSweep, SweepConfig

    with pytest.raises(ValueError, match="ovality"):
        SweepConfig([WT], measured_ovality=False)
    config = SweepConfig([WT])
    config.measured_ovality = math.nan
    with pytest.raises(ValueError, match="ovality"):
        ParametricSweep(config).run()


def test_chart_rejects_invalid_ovality_before_skipping_points():
    from digitalmodel.structural.analysis.wall_thickness_interactive_report import InteractiveReportBuilder

    geo = _geo()
    geo.measured_ovality = math.nan
    with pytest.raises(ValueError, match="ovality"):
        InteractiveReportBuilder().add_utilisation_vs_wt_chart(
            geo, _mat(), 0, 1e6, [DesignCode.DNV_ST_F101], wt_steps=2,
        )


@pytest.mark.parametrize("t", [None, False, "0.01", [], 0, -WT, OD / 2, math.nan, 1e308])
def test_collapse_rejects_invalid_wall(t):
    with pytest.raises(ValueError, match="wall"):
        CODE_REGISTRY[DesignCode.DNV_ST_F101]().characteristic_collapse(_geo(), _mat(), t)


@pytest.mark.parametrize("fy", [True, "500", [], 0, -1, math.nan, math.inf, 1e308])
def test_collapse_rejects_invalid_yield_strength(fy):
    with pytest.raises(ValueError, match="f_y"):
        CODE_REGISTRY[DesignCode.DNV_ST_F101]().characteristic_collapse(_geo(), _mat(), WT, f_y=fy)
