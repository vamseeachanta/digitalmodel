"""Tests for Go/No-Go integration into the pipeline."""
import math
import sys
import importlib.util
from dataclasses import replace
from pathlib import Path
import pytest

# Load modules directly (avoid namespace issues)
def load_module(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    mod.__module__ = name
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod

_INSTALLATION_DIR = Path(__file__).resolve().parents[3] / "src/digitalmodel/marine_ops/installation"
gng = load_module("go_no_go", str(_INSTALLATION_DIR / "go_no_go.py"))
jl = load_module("jumper_lift", str(_INSTALLATION_DIR / "jumper_lift.py"))


def _config_with_the_table_factor():
    """The 47.2 t jumper with a factor above Table 16-1 offshore (1.364); its own is 1.3."""
    return replace(jl.KNOWN_JUMPER_CONFIGS["gom_tieback_mf_plet"], ddf=1.4)


class TestGoNoGoDecision:
    """Test overall Go/No-Go decision logic."""

    def setup_method(self):
        cfg = _config_with_the_table_factor()
        self.results = jl.run_jumper_analysis(cfg)
        self.decision = gng.evaluate_go_no_go(
            "GoM tieback Manifold-to-PLET", self.results, sling_static_load_te=47.2,
            conditions={"hs_m": 0.5},
        )

    def test_returns_decision(self):
        assert isinstance(self.decision, gng.GoNoGoDecision)

    def test_has_criteria(self):
        assert len(self.decision.criteria) > 0

    def test_jumper_name_set(self):
        assert self.decision.jumper_name == "GoM tieback Manifold-to-PLET"

    def test_criteria_have_states(self):
        for c in self.decision.criteria:
            assert c.state in [
                gng.CriterionState.PASS,
                gng.CriterionState.WARNING,
                gng.CriterionState.FAIL,
            ]

    def test_criteria_have_values(self):
        for c in self.decision.criteria:
            assert isinstance(c.value, (int, float))

    def test_criteria_have_limits(self):
        for c in self.decision.criteria:
            assert isinstance(c.limit, (int, float))

    def test_criteria_have_descriptions(self):
        for c in self.decision.criteria:
            assert len(c.description) > 0

    def test_criteria_have_references(self):
        for c in self.decision.criteria:
            assert len(c.reference) > 0

    def test_summary_generated(self):
        assert len(self.decision.summary) > 50

    def test_no_failed_criteria(self):
        """GoM tieback jumper should have no FAIL criteria."""
        fail_states = [c for c in self.decision.criteria if c.state == gng.CriterionState.FAIL]
        assert len(fail_states) == 0, f"Unexpected FAIL: {[c.name for c in fail_states]}"

    def test_overall_state_is_marginal_or_go(self):
        """GoM tieback jumper should be GO or MARGINAL."""
        assert self.decision.overall_state in [
            gng.DecisionState.GO,
            gng.DecisionState.MARGINAL,
        ]


class TestCriterionChecks:
    """Test individual criterion evaluation."""

    def test_check_above_is_safe_pass(self):
        result = gng._check_criterion(
            "Test", value=10.0, limit=5.0, unit="x", above_is_safe=True
        )
        assert result.state == gng.CriterionState.PASS
        assert result.margin > 0

    def test_check_above_is_safe_fail(self):
        result = gng._check_criterion(
            "Test", value=3.0, limit=5.0, unit="x", above_is_safe=True
        )
        assert result.state == gng.CriterionState.FAIL
        assert result.margin < 0

    def test_check_below_is_safe_pass(self):
        result = gng._check_criterion(
            "Test", value=0.3, limit=0.7, unit="x", above_is_safe=False
        )
        assert result.state == gng.CriterionState.PASS

    def test_check_below_is_safe_fail(self):
        result = gng._check_criterion(
            "Test", value=0.9, limit=0.7, unit="x", above_is_safe=False
        )
        assert result.state == gng.CriterionState.FAIL

    def test_check_warning_zone(self):
        """Value close to limit should trigger WARNING."""
        result = gng._check_criterion(
            "Test", value=0.68, limit=0.7, unit="x", above_is_safe=False,
            warning_factor=0.9
        )
        assert result.state == gng.CriterionState.WARNING

    def test_warning_factor_default(self):
        result = gng._check_criterion(
            "Test", value=0.92, limit=1.0, unit="x", above_is_safe=False
        )
        # 0.92 is between 0.9*1.0 and 1.0 -> WARNING
        assert result.state == gng.CriterionState.WARNING


class TestCraneCriteria:
    """Test crane-specific criteria."""

    def setup_method(self):
        cfg = jl.KNOWN_JUMPER_CONFIGS["gom_tieback_mf_plet"]
        self.results = jl.run_jumper_analysis(cfg)

    def test_sz_crane_utilisation_passes(self):
        decision = gng.evaluate_go_no_go("test", self.results)
        sz_crit = [c for c in decision.criteria if "SZ" in c.name and "SWL" in c.name]
        assert len(sz_crit) == 1
        assert sz_crit[0].state == gng.CriterionState.PASS
        assert sz_crit[0].value < 0.7  # Well under limit

    def test_dz_crane_utilisation_passes(self):
        decision = gng.evaluate_go_no_go("test", self.results)
        dz_crit = [c for c in decision.criteria if "DZ" in c.name and "SWL" in c.name]
        assert len(dz_crit) == 1
        assert dz_crit[0].state == gng.CriterionState.PASS


class TestPrintDecision:
    """Test decision formatting."""

    def test_print_decision_returns_string(self):
        decision = gng.GoNoGoDecision(
            jumper_name="Test",
            overall_state=gng.DecisionState.GO,
            criteria=[
                gng.CriterionResult(
                    name="Test criterion",
                    state=gng.CriterionState.PASS,
                    value=1.0, limit=2.0, unit="x", margin=1.0
                )
            ],
            summary="Test summary"
        )
        output = gng.print_decision(decision)
        assert isinstance(output, str)
        assert "GO" in output
        assert "Test" in output

    def test_no_go_format(self):
        decision = gng.GoNoGoDecision(
            jumper_name="Bad Jumper",
            overall_state=gng.DecisionState.NO_GO,
            criteria=[
                gng.CriterionResult(
                    name="Failed criterion",
                    state=gng.CriterionState.FAIL,
                    value=1.0, limit=0.5, unit="x", margin=-0.5
                )
            ],
            summary="Test failure"
        )
        output = gng.print_decision(decision)
        assert "NO_GO" in output
        assert "FAIL" in output


class TestIssue472Criteria:
    """Issue #472: DNV weather/limit Go/No-Go threshold logic.

    Exercises the splash-zone Hs (DNV-ST-N001, < 1.0 m) and bend-radius
    (R/OD) criteria added for #472, plus governing-constraint reporting,
    boundary convention, and multiple-violation handling.
    """

    def setup_method(self):
        cfg = _config_with_the_table_factor()
        self.results = jl.run_jumper_analysis(cfg)

    # ----- helpers --------------------------------------------------------
    def _criterion(self, decision, name):
        match = [c for c in decision.criteria if c.name == name]
        assert len(match) == 1, f"expected exactly one '{name}'"
        return match[0]

    # ----- GO case (all within limits) ------------------------------------
    def test_go_all_within_limits(self):
        """Calm weather window (Hs 0.5 m) -> splash-zone PASS, no FAILs."""
        decision = gng.evaluate_go_no_go(
            "calm-window", self.results, sling_static_load_te=47.2, conditions={"hs_m": 0.5}
        )
        splash = self._criterion(decision, "Splash zone Hs")
        assert splash.state == gng.CriterionState.PASS
        fails = [c for c in decision.criteria if c.state == gng.CriterionState.FAIL]
        assert fails == []
        assert decision.overall_state in (
            gng.DecisionState.GO, gng.DecisionState.MARGINAL
        )

    # ----- NO-GO case (one limit exceeded, governing reported) ------------
    def test_no_go_splash_zone_exceeded_is_governing(self):
        """Hs 1.5 m > 1.0 m limit -> NO_GO with splash-zone the governing FAIL."""
        decision = gng.evaluate_go_no_go(
            "rough-window", self.results, sling_static_load_te=47.2, conditions={"hs_m": 1.5}
        )
        assert decision.overall_state == gng.DecisionState.NO_GO
        fails = [c for c in decision.criteria if c.state == gng.CriterionState.FAIL]
        assert len(fails) == 1
        assert fails[0].name == "Splash zone Hs"
        assert fails[0].value == 1.5
        assert fails[0].limit == 1.0
        assert fails[0].margin < 0  # negative margin = over the limit

    # ----- boundary case (exactly at limit) -------------------------------
    def test_boundary_exactly_at_limit_is_inclusive(self):
        """Hs == 1.0 m (exactly at limit) is allowed (inclusive: <= limit).

        Convention: a value EQUAL to a not-to-exceed limit is not a FAIL
        (value <= limit). Being exactly at the limit lands in the WARNING
        band (>= warning_factor * limit) rather than PASS.
        """
        decision = gng.evaluate_go_no_go(
            "boundary-window", self.results, conditions={"hs_m": 1.0}
        )
        splash = self._criterion(decision, "Splash zone Hs")
        assert splash.state != gng.CriterionState.FAIL
        assert splash.state == gng.CriterionState.WARNING
        assert splash.margin == 0.0  # limit - value == 0 at the boundary

    # ----- multiple violations: ordering / count -------------------------
    def test_multiple_violations_reported_in_criteria_order(self):
        """Two limits breached (Hs and R/OD) -> both reported, source order."""
        decision = gng.evaluate_go_no_go(
            "multi-violation", self.results,
            conditions={"hs_m": 2.0},
            min_bend_radius_factor=50.0,  # rigid jumper is only ~4.65x OD -> FAIL
        )
        assert decision.overall_state == gng.DecisionState.NO_GO
        fail_names = [
            c.name for c in decision.criteria
            if c.state == gng.CriterionState.FAIL
        ]
        assert "Minimum bend radius factor (R/OD)" in fail_names
        assert "Splash zone Hs" in fail_names
        # R/OD criterion is appended before the splash-zone criterion
        assert fail_names.index("Minimum bend radius factor (R/OD)") < \
            fail_names.index("Splash zone Hs")

    def test_missing_hs_is_not_a_pass(self):
        """No conditions dict -> splash-zone FAIL and NO_GO (#5143), not a
        benign 0.0 m PASS."""
        decision = gng.evaluate_go_no_go("no-weather-window", self.results)
        splash = self._criterion(decision, "Splash zone Hs")
        assert math.isnan(splash.value)
        assert splash.state == gng.CriterionState.FAIL
        assert "No splash-zone Hs" in splash.description
        assert decision.overall_state == gng.DecisionState.NO_GO


class TestPipePropertiesSensitivity:
    """The bend-radius criteria must read the analysed pipe, not fallbacks.

    Regression for the dead ``hasattr(pipe, "OD_m")`` branch:
    BarePipeProperties exposes lowercase ``od_m``/``bend_radius_m``, so the
    dataclass values previously never reached the criteria and a
    non-compliant pipe (bend radius < 1.270 m) still PASSED at the
    hardcoded fallback 1.27 m.
    """

    def _decision_for(self, pipe):
        results = {
            "pipe_properties": pipe,
            "weight_check": {"grand_total_kg": 46032.0},
        }
        return gng.evaluate_go_no_go(
            "pipe-sensitivity", results, conditions={"hs_m": 0.5},
            sz_crane_swl_te=77.5, dz_crane_swl_te=100.0,
            dynamic_factor=1.3, sling_mbl_te=1200.0,
        )

    def _criterion(self, decision, name):
        match = [c for c in decision.criteria if c.name == name]
        assert len(match) == 1
        return match[0]

    def test_noncompliant_bend_radius_fails(self):
        """40 in bend radius (1.016 m) < 1.270 m minimum -> FAIL, not a
        false PASS at the 1.27 m fallback."""
        pipe = jl.BarePipeProperties(bend_radius_inch=40.0)
        decision = self._decision_for(pipe)
        crit = self._criterion(decision, "Minimum bend radius compliance")
        assert crit.value == pytest.approx(1.016, abs=1e-6)
        assert crit.state == gng.CriterionState.FAIL
        assert decision.overall_state == gng.DecisionState.NO_GO

    def test_dataclass_od_reaches_r_over_od_criterion(self):
        pipe = jl.BarePipeProperties(od_inch=12.75)
        decision = self._decision_for(pipe)
        crit = self._criterion(decision, "Minimum bend radius factor (R/OD)")
        expected = pipe.bend_radius_m / pipe.od_m
        assert crit.value == pytest.approx(expected, abs=1e-6)

    def test_compliant_dataclass_pipe_passes(self):
        pipe = jl.BarePipeProperties()  # 50 in radius = 1.27 m exactly
        decision = self._decision_for(pipe)
        crit = self._criterion(decision, "Minimum bend radius compliance")
        assert crit.value == pytest.approx(1.27, abs=1e-6)
        assert crit.state == gng.CriterionState.WARNING


class TestIssue5143DynamicFactorOnLoad:
    """#5143: the dynamic factor multiplies the static load, not the crane
    capacity (API Spec 2C 5th ed. Sec. 3.1.2(a); API RP 2A-WSD 21st ed.
    Sec. 2.4.2.c). Values from the issue table: SZ crane 77.5 t, factor 1.3.
    """

    SZ_SWL = 77.5
    FACTOR = 1.3

    def _decision(self, lift_te, **kw):
        results = {"weight_check": {"grand_total_kg": lift_te * 1000.0}}
        args = dict(
            conditions={"hs_m": 0.5},
            sz_crane_swl_te=self.SZ_SWL, dz_crane_swl_te=100.0,
            dynamic_factor=self.FACTOR, sling_mbl_te=1200.0,
            crane_swl_uc_limit=2.0,  # isolate the dynamic check
        )
        args.update(kw)
        return gng.evaluate_go_no_go("lift", results, **args)

    def _crit(self, decision, name):
        return next(c for c in decision.criteria if c.name == name)

    @pytest.mark.parametrize(
        "lift_te, expected_uc, expected_state",
        [
            (46.0, 0.772, "PASS"),
            (60.0, 1.006, "FAIL"),
            (77.5, 1.300, "FAIL"),
            (90.0, 1.510, "FAIL"),
        ],
    )
    def test_sz_dynamic_utilisation_pins_issue_table(
        self, lift_te, expected_uc, expected_state
    ):
        crit = self._crit(
            self._decision(lift_te), "Crane dynamic capacity utilisation (SZ)"
        )
        # Closed form: static load x factor / SWL.
        assert crit.value == pytest.approx(lift_te * self.FACTOR / self.SZ_SWL)
        assert crit.value == pytest.approx(expected_uc, abs=5e-4)
        assert crit.state.name == expected_state

    def test_dz_dynamic_utilisation_uses_factor_on_load(self):
        crit = self._crit(
            self._decision(90.0), "Crane dynamic capacity utilisation (DZ)"
        )
        assert crit.value == pytest.approx(90.0 * 1.3 / 100.0)  # 1.17
        assert crit.state.name == "FAIL"

    def test_crane_inputs_change_the_result(self):
        small = self._crit(self._decision(46.0, sz_crane_swl_te=50.0),
                           "Crane dynamic capacity utilisation (SZ)")
        assert small.value == pytest.approx(46.0 * 1.3 / 50.0)
        higher_factor = self._crit(self._decision(46.0, dynamic_factor=1.5),
                                   "Crane dynamic capacity utilisation (SZ)")
        assert higher_factor.value == pytest.approx(46.0 * 1.5 / 77.5)

    def test_job_values_read_from_analysis_config(self):
        cfg = jl.KNOWN_JUMPER_CONFIGS["gom_tieback_mf_plet"]
        results = jl.run_jumper_analysis(cfg)
        weight_te = results["weight_check"]["grand_total_kg"] / 1000.0
        decision = gng.evaluate_go_no_go(
            "cfg", results, conditions={"hs_m": 0.5}
        )
        crit = self._crit(decision, "Crane dynamic capacity utilisation (SZ)")
        assert crit.value == pytest.approx(
            weight_te * cfg.ddf / cfg.crane_sz_swl_te
        )

    def test_missing_weight_refuses(self):
        with pytest.raises(ValueError, match="no total lift weight"):
            gng.evaluate_go_no_go(
                "no-weight", {}, conditions={"hs_m": 0.5},
                sz_crane_swl_te=77.5, dz_crane_swl_te=100.0,
                dynamic_factor=1.3, sling_mbl_te=1200.0,
            )

    def test_zero_weight_refuses(self):
        with pytest.raises(ValueError, match="must be positive"):
            self._decision(0.0)

    def test_missing_crane_data_refuses(self):
        results = {"weight_check": {"grand_total_kg": 46000.0}}
        with pytest.raises(ValueError, match="SZ crane SWL"):
            gng.evaluate_go_no_go("no-crane", results, conditions={"hs_m": 0.5})

    def test_sling_factor_four_on_static_load(self):
        """API RP 2A-WSD Sec. 2.4.2.f: 4 on the static sling load."""
        ok = self._crit(self._decision(46.0, sling_mbl_te=200.0,
                                       sling_static_load_te=46.0),
                        "Sling safety factor (MBL / static sling load)")
        assert ok.limit == 4.0
        assert ok.value == pytest.approx(200.0 / 46.0)  # 4.35
        assert ok.state.name == "WARNING"
        low = self._crit(self._decision(46.0, sling_mbl_te=150.0,
                                        sling_static_load_te=46.0),
                         "Sling safety factor (MBL / static sling load)")
        assert low.value == pytest.approx(150.0 / 46.0)  # 3.26 < 4
        assert low.state.name != "PASS"

    def test_no_dnv_rp_h103_section_references_remain(self):
        decision = self._decision(46.0)
        assert all("H103" not in c.reference for c in decision.criteria)


class TestIssue5243LeastDynamicFactor:
    """The least lift factor is DNVGL-ST-N001 (2016) Table 16-1, not a fixed 1.1 to 1.3."""

    def _minimum(self, lift_te, factor, **kw):
        decision = gng.evaluate_go_no_go(
            "lift", {"weight_check": {"grand_total_kg": lift_te * 1000.0}},
            conditions={"hs_m": 0.5}, sz_crane_swl_te=500.0, dz_crane_swl_te=500.0,
            dynamic_factor=factor, sling_mbl_te=1200.0, **kw)
        assert not any(c.name == "DAF maximum" for c in decision.criteria) or "daf_max" in kw
        return decision, next(c for c in decision.criteria if c.name == "DAF minimum")

    @pytest.mark.parametrize("lift_te, location, least", [
        (50.0, "offshore", 1.0 + 0.25 * math.sqrt(100.0 / 50.0)),  # 1.354
        (10.0, "offshore", 1.0 + 0.25 * math.sqrt(100.0 / 10.0)),  # 1.791
        (50.0, "inshore", 1.07 + 0.05 * math.sqrt(100.0 / 50.0)),  # 1.141
        (50.0, "onshore", 1.10),
        (150.0, "offshore", 1.25),
    ])
    def test_table_16_1_sets_the_minimum(self, lift_te, location, least):
        _, at_limit = self._minimum(lift_te, least, lift_location=location)
        assert at_limit.limit == pytest.approx(least)
        assert at_limit.state == gng.CriterionState.PASS
        assert "Table 16-1" in at_limit.reference
        decision, below = self._minimum(lift_te, least - 0.01, lift_location=location)
        assert below.state == gng.CriterionState.FAIL  # no warning band
        assert decision.overall_state == gng.DecisionState.NO_GO

    def test_a_higher_factor_is_not_rejected(self):
        """The factor 1.791 of a 10 t offshore lift failed the old maximum of 1.3."""
        decision, crit = self._minimum(10.0, 1.8, lift_location="offshore")
        assert crit.state == gng.CriterionState.PASS
        assert all("DAF" not in c.name or c.state == gng.CriterionState.PASS
                   for c in decision.criteria)

    def test_without_a_location_the_minimum_is_not_established(self):
        decision, crit = self._minimum(50.0, 1.3)
        assert crit.state == gng.CriterionState.FAIL
        assert "not established" in crit.description
        assert decision.overall_state == gng.DecisionState.NO_GO

    def test_project_limits_are_used_when_given(self):
        _, crit = self._minimum(50.0, 1.2, daf_min=1.15, daf_max=1.25)
        assert (crit.limit, crit.state) == (1.15, gng.CriterionState.PASS)
        assert crit.reference == gng.PROJECT_LIMIT
        decision, _ = self._minimum(50.0, 1.3, daf_min=1.15, daf_max=1.25)
        top = next(c for c in decision.criteria if c.name == "DAF maximum")
        assert top.state == gng.CriterionState.FAIL

    def test_workbook_jumper_factor_is_below_the_table(self):
        """47.2 t offshore: 1 + 0.25 sqrt(100 / 47.2) = 1.364, above the workbook's 1.3."""
        cfg = jl.KNOWN_JUMPER_CONFIGS["gom_tieback_mf_plet"]
        decision = gng.evaluate_go_no_go("cfg", jl.run_jumper_analysis(cfg), conditions={"hs_m": 0.5},
                                           sling_static_load_te=47.2)
        failed = [c for c in decision.criteria if c.state == gng.CriterionState.FAIL]
        assert [c.name for c in failed] == ["DAF minimum"]
        assert failed[0].limit == pytest.approx(1.364, abs=5e-4)
        assert decision.overall_state == gng.DecisionState.NO_GO


class TestGoNoGoRefusesInvalidInputs:
    """c124 audit: these inputs gave GO before the fix."""

    def setup_method(self):
        self.results = jl.run_jumper_analysis(_config_with_the_table_factor())

    def test_negative_hs_is_refused(self):
        with pytest.raises(ValueError, match="Hs must be non-negative"):
            gng.evaluate_go_no_go("neg-hs", self.results, conditions={"hs_m": -3.0})

    @pytest.mark.parametrize("kw", [
        {"sz_crane_swl_te": math.inf},
        {"dz_crane_swl_te": math.inf},
        {"sling_mbl_te": math.inf},
        {"sz_crane_swl_te": True},
    ])
    def test_non_finite_or_boolean_capacity_is_refused(self, kw):
        with pytest.raises(ValueError, match="Go/No-Go refused"):
            gng.evaluate_go_no_go("inf-cap", self.results, conditions={"hs_m": 0.5}, **kw)

    def test_dynamic_factor_below_one_is_refused(self):
        with pytest.raises(ValueError, match="below 1.0"):
            gng.evaluate_go_no_go("low-daf", self.results, conditions={"hs_m": 0.5},
                                  dynamic_factor=0.5, daf_min=0.5)

    @pytest.mark.parametrize("daf_min", [0.5, math.nan])
    def test_daf_minimum_below_one_is_refused(self, daf_min):
        with pytest.raises(ValueError, match="daf_min"):
            gng.evaluate_go_no_go("low-min", self.results, conditions={"hs_m": 0.5},
                                  daf_min=daf_min)
