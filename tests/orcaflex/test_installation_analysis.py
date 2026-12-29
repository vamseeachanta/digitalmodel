"""Tests for digitalmodel.orcaflex.installation_analysis module."""

import math

import pytest

from digitalmodel.orcaflex.installation_analysis import (
    DAFInput,
    SlingConfig,
    SplashZoneInput,
    VesselRAO,
    WeightItem,
    WeightManagement,
)


class TestVesselRAO:
    """Tests for vessel RAO and crane tip motion."""

    def test_crane_tip_heave_zero_hs(self):
        """Zero Hs should give zero crane tip motion."""
        rao = VesselRAO()
        assert rao.crane_tip_heave(0.0) == pytest.approx(0.0)

    def test_crane_tip_heave_increases_with_hs(self):
        """Crane tip heave should increase with Hs."""
        rao = VesselRAO()
        h1 = rao.crane_tip_heave(1.0)
        h2 = rao.crane_tip_heave(3.0)
        assert h2 > h1

    def test_crane_tip_velocity_positive(self):
        """Crane tip velocity should be positive for non-zero Hs."""
        rao = VesselRAO()
        v = rao.crane_tip_velocity(hs=2.0, tp=10.0)
        assert v > 0

    def test_velocity_increases_with_shorter_period(self):
        """Shorter period should give higher velocity."""
        rao = VesselRAO()
        v_long = rao.crane_tip_velocity(hs=2.0, tp=15.0)
        v_short = rao.crane_tip_velocity(hs=2.0, tp=6.0)
        assert v_short > v_long

    # Input rule #5364, issue #6305: refuse NaN and values with no physical meaning.
    @pytest.mark.parametrize(
        "hs", [float("nan"), float("inf"), -2.0, -1e-9, None, "2.0", True]
    )
    def test_crane_tip_heave_refuses_bad_hs(self, hs):
        with pytest.raises(ValueError, match="hs"):
            VesselRAO().crane_tip_heave(hs)

    @pytest.mark.parametrize("tp", [0.0, -10.0, float("nan"), float("inf"), None])
    def test_crane_tip_velocity_refuses_bad_tp(self, tp):
        with pytest.raises(ValueError, match="tp"):
            VesselRAO().crane_tip_velocity(2.0, tp)

    @pytest.mark.parametrize("hs", [float("nan"), -2.0])
    def test_crane_tip_velocity_refuses_bad_hs(self, hs):
        with pytest.raises(ValueError, match="hs"):
            VesselRAO().crane_tip_velocity(hs, 10.0)

    def test_numpy_integer_inputs_match_float(self):
        import numpy as np

        rao = VesselRAO()
        assert rao.crane_tip_heave(np.int32(2)) == rao.crane_tip_heave(2.0)
        assert rao.crane_tip_velocity(np.int32(2), np.int64(10)) == (
            rao.crane_tip_velocity(2.0, 10.0)
        )
        assert rao.crane_tip_heave(np.float32(2.0)) == pytest.approx(
            rao.crane_tip_heave(2.0)
        )

    def test_valid_values_unchanged(self):
        """Pinned from main d5b03e09b before the guards were added."""
        rao = VesselRAO()
        assert rao.crane_tip_heave(0.0) == 0.0
        assert rao.crane_tip_heave(2.0) == pytest.approx(1.5339, abs=5e-5)
        assert rao.crane_tip_velocity(2.0, 10.0) == pytest.approx(
            2.0 * math.pi * rao.crane_tip_heave(2.0) / 10.0
        )


class TestDAF:
    """Tests for Dynamic Amplification Factor."""

    def test_daf_at_least_one(self):
        """DAF should be at least 1.0."""
        daf_input = DAFInput(
            static_weight_kN=500.0,
            crane_tip_heave_m=1.0,
            sling_stiffness_kN_per_m=5000.0,
            lifted_mass_kg=50000.0,
        )
        result = daf_input.calculate_daf(wave_period=10.0)
        assert result["daf"] >= 1.0

    def test_daf_increases_with_heave(self):
        """Larger crane tip heave should give higher DAF."""
        base = dict(
            static_weight_kN=10000.0,
            sling_stiffness_kN_per_m=5000.0,
            lifted_mass_kg=50000.0,
            crane_tip_velocity_mps=0.5,
        )
        daf1 = DAFInput(crane_tip_heave_m=0.5, **base).calculate_daf()["daf"]
        daf2 = DAFInput(crane_tip_heave_m=2.0, **base).calculate_daf()["daf"]
        assert daf2 > daf1

    # Issue #5144 worked case: 50 t in air, K = 5,000 kN/m, no added mass,
    # 10 s period (beta = 0.063). W = 50 t x g = 490.33 kN. Expected values
    # from F = K z beta^2 / |1 - beta^2|, hand-computed:
    #   beta^2 = (2 pi / 10)^2 * 50,000 / 5e6 = 0.0039478
    #   F/z    = 5000 * 0.0039478 / 0.9960522 = 19.817 kN/m
    @pytest.mark.parametrize(
        "heave_m, expected_daf",
        [(0.1, 1.004), (0.5, 1.020), (1.0, 1.040)],
    )
    def test_daf_issue_5144_worked_case(self, heave_m, expected_daf):
        """Load follows the crane tip: force carries beta squared (#5144)."""
        daf_input = DAFInput(
            static_weight_kN=50.0 * 9.80665,
            crane_tip_heave_m=heave_m,
            sling_stiffness_kN_per_m=5000.0,
            lifted_mass_kg=50000.0,
            added_mass_factor=0.0,
        )
        result = daf_input.calculate_daf(wave_period=10.0)
        assert result["frequency_ratio"] == pytest.approx(0.0628, abs=1e-4)
        assert result["dynamic_force_kN"] == pytest.approx(19.817 * heave_m, abs=0.06)
        assert result["daf"] == pytest.approx(expected_daf, abs=1e-3)
        assert result["near_resonance"] is False
        assert result["slack_sling"] is False

    def test_daf_quasi_static_limit_matches_tip_acceleration(self):
        """For beta << 1 and W = M' g, DAF -> 1 + a_ct / g (closed form)."""
        mass = 50000.0
        daf_input = DAFInput(
            static_weight_kN=mass * 9.80665 / 1000.0,
            crane_tip_heave_m=1.0,
            sling_stiffness_kN_per_m=1.0e6,  # very stiff: beta ~ 0.0044
            lifted_mass_kg=mass,
            added_mass_factor=0.0,
        )
        a_ct = (2.0 * math.pi / 10.0) ** 2 * 1.0
        result = daf_input.calculate_daf(wave_period=10.0)
        assert result["daf"] == pytest.approx(1.0 + a_ct / 9.80665, abs=1e-3)

    def test_daf_falls_with_sling_stiffness_below_resonance(self):
        """A stiffer sling lowers beta and so the force (the #5144 trend)."""
        base = dict(
            static_weight_kN=490.33,
            crane_tip_heave_m=1.0,
            lifted_mass_kg=50000.0,
            added_mass_factor=0.0,
        )
        soft = DAFInput(sling_stiffness_kN_per_m=500.0, **base).calculate_daf()
        stiff = DAFInput(sling_stiffness_kN_per_m=5000.0, **base).calculate_daf()
        assert stiff["daf"] < soft["daf"]

    def test_daf_near_resonance_flagged_not_capped(self):
        """Near resonance the factor is reported uncapped and flagged."""
        # K chosen so T_n = 10.5 s against a 10 s period: beta = 1.05.
        mass = 50000.0
        omega_n = 2.0 * math.pi / 10.5
        k_kn = mass * omega_n**2 / 1000.0
        result = DAFInput(
            static_weight_kN=490.33,
            crane_tip_heave_m=1.0,
            sling_stiffness_kN_per_m=k_kn,
            lifted_mass_kg=mass,
            added_mass_factor=0.0,
        ).calculate_daf(wave_period=10.0)
        beta2 = (10.5 / 10.0) ** 2
        expected_force = k_kn * beta2 / abs(1.0 - beta2)
        assert result["amplification"] == pytest.approx(1.0 / abs(1.0 - beta2), abs=1e-3)
        assert result["dynamic_force_kN"] == pytest.approx(expected_force, abs=0.1)
        assert result["daf"] == pytest.approx(1.0 + expected_force / 490.33, abs=1e-3)
        assert result["near_resonance"] is True
        assert result["slack_sling"] is False
        assert len(result["warnings"]) == 1

    def test_daf_slack_sling_flagged(self):
        """Dynamic force above the static hook load flags a slack sling."""
        # M' = 100 t, K = 5,000 kN/m, T = 10 s: F = 5000 * 2 * b2 / (1 - b2)
        b2 = (2.0 * math.pi / 10.0) ** 2 * 100000.0 / 5.0e6
        expected_force = 5000.0 * 2.0 * b2 / (1.0 - b2)
        result = DAFInput(
            static_weight_kN=10.0,
            crane_tip_heave_m=2.0,
            sling_stiffness_kN_per_m=5000.0,
            lifted_mass_kg=50000.0,
            added_mass_factor=1.0,
        ).calculate_daf(wave_period=10.0)
        assert result["dynamic_force_kN"] == pytest.approx(expected_force, abs=0.1)
        assert result["daf"] == pytest.approx(1.0 + expected_force / 10.0, abs=1e-2)
        assert result["slack_sling"] is True
        assert result["near_resonance"] is False

    def test_daf_at_resonance_raises(self):
        """At beta = 1 the undamped response is unbounded: refuse."""
        mass = 50000.0
        k_kn = mass * (2.0 * math.pi / 10.0) ** 2 / 1000.0
        daf_input = DAFInput(
            sling_stiffness_kN_per_m=k_kn,
            lifted_mass_kg=mass,
            added_mass_factor=0.0,
        )
        with pytest.raises(ValueError, match="unbounded"):
            daf_input.calculate_daf(wave_period=10.0)

    def test_daf_rejects_non_positive_period(self):
        with pytest.raises(ValueError, match="wave_period"):
            DAFInput().calculate_daf(wave_period=0.0)

    @pytest.mark.parametrize("period", [float("nan"), float("inf"), -float("inf")])
    def test_daf_rejects_non_finite_period(self, period):
        """Issue #6303: NaN gave NaN DAF with both flags clean."""
        with pytest.raises(ValueError, match="wave_period"):
            DAFInput().calculate_daf(wave_period=period)

    @pytest.mark.parametrize("limit", [float("nan"), float("inf")])
    def test_daf_rejects_non_finite_flag_limit(self, limit):
        """Issue #6303: NaN limit lost the resonance flag at beta = 0.8."""
        daf_input = DAFInput()
        period = daf_input.natural_period / 0.8
        with pytest.raises(ValueError, match="amplification_flag_limit"):
            daf_input.calculate_daf(period, limit)

    def test_daf_accepts_numpy_scalar_inputs(self):
        """NumPy scalars give the same result as Python floats."""
        import numpy as np

        daf_input = DAFInput()
        ref = daf_input.calculate_daf(10.0, 2.0)
        got = daf_input.calculate_daf(np.float32(10.0), np.int32(2))
        assert got["daf"] == pytest.approx(ref["daf"], rel=1e-6)
        assert got["near_resonance"] == ref["near_resonance"]

    @pytest.mark.parametrize(
        "field",
        ["static_weight_kN", "crane_tip_heave_m", "sling_stiffness_kN_per_m",
         "lifted_mass_kg", "added_mass_factor"],
    )
    @pytest.mark.parametrize("value", [float("nan"), float("inf")])
    def test_daf_input_rejects_non_finite_fields(self, field, value):
        """Issue #6303: infinite stiffness gave ZeroDivisionError later."""
        with pytest.raises(ValueError):
            DAFInput(**{field: value})

    def test_natural_period_positive(self):
        """System natural period should be positive."""
        daf_input = DAFInput(
            static_weight_kN=100.0,
            sling_stiffness_kN_per_m=10000.0,
            lifted_mass_kg=10000.0,
        )
        assert daf_input.natural_period > 0


class TestSlingConfig:
    """Tests for sling tension calculation."""

    def test_sling_tension_per_leg(self):
        """Sling tension should account for angle and number of slings."""
        sling = SlingConfig(num_slings=4, sling_angle_deg=60.0, sling_mbl_kN=2000.0)
        result = sling.calculate_sling_tension(hook_load_kN=1000.0)
        # DNVGL-ST-E273, 2.7-3 Portable offshore units, April 2016, §3.5.5:
        # matched four-leg SKL=1.33; T=1000*0.25*1.33*1.05/sin(60)=403.13 kN.
        assert result["sling_tension_per_leg_kN"] == pytest.approx(403.1348254616562)
        assert result["most_loaded_share"] == 0.25
        assert "equal split assumed" in result["load_share_basis"]

    @pytest.mark.parametrize("legs, skl", [(1, 1.0), (2, 1.1), (3, 1.1), (4, 1.33)])
    def test_default_skl_by_leg_count(self, legs, skl):
        sling = SlingConfig(num_slings=legs)
        result = sling.calculate_sling_tension(1000.0)
        assert sling.skew_load_factor is None
        assert sling.effective_skew_load_factor == skl
        assert result["skew_load_factor_input"] is None
        assert result["skew_load_factor"] == skl
        if legs > 1:
            assert "DNVGL-ST-E273" in result["skew_load_factor_source"]
            assert "April 2016" in result["skew_load_factor_source"]
            citation = result["citations"][0]
            assert citation["section"] == "3.5.5"
            assert citation["revision"] == "2016-04"
            assert citation["title"] == "2.7-3 Portable offshore units"
            assert citation["url"] == "https://www.dnv.com/rules-standards/"
            assert "POU standard" in citation["note"]
            assert "DNV-ST-N001 Sec.16" in citation["note"]
        else:
            assert "modelling convention" in result["clause_scope"]

    def test_offset_cog_exceeds_equal_split(self):
        # 2 points at x=-2,+2 m; extreme CoG x=+1 m. Moment balance:
        # R_right*4 = W*3 => shares 0.25,0.75 (SKL excludes this effect).
        sling = SlingConfig(
            num_slings=2, lift_points_m=[(-2.0, 0.0), (2.0, 0.0)],
            cog_offset_m=(1.0, 0.0),
        )
        result = sling.calculate_sling_tension(1000.0)
        equal = SlingConfig(num_slings=2).calculate_sling_tension(1000.0)
        assert result["sling_tension_per_leg_kN"] > equal["sling_tension_per_leg_kN"]
        assert result["most_loaded_share"] == pytest.approx(0.75)
        assert result["sling_tension_per_leg_kN"] == pytest.approx(1000.2593413710268)
        assert "statics" in result["load_share_basis"]

    def test_three_leg_hand_calculation(self):
        # Triangle (0,0),(6,0),(0,3), centroid (2,1), CoG (3,0.75).
        # Sum R=W; 6*R2=3*W; 3*R3=0.75*W => (0.25,0.5,0.25).
        sling = SlingConfig(
            num_slings=3, lift_points_m=[(0, 0), (6, 0), (0, 3)],
            cog_offset_m=(1.0, -0.25), sling_angle_deg=30, tilt_factor=1.0,
            sling_mbl_kN=3000,
        )
        result = sling.calculate_sling_tension(1000)
        assert result["most_loaded_share"] == pytest.approx(0.5)
        assert result["sling_tension_per_leg_kN"] == pytest.approx(1100.0)
        assert result["sling_utilisation"] == pytest.approx(0.3667)
        assert result["achieved_safety_factor"] == pytest.approx(2.73)
        assert result["pass"] is False

    def test_four_leg_extreme_cog_share_hand_calculation(self):
        # Independently supplied PL=40% at extreme CoG, not another SKL.
        sling = SlingConfig(
            num_slings=4, most_loaded_share=0.4, sling_angle_deg=30,
            tilt_factor=1.0,
        )
        result = sling.calculate_sling_tension(1000)
        assert result["sling_tension_per_leg_kN"] == pytest.approx(1064.0)
        assert result["most_loaded_share"] == 0.4
        assert "extreme CoG" in result["load_share_basis"]

    def test_explicit_skl_override_is_reported(self):
        result = SlingConfig(skew_load_factor=1.2).calculate_sling_tension(1000)
        assert result["skew_load_factor_input"] == 1.2
        assert result["skew_load_factor"] == 1.33
        assert result["sling_tension_per_leg_kN"] == pytest.approx(403.1348254616562)
        assert "explicit override" in result["skew_load_factor_source"]
        assert result["skew_load_factor_below_minimum"] is True
        assert result["achieved_safety_factor"] > 3.0
        assert result["pass"] is False

    @pytest.mark.parametrize("legs, minimum, tension", [
        (2, 1.1, 666.8395609140179), (3, 1.1, 444.5597072760119), (4, 1.33, 403.1348254616562),
    ])
    def test_below_minimum_skl_cannot_pass(self, legs, minimum, tension):
        result = SlingConfig(
            num_slings=legs, skew_load_factor=1.0, sling_mbl_kN=10000,
        ).calculate_sling_tension(1000)
        assert result["skew_load_factor_input"] == 1.0
        assert result["skew_load_factor"] == minimum
        assert result["sling_tension_per_leg_kN"] == pytest.approx(tension)
        assert result["skew_load_factor_below_minimum"] is True
        assert result["pass"] is False

    @pytest.mark.parametrize("factor", [None, 1.33, 1.5])
    @pytest.mark.parametrize("opt_in", [False, True])
    def test_revalidation_preserves_default_provenance(self, factor, opt_in):
        sling = SlingConfig(skew_load_factor=factor, allow_equal_load_share=opt_in)
        before = sling.calculate_sling_tension(1000)
        restored = SlingConfig.model_validate(sling.model_dump())
        assert restored is not sling
        assert restored.skew_load_factor == factor
        assert restored.calculate_sling_tension(1000) == before
        assert before["pass"] is opt_in
        assert before["load_share_assumed"] is True
        assert restored.allow_equal_load_share is opt_in

    @pytest.mark.parametrize("share", [0, 0.24, 1.01, float("nan"), float("inf")])
    def test_invalid_most_loaded_share(self, share):
        with pytest.raises(ValueError):
            SlingConfig(most_loaded_share=share).calculate_sling_tension(1000)

    @pytest.mark.parametrize("kwargs", [
        {"cog_offset_m": (1, 0)},
        {"num_slings": 2, "lift_points_m": [(0, 0), (0, 0)], "cog_offset_m": (0, 0)},
        {"num_slings": 2, "lift_points_m": [(-2, 0), (2, 0)], "cog_offset_m": (0, 1)},
        {"num_slings": 2, "lift_points_m": [(-2, 0), (2, 0)], "cog_offset_m": (3, 0)},
        {"num_slings": 3, "lift_points_m": [(0, 0), (1, 0), (2, 0)], "cog_offset_m": (0, 0)},
        {"num_slings": 3, "lift_points_m": [(0, 0), (6, 0), (0, 3)], "cog_offset_m": (5, 5)},
        {"num_slings": 2, "lift_points_m": [(-2, 0)], "cog_offset_m": (0, 0)},
        {"num_slings": 2, "lift_points_m": [(-2, 0), (2, 0)]},
        {"num_slings": 2, "lift_points_m": [(-2, 0), (2, 0)], "cog_offset_m": (float("nan"), 0)},
        {"num_slings": 2, "lift_points_m": [(-2, 0), (2, 0)], "cog_offset_m": (0, 0), "most_loaded_share": 0.6},
        {"num_slings": 4, "lift_points_m": [(-1, -1), (1, -1), (1, 1), (-1, 1)], "cog_offset_m": (0, 0)},
        {"num_slings": 5},
    ])
    def test_unsupported_or_inconsistent_geometry(self, kwargs):
        with pytest.raises(ValueError):
            SlingConfig(**kwargs).calculate_sling_tension(1000)

    def test_more_than_four_legs_requires_explicit_skl(self):
        result = SlingConfig(
            num_slings=5, skew_load_factor=1.5,
            skew_load_factor_justification="Independent five-leg tolerance assessment",
        ).calculate_sling_tension(1000)
        assert result["skew_load_factor"] == 1.5
        assert "explicit override" in result["skew_load_factor_source"]

    @pytest.mark.parametrize("load", [-1, float("nan"), float("inf")])
    def test_invalid_hook_load(self, load):
        with pytest.raises(ValueError):
            SlingConfig().calculate_sling_tension(load)

    def test_steeper_angle_lower_tension(self):
        """Steeper sling angle should give lower sling tension."""
        sling_steep = SlingConfig(
            sling_angle_deg=80.0, skew_load_factor=1.33,
            skew_load_factor_justification="Independent steep-angle rigging assessment",
        )
        sling_shallow = SlingConfig(sling_angle_deg=30.0)
        t_steep = sling_steep.calculate_sling_tension(500.0)["sling_tension_per_leg_kN"]
        t_shallow = sling_shallow.calculate_sling_tension(500.0)[
            "sling_tension_per_leg_kN"
        ]
        assert t_steep < t_shallow

    @pytest.mark.parametrize("kwargs", [
        {"sling_angle_deg": 75}, {"has_spreader_bars": True},
        {"portable_unit_mgw_t": 100.1}, {"matched_slings": False},
        {"num_slings": 5},
    ])
    def test_outside_clause_scope_requires_justified_skl(self, kwargs):
        for override in ({}, {"skew_load_factor": 1.5}, {
            "skew_load_factor": 1.5, "skew_load_factor_justification": "  ",
        }):
            with pytest.raises(ValueError, match="outside clause scope"):
                SlingConfig(**kwargs, **override)
        result = SlingConfig(
            **kwargs, skew_load_factor=1.5,
            skew_load_factor_justification="Independent rigging tolerance assessment",
        ).calculate_sling_tension(500)
        assert "outside clause scope" in result["clause_scope"]
        assert "outside clause scope" in result["skew_load_factor_source"]
        assert result["skew_load_factor"] == 1.5
        assert result["skew_load_factor_justification"] == "Independent rigging tolerance assessment"

    def test_clause_boundaries_and_matched_sling_assumption(self):
        result = SlingConfig(
            sling_angle_deg=60, portable_unit_mgw_t=100,
        ).calculate_sling_tension(500)
        assert result["skew_load_factor"] == 1.33
        assert result["clause_scope"] == "within clause scope"
        assert result["matched_slings"] is True
        assert "matched slings, EN 13414-1 tolerances" in result["skew_load_factor_source"]
        unknown_mass = SlingConfig().calculate_sling_tension(1000)
        assert "MGW <=100 t assumed; not verified" in unknown_mass["clause_scope"]

    def test_safety_factor_check(self):
        """Should pass with low load, fail with high load."""
        sling = SlingConfig(sling_mbl_kN=2000.0, most_loaded_share=0.25)
        result_low = sling.calculate_sling_tension(200.0)
        result_high = sling.calculate_sling_tension(5000.0)
        assert result_low["pass"] is True
        assert result_high["pass"] is False


class TestSplashZone:
    """Tests for splash zone analysis."""

    def test_hook_load_equals_force_component_sum(self):
        """Hook load must include each reported force component once in kN."""
        sz = SplashZoneInput()
        result = sz.calculate_splash_zone_loads()
        components = math.fsum(
            result[key]
            for key in (
                "object_inertia_kN",
                "slamming_force_kN",
                "drag_force_kN",
                "added_mass_force_kN",
            )
        )
        # Five independently rounded outputs can differ by at most 0.25 kN.
        assert result["max_dynamic_hook_load_kN"] == pytest.approx(
            sz.dry_weight_kN + components, abs=0.25
        )

    def test_hook_loads_keep_added_mass_force_6306(self):
        """Defaults: dry 500 kN, submerged 350 kN, z = 1.5 m, T = 8 s, A = 25 m2, h = 5 m, Ca = 1.

        Hand calculation (#6306), rho = 1025 kg/m3:
          omega = 2 pi / 8 = 0.785398 rad/s; v = 1.178097 m/s; a = 0.925275 m/s2
          slam  = 0.5 x 1025 x 5 x 25 x (1.178097 + 0.25)^2 = 130653.0 N
          drag  = 0.5 x 1025 x 2 x 25 x (1.178097 + 0.25)^2 = 52261.2 N
          added = 1 x 1025 x (25 x 5 x 0.5) x 0.925275      = 59275.5 N
          object = 500 x 0.925275 / 9.80665 = 47.176 kN
          max = 500 + 289.3656 kN, min = 350 - 289.3656 kN
        """
        result = SplashZoneInput().calculate_splash_zone_loads()
        assert result["added_mass_force_kN"] == pytest.approx(59.3, abs=0.05)
        assert result["max_dynamic_hook_load_kN"] == pytest.approx(789.3656, abs=0.05)
        assert result["min_dynamic_hook_load_kN"] == pytest.approx(60.6344, abs=0.05)
        no_ca = SplashZoneInput(added_mass_coefficient=0.0).calculate_splash_zone_loads()
        assert no_ca["max_dynamic_hook_load_kN"] == pytest.approx(730.0901, abs=0.05)

    def test_slamming_force_positive(self):
        """Slamming force should be positive."""
        sz = SplashZoneInput(
            dry_weight_kN=500.0,
            submerged_weight_kN=350.0,
            projected_area_m2=25.0,
            crane_tip_heave_m=1.5,
            wave_period_s=8.0,
        )
        result = sz.calculate_splash_zone_loads()
        assert result["slamming_force_kN"] > 0

    def test_max_load_exceeds_dry_weight(self):
        """Maximum dynamic load should exceed static dry weight."""
        sz = SplashZoneInput(crane_tip_heave_m=2.0)
        result = sz.calculate_splash_zone_loads()
        assert result["max_dynamic_hook_load_kN"] > sz.dry_weight_kN

    def test_zero_heave_small_dynamic(self):
        """Near-zero heave should give small dynamic loads."""
        sz = SplashZoneInput(crane_tip_heave_m=0.01)
        result = sz.calculate_splash_zone_loads()
        # Even small heave adds to steady lowering at 0.25 m/s.
        slam = 0.5 * 1.025 * 5 * 25 * (0.25 + 0.01 * math.pi / 4)**2
        assert result["slamming_force_kN"] == pytest.approx(slam, abs=0.05)


class TestWeightManagement:
    """Tests for weight management."""

    def test_total_weight(self):
        """Total weight should sum all items."""
        wm = WeightManagement(
            items=[
                WeightItem(
                    description="Structure",
                    dry_weight_kN=500.0,
                    submerged_weight_kN=350.0,
                ),
                WeightItem(
                    description="Equipment",
                    dry_weight_kN=200.0,
                    submerged_weight_kN=180.0,
                ),
            ]
        )
        assert wm.total_dry_weight == pytest.approx(700.0)
        assert wm.total_submerged_weight == pytest.approx(530.0)

    def test_contingency(self):
        """Contingency should add percentage to dry weight."""
        wm = WeightManagement(
            items=[
                WeightItem(
                    description="Main", dry_weight_kN=1000.0, submerged_weight_kN=700.0
                )
            ],
            contingency_pct=10.0,
        )
        assert wm.total_with_contingency == pytest.approx(1100.0)

    def test_cog_calculation(self):
        """COG should be weighted average."""
        wm = WeightManagement(
            items=[
                WeightItem(description="A", dry_weight_kN=100.0, cog_x=1.0),
                WeightItem(description="B", dry_weight_kN=100.0, cog_x=3.0),
            ]
        )
        cog = wm.calculate_cog()
        assert cog["cog_x"] == pytest.approx(2.0)

    def test_summary_table(self):
        """Summary table should include totals."""
        wm = WeightManagement(
            items=[
                WeightItem(
                    description="Item1", dry_weight_kN=100.0, submerged_weight_kN=80.0
                ),
            ]
        )
        summary = wm.generate_summary()
        assert len(summary) >= 2  # items + totals
        assert summary[-1]["description"].startswith("TOTAL")


@pytest.mark.parametrize("opt_in", [False, True])
def test_equal_share_requires_explicit_acceptance(opt_in):
    # DNVGL-ST-E273 (April 2016), §3.5.5: PL includes the extreme CoG;
    # the matched four-leg SKL=1.33 covers length tolerances only.
    result = SlingConfig(allow_equal_load_share=opt_in).calculate_sling_tension(1000)
    assert result["load_share_assumed"] is True
    assert result["allow_equal_load_share"] is opt_in
    assert result["pass"] is opt_in


def test_supplied_share_needs_no_equal_split_opt_in():
    result = SlingConfig(most_loaded_share=0.3).calculate_sling_tension(1000)
    assert result["load_share_assumed"] is False
    assert result["pass"] is True


def test_equal_share_opt_in_cannot_bypass_skew_floor():
    result = SlingConfig(allow_equal_load_share=True, skew_load_factor=1.1).calculate_sling_tension(10)
    assert result["skew_load_factor_below_minimum"] is True
    assert result["pass"] is False


def _two_leg_sling(**kwargs):
    return SlingConfig(**{**dict(
        num_slings=2, sling_angle_deg=45, sling_mbl_kN=500, most_loaded_share=0.5,
    ), **kwargs})


HOOK_20T_KN = 20 * 9.80665


def test_two_leg_sling_fails_the_api_factor_5166():
    # API RP 2A-WSD (21st edition) Sec. 2.4.2.f asks for 4 on static sling load.
    # 196.133 * 0.5 / sin 45 = 138.687 kN, 500 / 138.69 = 3.605; with SKL 1.1
    # and tilt 1.05 the tension is 160.183 kN and the factor 3.12.
    result = _two_leg_sling().calculate_sling_tension(HOOK_20T_KN)
    assert result["static_sling_load_kN"] == pytest.approx(138.6869743144611)
    assert result["safety_factor_on_static_load"] == pytest.approx(3.605, abs=0.006)
    assert result["sling_tension_per_leg_kN"] == pytest.approx(160.1834553332026)
    assert result["achieved_safety_factor"] == pytest.approx(3.12)
    assert result["required_safety_factor"] == 4.0
    assert result["pass"] is False
    assert "2.4.2.f" in result["safety_factor_basis"]
    assert "static sling load" in result["safety_factor_basis"]
    assert "project assumption" in result["tilt_factor_basis"]
    assert result["citations"][1]["section"] == "2.4.2.f"


def test_four_leg_sling_is_checked_with_skew_and_tilt_5166():
    # 4.33 on static load alone; 3.10 once SKL 1.33 and tilt 1.05 are included.
    result = _two_leg_sling(
        num_slings=4, sling_mbl_kN=300, most_loaded_share=0.25,
    ).calculate_sling_tension(HOOK_20T_KN)
    assert result["safety_factor_on_static_load"] == pytest.approx(4.33)
    assert result["achieved_safety_factor"] == pytest.approx(3.10)
    assert result["pass"] is False


def test_factor_below_four_needs_a_reason_5166():
    for reason in (None, "  "):
        with pytest.raises(ValueError, match="carefully controlled"):
            _two_leg_sling(safety_factor=3.0, safety_factor_justification=reason)
    result = _two_leg_sling(
        safety_factor=3.0, safety_factor_justification="Sheltered lift, weighed load",
    ).calculate_sling_tension(HOOK_20T_KN)
    assert result["pass"] is True
    assert result["safety_factor_justification"] == "Sheltered lift, weighed load"


@pytest.mark.parametrize("factor", [2.99, float("nan"), float("inf")])
def test_factor_below_three_or_not_finite_is_refused_5166(factor):
    with pytest.raises(ValueError):
        _two_leg_sling(safety_factor=factor, safety_factor_justification="any")


def test_factor_lowered_after_construction_is_refused_5166():
    sling = _two_leg_sling()
    sling.safety_factor = 3.0
    with pytest.raises(ValueError, match="carefully controlled"):
        sling.calculate_sling_tension(HOOK_20T_KN)


def _sling_with_legs_6348(legs):
    if legs <= 4:
        return SlingConfig(num_slings=legs, allow_equal_load_share=True)
    return SlingConfig(
        num_slings=legs, sling_angle_deg=89, skew_load_factor=1.0,
        skew_load_factor_justification="Independent rigging tolerance assessment",
        allow_equal_load_share=True,
    )


@pytest.mark.parametrize("legs", [1, 2, 3, 4, 5, 6])
def test_tension_doubles_exactly_with_hook_load_6348(legs):
    # Doubling a float is exact, so an unrounded T = W*PL*SKL*tilt/sin(theta)
    # doubles exactly; a 0.1 kN rounding breaks it (round(1.75, 1) = 1.8).
    sling = _sling_with_legs_6348(legs)
    for load in (1.0, 10.0, 123.4, 777.7, 10000.0):
        single = sling.calculate_sling_tension(load)
        double = sling.calculate_sling_tension(2 * load)
        for key in ("sling_tension_per_leg_kN", "static_sling_load_kN"):
            assert double[key] == 2 * single[key], (load, key)


def test_light_lift_tension_is_not_rounded_6348():
    # 4 legs, 60 deg, SKL 1.33, tilt 1.05: T = 1*0.25*1.33*1.05/sin 60;
    # static = 1*0.25/sin 60 (issue #6348; rounded code returned 0.4 and 0.3).
    result = SlingConfig().calculate_sling_tension(1.0)
    sin60 = math.sin(math.radians(60))
    assert result["sling_tension_per_leg_kN"] == pytest.approx(0.40313482546165624, rel=1e-12, abs=0)
    assert result["static_sling_load_kN"] == pytest.approx(0.25 / sin60, rel=1e-12, abs=0)
    six = _sling_with_legs_6348(6).calculate_sling_tension(10.0)
    assert six["sling_tension_per_leg_kN"] == pytest.approx(1.7502665740768386, rel=1e-12, abs=0)


@pytest.mark.parametrize("load", [None, True, False, "1000", "abc", [1000.0]])
def test_hook_load_refuses_non_numbers_6348(load):
    import numpy as np

    with pytest.raises(ValueError, match="hook_load_kN"):
        SlingConfig().calculate_sling_tension(load)
    with pytest.raises(ValueError, match="hook_load_kN"):
        SlingConfig().calculate_sling_tension(np.bool_(True))


@pytest.mark.parametrize("kind", ["int32", "int64", "float32", "float64"])
def test_hook_load_accepts_numpy_numbers_6348(kind):
    import numpy as np

    expected = SlingConfig().calculate_sling_tension(1000.0)
    result = SlingConfig().calculate_sling_tension(np.dtype(kind).type(1000))
    for key in ("sling_tension_per_leg_kN", "static_sling_load_kN"):
        assert type(result[key]) is float
        assert result[key] == expected[key]
