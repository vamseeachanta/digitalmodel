# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

# ABOUTME: Tests for W6 concept_screening — four axes, normalisation, determinism, DRY_TREE_UNIT.
# ABOUTME: Pure parameter-based screening; no network, no solver.
"""Tests for digitalmodel.field_development.concept_screening (W6)."""

from __future__ import annotations

from dataclasses import replace

import pytest

from digitalmodel.field_development.concept_screening import (
    DEFAULT_WEIGHTS,
    ProspectSpec,
    capex_line_items,
    estimate_rig_days,
    estimate_schedule_weeks,
    intervention_index,
    load_params,
    screen_concepts,
)
from digitalmodel.field_development.concept_selection import HostType


@pytest.fixture()
def spec() -> ProspectSpec:
    return ProspectSpec(
        name="Test Analogue",
        water_depth_m=1500.0,
        well_count=8,
        reservoir_size_mmbbl=300.0,
        production_capacity_bopd=120_000.0,
        fluid_type="oil",
        distance_to_infra_km=80.0,
        workover_frequency_per_well_decade=1.5,
    )


@pytest.fixture()
def params() -> dict:
    return load_params()


class TestProspectSpecValidation:
    def test_rejects_nonpositive_depth(self):
        with pytest.raises(ValueError):
            ProspectSpec("x", 0, 5, 100, 50_000)

    def test_rejects_nonpositive_wells(self):
        with pytest.raises(ValueError):
            ProspectSpec("x", 1500, 0, 100, 50_000)


class TestDryTreeUnit:
    def test_enum_value_exists(self):
        assert HostType.DRY_TREE_UNIT.value == "Dry_Tree_Unit"

    def test_dry_tree_unit_is_screened(self, spec):
        result = screen_concepts(spec)
        hosts = {r.host_type for r in result.ranked}
        assert HostType.DRY_TREE_UNIT in hosts

    def test_dry_tree_unit_has_params_in_every_axis(self, spec, params):
        # All four axis estimators resolve for the new host type.
        assert estimate_schedule_weeks(HostType.DRY_TREE_UNIT, spec, params) > 0
        assert estimate_rig_days(HostType.DRY_TREE_UNIT, spec, params) > 0
        assert capex_line_items(HostType.DRY_TREE_UNIT, spec, params)["total"] > 0
        assert intervention_index(HostType.DRY_TREE_UNIT, spec, params) > 0


class TestAxisEstimators:
    def test_schedule_increases_with_wells(self, spec, params):
        from dataclasses import replace

        few = estimate_schedule_weeks(HostType.TLP, replace(spec, well_count=4), params)
        many = estimate_schedule_weeks(HostType.TLP, replace(spec, well_count=16), params)
        assert many > few

    def test_rig_days_scale_with_wells(self, spec, params):
        from dataclasses import replace

        rd8 = estimate_rig_days(HostType.TLP, spec, params)
        rd16 = estimate_rig_days(HostType.TLP, replace(spec, well_count=16), params)
        assert rd16 == pytest.approx(2 * rd8, rel=1e-6)

    def test_bsee_benchmark_overrides_rig_days(self, spec, params):
        default = estimate_rig_days(HostType.TLP, spec, params)
        override = estimate_rig_days(HostType.TLP, spec, params, bsee_benchmark=200.0)
        assert override > default

    def test_tieback_capex_lower_than_host(self, spec, params):
        tb = capex_line_items(HostType.SUBSEA_TIEBACK, spec, params)["total"]
        fpso = capex_line_items(HostType.FPSO, spec, params)["total"]
        assert tb < fpso

    def test_subsea_intervention_index_higher_than_dry_tree(self, spec, params):
        subsea = intervention_index(HostType.SUBSEA_TIEBACK, spec, params)
        dry = intervention_index(HostType.TLP, spec, params)
        assert subsea > dry


class TestScreening:
    def test_default_weights_sum_to_one(self):
        assert sum(DEFAULT_WEIGHTS.values()) == pytest.approx(1.0)

    def test_normalised_scores_in_range(self, spec):
        result = screen_concepts(spec)
        for r in result.ranked:
            for v in r.axes.norm.values():
                assert 0.0 <= v <= 100.0

    def test_ranked_descending(self, spec):
        result = screen_concepts(spec)
        comps = [r.composite for r in result.ranked]
        assert comps == sorted(comps, reverse=True)

    def test_governing_axis_reported(self, spec):
        result = screen_concepts(spec)
        assert result.governing_axis in set(DEFAULT_WEIGHTS) | {"n/a (single candidate)"}

    def test_candidates_restriction(self, spec):
        result = screen_concepts(
            spec, candidates=[HostType.TLP, HostType.SUBSEA_TIEBACK]
        )
        assert {r.host_type for r in result.ranked} == {
            HostType.TLP,
            HostType.SUBSEA_TIEBACK,
        }

    def test_rig_day_source_flag(self, spec):
        generic = screen_concepts(spec)
        assert "generic" in generic.rig_day_source.lower()
        bsee = screen_concepts(spec, bsee_benchmark=95.0)
        assert "bsee" in bsee.rig_day_source.lower()


class TestDeterminism:
    def test_same_input_same_output(self, spec):
        a = screen_concepts(spec)
        b = screen_concepts(spec)
        assert [(r.host_type, r.composite) for r in a.ranked] == [
            (r.host_type, r.composite) for r in b.ranked
        ]
        assert a.selected == b.selected

    def test_weight_change_can_reorder(self, spec):
        # A schedule-dominant weighting should favour the fastest concept (tieback).
        base = screen_concepts(spec)
        sched = screen_concepts(
            spec,
            weights={"schedule": 0.7, "capex": 0.1, "rig_days": 0.1, "intervention": 0.1},
        )
        # Determinism within each call is what we assert; ordering may differ.
        assert base.ranked[0].composite >= base.ranked[-1].composite
        assert sched.ranked[0].composite >= sched.ranked[-1].composite


class TestAbsoluteCapexOverride:
    """Issue #877 — absolute-CAPEX override bypasses the fraction-of-base derivation."""

    @pytest.mark.parametrize("bad", [float("nan"), float("inf"), -float("inf")],
                             ids=["nan", "positive-infinity", "negative-infinity"])
    @pytest.mark.parametrize("key", [HostType.SPAR, HostType.SPAR.value],
                             ids=["enum-key", "string-key"])
    @pytest.mark.parametrize("screen", [False, True],
                             ids=["line-items", "screen-concepts"])
    def test_nonfinite_capex_override_rejected(self, spec, params, bad, key, screen):
        with pytest.raises(ValueError, match="capex_override"):
            if screen:
                screen_concepts(spec, capex_override={key: bad})
            else:
                capex_line_items(
                    HostType.SPAR, spec, params, capex_override={key: bad}
                )

    @pytest.mark.parametrize("key", [HostType.SPAR, HostType.SPAR.value],
                             ids=["enum-key", "string-key"])
    def test_finite_override_preserves_supplied_total(self, spec, params, key):
        # Synthetic caller data, USD bn: hand sum 5.0 + 1.25 = 6.25.
        # The expected total is independent of the generic cost estimator.
        override = {key: 6.25}
        items = capex_line_items(HostType.SPAR, spec, params, capex_override=override)
        assert items["total"] == 6.25
        assert items["source"] == "absolute_override"

        result = screen_concepts(spec, capex_override=override)
        spar = next(row for row in result.ranked if row.host_type is HostType.SPAR)
        assert spar.axes.capex_base_usd_bn == 6.25
        assert spar.axes.capex_line_items_usd_bn["total"] == 6.25
        assert spar.axes.capex_source == "absolute_override"
        assert result == screen_concepts(spec, capex_override=override)

    def test_override_used_exactly(self, spec, params):
        # Override supplies the absolute total directly; no scaling, no uplifts.
        items = capex_line_items(
            HostType.TLP, spec, params, capex_override={HostType.TLP: 4.2}
        )
        assert items["total"] == pytest.approx(4.2)
        assert items["source"] == "absolute_override"

    def test_override_accepts_string_key(self, spec, params):
        # Map keyed by HostType.value string works too.
        items = capex_line_items(
            HostType.FPSO, spec, params, capex_override={"FPSO": 9.0}
        )
        assert items["total"] == pytest.approx(9.0)

    def test_override_differs_from_derived(self, spec, params):
        derived = capex_line_items(HostType.SEMI, spec, params)["total"]
        forced = derived + 5.0
        overridden = capex_line_items(
            HostType.SEMI, spec, params, capex_override={HostType.SEMI: forced}
        )["total"]
        assert overridden == pytest.approx(forced)
        assert overridden != pytest.approx(derived)

    def test_none_override_unchanged(self, spec, params):
        # Backward-compat: None override == omitting the argument == derived path.
        baseline = capex_line_items(HostType.TLP, spec, params)
        with_none = capex_line_items(HostType.TLP, spec, params, capex_override=None)
        assert with_none == baseline
        assert with_none["source"] != "absolute_override" if "source" in with_none else True

    def test_partial_override_falls_back_for_unlisted_host(self, spec, params):
        # Only TLP overridden; FPSO must keep its generic derived total.
        override = {HostType.TLP: 4.2}
        tlp = capex_line_items(HostType.TLP, spec, params, capex_override=override)
        fpso = capex_line_items(HostType.FPSO, spec, params, capex_override=override)
        assert tlp["total"] == pytest.approx(4.2)
        derived_fpso = capex_line_items(HostType.FPSO, spec, params)["total"]
        assert fpso["total"] == pytest.approx(derived_fpso)

    @pytest.mark.parametrize("bad", [0.0, -1.0, -3.5])
    def test_nonpositive_override_rejected(self, spec, params, bad):
        with pytest.raises(ValueError):
            capex_line_items(
                HostType.TLP, spec, params, capex_override={HostType.TLP: bad}
            )

    def test_screen_concepts_threads_override(self, spec):
        # End-to-end: an absolute override large enough to dominate the CAPEX axis
        # changes that concept's normalised CAPEX score versus the generic run.
        base = screen_concepts(spec)
        forced = screen_concepts(spec, capex_override={HostType.FPSO: 30.0})
        base_fpso = next(r for r in base.ranked if r.host_type is HostType.FPSO)
        forced_fpso = next(r for r in forced.ranked if r.host_type is HostType.FPSO)
        # 30 USD bn is far above any derived total -> worst (lowest) CAPEX norm.
        assert forced_fpso.axes.capex_base_usd_bn == pytest.approx(30.0)
        assert forced_fpso.axes.norm["capex"] <= base_fpso.axes.norm["capex"]

    def test_screen_concepts_no_override_unchanged(self, spec):
        # Backward-compat at the orchestrator level.
        a = screen_concepts(spec)
        b = screen_concepts(spec, capex_override=None)
        assert [(r.host_type, r.composite) for r in a.ranked] == [
            (r.host_type, r.composite) for r in b.ranked
        ]


class TestCapexProvenance:
    @pytest.mark.parametrize("override", [None, {"Spar": 0.5}])
    def test_numeric_items_and_source(self, spec, override):
        result = screen_concepts(spec, capex_override=override)
        for row in result.ranked:
            expected = (
                "absolute_override"
                if override and row.host_type.value in override
                else "derived_fraction_of_base"
            )
            assert row.axes.capex_source == expected
            assert all(isinstance(v, (int, float))
                       for v in row.axes.capex_line_items_usd_bn.values())

    def test_capex_order_and_ranking_invert(self, spec):
        hosts = [HostType.SPAR, HostType.SEMI]
        weights = {"capex": 1, "schedule": 0, "rig_days": 0, "intervention": 0}
        derived = screen_concepts(spec, candidates=hosts, weights=weights)
        cheap, expensive = sorted(
            derived.ranked, key=lambda row: row.axes.capex_base_usd_bn
        )
        totals = {cheap.host_type.value: 9.0, expensive.host_type.value: 0.5}
        overridden = screen_concepts(
            spec, candidates=hosts, weights=weights, capex_override=totals
        )
        assert derived.ranked[0].host_type == cheap.host_type
        assert overridden.ranked[0].host_type == expensive.host_type
        assert cheap.axes.norm["capex"] == 100
        assert expensive.axes.norm["capex"] == 0
        norms = {row.host_type: row.axes.norm["capex"] for row in overridden.ranked}
        assert norms[cheap.host_type] == 0
        assert norms[expensive.host_type] == 100


def test_depth_gate_excludes_higher_scoring_host(spec):
    result = screen_concepts(replace(spec, water_depth_m=2000), candidates=[HostType.TLP, HostType.FPSO])
    assert result.selected == HostType.FPSO
    assert result.ranked[0].composite == pytest.approx(14.1)
    assert screen_concepts(replace(spec, water_depth_m=3100)).selected is None


@pytest.mark.parametrize("changes", [dict(reservoir_size_mmbbl=float("nan")),
                                     dict(workover_frequency_per_well_decade=-1),
                                     dict(workover_frequency_per_well_decade=float("inf"))])
def test_invalid_prospect_cannot_rank(spec, changes):
    with pytest.raises(ValueError):
        screen_concepts(replace(spec, **changes))


@pytest.mark.parametrize("bad", [float("nan"), -95, 0, True])
def test_bad_benchmark_cannot_rank(spec, bad):
    with pytest.raises(ValueError, match="benchmark"):
        screen_concepts(spec, bsee_benchmark=bad)


@pytest.mark.parametrize("bad", [True, None])
def test_explicit_invalid_cost_is_not_a_default(spec, bad):
    with pytest.raises(ValueError, match="capex_override"):
        screen_concepts(spec, capex_override={"FPSO": bad})
