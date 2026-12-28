# ABOUTME: Tests for W7 well_access — NHPP demand/realized/deferred, queue, uptime, determinism.
# ABOUTME: Asserts circularity guard (demand access-neutral) + FrPS-assumption flag.
"""Tests for digitalmodel.well_access (W7)."""

from __future__ import annotations

import datetime as dt
import json
import math
from dataclasses import replace
from decimal import Decimal
from fractions import Fraction
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.well_access import (
    AccessClass,
    AgeBandRate,
    EventExpectation,
    FieldRecord,
    InterventionType,
    ResourcePool,
    WellProgram,
    compute_resource_demand,
    expected_demand_per_well,
    expected_events,
    resolve_access_multiplier,
    rollup_uptime,
    router,
    run_lifecycle,
    compare_architectures,
    compare_recovery,
)


@pytest.fixture()
def calibration() -> dict:
    return {
        "base_rates": {
            "light_well_intervention": {
                "duration_days": 8.0,
                "resource_class": "lwi_vessel",
                "age_curve": [
                    {"age_min_yr": 0, "age_max_yr": 10, "rate_per_well_year": 0.15},
                    {"age_min_yr": 10, "age_max_yr": 30, "rate_per_well_year": 0.25},
                ],
            },
            "workover": {
                "duration_days": 45.0,
                "resource_class": "modu",
                "age_curve": [
                    {"age_min_yr": 0, "age_max_yr": 30, "rate_per_well_year": 0.03},
                ],
            },
            "recompletion": {
                "duration_days": 60.0,
                "resource_class": "modu",
                "low_confidence": True,
                "age_curve": [
                    {"age_min_yr": 0, "age_max_yr": 30, "rate_per_well_year": 0.01},
                ],
            },
        }
    }


@pytest.fixture()
def program() -> WellProgram:
    return WellProgram(
        n_wells=8,
        field_life_years=25,
        access_class=AccessClass.DRY_TREE_TLP,
        facility_availability=0.95,
    )


@pytest.fixture()
def access_table() -> dict:
    return {
        "dry_tree_tlp": {
            "light_well_intervention": 1.0,
            "workover": 1.0,
            "recompletion": 1.0,
        },
        "subsea_hub_spoke": {
            "light_well_intervention": 0.8,
            "workover": 0.6,
            "recompletion": 0.45,
        },
        "dry_tree_frps": {
            "light_well_intervention": 1.0,
            "workover": 0.98,
            "recompletion": 0.95,
        },
    }


@pytest.fixture()
def resources() -> list[dict]:
    return [
        {"resource_class": "modu", "available_days_per_year": 120.0,
         "mobilisation_lead_days": 45.0, "batch_campaign": True},
        {"resource_class": "lwi_vessel", "available_days_per_year": 200.0,
         "mobilisation_lead_days": 10.0, "batch_campaign": False},
    ]


class TestProgramValidation:
    def test_rejects_bad_availability(self):
        with pytest.raises(ValueError):
            WellProgram(4, 20, AccessClass.DRY_TREE_TLP, facility_availability=1.5)

    def test_rejects_zero_wells(self):
        with pytest.raises(ValueError):
            WellProgram(0, 20, AccessClass.DRY_TREE_TLP)


class TestNHPP:
    def test_demand_integrates_over_bands(self):
        itype = InterventionType(
            "x",
            [AgeBandRate(0, 10, 0.1), AgeBandRate(10, 30, 0.2)],
            duration_days=10.0,
            resource_class="modu",
        )
        # life 25 yr -> 10*0.1 + 15*0.2 = 1.0 + 3.0 = 4.0 per well
        assert expected_demand_per_well(itype, 25) == pytest.approx(4.0)

    def test_life_caps_band_integration(self):
        itype = InterventionType(
            "x", [AgeBandRate(0, 100, 0.1)], duration_days=1.0, resource_class="modu"
        )
        assert expected_demand_per_well(itype, 5) == pytest.approx(0.5)


class TestNHPPInputGuard:
    """#6020: a NaN or negative life must be refused, not integrate to 0 events."""

    @staticmethod
    def _two_bands():
        return InterventionType(
            "x",
            [AgeBandRate(0, 5, 0.1), AgeBandRate(5, 20, 0.2)],
            duration_days=1.0,
            resource_class="modu",
        )

    @pytest.mark.parametrize(
        "life", [float("nan"), np.float64("nan"), float("inf"), -1.0, np.int32(-3)]
    )
    def test_rejects_bad_life(self, life):
        with pytest.raises(ValueError, match="life_years"):
            expected_demand_per_well(self._two_bands(), life)

    def test_nan_life_refused_through_expected_events(self):
        prog = WellProgram(4, float("nan"), AccessClass.DRY_TREE_TLP)
        with pytest.raises(ValueError, match="life_years"):
            expected_events(prog, [self._two_bands()], {})

    @pytest.mark.parametrize(
        "band",
        [
            AgeBandRate(0, 5, float("nan")),
            AgeBandRate(0, 5, float("inf")),
            AgeBandRate(float("nan"), 5, 0.1),
            AgeBandRate(0, float("nan"), 0.1),
            AgeBandRate(0, float("inf"), 0.1),
        ],
    )
    def test_rejects_non_finite_band(self, band):
        itype = InterventionType("x", [band], duration_days=1.0, resource_class="modu")
        with pytest.raises(ValueError, match="band"):
            expected_demand_per_well(itype, 10)

    def test_valid_inputs_unchanged(self):
        # 5*0.1 + 10*0.2 = 2.5 events per well over 15 years
        assert expected_demand_per_well(self._two_bands(), 15) == pytest.approx(2.5)
        assert expected_demand_per_well(self._two_bands(), np.int32(15)) == pytest.approx(2.5)
        assert expected_demand_per_well(self._two_bands(), 0) == 0.0

    @pytest.mark.parametrize(
        "life", [np.int64(10), np.int32(10), np.float32(10.0), 10]
    )
    def test_infinite_upper_bound_refused_for_numpy_life(self, life):
        # Before #6020 a finite life clipped a +inf bound: 10 yr * 0.1 = 1.0 event.
        # The guard now refuses it for every numeric life type.
        itype = InterventionType(
            "x", [AgeBandRate(0, float("inf"), 0.1)], duration_days=1.0,
            resource_class="modu",
        )
        with pytest.raises(ValueError, match="band"):
            expected_demand_per_well(itype, life)

    def test_nan_float32_life_refused(self):
        with pytest.raises(ValueError, match="life_years"):
            expected_demand_per_well(self._two_bands(), np.float32("nan"))

    @pytest.mark.parametrize("bad", [True, np.bool_(False), "10", np.complex128(1 + 2j)])
    @pytest.mark.parametrize(
        "field", ["life_years", "age_min_yr", "age_max_yr", "rate_per_well_year"]
    )
    def test_refuses_non_real_inputs(self, field, bad):
        band = AgeBandRate(0, 20, 0.1)
        if field != "life_years":
            band = replace(band, **{field: bad})
        itype = InterventionType("x", [band], 1.0, "modu")
        with pytest.raises(TypeError, match=field):
            expected_demand_per_well(itype, bad if field == "life_years" else 10)

    @pytest.mark.parametrize(
        "curve",
        [
            [],
            [AgeBandRate(-1, 10, 0.1)],
            [AgeBandRate(5, 5, 0.1)],
            [AgeBandRate(10, 5, 0.1)],
            [AgeBandRate(0, 10, -1)],
            [AgeBandRate(0, 10, 0.1), AgeBandRate(5, 20, 0.2)],
        ],
    )
    def test_refuses_invalid_demand_curve(self, curve):
        with pytest.raises(ValueError, match="band"):
            expected_demand_per_well(InterventionType("x", curve, 1.0, "modu"), 10)

    def test_refuses_overflowing_event_count(self):
        itype = InterventionType("x", [AgeBandRate(0, 10, 1e308)], 1.0, "modu")
        with pytest.raises(ValueError, match="demand"):
            expected_demand_per_well(itype, 10)

    def test_docstring_states_finite_bands_as_input_requirement(self):
        # After-merge read of #6223: a +inf upper bound with a finite life
        # has a finite integral (it is clipped), so the docstring must not call
        # the integral undefined; finite bounds are an input requirement.
        doc = expected_demand_per_well.__doc__
        assert "undefined" not in doc
        assert "input requirement" in doc
        assert "+inf upper bound" in doc
        assert "infinite upper bound" not in doc

    def test_changelog_fragment_does_not_claim_all_returned_zero(self):
        # The fragment goes into the release notes verbatim. A NaN, -inf or
        # negative life, a +inf lower bound and a -inf upper bound used to give
        # 0; other refused inputs gave a positive count, NaN or +/-inf. Each
        # infinity must carry its sign (see _old_demand_6020 below). Skipped
        # once folded at release.
        from pathlib import Path

        frag = (
            Path(__file__).resolve().parents[2]
            / "changelog.d"
            / "6020-nhpp-nan-life.md"
        )
        if not frag.exists():
            pytest.skip("fragment folded into CHANGELOG.md")
        text = frag.read_text(encoding="utf-8")
        assert "instead of returning 0" not in text
        assert "input requirement" in text
        # Round-2 review: "NaN or infinite upper bound was clipped" was wrong
        # for -inf (it gave 0). No unsigned "infinite <input>" claims.
        assert "infinite upper bound" not in text
        assert "infinite lower bound" not in text
        assert "infinite field life" not in text
        for claim in (
            "a NaN, -inf or negative field life returned 0 events",
            "a +inf field life summed every band",
            "a NaN or -inf lower bound was read as 0",
            "a +inf lower bound gave the band 0 years",
            "a NaN or +inf upper bound was clipped to the field life",
            "a -inf upper bound gave the band 0 years",
            "a NaN, +inf or -inf rate returned NaN, +inf or -inf",
            "With zero overlap, all three returned NaN",
        ):
            assert claim in text, claim

    @staticmethod
    def _old_demand_6020(lo, hi, rate, life):
        # Pre-#6223 calculation of _years_in_band and the sum, kept here so the
        # release-note history is checked against the old arithmetic.
        lo_c = max(0.0, lo)
        hi_c = min(float(life), hi)
        return round(rate * max(0.0, hi_c - lo_c), 6)

    @pytest.mark.parametrize(
        "case, lo, hi, rate, life, expected",
        [
            # Band [0, 20), rate 0.1 /well-yr, life 10 yr; one input invalid.
            ("life nan", 0.0, 20.0, 0.1, float("nan"), 0.0),
            ("life +inf", 0.0, 20.0, 0.1, float("inf"), 2.0),  # 20 * 0.1
            ("life -inf", 0.0, 20.0, 0.1, float("-inf"), 0.0),
            ("life -5", 0.0, 20.0, 0.1, -5.0, 0.0),
            ("lo nan", float("nan"), 20.0, 0.1, 10.0, 1.0),  # 10 * 0.1
            ("lo +inf", float("inf"), 20.0, 0.1, 10.0, 0.0),
            ("lo -inf", float("-inf"), 20.0, 0.1, 10.0, 1.0),
            ("hi nan", 0.0, float("nan"), 0.1, 10.0, 1.0),
            ("hi +inf", 0.0, float("inf"), 0.1, 10.0, 1.0),
            ("hi -inf", 0.0, float("-inf"), 0.1, 10.0, 0.0),
            ("rate +inf", 0.0, 20.0, float("inf"), 10.0, float("inf")),
            ("rate -inf", 0.0, 20.0, float("-inf"), 10.0, float("-inf")),
        ],
    )
    def test_old_results_match_release_note(self, case, lo, hi, rate, life, expected):
        got = self._old_demand_6020(lo, hi, rate, life)
        assert got == expected, case
        # Every one of these is now refused.
        itype = InterventionType(
            "x", [AgeBandRate(lo, hi, rate)], duration_days=1.0,
            resource_class="modu",
        )
        with pytest.raises(ValueError):
            expected_demand_per_well(itype, life)

    @pytest.mark.parametrize(
        "lo, hi, rate",
        [
            (0.0, 20.0, math.nan),
            (15.0, 20.0, math.nan),
            (15.0, 20.0, math.inf),
            (15.0, 20.0, -math.inf),
        ],
    )
    def test_old_nan_results_match_release_note(self, lo, hi, rate):
        # NaN rate gave NaN; an infinite rate times zero overlap gave NaN.
        assert math.isnan(self._old_demand_6020(lo, hi, rate, 10.0))
        itype = InterventionType("x", [AgeBandRate(lo, hi, rate)], 1.0, "modu")
        with pytest.raises(ValueError, match="band"):
            expected_demand_per_well(itype, 10.0)


class TestCircularityGuard:
    def test_dry_tree_demand_equals_realized(self, program, calibration, access_table):
        from digitalmodel.well_access.intervention_rates import build_intervention_types

        itypes = build_intervention_types(calibration)
        mult, _ = resolve_access_multiplier(AccessClass.DRY_TREE_TLP, access_table)
        events = expected_events(program, itypes, mult)
        for e in events:
            # dry-tree m_access == 1 -> demand == realized, zero deferred
            assert e.realized == pytest.approx(e.demand)
            assert e.deferred == pytest.approx(0.0)

    def test_subsea_defers_demand(self, program, calibration, access_table):
        from dataclasses import replace
        from digitalmodel.well_access.intervention_rates import build_intervention_types

        itypes = build_intervention_types(calibration)
        sub = replace(program, access_class=AccessClass.SUBSEA_HUB_SPOKE)
        mult, _ = resolve_access_multiplier(AccessClass.SUBSEA_HUB_SPOKE, access_table)
        events = expected_events(sub, itypes, mult)
        total_deferred = sum(e.deferred for e in events)
        assert total_deferred > 0  # access suppression creates backlog


class TestFrPSAssumptionFlag:
    def test_frps_multiplier_flagged_as_assumption(self, access_table):
        _, basis = resolve_access_multiplier(AccessClass.DRY_TREE_FRPS, access_table)
        assert "ASSUMPTION" in basis
        assert "no operating analog" in basis


class TestResourceQueue:
    def test_rho_and_wait(self, program, calibration, access_table, resources):
        from digitalmodel.well_access.intervention_rates import build_intervention_types
        from digitalmodel.well_access.lifecycle_summary import _build_pools

        itypes = build_intervention_types(calibration)
        mult, _ = resolve_access_multiplier(AccessClass.DRY_TREE_TLP, access_table)
        events = expected_events(program, itypes, mult)
        demand = compute_resource_demand(events, itypes, _build_pools(resources), 25)
        by_class = {d.resource_class: d for d in demand}
        assert by_class["modu"].rho > 0
        # if rho <= 1, no wait
        for d in demand:
            if d.rho <= 1.0:
                assert d.wait_days == 0.0


class TestUptime:
    def test_uptime_bracket_bounded(self, program, calibration, access_table):
        from digitalmodel.well_access.intervention_rates import build_intervention_types

        itypes = build_intervention_types(calibration)
        mult, _ = resolve_access_multiplier(AccessClass.DRY_TREE_TLP, access_table)
        events = expected_events(program, itypes, mult)
        u = rollup_uptime(events, itypes, program, deferred_loss_per_event_days=90.0)
        assert 0.0 <= u.field_uptime <= program.facility_availability


class TestComparisonAndDeterminism:
    def test_dry_tree_uptime_geq_subsea(
        self, program, calibration, access_table, resources
    ):
        cmp = compare_architectures(
            program,
            AccessClass.DRY_TREE_TLP,
            AccessClass.SUBSEA_HUB_SPOKE,
            calibration,
            access_table,
            resources,
            deferred_loss_per_event_days=90.0,
        )
        # dry-tree should have >= uptime and subsea should defer more
        assert cmp["deltas"]["uptime_delta"] >= 0
        assert cmp["deltas"]["deferred_backlog_delta_events"] >= 0

    def test_run_lifecycle_deterministic(
        self, program, calibration, access_table, resources
    ):
        a = run_lifecycle(program, calibration, access_table, resources, 90.0)
        b = run_lifecycle(program, calibration, access_table, resources, 90.0)
        assert a.total_demand_events == b.total_demand_events
        assert a.total_realized_events == b.total_realized_events
        assert a.uptime.field_uptime == b.uptime.field_uptime


# --- Dry-tree vs subsea recovery comparison (#893) ---

UNIT = "distinct API_WELL_NUMBER"
SUB = AccessClass.SUBSEA_HUB_SPOKE

# BSEE OGOR-A 1996-2025 cumulative oil and distinct well numbers (issue #893 comments).
# Mars is per field (MC807); Julia and Stones per lease (G20351, G17001), so their
# scope is left unstated here; see JULIA_FIELD and STONES_FIELD below for per field.
MARS = FieldRecord("Mars", AccessClass.DRY_TREE_TLP, "Miocene", 1_855_059_903, 230, UNIT)
JULIA = FieldRecord("Julia", SUB, "Lower Tertiary", 75.2e6, 8, UNIT)
STONES = FieldRecord("Stones", SUB, "Lower Tertiary", 87.3e6, 23, UNIT)


def test_mars_julia_stones_table_is_confounded():
    out = compare_recovery([MARS, JULIA, STONES])
    per_well = {r.name: r.cum_per_well_bbl for r in out.rows}
    # 1,855,059,903 / 230; 75.2e6 / 8; 87.3e6 / 23
    assert per_well["Mars"] == pytest.approx(8_065_477.8, abs=0.1)
    assert per_well["Julia"] == pytest.approx(9_400_000.0)
    assert per_well["Stones"] == pytest.approx(3_795_652.2, abs=0.1)
    assert out.well_count_unit == UNIT
    assert out.architecture_effect_separable is False
    assert out.within_play_dry_to_subsea_ratio == {}
    assert any("confounded" in c for c in out.caveats)
    assert any("not a recovery factor" in c for c in out.caveats)
    assert all(r.recovery_factor is None for r in out.rows)


def test_within_play_ratio_and_recovery_factor():
    dry = FieldRecord("D", AccessClass.DRY_TREE_SPAR, "P", 300.0, 3, UNIT, 10, 1000.0)
    wet = FieldRecord("W", SUB, "P", 100.0, np.int32(2), UNIT, 10, 500.0)
    out = compare_recovery([dry, wet])
    # pooled per well: 300/3 = 100 vs 100/2 = 50
    assert out.within_play_dry_to_subsea_ratio == {"P": pytest.approx(2.0)}
    assert out.architecture_effect_separable is True
    assert [r.recovery_factor for r in out.rows] == [pytest.approx(0.3), pytest.approx(0.2)]
    assert [r.cum_per_well_year_bbl for r in out.rows] == [pytest.approx(10.0), pytest.approx(5.0)]
    assert out.caveats == ()


@pytest.mark.parametrize("field", ["cumulative_oil_bbl", "well_count", "producing_years", "ooip_bbl"])
@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True, np.bool_(False), 1 + 2j,
                                 dt.timedelta(days=1), dt.datetime(2020, 1, 1), "12",
                                 np.ma.masked])
def test_refuses_bad_numbers(field, bad):
    with pytest.raises((TypeError, ValueError)):
        compare_recovery([replace(JULIA, **{field: bad})])


@pytest.mark.parametrize("field,bad", [
    ("cumulative_oil_bbl", None), ("cumulative_oil_bbl", -1.0), ("well_count", None),
    ("well_count", 0), ("well_count", 2.5), ("producing_years", 0.0), ("ooip_bbl", 1.0),
    ("name", ""), ("name", None), ("play", 3), ("well_count_unit", " "),
    ("access_class", "subsea_hub_spoke"),
])
def test_refuses_out_of_domain(field, bad):
    with pytest.raises((TypeError, ValueError)):
        compare_recovery([replace(JULIA, **{field: bad})])


def test_refuses_mixed_units_duplicates_and_empty():
    with pytest.raises(ValueError, match="one unit"):
        compare_recovery([MARS, replace(JULIA, well_count_unit="completions")])
    with pytest.raises(ValueError, match="unique"):
        compare_recovery([JULIA, JULIA])
    with pytest.raises(ValueError):
        compare_recovery([])


# --- Side-by-side recovery table (#893) ---

from digitalmodel.well_access import recovery_table  # noqa: E402


def test_recovery_table_mars_julia_stones():
    text = recovery_table(compare_recovery([MARS, JULIA, STONES]))
    lines = text.splitlines()
    assert lines[0] == ("| Field | Architecture | Play | Cumulative oil (MMbbl) "
                        "| Wells (distinct API_WELL_NUMBER) | Oil per well (MMbbl) "
                        "| Oil per well-year (MMbbl/yr) | Recovery factor |")
    # 1,855,059,903 / 1e6 = 1,855.06; / 230 = 8.07 MMbbl per well
    assert lines[2] == ("| Mars | dry_tree_tlp | Miocene | 1,855.06 | 230 | 8.07 "
                        "| n/a | n/a |")
    # 75.2e6 / 8 = 9.40; 87.3e6 / 23 = 3.80
    assert lines[3] == "| Julia | subsea_hub_spoke | Lower Tertiary | 75.20 | 8 | 9.40 | n/a | n/a |"
    assert lines[4] == ("| Stones | subsea_hub_spoke | Lower Tertiary | 87.30 | 23 | 3.80 "
                        "| n/a | n/a |")
    assert "Within-play dry/subsea ratio of oil per well: none" in text
    assert text.count("\n- ") == 3  # three caveats
    # caption below the table
    assert text.index("Table:") > text.index("| Stones")


def test_recovery_table_within_play_ratio_and_rf():
    dry = FieldRecord("D", AccessClass.DRY_TREE_SPAR, "P", 3e6, np.int32(3), UNIT, 10, 10e6)
    wet = FieldRecord("W", SUB, "P", 1e6, 2, UNIT, 10, 5e6)
    text = recovery_table(compare_recovery([dry, wet]))
    # 3e6/3 = 1.00 MMbbl/well; /10 yr = 0.10; RF 3e6/10e6 = 30.0 %
    assert "| D | dry_tree_spar | P | 3.00 | 3 | 1.00 | 0.10 | 30.0% |" in text
    assert "| W | subsea_hub_spoke | P | 1.00 | 2 | 0.50 | 0.05 | 20.0% |" in text
    assert "P: 2.00" in text
    assert "Caveats" not in text


@pytest.mark.parametrize("bad", [None, True, np.bool_(True), "table", 1.0, [], float("nan")])
def test_recovery_table_refuses_non_comparison(bad):
    with pytest.raises(TypeError):
        recovery_table(bad)


@pytest.mark.parametrize("field,bad", [
    ("cum_per_well_bbl", float("nan")), ("cumulative_oil_bbl", -1.0),
    ("well_count", True), ("cum_per_well_year_bbl", float("inf")),
    ("recovery_factor", 1.5), ("recovery_factor", np.ma.masked), ("name", "a|b"),
])
def test_recovery_table_refuses_bad_rows(field, bad):
    out = compare_recovery([JULIA])
    row = replace(out.rows[0], **{field: bad})
    with pytest.raises((TypeError, ValueError)):
        recovery_table(replace(out, rows=(row,)))


# --- OOIP from the BSEE 2024 Sands Atlas and recovery factors (#893) ---

from digitalmodel.well_access import FieldOOIP, field_ooip  # noqa: E402

# BSEE 2024 Atlas Update, table 2024sands, column OIP (bbl), one value per sand.
JULIA_SANDS_OIP = [110_831_885, 191_568_429, 134_160_019, 55_320_121, 206_927_524]
STONES_SANDS_OIP = [424_686_060, 309_191_925, 80_102_849, 42_124_969, 60_158_920]
MARS_OIP_REPORTED = 6_076_386_058  # 41 of the 43 MC807 sands; 2 report no OIP


def test_field_ooip_sums_atlas_sands():
    julia = field_ooip("WR627", JULIA_SANDS_OIP)
    assert julia == FieldOOIP("WR627", 698_807_978.0, 5, 0, False)
    stones = field_ooip("WR508", np.array(STONES_SANDS_OIP, dtype=np.int64))
    assert stones.ooip_bbl == 916_264_723.0
    mars = field_ooip("MC807", [MARS_OIP_REPORTED], unreported_sands=np.int32(2))
    assert (mars.reported_sands, mars.unreported_sands, mars.lower_bound) == (1, 2, True)


@pytest.mark.parametrize("bad", [[], [float("nan")], [-1.0], [True], [1 + 2j], "12",
                                 [None], [dt.timedelta(days=1)],
                                 np.ma.masked_array([1.0, 2.0], mask=[0, 1]), [[1.0]], [0.0]])
def test_field_ooip_refuses_bad_sands(bad):
    with pytest.raises((TypeError, ValueError)):
        field_ooip("WR627", bad)


@pytest.mark.parametrize("field_code,unreported", [
    ("", 0), (None, 0), ("WR627", -1), ("WR627", 1.5), ("WR627", True), ("WR627", None),
    ("WR627", float("nan")), ("WR627", np.bool_(False)),
])
def test_field_ooip_refuses_bad_code_or_count(field_code, unreported):
    with pytest.raises((TypeError, ValueError)):
        field_ooip(field_code, JULIA_SANDS_OIP, unreported_sands=unreported)


def test_mars_julia_stones_recovery_factors():
    mars = field_ooip("MC807", [MARS_OIP_REPORTED], unreported_sands=2)
    rows = compare_recovery([
        replace(MARS, ooip_bbl=mars.ooip_bbl, ooip_lower_bound=mars.lower_bound),
        replace(JULIA, ooip_bbl=field_ooip("WR627", JULIA_SANDS_OIP).ooip_bbl),
        replace(STONES, ooip_bbl=field_ooip("WR508", STONES_SANDS_OIP).ooip_bbl),
    ])
    rf = {r.name: r.recovery_factor for r in rows.rows}
    # 1,855,059,903 / 6,076,386,058; 75.2e6 / 698,807,978; 87.3e6 / 916,264,723
    assert rf["Mars"] == pytest.approx(0.305290, abs=5e-7)
    assert rf["Julia"] == pytest.approx(0.107612, abs=5e-7)
    assert rf["Stones"] == pytest.approx(0.095278, abs=5e-7)
    assert not any("not a recovery factor" in c for c in rows.caveats)
    assert any("Mars" in c and "upper bound" in c for c in rows.caveats)


def test_ooip_lower_bound_needs_ooip_and_a_bool():
    with pytest.raises(ValueError):
        compare_recovery([replace(JULIA, ooip_lower_bound=True)])
    for bad in (1, "yes", None, np.int32(1)):
        with pytest.raises(TypeError):
            compare_recovery([replace(JULIA, ooip_bbl=1e9, ooip_lower_bound=bad)])


# --- Within-play analog: Thunder Horse, Miocene subsea (#893) ---

# BSEE OGOR-A 1996-2025 (ogora<year>delimit), field code MC778: oil summed over
# all rows, distinct API_WELL_NUMBER over all rows (the unit counted for Mars).
# OOIP: BSEE 2024 Sands Atlas, 15 of 15 MC778 sands report OIP. Wet-tree subsea
# wells to a semisubmersible, middle and lower Miocene turbidites (BSEE 2024
# atlas chronozones MMM, MML, MLM; Loveland, AAPG 2017). Mars is Upper Miocene
# and Pliocene (MUU, MLU, PL): "Miocene" pairs the two by epoch only.
THUNDER_HORSE = FieldRecord("Thunder Horse", SUB, "Miocene", 401_174_667, 39, UNIT,
                            ooip_bbl=1_526_757_061)


def test_thunder_horse_separates_miocene_architecture():
    out = compare_recovery([MARS, THUNDER_HORSE])
    per_well = {r.name: r.cum_per_well_bbl for r in out.rows}
    # 401,174,667 / 39 = 10,286,529.9; Mars 8,065,477.8; ratio 0.784082
    assert per_well["Thunder Horse"] == pytest.approx(10_286_529.9, abs=0.1)
    assert out.architecture_effect_separable is True
    assert out.within_play_dry_to_subsea_ratio == {"Miocene": pytest.approx(0.784082, abs=5e-7)}
    # 401,174,667 / 1,526,757,061
    assert out.rows[1].recovery_factor == pytest.approx(0.262763, abs=5e-7)
    assert not any("confounded" in c for c in out.caveats)


def test_docstring_states_the_miocene_pairing_is_by_epoch():
    """The module text shall not call the Mars/Thunder Horse ratio separable
    without the epoch qualifier: the two fields share no atlas chronozone."""
    from digitalmodel.well_access import recovery_comparison as rc

    doc = " ".join(rc.__doc__.split())
    assert "makes the Miocene ratio separable" not in doc
    assert "middle and lower Miocene" in doc
    assert "Upper Miocene and Pliocene" in doc
    assert "level of the epoch only" in doc


def test_play_with_one_architecture_stays_confounded():
    out = compare_recovery([MARS, THUNDER_HORSE, JULIA, STONES])
    assert out.within_play_dry_to_subsea_ratio == {"Miocene": pytest.approx(0.784082, abs=5e-7)}
    confounded = [c for c in out.caveats if "confounded" in c]
    assert len(confounded) == 1
    assert "Lower Tertiary" in confounded[0] and "Miocene" not in confounded[0]


def test_one_architecture_only_has_no_confounding_caveat():
    out = compare_recovery([THUNDER_HORSE, JULIA, STONES])
    assert out.architecture_effect_separable is False
    assert not any("confounded" in c for c in out.caveats)


# --- One counting scope for every field: per field, not per lease (#893) ---

# BSEE OGOR-A 1996-2025, oil summed by field code (WR627 Julia, WR508 Stones);
# distinct API_WELL_NUMBER per field from the issue #893 comments.
JULIA_FIELD = FieldRecord("Julia", SUB, "Lower Tertiary", 89_853_327, 10, UNIT,
                          production_scope="field")
STONES_FIELD = FieldRecord("Stones", SUB, "Lower Tertiary", 89_060_157, 25, UNIT,
                           production_scope="field")
MARS_FIELD = replace(MARS, production_scope="field")
THUNDER_HORSE_FIELD = replace(THUNDER_HORSE, production_scope="field")


def test_per_field_recovery_factors_match_field_ooip():
    out = compare_recovery([
        replace(JULIA_FIELD, ooip_bbl=field_ooip("WR627", JULIA_SANDS_OIP).ooip_bbl),
        replace(STONES_FIELD, ooip_bbl=field_ooip("WR508", STONES_SANDS_OIP).ooip_bbl),
    ])
    assert out.production_scope == "field"
    rf = {r.name: r.recovery_factor for r in out.rows}
    # 89,853,327 / 698,807,978; 89,060,157 / 916,264,723
    assert rf["Julia"] == pytest.approx(0.128581, abs=5e-7)
    assert rf["Stones"] == pytest.approx(0.097199, abs=5e-7)
    per_well = {r.name: r.cum_per_well_bbl for r in out.rows}
    assert per_well["Julia"] == pytest.approx(8_985_332.7, abs=0.1)
    assert per_well["Stones"] == pytest.approx(3_562_406.28, abs=0.01)


def test_per_field_thunder_horse_to_lower_tertiary():
    out = compare_recovery([MARS_FIELD, THUNDER_HORSE_FIELD, JULIA_FIELD, STONES_FIELD])
    assert out.within_play_dry_to_subsea_ratio == {"Miocene": pytest.approx(0.784082, abs=5e-7)}
    pooled_lt = (89_853_327 + 89_060_157) / 35
    assert pooled_lt == pytest.approx(5_111_813.83, abs=0.01)
    th = next(r for r in out.rows if r.name == "Thunder Horse")
    # 10,286,529.9 / 5,111,813.83 = 2.012305
    assert th.cum_per_well_bbl / pooled_lt == pytest.approx(2.012305, abs=5e-7)
    assert "per field" in recovery_table(out)


@pytest.mark.parametrize("other", [
    replace(JULIA_FIELD, production_scope="lease"),
    replace(JULIA_FIELD, production_scope=None),
])
def test_refuses_mixed_production_scope(other):
    with pytest.raises(ValueError, match="one scope"):
        compare_recovery([MARS_FIELD, other])


@pytest.mark.parametrize("bad", ["", " ", "well", 1, True, np.bool_(True), float("nan"),
                                 dt.datetime(2020, 1, 1), b"field"])
def test_refuses_bad_production_scope(bad):
    with pytest.raises((TypeError, ValueError)):
        compare_recovery([replace(JULIA_FIELD, production_scope=bad)])


def test_scope_text_is_normalised_and_unstated_scope_is_none():
    out = compare_recovery([replace(JULIA_FIELD, production_scope=" Field ")])
    assert out.production_scope == "field"
    assert compare_recovery([JULIA]).production_scope is None


# --- Follow-up to #7010: a shared play whose subsea oil per well is zero ---

DRY_P = FieldRecord("D", AccessClass.DRY_TREE_SPAR, "P", 300.0, 3, UNIT, 10, 1000.0)
WET_P0 = FieldRecord("W", SUB, "P", 0.0, 2, UNIT, 10, 500.0)


@pytest.mark.parametrize("dry_oil", [300.0, 0.0, np.int64(0)])
def test_zero_subsea_oil_still_holds_both_architectures(dry_oil):
    out = compare_recovery([replace(DRY_P, cumulative_oil_bbl=dry_oil), WET_P0])
    assert out.architecture_effect_separable is True
    assert out.within_play_dry_to_subsea_ratio == {}
    assert not any("confounded" in c for c in out.caveats)
    assert any("P: subsea oil per well is zero, ratio undefined" in c for c in out.caveats)


def test_zero_dry_oil_gives_zero_ratio():
    out = compare_recovery([replace(DRY_P, cumulative_oil_bbl=0.0), replace(WET_P0, cumulative_oil_bbl=100.0)])
    # pooled per well: 0/3 = 0 vs 100/2 = 50, ratio 0.0
    assert out.within_play_dry_to_subsea_ratio == {"P": 0.0}
    assert out.caveats == ()


def test_zero_subsea_play_next_to_single_architecture_play():
    out = compare_recovery([DRY_P, WET_P0, replace(STONES, producing_years=10)])
    assert out.architecture_effect_separable is True
    confounded = [c for c in out.caveats if "confounded" in c]
    assert len(confounded) == 1
    assert "Lower Tertiary" in confounded[0] and " P" not in confounded[0]


def test_recovery_table_names_undefined_ratio():
    text = recovery_table(compare_recovery([DRY_P, WET_P0]))
    assert "no play holds both" not in text
    assert "Within-play dry/subsea ratio of oil per well: P: undefined (subsea oil per well is zero)\n" in text


def test_recovery_table_lists_defined_and_undefined_ratios():
    other = [replace(DRY_P, name="D2", play="Q"), replace(WET_P0, name="W2", play="Q", cumulative_oil_bbl=100.0)]
    text = recovery_table(compare_recovery([DRY_P, WET_P0, *other]))
    # play Q: 300/3 = 100 vs 100/2 = 50, ratio 2.00
    assert ("Within-play dry/subsea ratio of oil per well: P: undefined (subsea oil "
            "per well is zero), Q: 2.00\n") in text


def test_zero_d_array_producing_years_is_read_as_its_value():
    out = compare_recovery([replace(DRY_P, producing_years=np.array(10.0)),
                            replace(WET_P0, cumulative_oil_bbl=100.0, producing_years=np.int32(10))])
    assert [r.cum_per_well_year_bbl for r in out.rows] == [pytest.approx(10.0), pytest.approx(5.0)]
    assert out.caveats == ()


def test_generator_and_object_array_inputs():
    pair = [DRY_P, replace(WET_P0, cumulative_oil_bbl=100.0)]
    for fields in ((f for f in pair), np.array(pair, dtype=object)):
        assert compare_recovery(fields).within_play_dry_to_subsea_ratio == {"P": pytest.approx(2.0)}


@pytest.mark.parametrize("bad", [[JULIA, "Julia"], [None], "ab", [(1, 2)]])
def test_refuses_items_that_are_not_field_records(bad):
    with pytest.raises(TypeError, match="FieldRecord"):
        compare_recovery(bad)


@pytest.mark.parametrize("field,bad", [
    ("producing_years", 5e-324),  # 300/3 / 5e-324 overflows to inf
    ("well_count", 2**53 + 1),  # stored as 2**53 by float
    ("well_count", np.int64(2**53 + 1)),
    ("well_count", np.uint64(2**53 + 1)),
    ("well_count", np.array(2**53 + 1)),  # 0-d array, unwrapped by positive()
    ("well_count", np.array(2**53 + 1, dtype=np.uint64)),
    ("well_count", Fraction(2**53 + 1)),
    ("well_count", Decimal(2**53 + 1)),
    ("well_count", Fraction(3) + Fraction(1, 10**20)),  # float() reads it as 3.0
    ("well_count", Decimal("3.0000000000000001")),
])
def test_refuses_values_that_lose_meaning_in_float(field, bad):
    with pytest.raises(ValueError):
        compare_recovery([replace(DRY_P, **{field: bad})])


@pytest.mark.parametrize("field", ["cumulative_oil_bbl", "well_count", "producing_years", "ooip_bbl"])
@pytest.mark.parametrize("bad", [np.timedelta64(1, "D"), np.datetime64("2020-01-01"),
                                 np.float64("nan"), np.array(np.nan), np.array([1.0]), [], dt.date(2020, 1, 1)])
def test_refuses_more_bad_numbers(field, bad):
    with pytest.raises((TypeError, ValueError)):
        compare_recovery([replace(JULIA, **{field: bad})])


def test_accepts_numpy_integer_types():
    out = compare_recovery([replace(DRY_P, cumulative_oil_bbl=np.int64(300), well_count=np.uint8(3),
                                    producing_years=np.int16(10), ooip_bbl=np.int32(1000)),
                            replace(WET_P0, cumulative_oil_bbl=np.uint32(100))])
    assert out.within_play_dry_to_subsea_ratio == {"P": pytest.approx(2.0)}
    assert out.rows[0].recovery_factor == pytest.approx(0.3)


def test_recovery_table_prints_zero_ratio():
    out = compare_recovery([replace(DRY_P, cumulative_oil_bbl=0.0), replace(WET_P0, cumulative_oil_bbl=100.0)])
    assert "Within-play dry/subsea ratio of oil per well: P: 0.00" in recovery_table(out)


def test_recovery_table_refuses_bad_undefined_plays():
    out = compare_recovery([DRY_P, replace(WET_P0, cumulative_oil_bbl=100.0)])
    with pytest.raises((TypeError, ValueError)):
        recovery_table(replace(out, undefined_ratio_plays=("P",)))
    with pytest.raises((TypeError, ValueError)):
        recovery_table(replace(out, within_play_dry_to_subsea_ratio={}, undefined_ratio_plays=["P"]))


def test_refuses_ratio_that_overflows():
    # pooled subsea 5e-324 bbl per well: 100 / 5e-324 overflows to inf
    with pytest.raises(ValueError, match="ratio"):
        compare_recovery([DRY_P, replace(WET_P0, cumulative_oil_bbl=5e-324, well_count=1)])


@pytest.mark.parametrize("count", [2**53, np.int64(2**53), np.array(2**53), float(2**53),
                                   Fraction(3), Decimal(3), np.array(3, dtype=np.int32),
                                   np.int32(3)])
def test_accepts_whole_counts_exact_in_float(count):
    row = compare_recovery([replace(DRY_P, well_count=count)]).rows[0]
    assert row.well_count == int(count)


def test_zero_subsea_play_is_separable_and_listed():
    out = compare_recovery([DRY_P, WET_P0])
    assert out.architecture_effect_separable is True
    assert out.undefined_ratio_plays == ("P",)


def test_recovery_table_prints_negative_zero_ratio_as_zero():
    out = compare_recovery([DRY_P, replace(WET_P0, cumulative_oil_bbl=100.0)])
    text = recovery_table(replace(out, within_play_dry_to_subsea_ratio={"P": -0.0}))
    assert "Within-play dry/subsea ratio of oil per well: P: 0.00\n" in text
    assert "-0.00" not in text


# --- After-merge read of #7127: zero oil in a mixed play, negative zero ---

def _mixed(dry_cum, wet_cum, **kw):
    return compare_recovery([
        FieldRecord("D", AccessClass.DRY_TREE_TLP, "P", dry_cum, 3, UNIT, **kw),
        FieldRecord("W", SUB, "P", wet_cum, 2, UNIT, **kw),
    ])


def test_zero_dry_oil_in_mixed_play_prints_zero_ratio():
    out = _mixed(0.0, 1e6)
    # pooled per well: 0/3 = 0 vs 1e6/2 = 5e5, ratio 0
    assert out.within_play_dry_to_subsea_ratio == {"P": 0.0}
    text = recovery_table(out)
    assert "Within-play dry/subsea ratio of oil per well: P: 0.00\n" in text


def test_zero_subsea_oil_in_mixed_play_is_undefined_not_confounded():
    out = _mixed(1e6, 0.0)
    assert out.within_play_dry_to_subsea_ratio == {}
    assert not any("confounded" in c for c in out.caveats)
    text = recovery_table(out)
    assert ("Within-play dry/subsea ratio of oil per well: "
            "P: undefined (subsea oil per well is zero)\n") in text
    assert "no play holds both" not in text


def test_zero_subsea_oil_keeps_caveat_for_single_architecture_play():
    out = compare_recovery([
        FieldRecord("D", AccessClass.DRY_TREE_TLP, "P", 1e6, 3, UNIT),
        FieldRecord("W", SUB, "P", 0.0, 2, UNIT),
        FieldRecord("X", SUB, "Q", 1e6, 2, UNIT),
    ])
    confounded = [c for c in out.caveats if "confounded" in c]
    assert len(confounded) == 1 and "in Q:" in confounded[0]
    text = recovery_table(out)
    assert "P: undefined (subsea oil per well is zero)\n" in text


def test_negative_zero_prints_without_minus_sign():
    out = _mixed(-0.0, 1e6, producing_years=10, ooip_bbl=1e7)
    text = recovery_table(out)
    assert "| D | dry_tree_tlp | P | 0.00 | 3 | 0.00 | 0.00 | 0.0% |" in text
    assert "P: 0.00\n" in text
    assert "-0.0" not in text


@pytest.mark.parametrize("field,bad", [
    ("within_play_dry_to_subsea_ratio", None), ("within_play_dry_to_subsea_ratio", [("P", 1.0)]),
    ("within_play_dry_to_subsea_ratio", {"P": float("nan")}),
    ("within_play_dry_to_subsea_ratio", {"P": -1.0}),
    ("within_play_dry_to_subsea_ratio", {"P": True}),
    ("within_play_dry_to_subsea_ratio", {"P": np.bool_(True)}),
    ("within_play_dry_to_subsea_ratio", {"P": np.timedelta64(1, "D")}),
    ("within_play_dry_to_subsea_ratio", {"P": 1 + 0j}),
    ("within_play_dry_to_subsea_ratio", {"P": None}),
    ("within_play_dry_to_subsea_ratio", {"P": "1.0"}),
    ("within_play_dry_to_subsea_ratio", {"P": np.ma.masked}),
    ("within_play_dry_to_subsea_ratio", {3: 1.0}),
    ("caveats", None), ("caveats", "one caveat"), ("caveats", ["a"]),
    ("rows", ()), ("rows", None), ("rows", []),
])
def test_recovery_table_refuses_bad_comparison_parts(field, bad):
    out = compare_recovery([JULIA])
    with pytest.raises((TypeError, ValueError)):
        recovery_table(replace(out, **{field: bad}))


@pytest.mark.parametrize("field,bad", [
    ("cumulative_oil_bbl", np.timedelta64(5, "D")), ("well_count", np.timedelta64(5, "D")),
    ("cum_per_well_bbl", None), ("cum_per_well_bbl", dt.datetime(2020, 1, 1)),
    ("recovery_factor", np.bool_(True)), ("recovery_factor", 0.1 + 0j),
    ("cum_per_well_year_bbl", dt.timedelta(days=1)), ("well_count", np.float64("nan")),
])
def test_recovery_table_refuses_unusual_row_values(field, bad):
    out = compare_recovery([JULIA])
    row = replace(out.rows[0], **{field: bad})
    with pytest.raises((TypeError, ValueError)):
        recovery_table(replace(out, rows=(row,)))


def test_recovery_table_accepts_numpy_integer_and_float_values():
    out = compare_recovery([replace(JULIA, cumulative_oil_bbl=np.int64(75_200_000),
                                    well_count=np.int64(8))])
    row = replace(out.rows[0], cum_per_well_bbl=np.float32(9.4e6))
    text = recovery_table(replace(out, rows=(row,), within_play_dry_to_subsea_ratio={"P": np.int32(2)}))
    # 75,200,000 / 1e6 = 75.20; 9.4e6 / 1e6 = 9.40
    assert "| Julia | subsea_hub_spoke | Lower Tertiary | 75.20 | 8 | 9.40 | n/a | n/a |" in text
    assert "P: 2.00\n" in text


class TestAccessMultiplierGuard:
    """#7860 F1: an invalid m_access or type key must be refused, not read as full access."""

    @staticmethod
    def _lwi():
        # 10 wells x 0.2 per well-year x 10 years = 20 events demanded.
        return InterventionType(
            "light_well_intervention", [AgeBandRate(0, 10, 0.2)],
            duration_days=8.0, resource_class="lwi_vessel",
        )

    @staticmethod
    def _program():
        return WellProgram(10, 10, AccessClass.SUBSEA_HUB_SPOKE)

    @pytest.mark.parametrize(
        "m", [float("nan"), np.float64("nan"), float("inf"), -float("inf"), 1.5, -0.2, True, "0.6"]
    )
    def test_rejects_invalid_multiplier(self, m):
        with pytest.raises(ValueError, match="light_well_intervention"):
            expected_events(self._program(), [self._lwi()], {"light_well_intervention": m})

    def test_rejects_unknown_type_key(self):
        with pytest.raises(ValueError, match="light_well_interventions"):
            expected_events(self._program(), [self._lwi()], {"light_well_interventions": 0.6})

    @pytest.mark.parametrize("m, deferred", [(0.6, 8.0), (np.float64(0.5), 10.0), (0, 20.0), (1, 0.0)])
    def test_valid_multiplier_unchanged(self, m, deferred):
        # deferred = 20 x (1 - m)
        (event,) = expected_events(self._program(), [self._lwi()], {"light_well_intervention": m})
        assert (event.demand, event.deferred) == (20.0, pytest.approx(deferred))

    def test_missing_type_still_defaults_to_full_access(self):
        (event,) = expected_events(self._program(), [self._lwi()], {})
        assert (event.realized, event.deferred) == (20.0, 0.0)


# Resource checks for #7860 F2 and F3. All case inputs are assumed.
DRY = AccessClass.DRY_TREE_TLP
PROGRAM = WellProgram(10, 20, DRY)
LWI = InterventionType("lwi", [], 8, "vessel")
EVENT = EventExpectation("lwi", 40, 24, 16)
POOL = ResourcePool("vessel", 60, 20, True)
CALIBRATION = {
    "base_rates": {
        "lwi": {
            "duration_days": 8,
            "resource_class": "vessel",
            "age_curve": [
                {"age_min_yr": 0, "age_max_yr": 20, "rate_per_well_year": 0.2}
            ],
        }
    }
}
ACCESS = {SUB.value: {"lwi": 0.6}}
DRY_POOLS = [{"resource_class": "vessel", "available_days_per_year": 40}]
SUB_POOLS = [
    {
        "resource_class": "vessel",
        "available_days_per_year": 25,
        "mobilisation_lead_days": 20,
        "batch_campaign": True,
    }
]
BAD = [
    float("nan"),
    float("inf"),
    -float("inf"),
    None,
    True,
    False,
    np.bool_(True),
    "8",
    -1,
]


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize(
    "field",
    [
        "duration_days",
        "available_days_per_year",
        "mobilisation_lead_days",
        "realized",
        "field_life_years",
    ],
)
def test_queue_refuses_invalid_numbers(field, bad):
    event, intervention, pool, life = EVENT, LWI, POOL, 20
    if field == "duration_days":
        intervention = replace(LWI, duration_days=bad)
    elif field == "realized":
        event = replace(EVENT, realized=bad)
    elif field == "field_life_years":
        life = bad
    else:
        pool = replace(POOL, **{field: bad})
    with pytest.raises((TypeError, ValueError), match=field):
        compute_resource_demand([event], [intervention], [pool], life)


@pytest.mark.parametrize(
    "field", ["duration_days", "available_days_per_year", "mobilisation_lead_days"]
)
@pytest.mark.parametrize("bad", [None, True, "10"])
def test_lifecycle_does_not_coerce_numbers(field, bad):
    spec = CALIBRATION["base_rates"]["lwi"].copy()
    pool = SUB_POOLS[0].copy()
    if field == "duration_days":
        spec[field] = bad
    else:
        pool[field] = bad
    with pytest.raises((TypeError, ValueError), match=field):
        run_lifecycle(PROGRAM, {"base_rates": {"lwi": spec}}, ACCESS, [pool], 90)


@pytest.mark.parametrize(
    "intervention,pool,life,field",
    [
        (replace(LWI, duration_days=0), POOL, 20, "duration_days"),
        (LWI, replace(POOL, available_days_per_year=0), 20, "available_days_per_year"),
        (LWI, POOL, 0, "field_life_years"),
        (LWI, replace(POOL, batch_campaign="false"), 20, "batch_campaign"),
        (replace(LWI, duration_days=1e308), POOL, 20, "demand"),
        (LWI, replace(POOL, available_days_per_year=1e308), 20, "available"),
        (LWI, replace(POOL, resource_class="wrong"), 20, "vessel"),
        (replace(LWI, name="other"), POOL, 20, "lwi"),
    ],
)
def test_invalid_or_unmapped_demand_is_never_zero_load(intervention, pool, life, field):
    with pytest.raises(ValueError, match=field):
        compute_resource_demand([EVENT], [intervention], [pool], life)


def test_small_excess_is_not_rounded_to_zero():
    # 24 x 8 = 192 days against 191.999 available.
    (result,) = compute_resource_demand(
        [EVENT], [LWI], [ResourcePool("vessel", 191.999)], 1
    )
    assert result.rho > 1
    assert result.wait_days == pytest.approx(0.001)


def _compare_pools(pools):
    return compare_architectures(PROGRAM, DRY, SUB, CALIBRATION, ACCESS, pools, 90)


def test_comparison_uses_each_capacity_lead_and_batch_policy():
    result = _compare_pools({"dry_tree": DRY_POOLS, "subsea": SUB_POOLS})
    (dry,) = result["dry_tree"]["summary"].resources
    (sub,) = result["subsea"]["summary"].resources
    # 10 x 20 x 0.2 = 40 events. Dry tree has 40 x 8 days, no lead.
    assert (dry.demand_days, dry.available_days, dry.rho, dry.wait_days) == (
        320,
        800,
        0.4,
        0,
    )
    # Subsea realizes 24 events. 24 x 8 + min(24, 20) x 20 = 592 days.
    assert (sub.demand_days, sub.available_days, sub.rho, sub.wait_days) == (
        592,
        500,
        1.184,
        92,
    )
    assert result["deltas"]["mobilisation_delta_days"] == 400
    assert result["deltas"]["deferred_backlog_delta_events"] == 16


@pytest.mark.parametrize(
    "pools",
    [
        None,
        {"dry_tree": DRY_POOLS},
        {"dry_tree": DRY_POOLS, "subsea": []},
        {"dry_tree": None, "subsea": SUB_POOLS},
        {"dry_tree": DRY_POOLS, "subseas": SUB_POOLS},
    ],
)
def test_incomplete_comparison_refused(pools):
    with pytest.raises(ValueError, match="resources_cfg"):
        _compare_pools(pools)


def test_legacy_shared_pools_are_explicit():
    result = _compare_pools(SUB_POOLS)
    assert "shared" in result["interpretation"]
    # Both have at least 20 events, so each has 20 mobilisations.
    assert result["deltas"]["mobilisation_delta_days"] == 0


@pytest.mark.parametrize("life", [*BAD, 0, 2.5])
def test_router_does_not_coerce_life(life, tmp_path):
    cfg = {
        "_config_dir_path": tmp_path,
        "well_access": {
            "well_program": {
                "n_wells": 10,
                "field_life_years": life,
                "access_class": DRY.value,
            },
            "calibration": CALIBRATION,
            "resources": DRY_POOLS,
        },
    }
    with pytest.raises((TypeError, ValueError), match="field_life_years"):
        router(cfg)


def test_unassessed_capacity_is_labelled():
    result = run_lifecycle(PROGRAM, CALIBRATION, ACCESS, [], 90)
    assert result.resources == []
    assert "NOT_EVALUATED" in " ".join(result.notes)


def _example_config(tmp_path):
    example = (
        Path(__file__).resolve().parents[2] / "examples/workflows/well-access/input.yml"
    )
    cfg = yaml.safe_load(example.read_text(encoding="utf-8"))
    cfg["_config_dir_path"] = example.parent
    cfg["well_access"]["outputs"]["directory"] = str(tmp_path)
    return cfg


def test_example_routes_distinct_pools(tmp_path):
    result = router(_example_config(tmp_path))["well_access"]
    comparison = result["comparison"]
    assert (
        result["primary"]["resources"] == comparison["dry_tree"]["summary"]["resources"]
    )
    assert all(r["mobilisation_days"] == 0 for r in result["primary"]["resources"])
    # Example calibration. 8 wells x (3 x .12 + 7 x .18 + 15 x .26) x .8 = 35.328 LWI.
    sub = {r["resource_class"]: r for r in comparison["subsea"]["summary"]["resources"]}
    assert sub["lwi_vessel"]["mobilisation_days"] == pytest.approx(35.328 * 10)


@pytest.mark.parametrize("wed_supply", [False, True])
def test_example_comparison_without_configured_pools(tmp_path, wed_supply):
    cfg = _example_config(tmp_path)
    params = cfg["well_access"]
    del params["resources"]
    del params["comparison"]["resources"]
    if wed_supply:
        params["wed_calibration"] = {"use_wed_supply": True}

    result = router(cfg)["well_access"]
    payload = json.loads(Path(result["summary_json"]).read_text(encoding="utf-8"))
    note = Path(result["note_md"]).read_text(encoding="utf-8")
    comparison = payload["comparison"]
    # Shipped calibration gives 44.16 LWI, 7.8 workovers and 3.04 recompletions.
    # Subsea defers 44.16 x .2 + 7.8 x .4 + 3.04 x .55 = 13.624 events.
    assert comparison["deltas"] == {
        "uptime_delta": 0.0119,
        "deferred_backlog_delta_events": 13.624,
        "mobilisation_delta_days": None,
    }
    assert "NOT_EVALUATED" in comparison["interpretation"]
    assert "Mobilisation (subsea − dry-tree), days | NOT_EVALUATED" in note
    dry = payload["primary"]
    assert dry == comparison["dry_tree"]["summary"]
    assert dry["total_realized_events"] == 55
    assert dry["uptime"]["field_uptime"] == round(
        0.95 * (1 - (44.16 * 8 + 7.8 * 45 + 3.04 * 60) / (8 * 25 * 365)), 4
    )
    if wed_supply:
        # Snapshot GoM supply, 2 units at 70% utilisation, 45 days per campaign.
        (modu,) = dry["resources"]
        assert modu["resource_class"] == "modu"
        assert modu["available_days"] == 511 * 25
        assert modu["demand_days"] == pytest.approx(7.8 * 45 + 3.04 * 60 + 10.84 * 45)
        assert dry["unassessed_resource_classes"] == ["lwi_vessel"]
        assert "lwi_vessel" in note
        assert any("lwi_vessel" in n and "NOT_EVALUATED" in n for n in dry["notes"])
    else:
        assert dry["resources"] == comparison["subsea"]["summary"]["resources"] == []


def test_explicit_incomplete_pools_still_refused(tmp_path):
    cfg = _example_config(tmp_path)
    params = cfg["well_access"]
    params["resources"] = params["resources"][:1]
    params["wed_calibration"] = {"use_wed_supply": True}
    with pytest.raises(ValueError, match="missing resource pools.*lwi_vessel"):
        router(cfg)


def test_wed_primary_leaves_explicit_comparison_pools_intact(tmp_path):
    cfg = _example_config(tmp_path)
    del cfg["well_access"]["resources"]
    cfg["well_access"]["wed_calibration"] = {"use_wed_supply": True}
    result = router(cfg)["well_access"]
    (modu,) = result["primary"]["resources"]
    assert modu["available_days"] == 511 * 25
    # Shipped subsea leads. 35.328 LWI visits and 6.048 heavy campaigns.
    comparison = result["comparison"]
    assert comparison["deltas"]["mobilisation_delta_days"] == pytest.approx(
        35.328 * 10 + (7.8 * 0.6 + 3.04 * 0.45) * 45
    )


def test_wed_unknown_fleet_refused(tmp_path):
    cfg = _example_config(tmp_path)
    del cfg["well_access"]["resources"]
    cfg["well_access"]["wed_calibration"] = {
        "use_wed_supply": True,
        "resource_class": "moduu",
    }
    with pytest.raises(ValueError, match="moduu"):
        router(cfg)


def test_subsea_needs_its_own_access_entry():
    program = replace(PROGRAM, access_class=SUB)
    # A valid dry-tree key alone cannot establish subsea access.
    with pytest.raises(ValueError, match=SUB.value):
        run_lifecycle(program, CALIBRATION, {DRY.value: {"lwi": 1.0}}, SUB_POOLS, 90)
    result = run_lifecycle(program, CALIBRATION, ACCESS, SUB_POOLS, 90)
    assert result.total_deferred_events == 10 * 20 * 0.2 * (1 - 0.6)


# After-merge read of #8669. All case inputs are synthetic.
UNUSUAL = [
    float("nan"),
    float("inf"),
    None,
    True,
    np.bool_(True),
    np.ma.masked,
    np.timedelta64(1, "D"),
    np.datetime64("2020-01-01"),
    dt.timedelta(days=1),
    dt.datetime(2020, 1, 1),
    1j,
    "0.1",
    "",
]
SUB = AccessClass.SUBSEA_HUB_SPOKE


def _workover_calibration(rate=0.027, duration=45, life=3):
    return {
        "base_rates": {
            "workover": {
                "duration_days": duration,
                "resource_class": "modu",
                "age_curve": [
                    {"age_min_yr": 0, "age_max_yr": life, "rate_per_well_year": rate}
                ],
            }
        }
    }


def _single_well_router(tmp_path, calibration, multiplier=None, capacity=1.02):
    cfg = {
        "_config_dir_path": tmp_path,
        "well_access": {
            "well_program": {
                "n_wells": 1,
                "field_life_years": 3,
                "access_class": SUB.value,
            },
            "calibration": calibration,
            "access_multiplier": multiplier or {},
            "resources": [{"resource_class": "modu", "available_days_per_year": capacity}],
        },
    }
    result = router(cfg)["well_access"]
    return result, Path(result["note_md"]).read_text(encoding="utf-8")


def _without(key):
    calibration = _workover_calibration()
    del calibration["base_rates"]["workover"][key]
    return calibration


@pytest.mark.parametrize(
    "calibration",
    [
        {},
        {"base_rates": {}},
        {"base_rates": None},
        {"base_rates": []},
        {"rates": _workover_calibration()["base_rates"]},
        _without("age_curve"),
        {"base_rates": {"workover": {**_without("age_curve")["base_rates"]["workover"],
                                     "age_curve": []}}},
    ],
)
def test_capacity_pass_needs_established_demand(calibration, tmp_path):
    # Review point 1: no base rates gave 0 demand-days and "within capacity".
    with pytest.raises(ValueError, match="base_rates|age_curve"):
        _single_well_router(tmp_path, calibration)


def test_event_rounding_does_not_hide_overload(tmp_path):
    # Review point 2. 1 well x 3 yr x 0.027 x 0.84 = 0.06804 realized events;
    # x 45 days = 3.0618 demand-days against 1.02 x 3 = 3.06 available.
    # Excess 3.0618 - 3.06 = 0.0018 days; rho = 3.0618 / 3.06 = 1.000588.
    result, note = _single_well_router(
        tmp_path, _workover_calibration(), {SUB.value: {"workover": 0.84}}
    )
    (event,) = result["primary"]["events"]
    assert event["realized"] == 0.068  # the reported count stays rounded
    (modu,) = result["primary"]["resources"]
    assert modu["demand_days"] == pytest.approx(3.0618, abs=1e-12)
    assert modu["available_days"] == pytest.approx(3.06, abs=1e-12)
    assert modu["wait_days"] == pytest.approx(0.0018, abs=1e-12)
    assert modu["rho"] == pytest.approx(1.000588, abs=1e-6)
    assert "(over capacity)" in note and "(within capacity)" not in note


def test_float_noise_at_equality_is_not_overload():
    # 1 well x 1 yr x 0.1 = 0.1 events x 24 days = 2.4 days against 2.4 x 1.
    # In floating point 0.1 * 24 is 2.4000000000000004, 4.44e-16 above 2.4.
    program = WellProgram(1, 1, DRY)
    result = run_lifecycle(
        program, _workover_calibration(rate=0.1, duration=24, life=1), {},
        [{"resource_class": "modu", "available_days_per_year": 2.4}], 90,
    )
    (modu,) = result.resources
    assert (modu.demand_days, modu.available_days, modu.rho, modu.wait_days) == (
        2.4, 2.4, 1.0, 0.0,
    )


def test_relative_tolerance_keeps_small_real_overload():
    # 1e-9 relative of 2.4 days is 2.4e-9 days; an excess of 1e-6 days stays.
    event = EventExpectation("w", 0.1, 0.1, 0.0)
    itype = InterventionType("w", [], 24.000010, "modu")
    (modu,) = compute_resource_demand([event], [itype], [ResourcePool("modu", 2.4)], 1)
    assert modu.wait_days == pytest.approx(1e-6, rel=1e-6)
    assert modu.rho > 1


@pytest.mark.parametrize("bad", UNUSUAL)
@pytest.mark.parametrize(
    "field",
    ["age_min_yr", "age_max_yr", "rate_per_well_year", "duration_days"],
)
def test_calibration_numbers_use_shared_validation(field, bad):
    calibration = _workover_calibration()
    spec = calibration["base_rates"]["workover"]
    if field == "duration_days":
        spec[field] = bad
    else:
        spec["age_curve"][0][field] = bad
    with pytest.raises((TypeError, ValueError), match=field):
        run_lifecycle(PROGRAM, calibration, {}, [], 90)


@pytest.mark.parametrize("bad", [None, 1, True, "", "   "])
def test_calibration_text_fields_refused(bad):
    calibration = _workover_calibration()
    calibration["base_rates"]["workover"]["resource_class"] = bad
    with pytest.raises(ValueError, match="resource_class"):
        run_lifecycle(PROGRAM, calibration, {}, [], 90)


@pytest.mark.parametrize("bad", [None, 1, "no", np.bool_(True)])
def test_low_confidence_must_be_boolean(bad):
    calibration = _workover_calibration()
    calibration["base_rates"]["workover"]["low_confidence"] = bad
    with pytest.raises(ValueError, match="low_confidence"):
        run_lifecycle(PROGRAM, calibration, {}, [], 90)


@pytest.mark.parametrize("bad", [None, 1, ""])
def test_pool_resource_class_must_be_text(bad):
    with pytest.raises(ValueError, match="resource_class"):
        run_lifecycle(
            PROGRAM, _workover_calibration(), {},
            [{"resource_class": bad, "available_days_per_year": 10}], 90,
        )


@pytest.mark.parametrize("bad", [b for b in UNUSUAL if b != ""] + [-0.1, 1.1])
def test_run_lifecycle_multiplier_domain(bad):
    with pytest.raises((TypeError, ValueError), match="access_multiplier"):
        run_lifecycle(
            replace(PROGRAM, access_class=SUB), _workover_calibration(),
            {SUB.value: {"workover": bad}}, [], 90,
        )


@pytest.mark.parametrize("bad", UNUSUAL + [0, 1.5])
def test_run_lifecycle_facility_availability_domain(bad):
    program = WellProgram(1, 3, DRY)
    object.__setattr__(program, "facility_availability", bad)
    with pytest.raises((TypeError, ValueError), match="facility_availability"):
        run_lifecycle(program, _workover_calibration(), {}, [], 90)


@pytest.mark.parametrize("bad", [np.timedelta64(3, "D"), np.timedelta64(3)])
def test_run_lifecycle_refuses_timedelta_well_count(bad):
    # np.timedelta64 is a NumPy integer, so WellProgram's Integral test admits it.
    program = WellProgram(1, 3, DRY)
    object.__setattr__(program, "n_wells", bad)
    with pytest.raises(TypeError, match="n_wells"):
        run_lifecycle(program, _workover_calibration(), {}, [], 90)


@pytest.mark.parametrize("bad", UNUSUAL)
def test_run_lifecycle_deferred_loss_domain(bad):
    with pytest.raises((TypeError, ValueError), match="deferred_loss"):
        run_lifecycle(PROGRAM, _workover_calibration(), {}, [], bad)


@pytest.mark.parametrize("good", [np.int64(3), np.float32(0.5)])
def test_numpy_numbers_accepted_in_calibration(good):
    calibration = _workover_calibration(rate=good, duration=np.int64(45))
    result = run_lifecycle(WellProgram(np.int64(2), 3, DRY), calibration, {}, [], 90)
    # 2 wells x 3 yr x rate.
    assert result.total_demand_events == pytest.approx(6 * float(good))


@pytest.mark.parametrize("field", ["intervention", "pool"])
@pytest.mark.parametrize("bad", [None, 1, ""])
def test_queue_text_fields_refused(field, bad):
    itype, pool = LWI, POOL
    if field == "intervention":
        itype = replace(LWI, resource_class=bad)
    else:
        pool = replace(POOL, resource_class=bad)
    with pytest.raises(ValueError, match="resource_class"):
        compute_resource_demand([EVENT], [itype], [pool], 20)
