"""
Tests for lifecycle planning: decommissioning-by-design flags,
tieback accommodation scoring, and the marginal field lifecycle score.
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.offshore_resilience.lifecycle_planning import (
    DecomFlag,
    DecomFlagSeverity,
    PipelineLayout,
    decom_flags_for_design_choices,
    score_tieback_accommodation,
    marginal_field_lifecycle_score,
)


# ---------------------------------------------------------------------------
# Decommissioning-by-design flags
# ---------------------------------------------------------------------------

class TestDecomFlagsForDesignChoices:
    def test_grouted_connections_flagged(self):
        """Grouted pile/conductor connections raise a decom concern."""
        flags = decom_flags_for_design_choices(
            has_grouted_connections=True,
            pile_removal_strategy="cut",
            jacket_pieces=1,
            has_mechanical_connectors=False,
        )
        categories = [f.category for f in flags]
        assert "grouted_connections" in categories

    def test_no_grouted_connections_not_flagged(self):
        flags = decom_flags_for_design_choices(
            has_grouted_connections=False,
            pile_removal_strategy="cut",
            jacket_pieces=2,
            has_mechanical_connectors=True,
        )
        categories = [f.category for f in flags]
        assert "grouted_connections" not in categories

    def test_leave_in_situ_piles_flagged(self):
        """Piles left in situ trigger a regulatory complexity flag."""
        flags = decom_flags_for_design_choices(
            has_grouted_connections=False,
            pile_removal_strategy="leave_in_situ",
            jacket_pieces=2,
            has_mechanical_connectors=True,
        )
        categories = [f.category for f in flags]
        assert "pile_removal" in categories

    def test_leave_in_situ_cites_subpart_q_not_well_records_ntl(self):
        """Issue 6564: BSEE NTL 2016-N07 is Well Records Submittal; the
        decommissioning rules are 30 CFR 250 Subpart Q."""
        flags = decom_flags_for_design_choices(
            has_grouted_connections=False,
            pile_removal_strategy="leave_in_situ",
            jacket_pieces=2,
            has_mechanical_connectors=True,
        )
        text = " ".join(f.description for f in flags)
        assert "NTL-2016-N07" not in text
        assert "30 CFR 250 Subpart Q" in text

    def test_single_piece_jacket_no_crane_flag(self):
        """Single-piece jacket is noted for heavy-lift requirement at decom."""
        flags = decom_flags_for_design_choices(
            has_grouted_connections=False,
            pile_removal_strategy="cut",
            jacket_pieces=1,
            has_mechanical_connectors=True,
        )
        categories = [f.category for f in flags]
        assert "jacket_lift" in categories

    def test_multi_piece_jacket_no_crane_flag(self):
        """Multi-piece jacket does not trigger heavy-lift decom flag."""
        flags = decom_flags_for_design_choices(
            has_grouted_connections=False,
            pile_removal_strategy="cut",
            jacket_pieces=3,
            has_mechanical_connectors=True,
        )
        categories = [f.category for f in flags]
        assert "jacket_lift" not in categories

    def test_flag_has_severity(self):
        flags = decom_flags_for_design_choices(
            has_grouted_connections=True,
            pile_removal_strategy="cut",
            jacket_pieces=1,
            has_mechanical_connectors=False,
        )
        for flag in flags:
            assert flag.severity in DecomFlagSeverity


# ---------------------------------------------------------------------------
# Tieback accommodation scoring
# ---------------------------------------------------------------------------

class TestScoreTiebackAccommodation:
    def test_high_score_for_well_designed_layout(self):
        """Ample manifold slots + loop pipeline + large mudmat => high score."""
        score = score_tieback_accommodation(
            manifold_future_slots=4,
            pipeline_layout=PipelineLayout.LOOP,
            mudmat_expansion_margin_pct=30.0,
        )
        assert score >= 0.75

    def test_low_score_for_constrained_layout(self):
        """No spare slots + single trunk + no mudmat margin => low score."""
        score = score_tieback_accommodation(
            manifold_future_slots=0,
            pipeline_layout=PipelineLayout.SINGLE_TRUNK,
            mudmat_expansion_margin_pct=0.0,
        )
        assert score <= 0.30

    def test_score_bounded_zero_to_one(self):
        for slots, layout, margin in [
            (0, PipelineLayout.SINGLE_TRUNK, 0.0),
            (6, PipelineLayout.LOOP, 50.0),
            (2, PipelineLayout.DAISY_CHAIN, 15.0),
        ]:
            s = score_tieback_accommodation(slots, layout, margin)
            assert 0.0 <= s <= 1.0

    def test_negative_margin_raises(self):
        with pytest.raises(ValueError, match="mudmat_expansion_margin_pct"):
            score_tieback_accommodation(
                manifold_future_slots=2,
                pipeline_layout=PipelineLayout.LOOP,
                mudmat_expansion_margin_pct=-5.0,
            )

    def test_numpy_inputs_accepted(self):
        """NumPy int32 slots and float64 margin give the plain-Python score:
        (2/4 + 0.55 + 15/30) / 3 = 1.55 / 3."""
        s = score_tieback_accommodation(
            np.int32(2), PipelineLayout.DAISY_CHAIN, np.float64(15.0)
        )
        assert s == pytest.approx(1.55 / 3.0, abs=1e-15)

    def test_layout_given_as_enum_value_text(self):
        s = score_tieback_accommodation(4, "loop", 30.0)
        assert s == pytest.approx(1.0, abs=1e-15)

    @pytest.mark.parametrize("slots", [-1, -4, True, 2.5, 2.0, None, "2", math.nan])
    def test_invalid_slots_refused(self, slots):
        """Issue 6564: -1 slots gave (-0.25 + 0.20 + 0) / 3 = -0.0167."""
        with pytest.raises(ValueError, match="manifold_future_slots"):
            score_tieback_accommodation(slots, PipelineLayout.SINGLE_TRUNK, 0.0)

    @pytest.mark.parametrize(
        "margin", [math.nan, np.float64("nan"), math.inf, True, None, "15"]
    )
    def test_invalid_margin_refused(self, margin):
        """Issue 6564: a NaN margin returned NaN instead of a score."""
        with pytest.raises(ValueError, match="mudmat_expansion_margin_pct"):
            score_tieback_accommodation(2, PipelineLayout.LOOP, margin)

    @pytest.mark.parametrize("layout", ["ring", "", None, 1])
    def test_unknown_layout_refused(self, layout):
        with pytest.raises(ValueError, match="pipeline_layout"):
            score_tieback_accommodation(2, layout, 10.0)


# ---------------------------------------------------------------------------
# Marginal field lifecycle score (composite)
# ---------------------------------------------------------------------------

class TestMarginalFieldLifecycleScore:
    def test_returns_dict_with_required_keys(self):
        result = marginal_field_lifecycle_score(
            installation_difficulty=2,
            operational_flexibility=4,
            decommissioning_complexity=2,
            expansion_headroom=4,
            tieback_score=0.70,
        )
        assert "lifecycle_value_index" in result
        assert "tieback_combined" in result
        assert "recommendation" in result

    def test_high_scores_give_positive_recommendation(self):
        result = marginal_field_lifecycle_score(
            installation_difficulty=1,
            operational_flexibility=5,
            decommissioning_complexity=1,
            expansion_headroom=5,
            tieback_score=0.90,
        )
        assert result["recommendation"] in ("proceed", "strongly_recommended")

    def test_low_scores_give_cautious_recommendation(self):
        result = marginal_field_lifecycle_score(
            installation_difficulty=5,
            operational_flexibility=1,
            decommissioning_complexity=5,
            expansion_headroom=1,
            tieback_score=0.05,
        )
        assert result["recommendation"] in ("review", "caution")

    def test_tieback_score_out_of_range_raises(self):
        with pytest.raises(ValueError, match="tieback_score"):
            marginal_field_lifecycle_score(
                installation_difficulty=3,
                operational_flexibility=3,
                decommissioning_complexity=3,
                expansion_headroom=3,
                tieback_score=1.5,
            )
