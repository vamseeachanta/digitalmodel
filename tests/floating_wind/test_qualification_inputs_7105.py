"""Report revision M (#7105): the qualification gate, worked by hand, and its input review.

H20: three synthetic concepts scored on the packaged criteria (weights 0.35,
0.25, 0.20, 0.20; thresholds 0.70 and 0.50). The TRL criterion uses
trl_to_maturity, TRL / 7.

F27: trl_to_maturity read True as TRL 1, returned NaN for a NaN TRL and took a
fractional TRL. F28: a criterion weight of inf gave a NaN score with a
not_qualified verdict, and a boolean weight was read as 1. F29: a boolean
maturity score or threshold was read as 1.0 (full maturity). F30: a score key
that no criterion reads was ignored, so a misspelt key scored 0 without a note.
"""

from __future__ import annotations

import math
from datetime import datetime, timedelta
from decimal import Decimal
from fractions import Fraction

import numpy as np

import pytest
from pydantic import ValidationError

from digitalmodel.floating_wind.qualification import (
    ConceptMaturity,
    Criterion,
    QualificationCriteria,
    QualificationVerdict,
    default_criteria,
    rank_concepts,
    score_concept,
    trl_to_maturity,
)

H20 = {
    "mature_semi": (7, 0.8, 0.7, 0.6),
    "pilot_spar": (5, 0.6, 0.8, 0.5),
    "novel_tlp": (2, 0.4, 0.5, 0.4),
}


def _concept(name):
    trl, track, supply, cost = H20[name]
    return ConceptMaturity(
        name=name,
        scores={
            "technology_readiness": trl_to_maturity(trl),
            "track_record": track,
            "supply_chain_readiness": supply,
            "cost_confidence": cost,
        },
    )


def test_h20_scores_and_verdicts_by_hand():
    criteria = default_criteria()
    # 0.35*7/7 + 0.25*0.8 + 0.20*0.7 + 0.20*0.6 = 0.35 + 0.20 + 0.14 + 0.12
    expected = {"mature_semi": 0.81, "pilot_spar": 0.66, "novel_tlp": 0.38}
    # 0.35*5/7 = 0.25; 0.25 + 0.15 + 0.16 + 0.10.  0.35*2/7 = 0.10; 0.10 + 0.10 + 0.10 + 0.08
    ranked = rank_concepts([_concept(n) for n in H20], criteria)
    assert [r.name for r in ranked] == ["mature_semi", "pilot_spar", "novel_tlp"]
    for r in ranked:
        assert r.score == pytest.approx(expected[r.name], rel=1e-12)
    assert [r.verdict for r in ranked] == [
        QualificationVerdict.QUALIFIED,
        QualificationVerdict.CONDITIONAL,
        QualificationVerdict.NOT_QUALIFIED,
    ]


@pytest.mark.parametrize("trl", [
    True, False, float("nan"), 3.5, np.float32(3.5), np.float32("nan"),
    Decimal("3.5"), Fraction(7, 2), Decimal("5.00000000000000001"),
])
def test_f27_trl_must_be_an_integer_level(trl):
    with pytest.raises(ValueError):
        trl_to_maturity(trl)


@pytest.mark.parametrize("flag", [np.bool_(True), np.array(True), np.array([True])])
def test_f27_to_f29_refuse_numpy_booleans(flag):
    with pytest.raises(ValueError, match="TRL"):
        trl_to_maturity(flag)
    with pytest.raises(ValueError, match="trl_max"):
        trl_to_maturity(1, trl_max=flag)
    with pytest.raises(ValidationError, match="weight"):
        Criterion(key="technology_readiness", weight=flag)
    with pytest.raises(ValidationError, match="track_record"):
        ConceptMaturity(name="x", scores={"track_record": flag})
    with pytest.raises(ValidationError) as exc:
        QualificationCriteria(criteria=default_criteria().criteria,
                              qualified_threshold=~flag, conditional_threshold=~flag)
    assert exc.value.error_count() == 2


def test_f27_integral_float_trl_still_maps():
    assert trl_to_maturity(5.0) == pytest.approx(5 / 7, rel=1e-15)


@pytest.mark.parametrize("weight", [math.inf, True])
def test_f28_weight_must_be_finite_and_not_boolean(weight):
    with pytest.raises(ValidationError):
        Criterion(key="a", weight=weight)


def test_f29_boolean_score_is_refused():
    with pytest.raises(ValidationError):
        ConceptMaturity(name="x", scores={"track_record": True})


def test_f29_boolean_threshold_is_refused():
    criteria = default_criteria().criteria
    with pytest.raises(ValidationError):
        QualificationCriteria(criteria=criteria, qualified_threshold=True)


@pytest.mark.parametrize("weight", [True, 0, -1])
def test_f28_edited_weight_cannot_promote_partial_evidence(weight):
    criteria = default_criteria()
    concept = ConceptMaturity(
        name="partial", scores={"technology_readiness": np.int64(1), "track_record": np.uint8(1)}
    )
    # The two unevidenced criteria stay in the denominator: (0.35 + 0.25) / 1.
    result = score_concept(concept, criteria)
    assert result.score == pytest.approx(0.60)
    assert result.verdict is QualificationVerdict.CONDITIONAL

    criteria.criteria[0].weight = weight
    with pytest.raises(ValidationError, match="weight"):
        score_concept(concept, criteria)


@pytest.mark.parametrize("threshold", [False, 0.4, 1.1])
def test_f29_edited_threshold_cannot_qualify_empty_concept(threshold):
    criteria = default_criteria()
    concept = ConceptMaturity(name="empty", scores={})
    criteria.qualified_threshold = threshold
    with pytest.raises(ValidationError, match="qualified_threshold"):
        score_concept(concept, criteria)


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.ma.array(1.0, mask=True),
    math.nan, math.inf, None, timedelta(days=1), np.timedelta64(1, "D"),
    datetime(2025, 1, 1), np.datetime64("2025-01-01"), 1+0j, np.complex64(1),
    "0.5", "not a number",
])
def test_scoring_rechecks_each_edited_numeric_input(bad):
    criteria = default_criteria()
    concept = ConceptMaturity(name="pilot", scores={})
    for field in ("qualified_threshold", "conditional_threshold"):
        edited = criteria.model_copy(update={field: bad})
        with pytest.raises(ValidationError, match=field):
            score_concept(concept, edited)

    concept.scores["track_record"] = bad
    with pytest.raises(ValidationError, match="track_record"):
        score_concept(concept, criteria)

    criteria.criteria[-1].weight = bad
    with pytest.raises(ValidationError, match="weight"):
        score_concept(ConceptMaturity(name="empty", scores={}), criteria)


def test_ranking_distinguishes_omitted_column_from_missing_values():
    criteria = default_criteria()
    criteria.criteria[0].weight = np.int64(1)
    criteria.qualified_threshold = np.uint8(1)
    concepts = [
        ConceptMaturity(name="partial", scores={"technology_readiness": 1}),
        ConceptMaturity(name="empty", scores={}),
    ]
    # No concept reports cost confidence. Its weight still counts.
    ranked = rank_concepts(concepts, criteria)
    assert [r.score for r in ranked] == pytest.approx([1 / (1 + 0.25 + 0.20 + 0.20), 0])
    for concept in concepts:
        concept.scores["cost_confidence"] = math.nan
    with pytest.raises(ValidationError, match="cost_confidence"):
        rank_concepts(concepts, criteria)


def test_f30_unknown_score_key_is_refused():
    concept = ConceptMaturity(
        name="x",
        scores={
            "technology_readines": 1.0,
            "track_record": 1.0,
            "supply_chain_readiness": 1.0,
            "cost_confidence": 1.0,
        },
    )
    with pytest.raises(ValueError, match="technology_readines"):
        score_concept(concept, default_criteria())
