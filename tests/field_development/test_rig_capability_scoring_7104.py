"""F5 and F7 of the #7104 rig capability report.

F5: the fit was the weighted mean of dimension scores already rounded to 4
decimals. F7: ``assess`` put the integer rank into ``dimension_scores`` as
``_rank``, next to the 0 to 1 scores.
"""

from __future__ import annotations

import pytest

from digitalmodel.field_development.rig_capability import RequiredCapability, assess, score_rig


def test_fit_uses_unrounded_dimension_scores():
    # Hand case: pad mobility 0.014 / 100 = 0.00014, HT readiness 0.00004,
    # weights 1 and 3: fit = (0.00014 + 3 x 0.00004) / 4 = 0.000065 -> 0.0001.
    # From the rounded scores (0.0001 and 0.0) it was 0.0001 / 4 = 0.000025 -> 0.0.
    rig = {"walk_speed_ft_hr": 0.014, "ht_track_record": 0.00004}
    req = RequiredCapability(min_hookload_lbf=1.0, min_drawworks_hp=1.0, min_mud_psi=1.0)
    weights = {"capability_margin": 0.0, "pad_mobility": 1.0, "automation_digital": 0.0,
               "power_emissions": 0.0, "ht_readiness": 3.0}
    fit, dims = score_rig(rig, req, weights)
    assert fit == pytest.approx(0.0001, abs=1e-12)
    assert dims["pad_mobility"] == pytest.approx(0.0001) and dims["ht_readiness"] == 0.0


def test_rank_is_its_own_field_not_a_dimension_score():
    cfg = {
        "string_design": {"heaviest_string_lbf": 400_000},
        "candidate_rigs": [
            {"id": "a", "source": "hp_flexrig"},
            {"id": "b", "source": "precision_st1500"},
        ],
    }
    out = assess(cfg)
    for r in out["ranked_rigs"]:
        assert "_rank" not in r["dimension_scores"]
        assert all(0.0 <= v <= 1.0 for v in r["dimension_scores"].values())
    qualified = [r for r in out["ranked_rigs"] if r["qualified"]]
    assert [r["rank"] for r in qualified] == list(range(1, len(qualified) + 1))
    assert all(r["rank"] is None for r in out["ranked_rigs"] if not r["qualified"])
