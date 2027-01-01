"""Step 1a trawl screening and handoff to Step 1b (#7299).

The conflict guard is a local FE review check. It blocks clearance when
scenario 1 is stable but another supplied scenario buckles.
"""

import pytest

from digitalmodel.subsea.pipeline.global_buckling.f110_step1a import figure_6_5_outcome
from digitalmodel.subsea.pipeline.global_buckling.f110_step1b import (
    ENTRIES,
    figure_6_6_outcome,
)


def test_intentional_imperfections_give_buckling():
    r = figure_6_5_outcome(intentional_imperfections=True)
    assert r["outcome"] == "buckling"
    assert "Sec. 6.3.1" in r["basis"]


def test_scenario_1_without_buckling_gives_no_buckling():
    r = figure_6_5_outcome(intentional_imperfections=False, scenario_1_buckles=False)
    assert r["outcome"] == "no_buckling"
    assert r["follow_up"] is None


@pytest.mark.parametrize(
    "s2, s3, outcome, clause",
    [
        (False, False, "no_buckling", None),
        (True, False, "maybe_buckling", "Sec. 6.4.3"),
        (False, True, "maybe_buckling", "Sec. 6.4.3"),
        (True, True, "buckling", "Sec. 6.4.4"),
    ],
)
def test_scenarios_2_and_3(s2, s3, outcome, clause):
    r = figure_6_5_outcome(
        intentional_imperfections=False,
        scenario_1_buckles=True,
        scenario_2_buckles=s2,
        scenario_3_buckles=s3,
    )
    assert r["outcome"] == outcome
    if clause is None:
        assert r["follow_up"] is None
    else:
        assert clause in r["follow_up"]


def test_scenario_1_unknown_uses_2_and_3():
    r = figure_6_5_outcome(
        intentional_imperfections=False, scenario_2_buckles=True, scenario_3_buckles=False
    )
    assert r["outcome"] == "maybe_buckling"


def test_scenarios_2_and_3_required_when_1_buckles_or_unknown():
    with pytest.raises(ValueError, match="scenario_2_buckles"):
        figure_6_5_outcome(intentional_imperfections=False, scenario_1_buckles=True)
    with pytest.raises(ValueError, match="scenario_3_buckles"):
        figure_6_5_outcome(intentional_imperfections=False, scenario_2_buckles=False)


def test_non_boolean_refused():
    with pytest.raises(ValueError):
        figure_6_5_outcome(intentional_imperfections=1)
    with pytest.raises(ValueError):
        figure_6_5_outcome(intentional_imperfections=False, scenario_1_buckles="no")


@pytest.mark.parametrize(
    "s2, s3", [(True, True), (True, False), (False, True), (True, None), (None, True)]
)
def test_conflicting_scenarios_cannot_clear_step_1b(s2, s3):
    with pytest.raises(ValueError, match="scenario 1.*FE review"):
        figure_6_5_outcome(
            intentional_imperfections=False,
            scenario_1_buckles=False,
            scenario_2_buckles=s2,
            scenario_3_buckles=s3,
        )


def test_scenarios_are_described():
    r = figure_6_5_outcome(intentional_imperfections=False, scenario_1_buckles=False)
    assert r["scenarios"] == {
        1: {"trawl_load": "FT_UB", "lateral_resistance": "fL_LB"},
        2: {"trawl_load": "FT_BE", "lateral_resistance": "fL_LB"},
        3: {"trawl_load": "FT_UB", "lateral_resistance": "fL_BE"},
    }
    assert "Figure 6-5" in r["source"] and "p. 24" in r["source"]


@pytest.mark.parametrize("s2, s3", [(False, False), (True, False), (True, True)])
def test_outcome_is_an_entry_of_figure_6_6(s2, s3):
    r = figure_6_5_outcome(
        intentional_imperfections=False,
        scenario_1_buckles=True,
        scenario_2_buckles=s2,
        scenario_3_buckles=s3,
    )
    assert r["outcome"] in ENTRIES
    step1b = figure_6_6_outcome(
        entry=r["outcome"],
        s_op_n=1.0e6, s_des_n=1.0e6,
        s_inf_100yr_n=2.0e6, s_inf_1yr_n=2.0e6,
        r_op_m=3000.0, r_des_m=3000.0,
        r_inf_100yr_m=1000.0, r_inf_1yr_m=1000.0,
        s_r_100yr_n=2.0e6, s_r_1yr_n=2.0e6,
        k_mb=1.5,
    )
    assert step1b["outcome"] == r["outcome"]
