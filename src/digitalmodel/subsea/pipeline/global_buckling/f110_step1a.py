# ABOUTME: DNV-RP-F110 (October 2007) Sec. 6.3.2 Step 1a: trawl-triggered lateral buckling (#7299).
# ABOUTME: Figure 6-5 outcome from the three FE trawl scenarios; feeds figure_6_6_outcome.
"""Global lateral buckling activated by external interference, DNV-RP-F110 (October 2007).

Sec. 6.3.2 and Figure 6-5, p. 24. The assessment rests on FE analyses of three
scenarios over the combined trawl load and lateral resistance matrix
(Figure 6-4):

- scenario 1: upper bound trawl load FT_UB with lower bound resistance fL_LB;
- scenario 2: best estimate trawl load FT_BE with fL_LB;
- scenario 3: FT_UB with best estimate resistance fL_BE.

The outcome is No Buckling when scenario 1 does not buckle, or when neither
scenario 2 nor 3 buckles; Maybe Buckling (SLS/ALS) when either 2 or 3 buckles,
with a single post-global buckling check (Sec. 6.4.3); Buckling (ULS) when both
buckle, with a post-global buckling check over the full soil matrix (Sec. 6.4.4
and Sec. 9). In Figure 6-5, intentional imperfections lead straight to Buckling;
Sec. 6.3.1 requires a purpose-made imperfection to make the pipeline buckle.

Whether each scenario buckles is a caller input from the FE analyses (straight
pipe, pressure and temperature at the trawling frequency of Table 3-4, trawl
loads per Table 3-3 and DNV-RP-F111): no FE model is run here. The outcome is
the ``entry`` of :func:`figure_6_6_outcome` (Step 1b, Figure 6-6).
"""

from __future__ import annotations

from typing import Any

SOURCE = "DNV-RP-F110 (October 2007) Sec. 6.3.2, Figure 6-5, p. 24"

SCENARIOS = {
    1: {"trawl_load": "FT_UB", "lateral_resistance": "fL_LB"},
    2: {"trawl_load": "FT_BE", "lateral_resistance": "fL_LB"},
    3: {"trawl_load": "FT_UB", "lateral_resistance": "fL_BE"},
}

_FOLLOW_UP = {
    "no_buckling": None,
    "maybe_buckling": "single post-global buckling check, F110 Sec. 6.4.3",
    "buckling": "post-global buckling check with a full soil matrix, F110 Sec. 6.4.4 and Sec. 9",
}


def _flag(name: str, value: object, *, optional: bool) -> bool | None:
    if value is None and optional:
        return None
    if not isinstance(value, bool):
        raise ValueError(f"{name} must be True or False, got {value!r}")
    return value


def figure_6_5_outcome(
    *,
    intentional_imperfections: bool,
    scenario_1_buckles: bool | None = None,
    scenario_2_buckles: bool | None = None,
    scenario_3_buckles: bool | None = None,
) -> dict[str, Any]:
    """Step 1a outcome, DNV-RP-F110 (October 2007) Sec. 6.3.2 and Figure 6-5, p. 24.

    ``scenario_N_buckles`` says whether global buckling occurs in FE scenario N
    (see :data:`SCENARIOS`). Scenario 1 may be left out (``None``); scenarios 2
    and 3 are then required, and also when scenario 1 buckles. Returns the
    outcome (``no_buckling``, ``maybe_buckling`` or ``buckling``, the Step 1b
    entries), the follow-up check it calls for, the basis, the scenarios,
    warnings and the source.
    """
    intentional = _flag("intentional_imperfections", intentional_imperfections, optional=False)
    s1 = _flag("scenario_1_buckles", scenario_1_buckles, optional=True)
    s2 = _flag("scenario_2_buckles", scenario_2_buckles, optional=True)
    s3 = _flag("scenario_3_buckles", scenario_3_buckles, optional=True)
    warnings: list[str] = []

    if intentional:
        outcome = "buckling"
        basis = ("intentional imperfections: Figure 6-5 leads to Buckling; a purpose-made "
                 "imperfection shall make the pipeline buckle (Sec. 6.3.1)")
    elif s1 is False:
        outcome = "no_buckling"
        basis = "scenario 1 (FT_UB, fL_LB) does not buckle (Sec. 6.3.2, first bullet)"
        if s2 or s3:
            warnings.append(
                "scenario 2 or 3 buckles while scenario 1 does not; scenario 1 combines "
                "the upper bound trawl load with the lower bound resistance, so the FE "
                "results should be checked"
            )
    else:
        for name, value in (("scenario_2_buckles", s2), ("scenario_3_buckles", s3)):
            if value is None:
                raise ValueError(f"{name} is required unless scenario 1 does not buckle "
                                 "or intentional imperfections are used")
        if s2 and s3:
            outcome = "buckling"
            basis = "scenarios 2 and 3 both buckle (Sec. 6.3.2, fourth bullet)"
        elif s2 or s3:
            outcome = "maybe_buckling"
            basis = "one of scenarios 2 and 3 buckles (Sec. 6.3.2, third bullet)"
        else:
            outcome = "no_buckling"
            basis = "neither scenario 2 nor 3 buckles (Sec. 6.3.2, second bullet)"

    return {
        "outcome": outcome,
        "follow_up": _FOLLOW_UP[outcome],
        "basis": basis,
        "intentional_imperfections": intentional,
        "scenario_buckles": {1: s1, 2: s2, 3: s3},
        "scenarios": {k: dict(v) for k, v in SCENARIOS.items()},
        "warnings": warnings,
        "source": SOURCE,
    }
