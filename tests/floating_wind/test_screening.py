"""Tests for the concept-screening orchestrator (issue #1024).

Closed-form / licence-free. Verifies the variant grid, the four checks, the
governing-margin verdict and the tidy row export.
"""

import math

import pytest

from digitalmodel.floating_wind.floaters import IEA_15MW_RNA, TLP, Spar
from digitalmodel.floating_wind.screening import (
    LoadCase,
    ScreeningCriteria,
    screen_concept,
)
from digitalmodel.floating_wind.tradespace import pareto_front
from digitalmodel.floating_wind.workflow import FloatingWindSizingWorkflow
from digitalmodel.orcaflex.batch_parametric import ParameterSweep


@pytest.fixture
def load_cases() -> list[LoadCase]:
    return [
        LoadCase(name="operational", hs_m=2.5, tp_s=8.0, steady_load_kN=2400.0),
        LoadCase(name="extreme", hs_m=10.0, tp_s=14.0, steady_load_kN=3000.0),
    ]


SEMI_BASE = dict(
    n_columns=3,
    column_diameter=12.5,
    column_radius=51.75,
    draft=20.0,
    pontoon_height=7.0,
    pontoon_volume=10000.0,
    steel_mass_t=4000.0,
)


def test_grid_is_full_factorial(load_cases):
    res = screen_concept(
        "semi",
        SEMI_BASE,
        sweeps=[
            ParameterSweep(name="column_diameter", values=[11.0, 12.5, 14.0]),
            ParameterSweep(name="column_radius", values=[45.0, 51.75]),
        ],
        topside=IEA_15MW_RNA,
        load_cases=load_cases,
    )
    assert res.n_variants == 6  # 3 x 2 full factorial
    assert res.archetype.value == "semi"
    assert res.load_cases == ["operational", "extreme"]


def test_a_well_proportioned_semi_passes(load_cases):
    res = screen_concept(
        "semi",
        SEMI_BASE,
        sweeps=[ParameterSweep(name="column_diameter", values=[12.5])],
        topside=IEA_15MW_RNA,
        load_cases=load_cases,
    )
    v = res.variants[0]
    assert v.feasible
    assert v.passed
    assert res.n_passed == 1
    # Every check present and passing; stability + modal are per-variant,
    # motion is per-load-case.
    names = {c.name for c in v.checks}
    assert {"stability", "modal", "motion"} <= names


def test_barge_is_flagged_for_wave_band_resonance(load_cases):
    # A barge's natural periods land inside the energetic wave band.
    res = screen_concept(
        "barge",
        dict(length=60.0, beam=60.0, draft=12.0, steel_mass_t=5000.0),
        sweeps=[ParameterSweep(name="draft", values=[10.0, 12.0])],
        topside=IEA_15MW_RNA,
        load_cases=load_cases,
    )
    assert res.n_passed == 0
    for v in res.variants:
        assert not v.passed
        assert v.governing_check in {"modal", "motion"}


def test_governing_check_has_smallest_margin(load_cases):
    res = screen_concept(
        "semi",
        SEMI_BASE,
        sweeps=[ParameterSweep(name="column_diameter", values=[12.5])],
        topside=IEA_15MW_RNA,
        load_cases=load_cases,
    )
    v = res.variants[0]
    smallest = min(v.checks, key=lambda c: c.margin)
    assert v.governing_check == smallest.name
    assert v.governing_margin == pytest.approx(smallest.margin)


def test_mooring_check_only_when_criteria_given(load_cases):
    without = screen_concept(
        "semi",
        SEMI_BASE,
        sweeps=[ParameterSweep(name="column_diameter", values=[12.5])],
        topside=IEA_15MW_RNA,
        load_cases=load_cases,
    )
    assert "mooring" not in {c.name for c in without.variants[0].checks}

    with_moor = screen_concept(
        "semi",
        SEMI_BASE,
        sweeps=[ParameterSweep(name="column_diameter", values=[12.5])],
        topside=IEA_15MW_RNA,
        load_cases=load_cases,
        criteria=ScreeningCriteria(
            mooring_stiffness_kN_per_m=400.0, max_offset_m=30.0
        ),
    )
    moor = [c for c in with_moor.variants[0].checks if c.name == "mooring"]
    assert len(moor) == 1
    # Offset = governing (largest) steady load / stiffness = 3000 / 400 = 7.5 m.
    assert moor[0].value == pytest.approx(3000.0 / 400.0)


def test_infeasible_variant_does_not_pass(load_cases):
    res = screen_concept(
        "barge",
        dict(length=20.0, beam=20.0, draft=4.0, steel_mass_t=3000.0),
        sweeps=[ParameterSweep(name="draft", values=[4.0])],
        topside=IEA_15MW_RNA,
        load_cases=load_cases,
    )
    v = res.variants[0]
    assert not v.feasible
    assert not v.passed


def test_to_rows_is_tidy_long_form(load_cases):
    res = screen_concept(
        "semi",
        SEMI_BASE,
        sweeps=[ParameterSweep(name="column_diameter", values=[11.0, 12.5])],
        topside=IEA_15MW_RNA,
        load_cases=load_cases,
    )
    rows = res.to_rows()
    # One row per variant x check.
    assert len(rows) == sum(len(v.checks) for v in res.variants)
    row = rows[0]
    assert {"case_id", "archetype", "check", "value", "passed", "margin"} <= set(row)
    assert "param_column_diameter" in row


LOAD = dict(name="sea", hs_m=3, tp_s=10)
SPAR = dict(diameter=15, draft=120, steel_mass_t=3000)
TENDONS = dict(n_columns=4, column_diameter=12, column_radius=35, draft=20,
               pontoon_height=5, pontoon_volume=4000, steel_mass_t=4000,
               n_tendons=4, tendon_length_m=200, tendon_EA_N=2e9)


def variant(arch, params, **criteria):
    return screen_concept(arch, params, [], IEA_15MW_RNA, [LoadCase(**LOAD)],
                          ScreeningCriteria(**criteria)).variants[0]


def test_longitudinal_pitch_enters_wave_band():
    barge = variant("barge", dict(length=90, beam=40, draft=3, steel_mass_t=5000, block_coeff=1))
    p = barge.properties
    # Rectangular waterplane, longitudinal BM = L²/(12T). Roll GM stays transverse.
    assert p.GM_m == pytest.approx(1.5 + 40**2 / 36 - p.KG_m)
    assert p.pitch_radius_gyration_m == pytest.approx(53.166, abs=0.001)
    assert p.pitch_natural_period_s == pytest.approx(
        2 * math.pi * math.sqrt(1.3 * 53.166**2 / (9.80665 * 201.960)), abs=0.001)
    assert not barge.passed


def test_tendon_force_is_not_moving_mass():
    p = variant("tlp", TENDONS).properties
    assert p.ballast_mass_t == 0
    assert p.total_mass_t == 6280
    assert p.tendon_pretension_kN == pytest.approx((11055.486 - 6280) * 9.80665)
    assert p.KG_m == pytest.approx((4000 * 9 + 2280 * 132.60855) / 6280)
    assert p.GM_m == pytest.approx(-19.018, abs=0.001)


def test_tendon_pitch_includes_parallel_axis_term():
    case = variant("tlp", TENDONS)
    inertia = 6280 * 31.5**2 + 4000 * 2280 / 6280 * (132.60855 - 9)**2
    assert case.properties.pitch_natural_period_s == pytest.approx(
        2 * math.pi * math.sqrt(1300 * inertia / 24.5e9))
    assert not next(c for c in case.checks if c.name == "modal").passed


@pytest.mark.parametrize("diameter", [14, 16, 18])
def test_taut_tlp_passes_with_negative_hydrostatic_gm(diameter):
    params = dict(TENDONS, column_diameter=diameter, column_radius=40, draft=30,
                  pontoon_height=6, pontoon_volume=6000, steel_mass_t=5000,
                  tendon_length_m=175, tendon_EA_N=2e10)
    case = variant("tlp", params)
    stability = next(c for c in case.checks if c.name == "stability")
    # Hand moments about the keel. Four circular waterplanes, two tendons
    # at the full pitch lever, steel at 0.45 draft and IEA 15 MW topside.
    area = math.pi * diameter**2
    buoyancy = 1025 * (6000 * 3 + area * 24 * 18 + area * (40**2 / 2 + diameter**2 / 16))
    weight = 1000 * (5000 * 13.5 + 1017 * 180 + 1263 * 112.5)
    stiffness = 2 * 2e10 / 175 * 40**2 + 9.80665 * (buoyancy - weight)
    assert case.properties.GM_m < 0
    assert stability.value == pytest.approx(stiffness)
    assert stability.limit == 0
    assert stability.margin == pytest.approx(stiffness)
    assert case.passed


def test_weak_tendons_cannot_restore_pitch_even_with_relaxed_gm():
    # Report H12 with EA reduced to 50 MN. The keel moment deficit is
    # 795.771 MN m/rad, greater than the tendon contribution.
    params = dict(TENDONS, column_diameter=10, column_radius=30, draft=25,
                  pontoon_height=6, pontoon_volume=8000, steel_mass_t=3000,
                  tendon_length_m=175, tendon_EA_N=5e7)
    case = variant("tlp", params, gm_min_m=-100)
    stability = next(c for c in case.checks if c.name == "stability")
    assert case.properties.tendon_pretension_kN > 0
    assert stability.margin == pytest.approx(2 * 5e7 / 175 * 30**2 - 795.771e6)
    assert not stability.passed
    assert not case.passed


def test_tlp_stability_requires_positive_pretension():
    case = variant("tlp", dict(TENDONS, steel_mass_t=9000), gm_min_m=-100)
    assert case.properties.tendon_pretension_kN == 0
    assert not next(c for c in case.checks if c.name == "stability").passed


def test_tlp_columns_must_fit_on_ring():
    with pytest.raises(ValueError, match="overlap"):
        TLP(**dict(TENDONS, column_radius=6))


def test_unstable_spar_cannot_pass_relaxed_threshold():
    case = variant("spar", dict(diameter=13.6, draft=100, steel_mass_t=4000), gm_min_m=-1)
    assert case.properties.GM_m == pytest.approx(-0.106184, abs=1e-6)
    assert not case.passed


def test_bad_load_key():
    with pytest.raises(ValueError, match="steady_load_kn"):
        LoadCase(**LOAD, steady_load_kn=3000)


def test_unknown_sweep():
    with pytest.raises(ValueError, match="diameter_m"):
        screen_concept("spar", SPAR, [ParameterSweep(name="diameter_m", values=[13])],
                       IEA_15MW_RNA, [LoadCase(**LOAD)])


def test_deepest_mode_governs():
    case = variant("barge", dict(length=70, beam=70, draft=6, steel_mass_t=4500))
    modal = next(c for c in case.checks if c.name == "modal")
    assert modal.margin == pytest.approx(10.7620 - 16, abs=1e-4)


@pytest.mark.parametrize("period", [0, math.inf])
def test_changed_wave_period(period):
    load = LoadCase(**LOAD)
    with pytest.raises(ValueError, match="tp_s"):
        screen_concept("spar", SPAR, [], IEA_15MW_RNA, [load.model_copy(update={"tp_s": period})])
    with pytest.raises(ValueError, match="tp_s"):
        load.tp_s = period


@pytest.mark.parametrize("load,sweep", [
    (dict(LOAD, steady_load_kn=1500), dict(name="draft", values=[120])),
    (LOAD, dict(name="draft", values=[120], unit="ft")),
    (LOAD, dict(name="draft_m", values=[40])),
    (LOAD, dict(name="steel_mass_t", values=[True])),
])
def test_router_does_not_silently_change_case(load, sweep):
    spec = dict(topside=IEA_15MW_RNA.model_dump(), load_cases=[load],
                concepts=[dict(archetype="spar", base_params=SPAR, sweeps=[sweep])])
    with pytest.raises(ValueError):
        FloatingWindSizingWorkflow().router({"floating_wind_sizing": spec})


@pytest.mark.parametrize("small", ["90", 90])
def test_draft_is_ranked_numerically(small):
    cases = [variant("spar", dict(SPAR, draft=d)) for d in (small, "120")]
    assert pareto_front(cases, [("param_draft", "min")])[0]["param_draft"] == 90


def test_unknown_gm_cannot_dominate():
    cases = [variant("spar", dict(SPAR, steel_mass_t=m)) for m in (2500, 3000, 3500)]
    cases[0].properties.GM_m = math.nan
    with pytest.raises(ValueError, match="GM_m"):
        pareto_front(cases, [("steel_mass_t", "min"), ("GM_m", "max")])


def test_gm_default_is_marked_assumed_without_unconfirmed_clauses():
    from digitalmodel.floating_wind import screening

    texts = [screening.__doc__, screening.ScreeningCriteria.model_fields["gm_min_m"].description]
    p = Spar(diameter=20.0, draft=120.0, steel_mass_t=6000.0).properties(IEA_15MW_RNA)
    texts.append(screening._stability_check(p, screening.ScreeningCriteria()).basis)
    for text in texts:
        assert "0030" not in text and "C301" not in text
    assert "assumed" in texts[1] and "assumed" in texts[2]
