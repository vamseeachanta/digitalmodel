"""FATG occurrence fractions follow the #4420 exposure rules (#4349 leftover).

Each fraction is finite and in [0, 1]. An omitted fraction means a full year and
is allowed only for a single sea state. The binary floating-point sum has a
one-sided inclusive cap of 1.001. Only the tolerance
magnitude is shared with the structural scatter path. The literal damages
are independently derived below from the synthetic deck.
"""

import math

import pytest

from digitalmodel.fatg_spectral_fatigue.workflow import router
from digitalmodel.fatigue.fatg import FatgSeaState, fatg_annual_damage
from tests.fatigue.test_fatg_workflow import OMEGA, RAO

ONE_STATE_FULL_YEAR = 1.134663164171911     # hs 3, tz 5, occurrence 1.0
FIRST_TWO_STATES = 4.2264729455591485      # (3, 5, 0.55) + (8, 7, 0.35)
STATES = [(3.0, 5.0), (8.0, 7.0), (15.0, 9.5)]


def kernel(fractions):
    states = [FatgSeaState(hs=hs, tz=tz, occurrence=f) for (hs, tz), f in zip(STATES, fractions)]
    return fatg_annual_damage(OMEGA, RAO, states, sn_curve="F", member_type="general")


OMITTED = object()


def run(tmp_path, fractions):
    sea_states = []
    for (hs, tz), f in zip(STATES, fractions):
        state = {"hs": hs, "tz": tz}
        if f is not OMITTED:
            state["occurrence_fraction"] = f
        sea_states.append(state)
    cfg = {
        "basename": "fatg_spectral_fatigue",
        "_config_dir_path": str(tmp_path),
        "fatg_spectral_fatigue": {
            "design_life_years": 20.0, "dff": 1.0, "sn_curve": "F", "member_type": "general",
            "rao": {"omega_rad_per_s": OMEGA, "stress_per_wave_height": RAO},
            "sea_states": sea_states, "output_dir": str(tmp_path / "results"),
        },
    }
    return router(cfg)["fatg_spectral_fatigue"]


INVALID = [
    (math.nan,), (math.inf,), (-0.1,), (1.2,),
    (0.55, 0.35, 0.111),          # total 1.011 > 1.001
    (0.0, 0.0),                   # no exposure
    (0.55, math.nan, 0.10),
]


@pytest.mark.parametrize("fractions", INVALID)
def test_kernel_rejects_invalid_fractions(fractions):
    with pytest.raises(ValueError, match="occurrence"):
        kernel(fractions)


@pytest.mark.parametrize("fractions", INVALID + [(0.55, OMITTED), (OMITTED, OMITTED), (None,)])
def test_router_rejects_invalid_fractions(tmp_path, fractions):
    with pytest.raises(ValueError, match="occurrence_fraction"):
        run(tmp_path, fractions)


def test_single_omitted_fraction_is_a_full_year(tmp_path):
    result = run(tmp_path, [OMITTED])
    assert result["annual_damage"] == pytest.approx(ONE_STATE_FULL_YEAR, rel=1e-12)
    assert result["sea_states"][0]["occurrence_fraction"] == 1.0


def test_zero_fraction_state_contributes_nothing(tmp_path):
    assert kernel([0.55, 0.35, 0.0]).annual_damage == pytest.approx(FIRST_TWO_STATES, rel=1e-12)
    assert run(tmp_path, [0.55, 0.35, 0.0])["annual_damage"] == pytest.approx(
        FIRST_TWO_STATES, rel=1e-12)


@pytest.mark.parametrize("fractions", [(0.55, 0.35, 0.1009), (0.5, 0.5), (0.25,)])
def test_totals_up_to_one_within_tolerance_are_accepted(tmp_path, fractions):
    # 1.0009 sits inside the +/-0.001 scatter tolerance; a partial year is allowed.
    assert kernel(fractions).annual_damage > 0
    assert run(tmp_path, fractions)["annual_damage"] > 0


def reference_uniform_damage(states):
    """Independent integral and 3-block/3-heading Miner sum for the fixtures.

    The synthetic RAO grid is integrated directly with the spectral ordinate
    1400 exp(-700 / (Tz**4 w**4)) / (Tz**4 w**5). The significant range is
    Hs sqrt(2 integral). Uniform mode assigns 31536000 f / (3 Tz) cycles
    to each block and heading. S-N intercept 18.2845, slope 3 and direction
    factors 1, cos(pi/4), cos(7pi/16) complete the explicit Miner sum.
    No production calculation helper or constant is used.
    """
    damage = 0.0
    for hs, tz, fraction in states:
        ordinates = [r*r * 1400 * math.exp(-700 / (tz**4 * w**4))
                     / (tz**4 * w**5) for w, r in zip(OMEGA, RAO)]
        integral = math.fsum((b-a) * (x+y) / 2 for a, b, x, y in
                             zip(OMEGA, OMEGA[1:], ordinates, ordinates[1:]))
        stress_range = hs * math.sqrt(2 * integral)
        damage += math.fsum(
            (31536000 * fraction / (3 * tz))
            * (stress_range * block * heading)**3 / 10**18.2845
            for block in (1.271, 0.59, 0.28)
            for heading in (1, math.cos(math.pi/4), math.cos(7*math.pi/16)))
    return damage


@pytest.mark.parametrize("states, expected", [
    ([(3, 5, 1)], ONE_STATE_FULL_YEAR),
    ([(3, 5, 0.55), (8, 7, 0.35)], FIRST_TWO_STATES),
])
def test_literal_damages_match_independent_derivation(states, expected):
    assert reference_uniform_damage(states) == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("value", [True, False, "1", "bad"])
def test_kernel_occurrence_type_rules(value):
    with pytest.raises(ValueError, match="occurrence"):
        kernel([value])


@pytest.mark.parametrize("value", [True, False, "bad"])
def test_router_rejects_invalid_occurrence_types(tmp_path, value):
    with pytest.raises(ValueError, match="occurrence_fraction"):
        run(tmp_path, [value])


def test_router_accepts_numeric_occurrence_strings(tmp_path):
    assert run(tmp_path, ["1"])["annual_damage"] == pytest.approx(ONE_STATE_FULL_YEAR, rel=1e-12)


@pytest.mark.parametrize("fractions, accepted", [
    ((0.5005, 0.5005), True),
    ((0.55, 0.35, 0.101), False),
    ((0.5, math.nextafter(1.001, math.inf) - 0.5), False),
])
def test_occurrence_cap_uses_inclusive_binary_sum(tmp_path, fractions, accepted):
    # Decimal component totals can round above 1.001; the binary cap is strict.
    if accepted:
        assert kernel(fractions).annual_damage > 0
        assert run(tmp_path, fractions)["annual_damage"] > 0
    else:
        with pytest.raises(ValueError, match="occurrence"):
            kernel(fractions)
        with pytest.raises(ValueError, match="occurrence_fraction"):
            run(tmp_path, fractions)


@pytest.mark.parametrize("fractions", [(0.25,), (0.5, 0.5)])
def test_router_reports_exposure_total_in_summary_csv(tmp_path, fractions):
    import csv

    result = run(tmp_path, fractions)
    assert result["exposure_total"] == math.fsum(fractions)
    with open(result["summary_csv"], newline="") as stream:
        row = next(csv.DictReader(stream))
    assert float(row["exposure_total"]) == math.fsum(fractions)
    assert float(row["annual_damage"]) == result["annual_damage"]
