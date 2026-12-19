"""BS 7910 laws and multiaxial criteria against FATLAS (#4922).

Pins the committed statistics, checks the BS 7910 laws against published and
hand-worked values, and recomputes everything from FATLAS (network opt-in).
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import pandas as pd
import pytest

from digitalmodel.fatigue import fatlas_growth_multiaxial as gm
from digitalmodel.fatigue.crack_growth import (
    BS7910_LAWS,
    N_MM15_PER_MPA_SQRT_M,
    paris_law_life,
    stress_intensity_factor,
)
from digitalmodel.fatigue.multiaxial_fatigue import (
    StressState,
    findley_critical_plane,
    shear_stress_correction,
    von_mises_equivalent,
)

OUT = Path(__file__).resolve().parents[2] / "docs" / "benchmarks" / "fatlas"
RESULTS = json.loads(
    (OUT / "fatlas_growth_multiaxial.json").read_text(encoding="utf-8")
)
GROWTH = {row["key"]: row for row in RESULTS["crack_growth"]}
MULTI = {row["key"]: row for row in RESULTS["multiaxial"]}

# key: (points, series, median rate ratio, highest series rate ratio)
GROWTH_PINS = {
    "low_alloy_air_air_simplified_upper": (300, 5, 0.427, 0.592),
    "austenitic_air_air_simplified_upper": (1111, 40, 0.277, 1.637),
    "precipitation_hardening_air_air_simplified_upper": (558, 14, 1.024, 4.502),
    "ultra_high_strength_air_air_simplified_upper": (1086, 30, 0.521, 1.455),
    "low_alloy_air_air_two_stage_upper": (300, 5, 0.734, 1.003),
    "austenitic_air_air_two_stage_upper": (1111, 40, 0.47, 2.594),
    "precipitation_hardening_air_air_two_stage_upper": (558, 14, 1.699, 7.303),
    "ultra_high_strength_air_air_two_stage_upper": (1086, 30, 0.895, 2.42),
    "precipitation_hardening_air_air_two_stage_mean_high_r": (178, 4, 1.786, 4.208),
    "ultra_high_strength_air_air_two_stage_mean_high_r": (110, 3, 2.591, 9.894),
    "low_alloy_seawater_air_simplified_upper": (168, 8, 0.579, 1.043),
}

# key: (tests, geometric mean life factor, fraction non-conservative)
MULTI_PINS = {
    "damage_interaction_e1_frequency_shift": (45, 0.13, 1.0),
    "damage_interaction_e1_phase_90": (72, 0.204, 0.986),
    "damage_interaction_e1_phase_other": (24, 0.292, 1.0),
    "damage_interaction_e1_proportional": (79, 0.418, 0.899),
    "damage_interaction_e2_frequency_shift": (45, 0.094, 1.0),
    "damage_interaction_e2_phase_90": (72, 0.164, 1.0),
    "damage_interaction_e2_phase_other": (24, 0.209, 1.0),
    "damage_interaction_e2_proportional": (79, 0.338, 0.924),
    "findley_normalised_frequency_shift": (45, 0.463, 0.933),
    "findley_normalised_phase_90": (76, 0.809, 0.632),
    "findley_normalised_phase_other": (24, 0.979, 0.625),
    "findley_normalised_proportional": (97, 1.501, 0.361),
    "findley_raw_frequency_shift": (45, 0.141, 1.0),
    "findley_raw_phase_90": (76, 0.245, 0.882),
    "findley_raw_phase_other": (24, 0.297, 1.0),
    "findley_raw_proportional": (97, 0.455, 0.804),
    "principal_frequency_shift": (45, 0.26, 1.0),
    "principal_phase_90": (76, 0.498, 0.776),
    "principal_phase_other": (24, 0.551, 0.792),
    "principal_proportional": (97, 0.961, 0.577),
    "von_mises_frequency_shift": (45, 0.492, 0.911),
    "von_mises_phase_90": (76, 0.844, 0.632),
    "von_mises_phase_other": (24, 1.04, 0.625),
    "von_mises_proportional": (97, 1.558, 0.351),
}


def test_growth_pins():
    assert {
        k: (
            r["n_points"],
            r["n_series"],
            r["rate_ratio_median"],
            r["rate_ratio_max_series"],
        )
        for k, r in GROWTH.items()
    } == GROWTH_PINS


def test_multiaxial_pins():
    assert {
        k: (r["n_tests"], r["life_factor_geomean"], r["fraction_non_conservative"])
        for k, r in MULTI.items()
    } == MULTI_PINS


# ── BS 7910 laws ───────────────────────────────────────────────────────────
@pytest.mark.parametrize(
    "key, published",
    [
        # Johnston (TWI) Table 1 transition points, N/mm^1.5.
        ("air_two_stage_mean_high_r", 196.0),
        ("seawater_free_corrosion_mean_high_r", 1098.0),
    ],
)
def test_stage_intersection_matches_published_transition(key, published):
    assert BS7910_LAWS[key].transition_dk == pytest.approx(published, abs=0.5)


def test_seawater_to_air_ratio_matches_published():
    # Johnston (TWI): mean seawater curve 1.7 x air at 220 and 3.6 x at 900.
    air = BS7910_LAWS["air_two_stage_mean_high_r"]
    sea = BS7910_LAWS["seawater_free_corrosion_mean_high_r"]
    for dk, factor in ((220.0, 1.7), (900.0, 3.6)):
        dk_si = dk / N_MM15_PER_MPA_SQRT_M
        assert sea.rate(dk_si) / air.rate(dk_si) == pytest.approx(factor, abs=0.1)


def test_simplified_law_hand_value_and_units():
    # 20 MPa sqrt(m) = 632.46 N/mm^1.5; 5.21e-13 x 632.46^3 = 1.318e-4 mm/cycle.
    law = BS7910_LAWS["air_simplified_upper"]
    assert law.rate(20.0) == pytest.approx(1.318e-7, rel=1e-3)
    c, m = law.paris_constants()
    assert (c, m) == (pytest.approx(1.6475e-11, rel=1e-4), 3.0)
    assert c * 20.0**m == pytest.approx(law.rate(20.0))


def test_two_stage_law_is_continuous_and_has_no_single_pair():
    law = BS7910_LAWS["air_two_stage_upper"]
    dk = law.transition_dk / N_MM15_PER_MPA_SQRT_M
    assert law.rate(dk * 1.000001) == pytest.approx(law.rate(dk * 0.999999), rel=1e-4)
    with pytest.raises(ValueError):
        law.paris_constants()


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf])
def test_rate_rejects_invalid_delta_k(bad):
    with pytest.raises(ValueError):
        BS7910_LAWS["air_simplified_upper"].rate(bad)


def test_life_with_bs7910_constants_matches_closed_form():
    # m = 3: N = 2 (ai^-0.5 - ac^-0.5) / (C (Y S sqrt(pi))^3)
    c, m = BS7910_LAWS["air_simplified_upper"].paris_constants()
    s, y, ai, ac = 100.0, 1.12, 1e-3, 20e-3
    life, _ = paris_law_life(
        c, m, lambda a: stress_intensity_factor(s, a, Y=y), ai, ac
    )
    hand = 2 * (ai**-0.5 - ac**-0.5) / (c * (y * s * math.sqrt(math.pi)) ** 3)
    assert life == pytest.approx(hand, rel=1e-3)


# ── Multiaxial criteria ────────────────────────────────────────────────────
def test_normalised_findley_returns_the_uniaxial_range():
    state = StressState(sigma_x=100.0)
    raw = findley_critical_plane(state).equivalent_stress_range
    assert raw == pytest.approx(50 * (0.3 + math.sqrt(1.09)), abs=0.02)
    normalised = findley_critical_plane(state, normalise_uniaxial=True)
    assert normalised.equivalent_stress_range == pytest.approx(100.0, abs=0.02)


def test_shear_correction_equals_von_mises_for_normal_plus_shear():
    # So the benchmark lists von Mises only.
    state = StressState(sigma_x=120.0, tau_xy=80.0)
    assert (
        von_mises_equivalent(state).equivalent_stress_range
        == shear_stress_correction(120.0, 80.0)
    )


def test_interaction_life():
    assert gm.interaction_life(1e6, 1e6, 1.0) == pytest.approx(5e5)
    assert gm.interaction_life(1e6, 1e6, 2.0) == pytest.approx(1e6 / math.sqrt(2))


@pytest.mark.parametrize(
    "case, phase, freq, group",
    [
        ("proportional", 0.0, 1.0, "proportional"),
        ("non-proportional", 180.0, 1.0, "proportional"),
        ("non-proportional", 90.0, 1.0, "phase_90"),
        ("non-proportional", 45.0, 1.0, "phase_other"),
        ("non-proportional", 0.0, 2.0, "frequency_shift"),
        ("non-proportional", 90.0, None, "phase_90"),
    ],
)
def test_load_group(case, phase, freq, group):
    row = pd.Series({"load_case": case, "phase_deg": phase, "freq_ratio": freq})
    assert gm.load_group(row) == group


# ── Note ───────────────────────────────────────────────────────────────────
def test_note_tables_quote_the_json():
    rows = {}
    for line in (OUT / "README.md").read_text(encoding="utf-8").splitlines():
        cells = [c.strip() for c in line.strip().strip("|").split("|")]
        if len(cells) > 2 and cells[0].startswith("`"):
            rows[cells[0].strip("`")] = cells
    for key, res in GROWTH.items():
        assert rows[key][1:] == [
            f"{res['n_points']} / {res['n_series']} / {res['n_sources']}",
            f"{res['rate_ratio_median']:.2f}",
            f"{res['rate_ratio_max_series']:.2f}",
            f"{100 * res['fraction_points_above_law']:.0f}",
        ]
    for key, res in MULTI.items():
        assert rows[key][1:] == [
            f"{res['n_tests']} / {res['n_families']}",
            f"{res['life_factor_geomean']:.2f}",
            f"{res['sd_log_life_factor']:.2f}",
            f"{100 * res['fraction_non_conservative']:.0f}",
        ]


# ── Full recomputation from the pinned source (network opt-in) ─────────────
@pytest.mark.network
def test_recompute_from_pinned_fatlas():
    assert gm.run_benchmark(*gm.load_tables()) == RESULTS
