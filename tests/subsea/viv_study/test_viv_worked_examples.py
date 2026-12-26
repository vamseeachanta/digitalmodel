"""Worked examples for the VIV analysis study (issue 204).

Expected values are closed-form hand calculations written beside each assert.
"""

import math

import pytest

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput
from digitalmodel.subsea.viv_analysis import (
    STEEL_CARBON,
    BoundaryCondition,
    FrequencyCalculator,
    TubularMember,
    VIVScreening,
    VortexSheddingAnalyzer,
)

D = 0.2731
L = 45.0


def _assess(current, gap=0.3):
    inp = PipeSpanInput(od_m=D, wt_m=0.0127, span_length_m=L, current_velocity_ms=current, seabed_gap_m=gap)
    return inp, FreespanVIVFatigue(inp, submerged_weight_N_m=850.0).assess()


@pytest.fixture(scope="module")
def case():
    return _assess(0.5)


def test_shedding_frequency_strouhal_relation():
    # f_s = St U / D = 0.2 * 0.5 / 0.2731
    assert VortexSheddingAnalyzer().shedding_frequency(D, 0.5, 0.2) == pytest.approx(0.2 * 0.5 / D)


def test_reduced_velocity_definition():
    # Vr = U / (fn D) = 0.5 / (0.25 * 0.2731)
    vr = VIVScreening().reduced_velocity(0.5, 0.25, D)
    assert vr == pytest.approx(0.5 / (0.25 * D))
    assert vr == pytest.approx(7.3234, rel=1e-4)


def test_f105_reduced_velocity_matches_hand_value(case):
    _, r = case
    assert r.Ur_CF == pytest.approx(0.5 / (r.fn_CF_hz * D), rel=1e-9)
    assert r.Ur_CF == pytest.approx(7.5092, rel=1e-4)


def test_cf_onset_includes_safety_factor(case):
    # Vr_onset = 3.0 * seabed_proximity(=1 for e/D >= 0.8) / gamma_on_CF(1.2), F105 (2006) Table 2-2
    _, r = case
    assert r.Ur_onset_CF == pytest.approx(3.0 / 1.2, rel=1e-9)


def test_cf_amplitude_decay_branch_hand_calculation(case):
    # Ks = 0.39658; Rk = 1 - 0.15 Ks; A1 = 0.9 Rk; A2 = 0.3 Rk
    # Vr_peak = V_R,1 = 7 - (7 - onset)/1.15 (1.3 - 0.9), F105 (2006) Sec. 4.4.4 (#5794);
    # linear A1 -> A2 over [Vr_peak, 16]
    _, r = case
    rk = 1 - 0.15 * r.Ks
    a1, a2 = 0.9 * rk, 0.3 * rk
    vp = 7.0 - (7.0 - 3.0 / 1.2) / 1.15 * (1.3 - 0.9)
    expected = a1 + (a2 - a1) * (r.Ur_CF - vp) / (16.0 - vp)
    assert r.cf_A_over_D == pytest.approx(expected, rel=1e-9)
    assert r.cf_A_over_D == pytest.approx(0.73566, rel=1e-4)


def test_in_line_response_zero_above_end_of_range(case):
    # Ks < 1: Vr_end = 4.5 - 0.8 Ks = 4.18; Ur_IL = 7.51 is beyond it
    _, r = case
    assert 4.5 - 0.8 * r.Ks < r.Ur_IL
    assert r.il_A_over_D == 0.0


def test_stress_from_amplitude_pinned_pinned_closed_form(case):
    # S = 2 C4 D (D - t) E / L^2 x A/D, C4 = 4.93 (pinned-pinned),
    # F105 (2006) Sec. 6.7 Eq. 6.9, Table 6-1 (#5795)
    inp, r = case
    expected = 2 * 4.93 * D * (D - inp.wt_m) * inp.e_modulus_pa / L**2 * r.cf_A_over_D / 1e6
    assert r.cf_stress_mpa == pytest.approx(expected, rel=1e-9)


def test_fatigue_life_is_reciprocal_of_damage(case):
    _, r = case
    assert r.fatigue_life_years == pytest.approx(1.0 / r.damage_per_year, rel=1e-9)
    # Regression pin for this repository's F-class S-N implementation
    assert r.damage_per_year == pytest.approx(2.5438, rel=1e-3)


def test_allowable_length_quoted_in_the_method_document(case):
    # In-line screen, F105 (2006) Sec. 2.3.3; 45 / 14.977 = 3.00
    _, r = case
    assert r.allowable_span_m == pytest.approx(14.977, abs=5e-4)
    assert "Sec. 2.3.3" in r.allowable_span_criterion


def test_no_response_below_onset():
    # U = 0.05 m/s gives Vr_CF = 0.75, below onset 2.50 and below IL onset 0.91
    _, r = _assess(0.05)
    assert r.cf_A_over_D == 0.0
    assert r.cf_stress_mpa == 0.0


def test_cf_amplitude_peaks_then_falls_with_current():
    amps = [_assess(u)[1].cf_A_over_D for u in (0.2, 0.35, 0.5, 0.8)]
    assert amps[1] == max(amps)
    assert amps[1] > amps[2] > amps[3]


def test_pinned_pinned_riser_frequency_is_beam_theory():
    # Pinned-pinned beam modes scale with n^2
    member = TubularMember(
        name="beam", length=30.0, outer_diameter=0.4, wall_thickness=0.02, material=STEEL_CARBON,
        boundary_condition=BoundaryCondition.PINNED_PINNED,
    )
    res = FrequencyCalculator().calculate_natural_frequency(member, mode=1)
    assert res.frequency > 0.0
    res2 = FrequencyCalculator().calculate_natural_frequency(member, mode=2)
    assert res2.frequency / res.frequency == pytest.approx(4.0, rel=1e-6)


_REPO = __import__("pathlib").Path(__file__).resolve().parents[3]
_GUIDE = _REPO / "docs" / "domains" / "viv" / "viv-analysis-method-selection.md"
_CSV = _REPO / "docs" / "domains" / "viv" / "viv_worked_example.csv"


def test_published_sweep_csv_matches_solver():
    # The CSV beside the guide must be the current output of
    # examples/viv/viv_worked_example.py (regenerate it with the PNG).
    import csv
    import importlib.util

    spec = importlib.util.spec_from_file_location("viv_worked_example", _REPO / "examples" / "viv" / "viv_worked_example.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    rows = mod.sweep([0.05 * k for k in range(1, 31)])
    with open(_CSV, encoding="utf-8") as fh:
        published = [[float(x) for x in row] for row in list(csv.reader(fh))[1:]]
    assert len(published) == len(rows)
    for got, pub in zip(rows, published):
        assert list(got) == pytest.approx(pub, rel=1e-9, abs=1e-15)


def test_guide_table_3_quotes_current_solver_values(case):
    # Table 3 and the life sentence quote the 0.5 m/s case at three/four decimals
    _, r = case
    text = _GUIDE.read_text(encoding="utf-8")
    assert f"| {r.cf_A_over_D:.3f} |" in text
    assert f"| {r.cf_stress_mpa:.3f} MPa |" in text
    assert f"fatigue life is {r.fatigue_life_years:.3f} years" in text
