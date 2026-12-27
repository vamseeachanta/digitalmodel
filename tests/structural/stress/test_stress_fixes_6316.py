"""Issue #6316: structural/stress maximum tension, 0.2 % offset, strain history.

Comparators are hand calculations from general methods; no standard value is
involved.

1. Pipe wall under tension T and moment M, no pressure: the axial stress at
   the two outer fibres is T/A +/- M*ro/I. The upper force bound is
   A*(sigma_allow - |M|*ro/I). Pipe OD 0.24765 m,
   WT 0.034925 m: A = pi/4*(OD^2 - ID^2) = 0.0233402 m^2,
   I = pi/64*(OD^4 - ID^4) = 1.35582e-4 m^4; sigma_allow = 0.666*552 MPa.
2. Bilinear curve E 200 GPa, f_y 400 MPa, hardening 2 GPa. The 0.2 % offset
   line sigma = E*(eps - 0.002) meets 400 + 2000*(eps - 0.002) MPa at
   eps - 0.002 = 400/198000, so the proof stress is 400 + 2000*400/198000
   = 404.040 MPa.
3. Strain-driven uniaxial loading to 0.005 with E 200 GPa, yield 250 MPa,
   linear hardening H 2 GPa: total strain stays 0.005; plastic strain
   (0.005 - 250/200000)/(1 + 2/200) = 0.0037129; stress 250 + 2000*0.0037129
   = 257.426 MPa.
"""

import math
import runpy
import shutil
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.structural.stress.nonlinear import solve_nonlinear_stress
from digitalmodel.structural.stress.nonlinear import (
    LinearHardening,
    NonlinearStressAnalyzer,
    VonMisesYield,
)
from digitalmodel.structural.stress.stress_strain import (
    StressStrainAnalyzer,
    StressStrainCurve,
)
from digitalmodel.structural.stress.vm_stress import (
    LoadingCondition,
    MaterialProperties,
    PipeGeometry,
    PipeStressAnalyzer,
)

OD, WT = 0.24765, 0.034925
ID = OD - 2 * WT
AREA = math.pi / 4 * (OD**2 - ID**2)
INERTIA = math.pi / 64 * (OD**4 - ID**4)
SIGMA_ALLOW = 0.666 * 552e6


@pytest.fixture
def analyzer():
    material = MaterialProperties(
        yield_strength=5.52e8, ultimate_strength=6.20e8,
        elastic_modulus=2.1e11, poisson_ratio=0.3,
    )
    return PipeStressAnalyzer(PipeGeometry(OD, WT), material)


def test_hand_section_properties():
    assert AREA == pytest.approx(0.023340, rel=1e-4)
    assert INERTIA == pytest.approx(1.35582e-4, rel=1e-5)


@pytest.mark.parametrize(
    ("moment", "tension_hand"),
    [(0.0, 8.58061e6), (1.0e5, 6.44899e6), (4.6e5, -1.22485e6)],
)
def test_maximum_tension_uses_full_bending_stress(analyzer, moment, tension_hand):
    t_pos, t_neg = analyzer.calculate_maximum_tension(moment)
    sigma_b = moment * (OD / 2) / INERTIA
    assert AREA * (SIGMA_ALLOW - sigma_b) == pytest.approx(tension_hand, rel=1e-5)
    assert t_pos == pytest.approx(tension_hand, rel=1e-5)
    assert t_pos == pytest.approx(AREA * (SIGMA_ALLOW - sigma_b), rel=1e-9)
    # compression limit: the fibre where bending adds compression reaches
    # -sigma_allow first, so T = -A*(sigma_allow - sigma_b) (round 3)
    assert t_neg == pytest.approx(-AREA * (SIGMA_ALLOW - sigma_b), rel=1e-9)


def _fibre_utilizations(analyzer, force, moment):
    # fibre=1 evaluates one signed fibre per call (the default reports the
    # governing fibre, #8564); reversing the moment gives the other fibre.
    return [
        analyzer.calculate_combined_stress(
            LoadingCondition(axial_force=force, bending_moment=m), fibre=1
        )["von_mises"] / SIGMA_ALLOW
        for m in (moment, -moment)
    ]


@pytest.mark.parametrize("moment", [0.0, 1.0e5, -1.0e5, 3.6e5])
def test_maximum_tension_round_trip_reaches_allowable(analyzer, moment):
    upper, lower = analyzer.calculate_maximum_tension(moment)
    assert lower <= upper
    for force in (lower, upper):
        assert max(_fibre_utilizations(analyzer, force, moment)) == pytest.approx(1.0, rel=1e-9)


@pytest.mark.parametrize(("factor", "hand_limit"), [(1.0, 402539.21), (0.8, 322031.37)])
def test_pure_bending_separates_feasible_and_empty_intervals(analyzer, factor, hand_limit):
    analyzer.set_design_factors(design_case_factor=factor)
    limit = (0.666 * factor * 552e6) * (INERTIA / (OD / 2))
    assert limit == pytest.approx(hand_limit, abs=0.005)
    for sign in (1, -1):
        assert analyzer.calculate_maximum_tension(sign * limit) == (0.0, 0.0)
        upper, lower = analyzer.calculate_maximum_tension(sign * math.nextafter(limit, math.inf))
        assert upper < 0 < lower


@pytest.mark.parametrize("moment", [math.nan, math.inf, -math.inf, True, np.bool_(False),
                                    "100000", 1j, np.complex128(100000 + 2j)])
def test_refuse_invalid_moment_before_conversion(analyzer, moment):
    with pytest.raises(ValueError, match="bending_moment"):
        analyzer.calculate_maximum_tension(moment)
    with pytest.raises(ValueError, match="moment"):
        analyzer.generate_interaction_envelope([0, 460000, moment])


@pytest.mark.parametrize("factor", [1.0, 0.5])
def test_envelope_ends_at_pure_bending(analyzer, factor):
    analyzer.set_design_factors(design_case_factor=factor)
    limit_knm = factor * SIGMA_ALLOW * INERTIA / (OD / 2) / 1000
    env = analyzer.generate_interaction_envelope([0, 100000, -420000, 460000])
    for side in ("positive_envelope", "negative_envelope"):
        assert env[side]["moments"] == pytest.approx([0, 100, limit_knm])
        assert env[side]["tensions"][-1] == 0.0
    assert min(env["moments"]) == pytest.approx(-limit_knm)
    assert max(env["moments"]) == pytest.approx(limit_knm)
    for moment, force in zip(env["moments"], env["tensions"], strict=True):
        assert _worst_fibre_ratio(force * 1000, moment * 1000) == pytest.approx(factor)


@pytest.mark.parametrize(("script", "entry", "overloads"), [
    ("simple_demo.py", "main", 1),
    ("stress_analysis_demo.py", "demonstrate_vm_stress_analysis", 1),
    ("vm_stress_example.py", "main", 2),
])
def test_demos_flag_infeasible_moments(script, entry, overloads, tmp_path, monkeypatch, capsys):
    import matplotlib.pyplot as plt

    # Keep example plot output and the simple demo's path changes local.
    source = Path(__file__).resolve().parents[3] / "examples/domains/stress/stress_examples"
    target = tmp_path / "domains/stress/stress_examples"
    target.mkdir(parents=True)
    shutil.copy(source / script, target)
    monkeypatch.syspath_prepend(str(tmp_path))
    monkeypatch.setattr(plt, "show", lambda: None)
    before = set(plt.get_fignums())
    try:
        runpy.run_path(str(target / script))[entry]()
        assert capsys.readouterr().out.count("No admissible axial force") == overloads
    finally:
        for number in set(plt.get_fignums()) - before:
            plt.close(number)


def _bilinear_curve():
    e, fy, h = 200e9, 400e6, 2e9
    strains = np.linspace(0.0, 0.02, 2001)
    stresses = np.where(strains <= fy / e, e * strains, fy + h * (strains - fy / e))
    return StressStrainCurve(list(strains), list(stresses))


def test_offset_yield_on_bilinear_curve():
    props = StressStrainAnalyzer().calculate_engineering_properties(_bilinear_curve())
    assert props["yield_strength_02"] / 1e6 == pytest.approx(404.040, abs=1e-3)


def test_ramberg_osgood_start_uses_offset_yield():
    fitted = StressStrainAnalyzer().fit_ramberg_osgood(_bilinear_curve())
    assert fitted["yield_strength"] / 1e6 == pytest.approx(404.040, abs=1e-3)


def test_strain_driven_solution_does_not_exceed_applied_strain():
    result = solve_nonlinear_stress(0.005, 200e9, 250e6, hardening_modulus=2e9)
    assert result["final_strain"] == pytest.approx(0.005, rel=1e-12)
    assert result["plastic_strain"] == pytest.approx(0.00375 / 1.01, rel=1e-6)
    assert result["final_stress"] / 1e6 == pytest.approx(257.426, abs=1e-3)


def test_failure_strain_above_applied_strain_is_not_reached():
    analyzer = NonlinearStressAnalyzer(
        elastic_modulus=200e9, poisson_ratio=0.3,
        yield_criterion=VonMisesYield(250e6),
        hardening_model=LinearHardening(2e9),
    )
    solution = analyzer.solve_incremental_plasticity(
        np.array([0.005, 0, 0, 0, 0, 0]), 10
    )
    assert max(s[0] for s in solution.strain_history) == pytest.approx(0.005)
    assert analyzer.predict_failure(solution, 0.006) is None
    assert analyzer.predict_failure(solution, 0.005) == 9


# Round 2 (the second reader): negative moment, absent offset crossing and
# strain-history rounding.


@pytest.mark.parametrize("moment", [1.0e5, 4.6e5, np.int32(100000)])
def test_maximum_tension_is_symmetric_in_moment(analyzer, moment):
    # The most stressed fibre for -M is at -ro, with the same |sigma_b|,
    # so the roots are A*(sigma_allow - |M|*ro/I) and -A*(sigma_allow - |M|*ro/I).
    assert analyzer.calculate_maximum_tension(-moment) == pytest.approx(
        analyzer.calculate_maximum_tension(moment), rel=1e-12
    )


def test_maximum_tension_negative_moment_hand_value(analyzer):
    t_pos, t_neg = analyzer.calculate_maximum_tension(-1.0e5)
    assert t_pos == pytest.approx(6.44899e6, rel=1e-5)
    # fibre at -ro: T/A + |M|*ro/I reaches the allowable, not 1.497x it
    assert (t_pos / AREA + 1.0e5 * (OD / 2) / INERTIA) / SIGMA_ALLOW == (
        pytest.approx(1.0, rel=1e-9)
    )


def _short_bilinear_curve(end_strain):
    e, fy, h = 200e9, 400e6, 2e9
    strains = np.linspace(0.0, end_strain, 31)
    stresses = np.where(strains <= fy / e, e * strains, fy + h * (strains - fy / e))
    return StressStrainCurve(list(strains), list(stresses))


@pytest.mark.parametrize("end_strain", [0.002, 0.003])
def test_offset_yield_absent_when_curve_stops_before_offset_line(end_strain):
    # The offset line meets this material at strain 0.00402 (> 0.003).
    props = StressStrainAnalyzer().calculate_engineering_properties(
        _short_bilinear_curve(end_strain)
    )
    assert props["yield_strength_02"] is None


def test_offset_yield_absent_on_elastic_only_curve():
    strains = np.linspace(0.0, 0.003, 31)
    curve = StressStrainCurve(list(strains), list(200e9 * strains))
    props = StressStrainAnalyzer().calculate_engineering_properties(curve)
    assert props["yield_strength_02"] is None


def test_ramberg_osgood_start_without_offset_crossing_is_flagged():
    fitted = StressStrainAnalyzer().fit_ramberg_osgood(_short_bilinear_curve(0.003))
    assert fitted["yield_strength_source"] == "max_sampled_stress"
    assert fitted["yield_strength"] / 1e6 == pytest.approx(402.0, abs=1e-6)
    full = StressStrainAnalyzer().fit_ramberg_osgood(_bilinear_curve())
    assert full["yield_strength_source"] == "offset_0.2pct"


@pytest.mark.parametrize("increments", [3, 7, 10, 13])
@pytest.mark.parametrize("applied", [0.0019, 0.0007, 0.0123, 0.0399])
def test_last_history_strain_equals_applied_strain(applied, increments):
    analyzer = NonlinearStressAnalyzer(
        elastic_modulus=200e9, poisson_ratio=0.3,
        yield_criterion=VonMisesYield(250e6),
        hardening_model=LinearHardening(2e9),
    )
    solution = analyzer.solve_incremental_plasticity(
        np.array([applied, 0, 0, 0, 0, 0]), increments
    )
    assert solution.strain_history[-1][0] == solution.final_strain[0] == applied
    assert analyzer.predict_failure(solution, applied) == increments - 1


def test_failure_sweep_never_misses_limit_equal_to_applied_strain():
    analyzer = NonlinearStressAnalyzer(
        elastic_modulus=200e9, poisson_ratio=0.3,
        yield_criterion=VonMisesYield(250e6),
        hardening_model=LinearHardening(2e9),
    )
    misses = 0
    for k in range(1, 400):
        applied = k * 1e-4
        for n in (3, 7, 10, 13):
            sol = analyzer.solve_incremental_plasticity(
                np.array([applied, 0, 0, 0, 0, 0]), n
            )
            misses += analyzer.predict_failure(sol, applied) is None
    assert misses == 0


def test_bilinear_comparison_falls_back_when_no_proof_stress():
    from digitalmodel.structural.stress.stress_strain import MaterialModel

    curve = _short_bilinear_curve(0.003)
    result = StressStrainAnalyzer().compare_models(curve, [MaterialModel.BILINEAR])
    params = result[MaterialModel.BILINEAR.value]["parameters"]
    assert params["yield_strength"] == pytest.approx(0.8 * 402.0e6, rel=1e-12)


# Round 3 (the second reader): compression root and NumPy integer minima.


def _worst_fibre_ratio(tension, moment):
    # Both fibres, no pressure: the larger |axial| is |T|/A + |M|*ro/I when
    # T and the bending stress add at one of the two fibres.
    sigma_b = abs(float(moment)) * (OD / 2) / INERTIA
    worst = max(abs(tension / AREA + sigma_b), abs(tension / AREA - sigma_b))
    return worst / SIGMA_ALLOW


@pytest.mark.parametrize("moment", [0.0, 1.0e5, -1.0e5, 3.0e5, -3.0e5])
def test_both_roots_put_worst_fibre_at_allowable(analyzer, moment):
    t_pos, t_neg = analyzer.calculate_maximum_tension(moment)
    assert _worst_fibre_ratio(t_pos, moment) == pytest.approx(1.0, rel=1e-9)
    assert _worst_fibre_ratio(t_neg, moment) == pytest.approx(1.0, rel=1e-9)


@pytest.mark.parametrize(
    ("moment", "compression_hand"),
    [(1.0e5, -6.44899e6), (-1.0e5, -6.44899e6), (3.0e5, -2.18575e6)],
)
def test_compression_root_hand_values(analyzer, moment, compression_hand):
    _, t_neg = analyzer.calculate_maximum_tension(moment)
    assert t_neg == pytest.approx(compression_hand, rel=1e-5)


@pytest.mark.parametrize("moment", [4.6e5, -4.6e5])
def test_no_axial_force_admissible_beyond_bending_limit(analyzer, moment):
    # sigma_b = 4.6e5*ro/I = 420.1 MPa > 367.6 MPa allowable
    t_pos, t_neg = analyzer.calculate_maximum_tension(moment)
    assert t_pos < 0 < t_neg
    # At either reversed bound the opposite fibre reaches 2*|M|/M_limit - 1.
    for force in (t_pos, t_neg):
        assert sorted(_fibre_utilizations(analyzer, force, moment)) == pytest.approx(
            [1.0, 1.28549165]
        )
    assert t_pos == pytest.approx(-1.22485e6, rel=1e-5)
    assert t_neg == pytest.approx(1.22485e6, rel=1e-5)


def test_envelope_agrees_with_function_at_negative_moment(analyzer):
    env = analyzer.generate_interaction_envelope([0.0, 1.0e5])
    t_pos_neg_m = analyzer.calculate_maximum_tension(-1.0e5)[0] / 1000
    points = list(zip(env["moments"], env["tensions"]))
    tensions_at_minus_100 = [t for m, t in points if m == -100.0]
    assert max(tensions_at_minus_100) == pytest.approx(t_pos_neg_m, rel=1e-12)
    assert t_pos_neg_m == pytest.approx(6449.0, abs=0.1)


@pytest.mark.parametrize(
    "moment", [np.int16(-32768), np.int8(-128), np.int32(-(2**31))]
)
def test_numpy_integer_minimum_moment_is_not_wrapped(analyzer, moment):
    expected = analyzer.calculate_maximum_tension(-float(moment))
    assert analyzer.calculate_maximum_tension(moment) == pytest.approx(
        expected, rel=1e-12
    )


def test_int16_minimum_hand_value(analyzer):
    # sigma_b = 32768*0.123825/1.355824e-4 = 29.926 MPa,
    # T = 0.0233402*(367.632 - 29.926) MPa = 7.88212e6 N
    t_pos, _ = analyzer.calculate_maximum_tension(np.int16(-32768))
    assert t_pos == pytest.approx(7.88212e6, rel=1e-5)
