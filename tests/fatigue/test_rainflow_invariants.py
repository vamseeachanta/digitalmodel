"""Correctness gate for every cycle-counting path in the repository.

Issue: https://github.com/vamseeachanta/workspace-hub/issues/3839
Plan:  workspace-hub docs/plans/2026-09-11-issue-3839-rainflow-divergence.md

The contract under test lives in ``digitalmodel.fatigue.counting_contract`` and is
callable independently of pytest. This module applies it to every registered path
and, in tests 8 to 10, tests the contract itself: without those the contract is
unfalsifiable.

Test map:

===  ======================================================================
  1  exact distribution over a conforming path against the hand-derived table
2-7  contract over every path and every signal, with held and equal peaks
  8  a counter returning one full-span half cycle plus fabricated counts
  9  a counter returning the correct count total but wrong ranges
 10  a declared discard-residual counter omitting the span
 11  a constant signal
 12  a two-point signal
 13  held damage entry points refuse; repaired ones give hand-checked damage
 14  registry completeness over the known fatigue and signal-processing packages
===  ======================================================================
"""

from __future__ import annotations

from importlib.metadata import version

import numpy as np
import pytest
from packaging.version import Version

from digitalmodel.fatigue.counting_contract import (
    CONTRACT_EXACT,
    CONTRACT_SIGNALS,
    COUNTING_PATHS,
    ContractViolation,
    CycleCount,
    NonConservativeCountingError,
    ResidualPolicy,
    assert_counting_contract,
    assert_exact_distribution,
    check_counting_contract,
    peak_to_valley_span,
    reversals_with_endpoints,
    unregistered_counting_callables,
)

ISSUE = "https://github.com/vamseeachanta/workspace-hub/issues/3839"

SIGNAL_KEYS = tuple(CONTRACT_SIGNALS)


def run_path(key: str, signal: np.ndarray) -> CycleCount:
    return COUNTING_PATHS[key].count(signal)


def assert_path_contract(key: str, signal_key: str) -> None:
    path = COUNTING_PATHS[key]
    signal = CONTRACT_SIGNALS[signal_key]
    assert_counting_contract(path.count(signal), signal, path.residual_policy)


# ---------------------------------------------------------------------------
# Registry sanity — every path in the issue is registered with a declared policy
# ---------------------------------------------------------------------------


def test_registry_declares_all_seven_paths_with_a_residual_policy():
    expected = {
        "pylife_4pt",
        "pypi_rainflow",
        "sigproc_astm",
        "calm_buoy",
        "fapps_counting",
        "fapps_counter",
        "struct_fatigue",
    }
    assert set(COUNTING_PATHS) == expected
    for path in COUNTING_PATHS.values():
        assert isinstance(path.residual_policy, ResidualPolicy)


# ---------------------------------------------------------------------------
# 1 — exact distribution on the hand-derived fixture
# ---------------------------------------------------------------------------


def test_1_exact_distribution_matches_hand_derived_table():
    """The literals in CONTRACT_EXACT are hand-derived, never captured."""
    signal = np.asarray(CONTRACT_EXACT["signal"], dtype=float)
    result = COUNTING_PATHS["pylife_4pt"].count(signal)
    assert_exact_distribution(result, CONTRACT_EXACT["expected"])


def test_1b_hand_derived_table_is_self_consistent():
    """The committed table must itself satisfy the contract it is used to check."""
    signal = np.asarray(CONTRACT_EXACT["signal"], dtype=float)
    expected = CONTRACT_EXACT["expected"]
    total = sum(count for _, _, count in expected)
    assert 2 * total == len(reversals_with_endpoints(signal)) - 1
    assert max(rng for rng, _, _ in expected) == pytest.approx(
        peak_to_valley_span(signal)
    )


# ---------------------------------------------------------------------------
# 2 through 7 — every path, every signal
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("key", sorted(COUNTING_PATHS))
@pytest.mark.parametrize("signal_key", SIGNAL_KEYS)
def test_2_contract_every_path(key, signal_key):
    path = COUNTING_PATHS[key]
    assert path.contract_status == "conforming"
    assert_path_contract(key, signal_key)


@pytest.mark.parametrize("key", sorted(COUNTING_PATHS))
def test_6_held_peak_is_counted(key):
    """[0, 10, 10, 0] rises and falls once: two half cycles of range 10."""
    result = run_path(key, np.array([0.0, 10.0, 10.0, 0.0]))
    damaging = result.ranges > 0
    assert set(result.ranges[damaging]) == {10.0}
    assert float(result.counts[damaging].sum()) == 1.0


@pytest.mark.parametrize("key", sorted(COUNTING_PATHS))
def test_7_constant_amplitude_is_counted(key):
    """[10, 0, 10, 0, 10]: four half cycles, all of range 10."""
    result = run_path(key, np.array([10.0, 0.0, 10.0, 0.0, 10.0]))
    assert set(result.ranges) == {10.0}
    assert float(result.counts.sum()) == 2.0


# ---------------------------------------------------------------------------
# 8, 9, 10 — the contract's own tests
# ---------------------------------------------------------------------------


def test_8_fabricated_counts_fail_clause_3():
    """Clauses 1 and 2 alone are not sufficient.

    This fake counter emits exactly one half cycle at the full peak-to-valley
    span — satisfying clause 1 and clause 2 — and then fabricates additional
    counts at smaller ranges. Only the exact count-conservation equality of
    clause 3 rejects it.
    """
    signal = CONTRACT_SIGNALS["astm_example"]
    span = peak_to_valley_span(signal)
    fabricated = CycleCount(
        ranges=np.array([span, span / 3.0]),
        counts=np.array([0.5, 7.0]),
        means=np.array([0.5, 0.0]),
    )

    violations = check_counting_contract(fabricated, signal, ResidualPolicy.RETAIN)
    assert violations, "the contract accepted a fabricated count distribution"
    assert any(v.startswith("clause 3") for v in violations), violations
    assert not any(v.startswith("clause 1") for v in violations), violations
    assert not any(v.startswith("clause 2") for v in violations), violations

    with pytest.raises(ContractViolation):
        assert_counting_contract(fabricated, signal, ResidualPolicy.RETAIN)


def test_9_correct_total_wrong_ranges_fails():
    """Correct count conservation does not license arbitrary ranges."""
    signal = CONTRACT_SIGNALS["astm_example"]
    span = peak_to_valley_span(signal)
    n_rev = len(reversals_with_endpoints(signal))
    total = (n_rev - 1) / 2.0

    wrong = CycleCount(
        ranges=np.full(int(total * 2), span / 2.0),
        counts=np.full(int(total * 2), 0.5),
        means=np.zeros(int(total * 2)),
    )

    violations = check_counting_contract(wrong, signal, ResidualPolicy.RETAIN)
    assert any(v.startswith("clause 1") for v in violations), violations
    assert not any(v.startswith("clause 3") for v in violations), violations

    with pytest.raises(ContractViolation):
        assert_exact_distribution(wrong, CONTRACT_EXACT["expected"])


def test_10_declared_discard_residual_counter_passes():
    """Clause 1 is conditional, and must not condemn a valid convention.

    A discard-residual implementation legitimately omits the global span when
    the span appears only in the residual. The contract must accept it.
    """
    signal = CONTRACT_SIGNALS["astm_example"]
    span = peak_to_valley_span(signal)

    # The closed cycles of the ASTM fixture only: the span (9.0) lives in the
    # residual, so a discard-residual counter never emits it.
    discarding = CycleCount(
        ranges=np.array([4.0]),
        counts=np.array([1.0]),
        means=np.array([1.0]),
    )

    assert max(discarding.ranges) < span
    assert check_counting_contract(discarding, signal, ResidualPolicy.DISCARD) == []
    assert_counting_contract(discarding, signal, ResidualPolicy.DISCARD)

    # The identical result under a RETAIN declaration must be rejected.
    retained_violations = check_counting_contract(
        discarding, signal, ResidualPolicy.RETAIN
    )
    assert any(v.startswith("clause 1") for v in retained_violations)


def test_10b_discard_residual_may_not_manufacture_cycles():
    """DISCARD relaxes clause 3's equality to an inequality, not to nothing."""
    signal = CONTRACT_SIGNALS["astm_example"]
    n_rev = len(reversals_with_endpoints(signal))
    too_many = CycleCount(
        ranges=np.full(20, 4.0),
        counts=np.full(20, 1.0),
        means=np.zeros(20),
    )
    assert 2 * float(np.sum(too_many.counts)) > n_rev - 1
    violations = check_counting_contract(too_many, signal, ResidualPolicy.DISCARD)
    assert any(v.startswith("clause 3") for v in violations), violations


# ---------------------------------------------------------------------------
# 11, 12 — degenerate signals
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("key", sorted(COUNTING_PATHS))
def test_11_constant_signal(key):
    """Zero span is handled without division and without a damaging cycle.

    The paths disagree here, and both conventions are admitted: pyLife and the
    PyPI package emit one zero-range half cycle, the shared kernel nothing. A zero range contributes exactly zero
    damage, so neither is wrong; what the contract must reject is a zero-range
    row emitted for a signal that moves, which test_11b covers.
    """
    signal = np.full(64, 7.5)
    assert peak_to_valley_span(signal) == 0.0
    assert len(reversals_with_endpoints(signal)) == 1

    result = COUNTING_PATHS[key].count(signal)
    damaging = result.ranges[result.ranges > 0.0]
    assert damaging.size == 0
    assert_counting_contract(result, signal, COUNTING_PATHS[key].residual_policy)


def test_11b_zero_range_row_is_rejected_when_the_signal_moves():
    signal = CONTRACT_SIGNALS["astm_example"]
    padded = CycleCount(
        ranges=np.array([9.0, 0.0, 0.0]),
        counts=np.array([0.5, 3.0, 0.5]),
        means=np.array([0.5, 0.0, 0.0]),
    )
    violations = check_counting_contract(padded, signal, ResidualPolicy.RETAIN)
    assert any("zero-range" in v for v in violations), violations


@pytest.mark.parametrize("key", sorted(set(COUNTING_PATHS) - {"pypi_rainflow"}))
def test_12_two_point_signal(key):
    """A single ramp is one half cycle at the full span."""
    signal = np.array([0.0, 10.0])
    assert peak_to_valley_span(signal) == 10.0
    assert len(reversals_with_endpoints(signal)) == 2

    result = COUNTING_PATHS[key].count(signal)
    assert float(np.sum(result.counts)) == pytest.approx(0.5)
    assert_counting_contract(result, signal, COUNTING_PATHS[key].residual_policy)


@pytest.mark.xfail(
    Version(version("rainflow")) < Version("3.3.0"),  # 3.3.0 returns the half cycle
    strict=True,
    reason=(
        "Divergence found by this gate, not by the issue: rainflow 3.2.0's "
        "extract_cycles returns nothing for a two-sample series, so the single "
        "half cycle at the full span is lost. Third-party behaviour, degenerate "
        "input, recorded rather than hidden — see the exposure record for #3839."
    ),
)
def test_12b_pypi_rainflow_two_point_signal():
    signal = np.array([0.0, 10.0])
    path = COUNTING_PATHS["pypi_rainflow"]
    assert_counting_contract(path.count(signal), signal, path.residual_policy)


# ---------------------------------------------------------------------------
# 13 — refusal of damage calculation
# ---------------------------------------------------------------------------


def _dummy_self(cls):
    """An uninitialised instance, sufficient because refusal is the first statement."""
    return cls.__new__(cls)


def _damage_calls():
    """(path_key, label, thunk) for every damage entry point on hold."""
    calls = []

    def sigproc_perform():
        from digitalmodel.solvers.orcaflex.time_trace_processor import (
            OrcaFlexTimeTraceProcessor,
        )

        OrcaFlexTimeTraceProcessor._perform_fatigue_analysis(
            _dummy_self(OrcaFlexTimeTraceProcessor), None
        )

    def sigproc_single():
        from digitalmodel.solvers.orcaflex.time_trace_processor import (
            OrcaFlexTimeTraceProcessor,
        )

        OrcaFlexTimeTraceProcessor._analyze_single_trace(
            None, "x", 1.0, {}, None, 25.0, 1.0
        )

    calls += [
        ("sigproc_astm", "OrcaFlexTimeTraceProcessor._perform_fatigue_analysis", sigproc_perform),
        ("sigproc_astm", "OrcaFlexTimeTraceProcessor._analyze_single_trace", sigproc_single),
    ]

    def calm_compute_life():
        from digitalmodel.marine_ops.marine_engineering.calm_buoy_fatigue import (
            CHAIN_SN_SEAWATER,
            compute_fatigue_life,
        )

        compute_fatigue_life(None, CHAIN_SN_SEAWATER)

    def calm_scatter():
        from digitalmodel.marine_ops.marine_engineering.calm_buoy_fatigue import (
            CHAIN_SN_SEAWATER,
            ScatterDiagramFatigue,
        )

        ScatterDiagramFatigue(sn_curve=CHAIN_SN_SEAWATER).compute(None, {})

    calls += [
        ("calm_buoy", "calm_buoy_fatigue.compute_fatigue_life", calm_compute_life),
        ("calm_buoy", "ScatterDiagramFatigue.compute", calm_scatter),
    ]

    return calls


@pytest.mark.parametrize(
    ("path_key", "label", "thunk"),
    _damage_calls(),
    ids=[f"{k}::{label}" for k, label, _ in _damage_calls()],
)
def test_13_held_route_refuses_damage_calculation(path_key, label, thunk):
    with pytest.raises(NonConservativeCountingError) as excinfo:
        thunk()
    message = str(excinfo.value)
    assert "3839" in message, message
    assert path_key in message, message


def test_13b_holds_and_refusals_match():
    """A path has a stated hold exactly when one of its routes refuses."""
    held = {key for key, path in COUNTING_PATHS.items() if path.damage_hold}
    assert held == {key for key, _, _ in _damage_calls()} == {"sigproc_astm", "calm_buoy"}
    for key, path in COUNTING_PATHS.items():
        assert bool(path.damage_entry_points) == (key in held)


# [0, 100] repeated 50 times: 99 half cycles of range 100 = 49.5 cycles.
# DNV D in air: N = 10^12.164 / 100^3 = 1,458,814 cycles, so D = 49.5 / N.
SQUARE_WAVE = np.tile([0.0, 100.0], 50)
SQUARE_DAMAGE = 49.5 / (10**12.164 / 100.0**3)


def _engine_damage(stress, **config):
    from digitalmodel.structural.fatigue.analysis import quick_time_domain_analysis

    return quick_time_domain_analysis(stress, **config)["damage_results"]["total_damage"]


def test_13c_structural_routes_give_hand_calculated_damage():
    from digitalmodel.structural.fatigue import quick_fatigue_analysis

    assert _engine_damage(SQUARE_WAVE) == pytest.approx(SQUARE_DAMAGE, rel=1e-4)
    quick = quick_fatigue_analysis(SQUARE_WAVE)
    assert quick["total_damage"] == pytest.approx(SQUARE_DAMAGE, rel=1e-4)
    assert quick["max_stress_range"] == 100.0


@pytest.mark.parametrize("signal_key", ["broadband_random", "clipped_sine", "quantised_random"])
def test_13e_structural_damage_matches_pylife_count(signal_key):
    """Merging similar ranges may only raise damage, and by little."""
    from digitalmodel.structural.fatigue.sn_curves import get_dnv_curve

    signal = CONTRACT_SIGNALS[signal_key]
    reference = run_path("pylife_4pt", signal)
    expected = float(np.sum(reference.counts / get_dnv_curve("D").get_allowable_cycles(reference.ranges)))
    damage = _engine_damage(signal, rainflow_gate_value=0.0)
    assert expected * (1 - 1e-9) <= damage <= expected * 1.02


def test_13f_mean_stress_correction_uses_the_counted_means():
    """Goodman, UTS 400: every cycle has mean 50, so range = 100 / (1 - 50/400)."""
    corrected = 49.5 / (10**12.164 / (100.0 / 0.875) ** 3)
    assert _engine_damage(SQUARE_WAVE, mean_stress_correction="goodman") == pytest.approx(
        corrected, rel=1e-4
    )


def test_13g_mean_stress_series_is_part_of_the_stress():
    from digitalmodel.structural.fatigue.analysis import (
        FatigueAnalysisConfig,
        FatigueAnalysisEngine,
    )

    engine = FatigueAnalysisEngine(FatigueAnalysisConfig(mean_stress_correction="goodman"))
    split = engine.analyze_time_series(SQUARE_WAVE - 50.0, mean_stress=np.full(100, 50.0))
    whole = engine.analyze_time_series(SQUARE_WAVE)
    assert split["damage_results"]["total_damage"] == whole["damage_results"]["total_damage"]


@pytest.mark.parametrize(
    ("stress", "config", "message"),
    [
        (SQUARE_WAVE + 400.0, {"mean_stress_correction": "goodman"}, "material strength"),
        (SQUARE_WAVE, {"mean_stress_correction": "unknown"}, "Unknown mean stress"),
        (SQUARE_WAVE, {"mean_stress_correction": "goodman", "damage_method": "nonlinear"}, "linear"),
    ],
)
def test_13h_uncorrectable_mean_stress_is_refused(stress, config, message):
    """Each of these once returned damage without the requested correction."""
    with pytest.raises(ValueError, match=message):
        _engine_damage(stress, **config)


def test_13i_batch_hand_off_writes_the_full_span(tmp_path):
    import pandas as pd

    from digitalmodel.structural.fatigue_apps.rainflow_counting import RainflowCounter

    signal = CONTRACT_SIGNALS["broadband_random"]
    pd.DataFrame({"time": range(len(signal)), "load": signal}).to_csv(
        tmp_path / "case.csv", index=False
    )
    counter = RainflowCounter(output_dir=str(tmp_path / "out"))
    summary = counter.process_batch(tmp_path, pattern="*.csv")
    assert summary["max_range"].tolist() == pytest.approx([peak_to_valley_span(signal)])
    table = pd.read_csv(tmp_path / "out" / "case_cycles.csv", comment="#")
    assert table["range"].max() == pytest.approx(peak_to_valley_span(signal))
    assert table["cycles"].sum() == pytest.approx(1370.0)


def test_13d_cycle_counting_itself_remains_callable():
    """A hold targets damage, not the diagnostic use of the counters."""
    for key in COUNTING_PATHS:
        result = COUNTING_PATHS[key].count(CONTRACT_SIGNALS["astm_example"])
        assert len(result.ranges) > 0


# ---------------------------------------------------------------------------
# 14 — registry completeness
# ---------------------------------------------------------------------------


def test_14_registry_completeness_over_known_packages():
    """A counting-named callable in the known packages cannot be added unregistered.

    Scope, stated honestly: this is a name-pattern scan over the fatigue and
    signal-processing packages named in COUNTING_SCAN_PACKAGES. A counting
    implementation under a novel name, or in an unrelated package, escapes it.
    The gate does not claim otherwise.
    """
    unregistered = unregistered_counting_callables()
    assert unregistered == [], (
        "counting-named callables found that no registered path claims:\n  "
        + "\n  ".join(unregistered)
        + f"\n\nRegister each in COUNTING_PATHS[...].implementations — {ISSUE}"
    )
