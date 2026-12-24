"""
Tests for CALM buoy mooring fatigue module.

Coverage: OrcaFlex tension reader, rainflow counting, S-N curves (API RP 2SK),
Miner's rule damage accumulation, fatigue life output, scatter diagram weighting.

References:
    - DNVGL-RP-C205
    - API RP 2SK
    - ASTM E1049

Test strategy: AAA (Arrange-Act-Assert), synthetic time histories with
analytically-known damage to verify numerical correctness.
"""
import io
import math
import textwrap

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.marine_engineering.calm_buoy_fatigue import (
    MooringLineResult,
    OrcaFlexTensionReader,
    RainflowFatigue,
    SNcurve,
    MinersRuleDamage,
    ScatterDiagramFatigue,
    FatigueLifeReport,
    CHAIN_SN_SEAWATER,
    WIRE_ROPE_SN_SEAWATER,
    compute_fatigue_life,
)
from digitalmodel.marine_ops.marine_engineering.calm_buoy_fatigue import (
    SECONDS_PER_YEAR,
    nominal_area_mm2,
)
from digitalmodel.mooring_fatigue.curves import MOORING_CURVES

STUDLESS = "DNVGL-OS-E301:studless_chain"
# Issue #4968: the damage routes run with a DNV-OS-E301 stress-range curve, a stated
# nominal diameter and the history duration. Common keyword arguments:
_ROUTE = dict(
    design_life_years=25.0,
    nominal_diameter_mm=84.0,
    inspection_interval_safety_factor=3.0,
)


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

def _make_sinusoidal_tension(
    mean_kn: float = 500.0,
    amplitude_kn: float = 100.0,
    n_cycles: int = 1000,
    points_per_cycle: int = 20,
) -> np.ndarray:
    """Synthetic single-frequency tension signal: exactly n_cycles full cycles."""
    t = np.linspace(0, 2 * math.pi * n_cycles, n_cycles * points_per_cycle + 1)
    return mean_kn + amplitude_kn * np.sin(t)


def _alternating_csv(duration_s: float, half_period_s: float = 5.0) -> str:
    """1000/1200 kN alternating every half period; starts and ends at 1000 kN."""
    t = np.arange(0.0, duration_s + 1e-9, half_period_s)
    tension = np.where(np.arange(len(t)) % 2 == 0, 1000.0, 1200.0)
    return _make_csv_content(t, tension, line_name="ML1")


def _make_csv_content(
    time: np.ndarray,
    tension: np.ndarray,
    line_name: str = "Line1",
) -> str:
    """Build CSV string in OrcaFlex-export style (time + one tension column)."""
    header = f"Time (s),{line_name} Effective Tension (kN)"
    rows = [header]
    for t_val, ten_val in zip(time, tension):
        rows.append(f"{t_val:.4f},{ten_val:.4f}")
    return "\n".join(rows)


# ---------------------------------------------------------------------------
# 1. SNcurve
# ---------------------------------------------------------------------------

class TestSNcurve:
    """Unit tests for the SNcurve dataclass / helper."""

    def test_chain_sn_constant_is_defined(self):
        """CHAIN_SN_SEAWATER constant must expose K and m."""
        sn = CHAIN_SN_SEAWATER
        assert sn.K > 0
        assert sn.m > 0

    def test_wire_rope_sn_constant_is_defined(self):
        """WIRE_ROPE_SN_SEAWATER constant must expose K and m."""
        sn = WIRE_ROPE_SN_SEAWATER
        assert sn.K > 0
        assert sn.m > 0

    def test_chain_sn_parameters_are_unchanged(self):
        """K=1.57e11, m=3.0; the source is not established, so no code is named."""
        sn = CHAIN_SN_SEAWATER
        assert "API" not in sn.name and "API" not in WIRE_ROPE_SN_SEAWATER.name
        assert pytest.approx(sn.K, rel=1e-3) == 1.57e11
        assert pytest.approx(sn.m, rel=1e-6) == 3.0

    def test_wire_rope_sn_parameters_are_unchanged(self):
        """K=1.0e11, m=4.0; the source is not established."""
        sn = WIRE_ROPE_SN_SEAWATER
        assert pytest.approx(sn.K, rel=1e-3) == 1.0e11
        assert pytest.approx(sn.m, rel=1e-6) == 4.0

    def test_cycles_to_failure_chain_known_value(self):
        """N = K / S^m  =>  N = 1.57e11 / 100^3 = 1.57e5."""
        sn = CHAIN_SN_SEAWATER
        stress_range_kn = 100.0
        n_fail = sn.cycles_to_failure(stress_range_kn)
        expected = 1.57e11 / (100.0 ** 3)
        assert pytest.approx(n_fail, rel=1e-6) == expected

    def test_cycles_to_failure_wire_rope_known_value(self):
        """N = K / S^m  =>  N = 1.0e11 / 50^4 = 1.6e3."""
        sn = WIRE_ROPE_SN_SEAWATER
        stress_range_kn = 50.0
        n_fail = sn.cycles_to_failure(stress_range_kn)
        expected = 1.0e11 / (50.0 ** 4)
        assert pytest.approx(n_fail, rel=1e-6) == expected

    def test_cycles_to_failure_zero_range_returns_inf(self):
        """Zero stress range must return infinity (no damage)."""
        sn = CHAIN_SN_SEAWATER
        assert sn.cycles_to_failure(0.0) == math.inf

    def test_custom_sn_curve(self):
        """SNcurve accepts arbitrary K and m."""
        sn = SNcurve(name="Custom", K=1e12, m=3.5)
        n_fail = sn.cycles_to_failure(200.0)
        expected = 1e12 / (200.0 ** 3.5)
        assert pytest.approx(n_fail, rel=1e-6) == expected


# ---------------------------------------------------------------------------
# 2. OrcaFlexTensionReader
# ---------------------------------------------------------------------------

class TestOrcaFlexTensionReader:
    """Unit tests for CSV/XLSX tension reader."""

    def test_read_csv_returns_dataframe(self):
        """Reader must return a DataFrame with time and tension columns."""
        n_cycles = 10
        time = np.linspace(0, 10, n_cycles * 20 + 1)
        tension = _make_sinusoidal_tension(n_cycles=n_cycles)
        csv_text = _make_csv_content(time, tension, line_name="ML1")
        reader = OrcaFlexTensionReader()
        result = reader.read_csv(io.StringIO(csv_text))
        assert isinstance(result, dict)
        assert "ML1" in result
        assert isinstance(result["ML1"], np.ndarray)
        assert len(result["ML1"]) == len(time)

    def test_read_csv_multiple_lines(self):
        """Reader handles multiple mooring lines in one CSV."""
        n = 50
        time = np.linspace(0, 50, n)
        t1 = np.ones(n) * 400.0
        t2 = np.ones(n) * 600.0
        header = "Time (s),Line1 Effective Tension (kN),Line2 Effective Tension (kN)"
        rows = [header]
        for i in range(n):
            rows.append(f"{time[i]:.3f},{t1[i]:.3f},{t2[i]:.3f}")
        csv_text = "\n".join(rows)
        reader = OrcaFlexTensionReader()
        result = reader.read_csv(io.StringIO(csv_text))
        assert "Line1" in result
        assert "Line2" in result

    def test_read_csv_extracts_tension_values_correctly(self):
        """Tension values must match source data within floating-point tolerance."""
        time = np.array([0.0, 0.5, 1.0, 1.5, 2.0])
        tension = np.array([500.0, 520.0, 480.0, 510.0, 495.0])
        csv_text = _make_csv_content(time, tension, line_name="ML1")
        reader = OrcaFlexTensionReader()
        result = reader.read_csv(io.StringIO(csv_text))
        np.testing.assert_allclose(result["ML1"], tension, rtol=1e-5)

    def test_read_csv_raises_on_missing_time_column(self):
        """CSV without a time column must raise ValueError."""
        csv_text = "LineA Effective Tension (kN)\n500\n510\n"
        reader = OrcaFlexTensionReader()
        with pytest.raises(ValueError, match="[Tt]ime"):
            reader.read_csv(io.StringIO(csv_text))

    def test_parse_line_name_strips_descriptor(self):
        """Column 'Line3 Effective Tension (kN)' should produce key 'Line3'."""
        reader = OrcaFlexTensionReader()
        name = reader.parse_line_name("Line3 Effective Tension (kN)")
        assert name == "Line3"

    def test_parse_line_name_bare_name(self):
        """Column with no descriptor suffix should pass through unchanged."""
        reader = OrcaFlexTensionReader()
        name = reader.parse_line_name("ML4")
        assert name == "ML4"

    def test_read_csv_from_file_path(self, tmp_path):
        """Reader accepts a file path (str or Path) as well as file-like objects."""
        time = np.linspace(0, 5, 11)
        tension = np.linspace(400, 600, 11)
        csv_text = _make_csv_content(time, tension)
        p = tmp_path / "tension.csv"
        p.write_text(csv_text)
        reader = OrcaFlexTensionReader()
        result = reader.read_csv(str(p))
        assert "Line1" in result


# ---------------------------------------------------------------------------
# 3. RainflowFatigue
# ---------------------------------------------------------------------------

class TestRainflowFatigue:
    """Unit tests for rainflow cycle extraction (ASTM E1049)."""

    def test_single_frequency_cycle_count(self):
        """Sinusoidal signal with n_cycles must extract approximately n_cycles."""
        n_cycles = 200
        tension = _make_sinusoidal_tension(n_cycles=n_cycles, points_per_cycle=40)
        rf = RainflowFatigue()
        ranges, counts = rf.count_cycles(tension)
        total = float(np.sum(counts))
        # Allow ±10 % tolerance for half-cycle handling at signal edges
        assert abs(total - n_cycles) / n_cycles < 0.1

    def test_dominant_range_is_peak_to_valley(self):
        """A sinusoid of amplitude A swings 2A between peak and valley.

        Only the first and last half cycles, from and to the mean, span A.
        """
        amplitude = 150.0
        tension = _make_sinusoidal_tension(amplitude_kn=amplitude, n_cycles=100)
        rf = RainflowFatigue()
        ranges, counts = rf.count_cycles(tension)
        dominant_range = ranges[np.argmax(counts)]
        assert pytest.approx(dominant_range, rel=1e-6) == 2 * amplitude

    def test_constant_signal_produces_no_cycles(self):
        """Flat tension time history must produce zero cycles."""
        tension = np.full(1000, 500.0)
        rf = RainflowFatigue()
        ranges, counts = rf.count_cycles(tension)
        assert float(np.sum(counts)) == pytest.approx(0.0)

    def test_returns_numpy_arrays(self):
        """count_cycles must return (np.ndarray, np.ndarray)."""
        tension = _make_sinusoidal_tension(n_cycles=10)
        rf = RainflowFatigue()
        ranges, counts = rf.count_cycles(tension)
        assert isinstance(ranges, np.ndarray)
        assert isinstance(counts, np.ndarray)

    def test_ranges_are_non_negative(self):
        """All extracted ranges must be >= 0."""
        tension = _make_sinusoidal_tension(n_cycles=50)
        rf = RainflowFatigue()
        ranges, _ = rf.count_cycles(tension)
        assert np.all(ranges >= 0)

    def test_two_frequency_signal_extracts_both_ranges(self):
        """Superimposed sine waves should yield cycles near each wave's range."""
        n = 5000
        t = np.linspace(0, 4 * math.pi * 100, n)
        a1, a2 = 80.0, 20.0
        tension = 500 + a1 * np.sin(t) + a2 * np.sin(5 * t)
        rf = RainflowFatigue()
        ranges, counts = rf.count_cycles(tension)
        assert len(ranges) > 1


# ---------------------------------------------------------------------------
# 4. MinersRuleDamage
# ---------------------------------------------------------------------------

class TestMinersRuleDamage:
    """Unit tests for Miner's rule damage accumulation."""

    def test_single_range_known_damage(self):
        """D = n / N = n * S^m / K for a single stress range."""
        sn = CHAIN_SN_SEAWATER
        stress_range = 100.0  # kN
        n_cycles = 1000.0
        n_fail = sn.cycles_to_failure(stress_range)
        expected_damage = n_cycles / n_fail

        calc = MinersRuleDamage(sn_curve=sn)
        damage = calc.compute(
            ranges=np.array([stress_range]),
            counts=np.array([n_cycles]),
        )
        assert pytest.approx(damage, rel=1e-6) == expected_damage

    def test_zero_range_contributes_zero_damage(self):
        """A zero-range cycle must add zero damage (D_i = n_i / inf = 0)."""
        sn = CHAIN_SN_SEAWATER
        calc = MinersRuleDamage(sn_curve=sn)
        damage = calc.compute(
            ranges=np.array([0.0, 50.0]),
            counts=np.array([1000.0, 0.0]),
        )
        assert damage == pytest.approx(0.0, abs=1e-12)

    def test_damage_additivity(self):
        """Miner's rule: D_total = sum(n_i / N_i)."""
        sn = CHAIN_SN_SEAWATER
        ranges = np.array([50.0, 100.0, 150.0])
        counts = np.array([5000.0, 2000.0, 500.0])
        expected = sum(
            counts[i] / sn.cycles_to_failure(ranges[i]) for i in range(3)
        )
        calc = MinersRuleDamage(sn_curve=sn)
        damage = calc.compute(ranges=ranges, counts=counts)
        assert pytest.approx(damage, rel=1e-6) == expected

    def test_empty_input_returns_zero(self):
        """Empty ranges/counts arrays must return zero damage."""
        calc = MinersRuleDamage(sn_curve=CHAIN_SN_SEAWATER)
        damage = calc.compute(ranges=np.array([]), counts=np.array([]))
        assert damage == 0.0

    def test_wire_rope_damage_differs_from_chain(self):
        """Different S-N curve must yield different damage for same loading."""
        ranges = np.array([80.0, 120.0])
        counts = np.array([3000.0, 1000.0])
        d_chain = MinersRuleDamage(sn_curve=CHAIN_SN_SEAWATER).compute(ranges, counts)
        d_wire = MinersRuleDamage(sn_curve=WIRE_ROPE_SN_SEAWATER).compute(ranges, counts)
        assert d_chain != pytest.approx(d_wire)


# ---------------------------------------------------------------------------
# 5. ScatterDiagramFatigue
# ---------------------------------------------------------------------------

class TestScatterDiagramFatigue:
    """Scatter-diagram damage, scaled from each history to the design life."""

    def _make_scatter(self) -> pd.DataFrame:
        """Minimal 2-bin scatter diagram."""
        return pd.DataFrame({
            "Hs": [1.0, 2.0],
            "Tp": [6.0, 8.0],
            "probability": [0.6, 0.4],
        })

    def _make_tension_per_seastate(self) -> dict:
        """Tension histories keyed by (Hs, Tp)."""
        hs_tp = [(1.0, 6.0), (2.0, 8.0)]
        result = {}
        for hs, tp in hs_tp:
            amplitude = hs * 50  # crude proxy
            result[(hs, tp)] = {
                "ML1": _make_sinusoidal_tension(amplitude_kn=amplitude, n_cycles=100)
            }
        return result

    def _compute(self, scatter, tensions, duration=1000.0):
        return ScatterDiagramFatigue(sn_curve=STUDLESS).compute(
            scatter,
            tensions,
            history_duration_s=duration,
            design_life_years=25.0,
            nominal_diameter_mm=84.0,
        )

    def test_scatter_weighted_damage_is_probability_weighted_sum(self):
        """D = sum(p_i * D_i * T_D / T_i) across sea states, hand-checked."""
        # Exact reversals: lo, hi, lo, ... lo gives 100 full cycles of 2 * amp.
        tensions = {
            (hs, tp): {"ML1": np.append(np.tile([1000.0 - amp, 1000.0 + amp], 100), 1000.0 - amp)}
            for hs, tp, amp in ((1.0, 6.0, 50.0), (2.0, 8.0, 100.0))
        }
        result = self._compute(self._make_scatter(), tensions)
        area = 2.0 * math.pi * 84.0**2 / 4.0
        # 100 cycles of range 2 * amplitude per history of 1000 s.
        expected = sum(
            p * 100.0 * (2.0 * amp * 1000.0 / area) ** 3 / 6.0e10
            for p, amp in ((0.6, 50.0), (0.4, 100.0))
        ) * 25.0 * SECONDS_PER_YEAR / 1000.0
        assert result["ML1"] == pytest.approx(expected, rel=1e-9)

    def test_per_seastate_duration(self):
        """A history twice as long carries half the damage rate."""
        tensions = self._make_tension_per_seastate()
        scatter = self._make_scatter()
        same = self._compute(scatter, tensions, {(1.0, 6.0): 1000.0, (2.0, 8.0): 1000.0})
        longer = self._compute(scatter, tensions, {(1.0, 6.0): 2000.0, (2.0, 8.0): 2000.0})
        assert longer["ML1"] == pytest.approx(same["ML1"] / 2.0, rel=1e-12)
        with pytest.raises(KeyError, match="duration"):
            self._compute(scatter, tensions, {(1.0, 6.0): 1000.0})

    def test_scatter_probabilities_must_sum_to_one(self):
        """Scatter diagram with probabilities not summing to ~1.0 raises ValueError."""
        bad_scatter = pd.DataFrame({
            "Hs": [1.0, 2.0],
            "Tp": [6.0, 8.0],
            "probability": [0.3, 0.3],  # sums to 0.6
        })
        with pytest.raises(ValueError, match="[Pp]robabilit"):
            self._compute(bad_scatter, self._make_tension_per_seastate())

    def test_missing_seastate_tension_raises_keyerror(self):
        """Scatter with a (Hs,Tp) bin absent from tension dict must raise KeyError."""
        scatter = pd.DataFrame({
            "Hs": [1.0, 3.0],
            "Tp": [6.0, 10.0],
            "probability": [0.7, 0.3],
        })
        with pytest.raises(KeyError):
            self._compute(scatter, self._make_tension_per_seastate())

    def test_legacy_curves_are_refused(self):
        """The kN curves of unestablished source keep refusing (#5101, #4968)."""
        for legacy in (CHAIN_SN_SEAWATER, WIRE_ROPE_SN_SEAWATER):
            with pytest.raises(ValueError, match="no established source"):
                ScatterDiagramFatigue(sn_curve=legacy).compute(
                    self._make_scatter(),
                    self._make_tension_per_seastate(),
                    history_duration_s=1000.0,
                    design_life_years=25.0,
                    nominal_diameter_mm=84.0,
                )

    def test_tension_ratio_curve_is_refused(self):
        with pytest.raises(ValueError, match="tension-ratio"):
            ScatterDiagramFatigue(sn_curve="API-RP-2SK:studless_chain").compute(
                self._make_scatter(),
                self._make_tension_per_seastate(),
                history_duration_s=1000.0,
                design_life_years=25.0,
                nominal_diameter_mm=84.0,
            )


# ---------------------------------------------------------------------------
# 6. FatigueLifeReport
# ---------------------------------------------------------------------------

class TestFatigueLifeReport:
    """Unit tests for fatigue life and inspection interval output."""

    def test_fatigue_life_inverse_of_damage_per_year(self):
        """Fatigue life [years] = design_life / damage_per_design_life."""
        damage = 0.1  # per design_life of 25 years
        design_life_years = 25.0
        report = FatigueLifeReport(design_life_years=design_life_years, inspection_interval_safety_factor=3.0)
        result = report.build({"ML1": damage, "ML2": 0.5})
        # Fatigue life = design_life / damage
        assert pytest.approx(result["ML1"].fatigue_life_years, rel=1e-6) == (
            design_life_years / damage
        )

    def test_inspection_interval_is_fraction_of_fatigue_life(self):
        """Default inspection interval = fatigue_life / safety_factor."""
        damage = 0.2
        design_life_years = 20.0
        safety_factor = 3.0
        report = FatigueLifeReport(
            design_life_years=design_life_years,
            inspection_interval_safety_factor=safety_factor,
        )
        result = report.build({"ML1": damage})
        expected_life = design_life_years / damage
        expected_interval = expected_life / safety_factor
        assert pytest.approx(result["ML1"].inspection_interval_years, rel=1e-6) == (
            expected_interval
        )

    def test_damage_fraction_is_capped_description(self):
        """Damage > 1.0 must be reported as exceeded."""
        damage = 2.5
        report = FatigueLifeReport(design_life_years=25.0, inspection_interval_safety_factor=3.0)
        result = report.build({"ML1": damage})
        assert result["ML1"].design_life_exceeded is True

    def test_damage_below_one_not_exceeded(self):
        """Damage < 1.0 means design life not exceeded."""
        damage = 0.8
        report = FatigueLifeReport(design_life_years=25.0, inspection_interval_safety_factor=3.0)
        result = report.build({"ML1": damage})
        assert result["ML1"].design_life_exceeded is False

    def test_report_all_lines_present(self):
        """All lines passed in damages dict must appear in report."""
        damages = {"ML1": 0.1, "ML2": 0.5, "ML3": 1.2}
        report = FatigueLifeReport(design_life_years=25.0, inspection_interval_safety_factor=3.0)
        result = report.build(damages)
        assert set(result.keys()) == {"ML1", "ML2", "ML3"}

    def test_zero_damage_gives_infinite_fatigue_life(self):
        """Zero damage must yield infinite fatigue life."""
        report = FatigueLifeReport(design_life_years=25.0, inspection_interval_safety_factor=3.0)
        result = report.build({"ML1": 0.0})
        assert result["ML1"].fatigue_life_years == math.inf


# ---------------------------------------------------------------------------
# 7. MooringLineResult dataclass
# ---------------------------------------------------------------------------

class TestMooringLineResult:
    """Tests for the result dataclass."""

    def test_fields_present(self):
        """MooringLineResult must expose required fields."""
        r = MooringLineResult(
            line_name="ML1",
            damage=0.4,
            fatigue_life_years=62.5,
            inspection_interval_years=20.0,
            design_life_exceeded=False,
        )
        assert r.line_name == "ML1"
        assert pytest.approx(r.damage) == 0.4
        assert pytest.approx(r.fatigue_life_years) == 62.5
        assert r.design_life_exceeded is False


# ---------------------------------------------------------------------------
# 8. compute_fatigue_life integration function
# ---------------------------------------------------------------------------

class TestComputeFatigueLife:
    """Integration tests for the top-level convenience function (#4968)."""

    def test_hand_calculated_reference_case(self):
        """84 mm studless chain, 3 h history, 1080 cycles of 200 kN.

        Nominal area 2 pi 84^2 / 4 = 11,083.5 mm2 (E301 (2008) F102), so
        S = 200,000 / 11,083.5 = 18.045 MPa. N = 6.0e10 / S^3 = 1.0212e7,
        D = 1080 / N = 1.0576e-4 in 10,800 s. Exposure: the 3 h history
        repeats; 25 years = 7.8894e8 s, so D_25 = 7.726 and life = 3.236 years.
        """
        result = compute_fatigue_life(
            io.StringIO(_alternating_csv(10800.0)), STUDLESS, **_ROUTE
        )["ML1"]
        assert result.basis["nominal_area_mm2"] == pytest.approx(11083.53888, rel=1e-9)
        assert result.basis["history_duration_s"] == 10800.0
        assert result.damage == pytest.approx(7.72587, rel=1e-5)
        assert result.fatigue_life_years == pytest.approx(3.23588, rel=1e-5)
        assert result.inspection_interval_years == pytest.approx(3.23588 / 3.0, rel=1e-5)
        assert result.design_life_exceeded is True
        assert result.basis["curve"] == STUDLESS

    def test_life_is_proportional_to_duration(self):
        """Same 1080 cycles spread over twice the time: twice the life."""
        short = compute_fatigue_life(
            io.StringIO(_alternating_csv(10800.0, 5.0)), STUDLESS, **_ROUTE
        )["ML1"]
        long = compute_fatigue_life(
            io.StringIO(_alternating_csv(21600.0, 10.0)), STUDLESS, **_ROUTE
        )["ML1"]
        assert long.fatigue_life_years == pytest.approx(
            2.0 * short.fatigue_life_years, rel=1e-12
        )

    def test_life_does_not_depend_on_design_life(self):
        a = compute_fatigue_life(io.StringIO(_alternating_csv(10800.0)), STUDLESS, **_ROUTE)
        b = compute_fatigue_life(
            io.StringIO(_alternating_csv(10800.0)), STUDLESS,
            **{**_ROUTE, "design_life_years": 50.0},
        )
        assert b["ML1"].fatigue_life_years == pytest.approx(a["ML1"].fatigue_life_years)
        assert b["ML1"].damage == pytest.approx(2.0 * a["ML1"].damage)

    def test_wire_rope_uses_one_bar(self):
        """Stranded rope: area pi d^2/4, aD 3.4e14, m 4 (E301 (2008) Table F1)."""
        result = compute_fatigue_life(
            io.StringIO(_alternating_csv(10800.0)), "DNVGL-OS-E301:stranded_rope", **_ROUTE
        )["ML1"]
        s = 200e3 / (math.pi * 84.0**2 / 4.0)
        expected = 1080.0 * s**4 / 3.4e14 * 25.0 * SECONDS_PER_YEAR / 10800.0
        assert result.damage == pytest.approx(expected, rel=1e-12)

    def test_higher_tension_amplitude_yields_higher_damage(self):
        """Larger tension amplitude (larger stress range) must increase damage."""
        def _damage(amplitude_kn):
            n = 200
            tension = _make_sinusoidal_tension(
                amplitude_kn=amplitude_kn, n_cycles=n
            )
            csv_content = _make_csv_content(
                np.linspace(0, 200, len(tension)), tension, line_name="ML1"
            )
            report = compute_fatigue_life(
                tension_csv=io.StringIO(csv_content), sn_curve=STUDLESS, **_ROUTE
            )
            return report["ML1"].damage

        assert _damage(150.0) > _damage(50.0)

    def test_compute_fatigue_life_with_scatter_diagram(self):
        """Scatter mode needs the history duration and returns design-life damage."""
        n = 100
        scatter = pd.DataFrame({
            "Hs": [1.0, 3.0],
            "Tp": [6.0, 10.0],
            "probability": [0.7, 0.3],
        })
        tension_per_seastate = {
            (1.0, 6.0): {"ML1": _make_sinusoidal_tension(amplitude_kn=50.0, n_cycles=n)},
            (3.0, 10.0): {"ML1": _make_sinusoidal_tension(amplitude_kn=150.0, n_cycles=n)},
        }
        with pytest.raises(ValueError, match="history_duration_s"):
            compute_fatigue_life(
                None, STUDLESS, scatter_diagram=scatter,
                tension_per_seastate_kN=tension_per_seastate, **_ROUTE,
            )
        report = compute_fatigue_life(
            None, STUDLESS, scatter_diagram=scatter,
            tension_per_seastate_kN=tension_per_seastate,
            history_duration_s=1000.0, **_ROUTE,
        )
        assert report["ML1"].damage > 0.0
        assert report["ML1"].basis["history_duration_s"] == 1000.0

    def test_legacy_curves_are_refused(self):
        for legacy in (CHAIN_SN_SEAWATER, WIRE_ROPE_SN_SEAWATER):
            with pytest.raises(ValueError, match="no established source"):
                compute_fatigue_life(
                    io.StringIO(_alternating_csv(100.0)), legacy, **_ROUTE
                )

    def test_units_must_be_stated_in_headers(self):
        bad_tension = "Time (s),ML1 Effective Tension\n0,1\n1,2\n"
        with pytest.raises(ValueError, match="kN"):
            compute_fatigue_life(io.StringIO(bad_tension), STUDLESS, **_ROUTE)
        bad_time = "Time,ML1 Effective Tension (kN)\n0,1\n1,2\n"
        with pytest.raises(ValueError, match=r"\(s\)"):
            compute_fatigue_life(io.StringIO(bad_time), STUDLESS, **_ROUTE)

    def test_required_inputs_have_no_default(self):
        csv = _alternating_csv(100.0)
        for name in _ROUTE:
            kwargs = {k: v for k, v in _ROUTE.items() if k != name}
            with pytest.raises(TypeError, match=name):
                compute_fatigue_life(io.StringIO(csv), STUDLESS, **kwargs)
        with pytest.raises(ValueError, match="nominal_diameter_mm"):
            compute_fatigue_life(
                io.StringIO(csv), STUDLESS, **{**_ROUTE, "nominal_diameter_mm": 0.0}
            )

    def test_e301_constants_match_2008_table_f1(self):
        """aD and m used here equal DNV-OS-E301 (October 2008) Table F1."""
        expected = {
            "stud_chain": (1.2e11, 3.0), "studless_chain": (6.0e10, 3.0),
            "stranded_rope": (3.4e14, 4.0), "spiral_rope": (1.7e17, 4.8),
        }
        for name, (a_d, m) in expected.items():
            curve = MOORING_CURVES[f"DNVGL-OS-E301:{name}"]
            assert (curve.intercept, curve.m) == (a_d, m)
        assert nominal_area_mm2(MOORING_CURVES[STUDLESS], 10.0) == pytest.approx(
            50.0 * math.pi
        )

    def test_compute_requires_either_csv_or_scatter(self):
        """Passing neither tension_csv nor scatter_diagram must raise ValueError."""
        with pytest.raises(ValueError, match="[Tt]ension"):
            compute_fatigue_life(tension_csv=None, sn_curve=STUDLESS, **_ROUTE)
