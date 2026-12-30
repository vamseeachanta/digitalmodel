"""
CALM Buoy Mooring Fatigue Analysis.

Spectral fatigue for CALM buoy mooring systems using time-domain tension
histories exported from OrcaFlex.

Implements:
    - OrcaFlex CSV/XLSX tension reader (per mooring line)
    - Rainflow cycle counting per ASTM E1049
    - Miner's rule accumulated damage
    - Damage of a tension history scaled by its duration to the design life
    - Scatter diagram weighting (Hs/Tp bins)
    - Fatigue life and inspection interval output

Damage routes (``compute_fatigue_life``, ``ScatterDiagramFatigue.compute``):
    - Curves: the DNV-OS-E301 tension-tension curves of
      ``digitalmodel.mooring_fatigue.curves`` (``N = aD * S**-m``, S the nominal
      stress range in MPa). The aD and m values equal DNV-OS-E301 (October 2008)
      Ch.2 Sec.2 F201, Table F1.
    - Nominal stress range: tension range (kN) over the nominal area, two bars
      ``2 * pi * d**2 / 4`` for chain and ``pi * d**2 / 4`` for wire rope,
      DNV-OS-E301 (October 2008) Ch.2 Sec.2 F102. ``nominal_diameter_mm`` is
      required; any corrosion deduction (F302) is the caller's.
    - Duration: a history of T seconds is taken to repeat for the whole design
      life, so the design-life damage is ``D_history * T_D / T`` with T_D the
      design life in seconds (F103: n_i = v_i P_i T_D). One year is 365.25 days.
    - The legacy ``CHAIN_SN_SEAWATER`` and ``WIRE_ROPE_SN_SEAWATER`` constants have
      no established source or load variable (#5101) and are refused by both
      damage routes (#4968).

References:
    - DNV-OS-E301 (October 2008, amended April 2009), Ch.2 Sec.2 F100 to F200
    - ASTM E1049-85: Cycle Counting in Fatigue Analysis
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from pathlib import Path
from typing import Dict, Optional, Tuple, Union

import numpy as np
import pandas as pd

from digitalmodel.common.validate import finite_values, non_negative_values

from digitalmodel.mooring_fatigue.curves import (
    CHAIN,
    MOORING_CURVES,
    STEEL_WIRE,
    STRESS_RANGE,
    MooringCurve,
)
from digitalmodel.structural.rainflow_cycles import count_reversals, extract_reversals
from digitalmodel.common.limits import within_limit

#: Seconds in one year of 365.25 days (8,766 h), as the OrcaFlex time-trace route.
SECONDS_PER_YEAR = 365.25 * 24.0 * 3600.0

NOMINAL_AREA_CLAUSE = "DNV-OS-E301 (October 2008) Ch.2 Sec.2 F102"
DURATION_ASSUMPTION = (
    "the tension history repeats for the whole design life; damage over the design "
    "life is the history damage times design life over history duration "
    "(DNV-OS-E301 (October 2008) Ch.2 Sec.2 F103)"
)

# ---------------------------------------------------------------------------
# S-N Curve
# ---------------------------------------------------------------------------

_EFFECTIVE_TENSION_SUFFIX = "Effective Tension"
_TIME_COLUMN_KEYWORDS = ("time", "Time")


@dataclass
class SNcurve:
    """S-N curve: log10(N) = log10(K) - m * log10(S).

    Attributes:
        name: Human-readable identifier.
        K: Intercept parameter (N at S=1).
        m: Inverse slope of S-N curve.
    """

    name: str
    K: float
    m: float

    def cycles_to_failure(self, stress_range: float) -> float:
        """Return number of cycles to failure N for given stress range S.

        Formula: N = K / S^m

        Args:
            stress_range: Tension range in kN (or MPa for structural curves).

        Returns:
            Cycles to failure. Returns math.inf when stress_range <= 0.

        Raises:
            ValueError: for a NaN stress range.
        """
        if math.isnan(stress_range):
            raise ValueError("stress_range must not be NaN")
        if stress_range <= 0.0:
            return math.inf
        return self.K / (stress_range ** self.m)


# The source of these two curves is not established (#5101). They were labelled
# "API RP 2SK", but API RP 2SK (2005) 6.2.1 gives tension-ratio curves and neither
# pair is in its Table 3. For 84 mm studless chain at 65 MPa the chain curve gives
# 2.6 times the DNVGL-OS-E301 life. For design use
# digitalmodel.mooring_fatigue.curves.
CHAIN_SN_SEAWATER: SNcurve = SNcurve(
    name="Chain, source not established",
    K=1.57e11,
    m=3.0,
)

WIRE_ROPE_SN_SEAWATER: SNcurve = SNcurve(
    name="Wire rope, source not established",
    K=1.0e11,
    m=4.0,
)


# ---------------------------------------------------------------------------
# OrcaFlex tension reader
# ---------------------------------------------------------------------------

class OrcaFlexTensionReader:
    """Parse OrcaFlex time-domain tension export files (CSV or XLSX).

    Expected CSV format (typical OrcaFlex export):
        Time (s),Line1 Effective Tension (kN),Line2 Effective Tension (kN),...
        0.000,512.3,488.1,...
    """

    # Column name patterns used for auto-detection
    _TIME_KEYWORDS = ("time", "Time", "TIME")
    _TENSION_SUFFIX = "Effective Tension"

    @staticmethod
    def _read_csv_frame(source: Union[str, Path, "io.StringIO"]) -> pd.DataFrame:
        """Read a CSV path or stream with unique headers and finite real samples."""
        # Reading the header as data preserves repeated bare names. With
        # header=0 pandas silently renames the second occurrence to name.1.
        raw = pd.read_csv(source, header=None, dtype=str, keep_default_na=False)
        headers = raw.iloc[0].str.strip()
        if headers.duplicated().any():
            raise ValueError("Duplicate tension export header")
        if (headers == "").any() or len(raw) < 2:
            raise ValueError("Expected named columns and tension samples")
        data = raw.iloc[1:].set_axis(headers, axis="columns").apply(pd.to_numeric)
        finite_values("time and tension", data.to_numpy())
        return data

    def read_csv(
        self, source: Union[str, Path, "io.StringIO"]
    ) -> Dict[str, np.ndarray]:
        """Read finite time and tension columns with unique line identifiers.

        Args:
            source: Path string, Path object, or file-like object (StringIO).

        Returns:
            Dictionary mapping line name to 1-D numpy array of tension values.

        Raises:
            ValueError: If no time column is detected.
        """
        df = self._read_csv_frame(source)
        return self._parse_dataframe(df)

    def read_csv_with_time(
        self, source: Union[str, Path, "io.StringIO"]
    ) -> Tuple[np.ndarray, Dict[str, np.ndarray]]:
        """Read a CSV path or stream with distinct tension lines in kN.

        Require finite samples and strictly increasing time in seconds.

        Returns:
            (time_s, tensions_kN): the time column and line name -> tension.

        Raises:
            ValueError: If the time header does not state ``(s)``, a tension
                header does not state ``(kN)``, or time does not increase.
        """
        df = self._read_csv_frame(source)
        time_col = self._find_time_column(list(df.columns))
        if time_col is None:
            raise ValueError(
                "No time column found. Expected a column containing 'Time' or 'time'."
            )
        if "(s)" not in time_col:
            raise ValueError(
                f"time column {time_col!r} does not state its unit as (s)"
            )
        unstated = [c for c in df.columns if c != time_col and "(kN)" not in c]
        if unstated:
            raise ValueError(
                "tension columns must state their unit as (kN): "
                + ", ".join(map(str, unstated))
            )
        time_s = df[time_col].to_numpy(dtype=float)
        if len(time_s) < 2 or np.any(np.diff(time_s) <= 0.0):
            raise ValueError("time (s) must be finite and strictly increasing")
        return time_s, self._parse_dataframe(df)

    def read_xlsx(
        self, source: Union[str, Path], sheet_name: Union[str, int] = 0
    ) -> Dict[str, np.ndarray]:
        """Read tension time histories from an Excel workbook.

        Args:
            source: Path to .xlsx file.
            sheet_name: Sheet name or index (default 0).

        Returns:
            Dictionary mapping line name to 1-D numpy array of tension values.

        Raises:
            ValueError: If no time column is detected.
        """
        df = pd.read_excel(source, sheet_name=sheet_name)
        return self._parse_dataframe(df)

    # ------------------------------------------------------------------
    # Internal helpers
    # ------------------------------------------------------------------

    def _parse_dataframe(self, df: pd.DataFrame) -> Dict[str, np.ndarray]:
        """Extract line tensions from a DataFrame.

        Args:
            df: Time and one or more finite numeric tension columns.

        Returns:
            Dict of line_name -> tension array.

        Raises:
            ValueError: If no time column found.
        """
        columns = list(df.columns)
        time_col = self._find_time_column(columns)
        if time_col is None:
            raise ValueError(
                "No time column found. "
                "Expected a column containing 'Time' or 'time'."
            )
        if len(columns) < 2:
            raise ValueError("Expected at least one tension column")
        result: Dict[str, np.ndarray] = {}
        for col in columns:
            if col == time_col:
                continue
            line_name = self.parse_line_name(col)
            if line_name in result:
                raise ValueError(f"Duplicate tension line {line_name!r}")
            result[line_name] = finite_values(line_name, df[col])
        return result

    def _find_time_column(self, columns: list) -> Optional[str]:
        """Return the first column whose name suggests it contains time data."""
        for col in columns:
            for keyword in self._TIME_KEYWORDS:
                if keyword in col:
                    return col
        return None

    def parse_line_name(self, column_name: str) -> str:
        """Extract mooring line identifier from a column header.

        E.g. 'Line3 Effective Tension (kN)' -> 'Line3'.
        Bare column names without the descriptor pass through unchanged.

        Args:
            column_name: Raw CSV column header.

        Returns:
            Clean line identifier string.
        """
        idx = column_name.find(self._TENSION_SUFFIX)
        if idx > 0:
            return column_name[:idx].strip()
        return column_name.strip()


# ---------------------------------------------------------------------------
# Rainflow cycle counting (ASTM E1049)
# ---------------------------------------------------------------------------

class RainflowFatigue:
    """ASTM E1049 rainflow cycle counting for tension time histories.

    Uses the shared structural kernel.  Half-cycles from incomplete
    sequences are counted with weight 0.5.
    """

    def repeated_cycles(self, tension):
        """Close the repeated block at a maximum (NASA CR-189670, p. 17).

        Tension is a 1-D history of at least two finite real samples in kN.
        Every sample must be observed, including the closing sample.
        """
        data = finite_values("tension", tension)
        if data.ndim != 1 or len(data) < 2:
            raise ValueError("A repeated history needs at least two finite samples")
        peak = int(np.argmax(data))
        return self.count_cycles(np.concatenate((data[peak:], data[:peak + 1])))

    def count_cycles(
        self, tension: np.ndarray
    ) -> Tuple[np.ndarray, np.ndarray]:
        """Extract stress/tension cycles via rainflow counting.

        Args:
            tension: 1-D array of tension values (kN).

        Returns:
            Tuple (ranges, counts):
                ranges: Unique tension ranges extracted.
                counts: Corresponding cycle counts (sum ~ n_full_cycles).
        """
        data = np.asarray(tension, dtype=float)
        if len(data) < 2:
            return np.array([]), np.array([])

        reversals = self._extract_reversals(data)
        if len(reversals) < 2:
            return np.array([]), np.array([])

        raw_cycles = self._rainflow_algorithm(reversals)
        return self._aggregate(raw_cycles)

    # ------------------------------------------------------------------
    # Internal helpers
    # ------------------------------------------------------------------

    @staticmethod
    def _extract_reversals(data: np.ndarray) -> np.ndarray:
        """Return peaks and valleys of the time series."""
        return np.array(extract_reversals(data)[0], dtype=float)

    @staticmethod
    def _rainflow_algorithm(
        reversals: np.ndarray,
    ) -> list:
        """Stack-based ASTM E1049 algorithm.

        Returns list of (range, count) pairs where count is 0.5 or 1.0.
        """
        return [
            (cycle.range_value, cycle.count)
            for cycle in count_reversals(reversals, range(len(reversals)))
        ]

    @staticmethod
    def _aggregate(
        raw_cycles: list,
    ) -> Tuple[np.ndarray, np.ndarray]:
        """Aggregate (range, count) pairs by unique range value."""
        if not raw_cycles:
            return np.array([]), np.array([])

        acc: Dict[float, float] = {}
        for rng, cnt in raw_cycles:
            # Exact range: a key rounded to 8 decimals lowered ranges and
            # dropped those below 5e-9 in the input unit (PRO-108).
            key = rng
            acc[key] = acc.get(key, 0.0) + cnt

        # Remove zero-range entries
        acc = {k: v for k, v in acc.items() if k > 0.0}
        if not acc:
            return np.array([]), np.array([])

        sorted_items = sorted(acc.items())
        ranges = np.array([it[0] for it in sorted_items], dtype=float)
        counts = np.array([it[1] for it in sorted_items], dtype=float)
        return ranges, counts


# ---------------------------------------------------------------------------
# Miner's rule damage accumulation
# ---------------------------------------------------------------------------

class MinersRuleDamage:
    """Linear damage accumulation per Miner's rule.

    D = sum( n_i / N_i )  where N_i = K / S_i^m.
    """

    def __init__(self, sn_curve: SNcurve) -> None:
        """Initialise with an S-N curve.

        Args:
            sn_curve: SNcurve instance defining K and m.
        """
        self.sn_curve = sn_curve

    def compute(
        self, ranges: np.ndarray, counts: np.ndarray
    ) -> float:
        """Compute cumulative Miner's damage.

        Args:
            ranges: Array of tension/stress ranges.
            counts: Array of cycle counts corresponding to each range.

        Returns:
            Scalar damage ratio D (dimensionless).

        Raises:
            ValueError: when ranges and counts differ in length, or hold a
                negative or non-finite value.
        """
        ranges, counts = _paired_cycles(ranges, counts)
        if ranges.size == 0:
            return 0.0

        total_damage = 0.0
        for s, n in zip(ranges, counts):
            n_fail = self.sn_curve.cycles_to_failure(float(s))
            if math.isinf(n_fail):
                continue
            total_damage += float(n) / n_fail
        return total_damage


# ---------------------------------------------------------------------------
# Sourced curve, nominal stress and duration helpers (#4968)
# ---------------------------------------------------------------------------

def _paired_cycles(ranges, counts) -> Tuple[np.ndarray, np.ndarray]:
    """Return ranges and counts as 1-D float arrays of one length, each finite and >= 0."""
    ranges = non_negative_values("ranges", ranges).reshape(-1)
    counts = non_negative_values("counts", counts).reshape(-1)
    if ranges.shape != counts.shape:
        raise ValueError(
            f"ranges and counts must have the same length, got {ranges.size} and {counts.size}"
        )
    return ranges, counts


def _positive(value: float, name: str) -> float:
    if isinstance(value, (bool, np.bool_)):
        raise ValueError(f"{name} must be a positive finite number")
    value = float(value)
    if not math.isfinite(value) or value <= 0.0:
        raise ValueError(f"{name} must be a positive finite number, got {value}")
    return value


def _sourced_curve(curve: Union[MooringCurve, str, "SNcurve"]) -> MooringCurve:
    """Return a DNV-OS-E301 stress-range curve; refuse every other curve."""
    if isinstance(curve, str):
        if curve not in MOORING_CURVES:
            raise ValueError(f"unknown mooring curve {curve!r}")
        curve = MOORING_CURVES[curve]
    if isinstance(curve, SNcurve):
        raise ValueError(
            f"S-N curve {curve.name!r} has no established source or load variable "
            "(#5101, #4968). Use a DNV-OS-E301 stress-range curve from "
            "digitalmodel.mooring_fatigue.curves.MOORING_CURVES"
        )
    if not isinstance(curve, MooringCurve):
        raise ValueError("sn_curve must be a MooringCurve or its curve_id")
    if curve.load_variable != STRESS_RANGE or curve.intercept is None:
        raise ValueError(
            f"{curve.curve_id} is a tension-ratio curve; this route takes a nominal "
            "stress range in MPa. Use the mooring_fatigue workflow for API RP 2SK"
        )
    return curve


def nominal_area_mm2(curve: MooringCurve, nominal_diameter_mm: float) -> float:
    """Nominal area for the stress range: DNV-OS-E301 (October 2008) Ch.2 Sec.2 F102.

    Two bars, ``2 * pi * d**2 / 4``, for chain; ``pi * d**2 / 4`` for wire rope.
    """
    d = _positive(nominal_diameter_mm, "nominal_diameter_mm")
    if curve.material == CHAIN:
        return 2.0 * math.pi * d**2 / 4.0
    if curve.material == STEEL_WIRE:
        return math.pi * d**2 / 4.0
    raise ValueError(f"no nominal area for material {curve.material}")


def history_damage(
    curve: MooringCurve,
    area_mm2: float,
    ranges_kN: np.ndarray,
    counts: np.ndarray,
) -> float:
    """Miner damage of one history: tension ranges in kN, nominal area in mm2.

    The area must be a positive finite number, and ranges and counts must be of
    one length with every value finite and >= 0; otherwise ValueError.
    """
    area_mm2 = _positive(area_mm2, "area_mm2")
    ranges_kN, counts = _paired_cycles(ranges_kN, counts)
    curve = _sourced_curve(curve)
    if ranges_kN.size == 0:
        return 0.0
    stress_MPa = ranges_kN * 1000.0 / area_mm2
    cycles = curve.cycles(stress_MPa)
    return float(np.sum(counts / cycles))


# ---------------------------------------------------------------------------
# Scatter diagram weighted fatigue
# ---------------------------------------------------------------------------

class ScatterDiagramFatigue:
    """Compute sea-state-weighted fatigue damage from a scatter diagram.

    D_total = sum_i( p_i * D_i )

    where p_i is the occurrence probability of sea state (Hs_i, Tp_i)
    and D_i is the Miner's damage computed from the tension history for
    that sea state, scaled from the history's duration to the design life.
    """

    _PROB_TOLERANCE = 0.02  # allow 2 % rounding in scatter table

    def __init__(self, sn_curve: Union[MooringCurve, str]) -> None:
        """Initialise with a DNV-OS-E301 curve (or its curve_id).

        The curve is checked when ``compute`` runs; the legacy ``SNcurve``
        constants are refused there.
        """
        self.sn_curve = sn_curve
        self._rf = RainflowFatigue()

    def compute(
        self,
        scatter: pd.DataFrame,
        tension_per_seastate_kN: Dict[Tuple[float, float], Dict[str, np.ndarray]],
        *,
        history_duration_s: Union[float, Dict[Tuple[float, float], float]],
        design_life_years: float,
        nominal_diameter_mm: float,
    ) -> Dict[str, float]:
        """Design-life damage per mooring line, weighted by the scatter diagram.

        ``D = sum_i p_i * D_i * T_D / T_i``: D_i is the Miner damage of the
        history of sea state i, T_i its duration in seconds and T_D the design
        life in seconds (DNV-OS-E301 (October 2008) Ch.2 Sec.2 F103).

        Args:
            scatter: DataFrame with columns ['Hs', 'Tp', 'probability'].
            tension_per_seastate_kN: Dict keyed by (Hs, Tp) to a dict of
                line_name -> effective tension history in kN.
            history_duration_s: Duration of each history in seconds; one value
                for all sea states or a dict keyed by (Hs, Tp).
            design_life_years: Design life in years (365.25 days).
            nominal_diameter_mm: Nominal chain or rope diameter in mm.

        Returns:
            Dict mapping line name to the damage over the design life.

        Raises:
            ValueError: If probabilities do not sum to approximately 1.0, the
                curve is not a sourced stress-range curve, or an input is not
                positive and finite.
            KeyError: If a (Hs, Tp) bin from the scatter is absent from
                tension_per_seastate_kN or history_duration_s.
        """
        curve = _sourced_curve(self.sn_curve)
        area_mm2 = nominal_area_mm2(curve, nominal_diameter_mm)
        design_life_s = _positive(design_life_years, "design_life_years") * SECONDS_PER_YEAR

        probabilities = scatter["probability"].to_numpy(dtype=float)
        if not np.all((probabilities >= 0) & (probabilities <= 1)):
            raise ValueError("Each probability must be finite and in [0, 1]")
        prob_sum = float(probabilities.sum())
        if abs(prob_sum - 1.0) > self._PROB_TOLERANCE:
            raise ValueError(
                f"Scatter diagram probabilities sum to {prob_sum:.4f}; "
                "expected ~1.0."
            )

        weighted: Dict[str, float] = {}

        for _, row in scatter.iterrows():
            hs = float(row["Hs"])
            tp = float(row["Tp"])
            prob = float(row["probability"])
            if prob == 0:
                continue
            key = (hs, tp)

            if key not in tension_per_seastate_kN:
                raise KeyError(
                    f"No tension data for sea state (Hs={hs}, Tp={tp})."
                )
            if isinstance(history_duration_s, dict):
                if key not in history_duration_s:
                    raise KeyError(
                        f"No history duration for sea state (Hs={hs}, Tp={tp})."
                    )
                duration_s = history_duration_s[key]
            else:
                duration_s = history_duration_s
            duration_s = _positive(duration_s, "history_duration_s")

            line_tensions = tension_per_seastate_kN[key]
            if not line_tensions or (weighted and line_tensions.keys() != weighted.keys()):
                raise ValueError("Every occupied sea state must cover the same lines")
            for line_name, tension in line_tensions.items():
                ranges_kN, counts = self._rf.repeated_cycles(tension)
                damage = history_damage(curve, area_mm2, ranges_kN, counts)
                weighted[line_name] = weighted.get(line_name, 0.0) + (
                    prob * damage * design_life_s / duration_s
                )

        return weighted


# ---------------------------------------------------------------------------
# Result dataclass
# ---------------------------------------------------------------------------

@dataclass
class MooringLineResult:
    """Fatigue analysis result for a single mooring line.

    Attributes:
        line_name: Identifier string for the mooring line.
        damage: Miner's damage ratio (dimensionless).
        fatigue_life_years: Estimated fatigue life in years.
        inspection_interval_years: Recommended inspection interval.
        design_life_exceeded: True when damage ratio > 1.0.
    """

    line_name: str
    damage: float
    fatigue_life_years: float
    inspection_interval_years: float
    design_life_exceeded: bool
    basis: Dict[str, object] = field(default_factory=dict)


# ---------------------------------------------------------------------------
# Fatigue life report builder
# ---------------------------------------------------------------------------

class FatigueLifeReport:
    """Convert Miner's damage ratios to fatigue life and inspection intervals.

    Fatigue life [years] = design_life_years / damage_ratio
    Inspection interval [years] = fatigue_life / safety_factor
    """

    def __init__(
        self,
        design_life_years: float,
        inspection_interval_safety_factor: float,
    ) -> None:
        """Initialise report builder.

        Args:
            design_life_years: Target design life in years.
            inspection_interval_safety_factor: Divisor applied to fatigue
                life to obtain the inspection interval. No code value is
                assumed; the caller states it.
        """
        self.design_life_years = _positive(design_life_years, "design_life_years")
        self.safety_factor = _positive(
            inspection_interval_safety_factor, "inspection_interval_safety_factor"
        )

    def build(
        self,
        damages: Dict[str, float],
        basis: Optional[Dict[str, object]] = None,
    ) -> Dict[str, MooringLineResult]:
        """Build fatigue life report for all mooring lines.

        Args:
            damages: Dict mapping line name to Miner's damage ratio
                (computed over the design life).

        Returns:
            Dict mapping line name to MooringLineResult.
        """
        results: Dict[str, MooringLineResult] = {}
        for line_name, damage in damages.items():
            if damage <= 0.0:
                fatigue_life = math.inf
                inspection_interval = math.inf
            else:
                fatigue_life = self.design_life_years / damage
                inspection_interval = fatigue_life / self.safety_factor

            results[line_name] = MooringLineResult(
                line_name=line_name,
                damage=damage,
                fatigue_life_years=fatigue_life,
                inspection_interval_years=inspection_interval,
                design_life_exceeded=(not within_limit(damage, 1.0)),
                basis=dict(basis or {}),
            )
        return results


# ---------------------------------------------------------------------------
# Top-level convenience function
# ---------------------------------------------------------------------------

def compute_fatigue_life(
    tension_csv: Optional[Union[str, Path, "io.StringIO"]],
    sn_curve: Union[MooringCurve, str],
    *,
    design_life_years: float,
    nominal_diameter_mm: float,
    inspection_interval_safety_factor: float,
    scatter_diagram: Optional[pd.DataFrame] = None,
    tension_per_seastate_kN: Optional[
        Dict[Tuple[float, float], Dict[str, np.ndarray]]
    ] = None,
    history_duration_s: Optional[
        Union[float, Dict[Tuple[float, float], float]]
    ] = None,
) -> Dict[str, MooringLineResult]:
    """Compute CALM buoy mooring fatigue life.

    Two operating modes:

    1. **Single sea state** — provide *tension_csv* only. Its headers state
       ``Time (s)`` and ``... (kN)``; the history duration is the last time
       less the first. The history is taken to repeat for the design life.

    2. **Scatter diagram** — provide *scatter_diagram*,
       *tension_per_seastate_kN* and *history_duration_s*; *tension_csv*
       should be None. Damage is weighted by sea-state occurrence probability.

    The fatigue life in years is ``T / (D_history * SECONDS_PER_YEAR)`` for one
    history of T seconds, so it is proportional to the stated duration.

    Args:
        tension_csv: Path or file-like object containing OrcaFlex tension
            export (CSV format).  Pass None when using scatter mode.
        sn_curve: DNV-OS-E301 stress-range curve (``MooringCurve`` or its
            ``curve_id``). ``CHAIN_SN_SEAWATER`` and ``WIRE_ROPE_SN_SEAWATER``
            are refused.
        design_life_years: Design life in years (365.25 days).
        nominal_diameter_mm: Nominal chain or rope diameter in mm.
        inspection_interval_safety_factor: Divisor on fatigue life for the
            inspection interval; stated by the caller.
        scatter_diagram: Optional DataFrame with columns
            ['Hs', 'Tp', 'probability'].
        tension_per_seastate_kN: Optional dict keyed by (Hs, Tp) to a dict
            of line_name -> tension history in kN.
        history_duration_s: Duration of each scatter-mode history in seconds.

    Returns:
        Dict mapping line name to MooringLineResult; ``damage`` is the damage
        over the design life and ``basis`` states curve, area and duration.

    Raises:
        ValueError: If neither tension_csv nor scatter_diagram is provided,
            or an input is missing, unsourced or out of range.
    """
    if tension_csv is None and scatter_diagram is None:
        raise ValueError(
            "Either tension_csv or (scatter_diagram + tension_per_seastate_kN) "
            "must be provided."
        )

    curve = _sourced_curve(sn_curve)
    area_mm2 = nominal_area_mm2(curve, nominal_diameter_mm)
    report_builder = FatigueLifeReport(
        design_life_years=design_life_years,
        inspection_interval_safety_factor=inspection_interval_safety_factor,
    )
    basis: Dict[str, object] = {
        "curve": curve.curve_id,
        "standard": curve.standard,
        "edition": curve.edition,
        "clause": curve.clause,
        "load_variable": STRESS_RANGE,
        "nominal_diameter_mm": float(nominal_diameter_mm),
        "nominal_area_mm2": area_mm2,
        "nominal_area_clause": NOMINAL_AREA_CLAUSE,
        "design_life_years": report_builder.design_life_years,
        "seconds_per_year": SECONDS_PER_YEAR,
        "assumption": DURATION_ASSUMPTION,
    }

    if scatter_diagram is not None:
        if tension_per_seastate_kN is None or history_duration_s is None:
            raise ValueError(
                "scatter mode needs tension_per_seastate_kN and history_duration_s"
            )
        calc = ScatterDiagramFatigue(sn_curve=curve)
        damages = calc.compute(
            scatter_diagram,
            tension_per_seastate_kN,
            history_duration_s=history_duration_s,
            design_life_years=design_life_years,
            nominal_diameter_mm=nominal_diameter_mm,
        )
        basis["history_duration_s"] = history_duration_s
        return report_builder.build(damages, basis)

    if history_duration_s is not None:
        raise ValueError(
            "single sea-state mode takes the duration from the Time (s) column; "
            "do not give history_duration_s"
        )
    time_s, line_tensions = OrcaFlexTensionReader().read_csv_with_time(tension_csv)
    duration_s = float(time_s[-1] - time_s[0])
    design_life_s = report_builder.design_life_years * SECONDS_PER_YEAR

    rf = RainflowFatigue()
    damages: Dict[str, float] = {}
    for line_name, tension in line_tensions.items():
        ranges_kN, counts = rf.repeated_cycles(tension)
        history = history_damage(curve, area_mm2, ranges_kN, counts)
        damages[line_name] = history * design_life_s / duration_s

    basis["history_duration_s"] = duration_s
    return report_builder.build(damages, basis)
