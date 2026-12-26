from math import isfinite, log10

# Third party imports
import pandas as pd
from assetutilities.common.yml_utilities import WorkingWithYAML

# Reader imports
from digitalmodel.common.validate import non_negative
from digitalmodel.signal_processing.time_series.time_series_components import TimeSeriesComponents

wwy = WorkingWithYAML()
# TimeSeriesAnalysis is the router and has no count_cycles; the ASTM E1049
# rainflow count lives on TimeSeriesComponents (#785).
tsa = TimeSeriesComponents()


def trace_count(name, value):
    """Validate repetitions before a nonzero count can round to zero."""
    count = non_negative(name, value)
    if count == 0 and value != 0:
        raise ValueError(f"{name} is too small to represent")
    return count


class FatigueAnalysis:
    """Fatigue damage analysis using S-N curves and rainflow cycle counting.

    Supports damage calculation from direct S-N data inputs and from
    time-domain stress traces via rainflow counting.
    """

    def __init__(self):
        """Initialize FatigueAnalysis."""
        pass

    def router(self, cfg):
        """Route fatigue analysis to the appropriate calculation method.

        Args:
            cfg: Configuration dictionary with 'inputs' containing
                'calculation_type' and 'stress_input' keys.

        Returns:
            dict: Updated configuration with fatigue analysis results.

        Raises:
            NotImplementedError: If 'orcaflex' or 'abaqus' software is specified.
            Exception: If stress_input is not 'sn' or 'timetrace'.
        """
        if "software" in cfg["inputs"]:
            if cfg["inputs"]["software"] == "orcaflex":
                raise NotImplementedError
            elif cfg["inputs"]["software"] == "abaqus":
                raise NotImplementedError
        if cfg["inputs"]["calculation_type"] == "damage":
            if cfg["inputs"]["stress_input"] == "timetrace":
                cfg = self.damage_from_timetrace(cfg)
            elif cfg["inputs"]["stress_input"] == "sn":
                cfg = self.damage_from_sn_data(cfg)
            else:
                raise Exception("Only SN and timetrace data inputs are supported")

        return cfg

    def damage_from_sn_data(self, cfg):
        """Calculate cumulative fatigue damage from S-N data pairs.

        Args:
            cfg: Configuration dictionary with 'inputs.SN' list of
                stress-cycle pairs and fatigue curve specification.

        Returns:
            dict: Updated configuration with 'fatigue_analysis.damage' result.
        """
        fatigue_curve = self.get_fatigue_curve(cfg)
        damage = 0
        for sn in cfg["inputs"]["SN"]:
            s = non_negative("s", sn["s"])
            n = non_negative("n_cycles", sn["n_cycles"])
            N = self.get_cycles_to_failure(fatigue_curve, s)
            damage += n / N

        cfg.update({"fatigue_analysis": {"damage": damage, "inputs_not_used": _sn_not_used(cfg)}})

        return cfg

    def damage_from_rainflow_cycles(self, rainflow_df, fatigue_curve):
        """Calculate cumulative damage from rainflow-counted stress cycles.

        Args:
            rainflow_df: DataFrame with 'range' and 'count' columns from
                rainflow cycle counting.
            fatigue_curve: Dictionary with 'a1' and 'm1' S-N curve parameters.

        Returns:
            float: Cumulative fatigue damage (Miner's rule summation).
        """
        damage = 0
        for index, row in rainflow_df.iterrows():
            s = non_negative("range", row["range"])
            n = non_negative("count", row["count"])
            try:
                N = self.get_cycles_to_failure(fatigue_curve, s)
            except (OverflowError, ZeroDivisionError) as exc:
                raise ValueError("Cannot represent cycles to failure") from exc
            if not isfinite(N) or N <= 0:
                raise ValueError("Expected finite positive cycles to failure")
            damage += n / N

        return damage

    def damage_from_timetrace(self, cfg):
        """Calculate fatigue damage from stress time traces.

        Performs rainflow counting on each timetrace and accumulates damage.

        Args:
            cfg: Configuration dictionary with 'inputs.timetraces' list.

        Returns:
            dict: Updated configuration with 'fatigue_analysis' results.
        """
        fatigue_curve = self.get_fatigue_curve(cfg)
        damage = 0
        cfg_timetraces = cfg["inputs"]["timetraces"].copy()
        if not cfg_timetraces:
            raise ValueError("inputs.timetraces requires at least one trace")
        for index, timetrace in enumerate(cfg_timetraces):
            s_trace = timetrace["s_trace"]
            if not hasattr(s_trace, "__len__"):
                s_trace = list(s_trace)
            if len(s_trace) < 2:
                raise ValueError(f"inputs.timetraces[{index}].s_trace requires at least two samples")
            # The count multiplies the trace damage: a negative, NaN, infinite
            # or non-numeric count would give a false result (#5913 follow-up).
            n_traces = trace_count(f"inputs.timetraces[{index}].n_traces", timetrace["n_traces"])
            rainflow_df, rainflow_dict = self.get_rainflow_from_timetrace(s_trace)
            timetrace.update({"rainflow": rainflow_dict})

            damage_timetrace = self.damage_from_rainflow_cycles(
                rainflow_df, fatigue_curve
            )
            damage_n_timetraces = damage_timetrace * n_traces
            timetrace.update(
                {
                    "damage": {
                        "timetrace": float(damage_timetrace),
                        "n_timetraces": float(damage_n_timetraces),
                    }
                }
            )

            damage += damage_n_timetraces
            if not isfinite(damage) or (damage_n_timetraces == 0 and n_traces and damage_timetrace):
                raise ValueError(f"Cannot represent fatigue damage at timetrace {index}")

        cfg.update(
            {
                "fatigue_analysis": {
                    "total_damage": float(damage),
                    "timetraces": cfg_timetraces.copy(),
                }
            }
        )

        return cfg

    def get_cycles_to_failure(self, fatigue_curve, s):
        """Calculate cycles to failure for a given stress range using S-N curve.

        Args:
            fatigue_curve: S-N curve parameters from a CSV row or a single
                power law with 'a1' and 'm1'. Slopes are used as magnitudes.
                A multi-slope row is read in one of two conventions: the
                legacy archive encoding, identified by its 1 MPa checkpoint,
                or log10 intercepts under the 'Log a~' headings whose branches
                meet at each tabulated knee (see ``_log10_branch_laws``).
            s: Stress range in the same units as the curve (MPa for the CSV).

        Returns:
            float: Number of cycles to failure (N).

        Raises:
            ValueError: A multi-slope row matches neither convention.
        """
        stress = float(s)
        laws = _branch_laws(fatigue_curve)
        a, m = laws[0]
        for next_a, next_m in laws[1:]:
            # Rounded coefficients need not meet at the tabulated knee.
            # Switching at their intersection keeps life continuous.
            intersection = (a / next_a) ** (1 / (m - next_m))
            if stress >= intersection:
                break
            a, m = next_a, next_m
        return a * stress ** -m

    def get_fatigue_curve(self, cfg):
        """Retrieve the specified fatigue curve from the fatigue data.

        Args:
            cfg: Configuration with 'inputs.fatigue_curve' label.

        Returns:
            dict: Fatigue curve parameters as a dictionary.
        """
        fatigue_curve_data = self.get_fatigue_curve_data(cfg)
        fatigue_curve_df = fatigue_curve_data[
            fatigue_curve_data["Curve Label"] == cfg["inputs"]["fatigue_curve"]
        ]
        fatigue_curve = fatigue_curve_df.to_dict("records")[0]

        return fatigue_curve

    def get_fatigue_curve_data(self, cfg):
        """Load fatigue curve data from a CSV file.

        Args:
            cfg: Configuration with 'fatigue_data.io' file path.

        Returns:
            pd.DataFrame: DataFrame containing fatigue curve data.
        """

        if cfg["fatigue_data"]["csv"]:
            fatigue_data_file = cfg["fatigue_data"]["io"]

        library_name = "digitalmodel"
        library_cfg = {"filename": fatigue_data_file, "library_name": library_name}

        fatigue_data_file = wwy.get_library_filename(library_cfg)
        fatigue_curve_data = pd.read_csv(fatigue_data_file)

        return fatigue_curve_data

    def get_default_sn_cfg(self):
        """Get default configuration for S-N based fatigue analysis.

        Returns:
            dict: Default configuration dictionary for S-N damage calculation.
        """
        default_cfg = {
            "basename": "fatigue_analysis",
            "inputs": {
                "calculation_type": "damage",
                "stress_input": "sn",
                "SN": [{"s": 2000000, "n_cycles": 1, "thickness": 15}],
                "fatigue_curve": "DnV 2005 C2 Seawater CP",
            },
            "fatigue_data": {
                "csv": True,  # True
                "io": "tests/test_data/fatigue_analysis/fatigue_data.csv",
            },
        }

        return default_cfg

    def get_default_timetrace_cfg(self):
        """Get default configuration for timetrace-based fatigue analysis.

        Returns:
            dict: Default configuration dictionary for timetrace damage calculation.
        """
        default_cfg = {
            "basename": "fatigue_analysis",
            "inputs": {
                "calculation_type": "damage",
                "stress_input": "timetrace",
                "timetraces": [
                    {
                        "s_trace": [
                            -7565518.75,
                            23879775.0,
                            -7565518.75,
                            23879775.0,
                            -7565518.75,
                            23879775.0,
                        ],
                        "n_traces": 1,
                        "thickness": 15,
                    }
                ],
                "fatigue_curve": "DnV 2005 C2 Seawater CP",
            },
            "fatigue_data": {
                "csv": True,  # True
                "io": "tests/test_data/fatigue_analysis/fatigue_data.csv",
            },
        }

        return default_cfg

    def get_rainflow_from_timetrace(self, timetrace):
        """Perform rainflow cycle counting on a stress timetrace.

        Args:
            timetrace: List of stress values forming the time trace.

        Returns:
            tuple: A pair of (rainflow_df, rainflow_dict) containing the
                cycle counting results as DataFrame and dictionary.
        """
        rainflow_df, rainflow_dict = tsa.count_cycles(timetrace)

        return rainflow_df, rainflow_dict


#: Knee columns of the S-N CSV after branch 1, 2 and 3: (cycles, stress in MPa).
_KNEE_COLUMNS = (
    ("Transfer Cycles 1", "Transfer Stress 1 (Mpa)"),
    ("Transfer Cycles 2", "Transfer Stress 2 (Mpa)"),
    ("Cycles at Fatigue Limit", "CAFL (Mpa)"),
)

#: Allowed disagreement in log10 N at a knee and between "a1" and "Log a1~".
#: Intercepts tabulated to three decimals carry up to 0.0005 rounding each, so
#: two branches can differ by up to 0.001 at their stated knee.
_KNEE_TOLERANCE_LOG10_N = 0.001


def _has_legacy_checkpoint(curve):
    """The archive records N at 1 MPa equal to its linear second intercept."""
    return (
        curve.get("Low Stress Range(Mpa)") == 1
        and curve.get("N - Low Stress Range") == curve.get("Log a2~")
    )


def _legacy_branch_laws(curve, slope_count):
    """Decode the archive encoding: linear intercepts, second slope as 10**m2."""
    laws = [(curve["a1"], abs(curve["m1"]))]
    for branch in range(2, slope_count + 1):
        next_a = float(curve[f"Log a{branch}~"])
        next_m = float(curve[f"m{branch}"])
        # Only the second slope is exported as 10**slope.
        next_m = abs(log10(next_m)) if branch == 2 else abs(next_m)
        laws.append((next_a, next_m))
    return laws


def _finite_field(curve, column):
    try:
        value = float(curve[column])
    except (KeyError, TypeError, ValueError):
        raise ValueError(f"multi-slope S-N row lacks a numeric {column!r}") from None
    if not isfinite(value):
        raise ValueError(f"multi-slope S-N row has a non-finite {column!r}")
    return value


def _log10_branch_laws(curve, slope_count):
    """Read log10 intercepts and verify each active branch at its knee.

    Each knee's cycle count and stress must be stated, every slope must be
    positive, and both adjoining branches must give log10 of the stated cycle
    count at the stated stress within ``_KNEE_TOLERANCE_LOG10_N``. A sentinel
    slope (for example the archive's 100000) or a linear intercept under a
    "Log a" heading fails this check, so it never becomes an active branch.
    """
    a1 = _finite_field(curve, "a1")
    log_a1 = _finite_field(curve, "Log a1~")
    if a1 <= 0 or abs(log10(a1) - log_a1) > _KNEE_TOLERANCE_LOG10_N:
        raise ValueError("multi-slope S-N row: 'Log a1~' is not log10 of 'a1'")
    log_laws = [(log_a1, abs(_finite_field(curve, "m1")))]
    for branch in range(2, slope_count + 1):
        log_a = _finite_field(curve, f"Log a{branch}~")
        m = _finite_field(curve, f"m{branch}")
        if m <= 0:
            raise ValueError(f"multi-slope S-N row: m{branch} must be positive")
        cycles_column, stress_column = _KNEE_COLUMNS[branch - 2]
        knee_cycles = _finite_field(curve, cycles_column)
        knee_stress = _finite_field(curve, stress_column)
        if knee_cycles <= 0 or knee_stress <= 0:
            raise ValueError(f"multi-slope S-N row: knee {branch - 1} must be positive")
        log_n, log_s = log10(knee_cycles), log10(knee_stress)
        for side, (law_log_a, law_m) in (("upper", log_laws[-1]), ("lower", (log_a, m))):
            if abs(law_log_a - law_m * log_s - log_n) > _KNEE_TOLERANCE_LOG10_N:
                raise ValueError(
                    f"multi-slope S-N row: {side} branch misses knee {branch - 1} "
                    f"({knee_cycles:g} cycles at {knee_stress:g} MPa) by more than "
                    f"{_KNEE_TOLERANCE_LOG10_N} in log10 N"
                )
        if m == log_laws[-1][1]:
            raise ValueError(f"multi-slope S-N row: m{branch} repeats the previous slope")
        log_laws.append((log_a, m))
    return [(a1, log_laws[0][1])] + [(10**log_a, m) for log_a, m in log_laws[1:]]


def _branch_laws(curve):
    """Return [(A, m), ...] with N = A * S**-m for each branch, high stress first."""
    slope_count = int(curve.get("# of Slopes", 1))
    if slope_count <= 1:
        return [(curve["a1"], abs(curve["m1"]))]
    if _has_legacy_checkpoint(curve):
        return _legacy_branch_laws(curve, slope_count)
    if "Log a1~" not in curve or _KNEE_COLUMNS[0][0] not in curve:
        raise ValueError(
            "Unsupported multi-slope intercept convention: missing legacy checkpoint "
            "and no log10 intercepts with stated knees"
        )
    return _log10_branch_laws(curve, slope_count)


# The S-N damage applies no thickness correction: the S-N curve rows give no
# thickness exponent or reference thickness, so a supplied thickness changes
# no result (#5415).
_SN_NOT_USED = {
    "thickness": (
        "not read: no thickness correction is applied; the S-N curve row gives "
        "no thickness exponent or reference thickness"
    ),
}


def _sn_not_used(cfg):
    """Entries of ``inputs.SN`` that the S-N damage does not read (#5415)."""
    from digitalmodel.common.workflow_inputs import inputs_not_used

    not_used = []
    for index, sn in enumerate(cfg["inputs"]["SN"]):
        not_used += inputs_not_used(f"inputs.SN[{index}]", sn, _SN_NOT_USED)
    return not_used
