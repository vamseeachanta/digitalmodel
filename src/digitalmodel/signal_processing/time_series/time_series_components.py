"""
DEPRECATED: This module is being replaced by digitalmodel.signal_processing.signal_analysis

Please migrate to the new signal analysis module:
- RainflowCounter for rainflow counting
- SpectralAnalyzer for FFT/spectral analysis
- FatigueDamageCalculator for fatigue calculations

See migration guide: docs/migration/signal_analysis_migration.md
"""

# Standard library imports
import array
import collections.abc
import logging
import math
import numbers
import os
import warnings
from decimal import Decimal
from fractions import Fraction
from itertools import pairwise
from numbers import Real

# Issue deprecation warning
warnings.warn(
    "TimeSeriesComponents is deprecated. Use digitalmodel.signal_processing.signal_analysis instead",
    DeprecationWarning,
    stacklevel=2
)

# Third party imports
import numpy as np
import pandas as pd
import rainflow
import scipy.fftpack
import scipy.integrate
from assetutilities.common.data import PandasChainedAssignent
from assetutilities.common.data_management import DataManagement
from assetutilities.common.utilities import is_file_valid_func
from assetutilities.common.visualization.visualization_templates_matplotlib import (
    VisualizationTemplates,
)
from assetutilities.engine import engine as au_engine
from colorama import Fore, Style
from colorama import init as colorama_init

_cumtrapz = getattr(scipy.integrate, "cumulative_trapezoid", None) or scipy.integrate.cumtrapz

colorama_init()
dm = DataManagement()
viz_templates = VisualizationTemplates()


class _SampleError(TypeError, ValueError):
    """A sample that is no real stress reading.

    #5957 refuses such a sample with TypeError and the #5966 follow-up with
    ValueError; both contracts hold.
    """


def _finite_sample(index, value):
    """Sample ``index`` of a trace as an exact Python int or a finite float, else raise.

    rainflow 3.2.0 finds a reversal from the sign of the product of successive
    differences. With NumPy fixed-width integers that product wraps (int16:
    200 x -200 = -40,000 becomes +25,536), so the peak of [0, 200, 0] is lost
    and the trace gives no cycle. A NaN compares false and loses its reversal
    the same way, so a missing reading would count as zero damage (#5957
    round 3). Booleans and text are not stresses.

    Integers stay exact Python ints: as floats, 2**53 and 2**53 + 1 are equal
    and their cycles vanish (#5957 round 4). Complex is refused before any
    conversion: NumPy's float() of a complex scalar only warns and keeps the
    real part, even when the imaginary part is NaN (#5957 round 4).

    A 0-D array is unwrapped to its scalar first, so the checks below see
    its true type: float() of np.array(2**53 + 1) would round it, and of
    np.array(True) or np.array("5") would pass it (#5957 round 5). An array
    with any dimension is not one sample.
    """
    if isinstance(value, np.ndarray):
        if value.ndim != 0:
            raise _SampleError(
                f"time series sample {index} is an array, not a number "
                f"(time_series must be a 1-D sequence): {value!r}"
            )
        value = value[()]
    if isinstance(value, (complex, np.complexfloating)):
        raise _SampleError(
            f"time series sample {index} is not a number: "
            f"time_series must hold real numbers, not complex values ({value!r})"
        )
    if value is None or value is pd.NA or value is pd.NaT:
        raise _SampleError(
            f"time series sample {index} is not a number: time_series must not "
            f"contain NaN or infinite values (first at index {index})"
        )
    if isinstance(value, (bool, np.timedelta64)) or not isinstance(value, (Real, Decimal)):
        raise _SampleError(
            f"time series sample {index} is not a number: "
            f"time_series must hold real numbers (got {value!r} at index {index})"
        )
    try:
        sample = float(value)
    except OverflowError:
        sample = math.inf
    except (TypeError, ValueError) as error:
        raise _SampleError(
            f"time series sample {index} is not a number: "
            f"time_series must hold real numbers (got {value!r} at index {index})"
        ) from error
    if not math.isfinite(sample):
        raise ValueError(_not_finite(index, value))
    if isinstance(value, (int, np.integer)):
        return int(value)
    # Extended precision readings may differ by a whole cycle even
    # when their nearest binary64 values coincide.
    if isinstance(value, (Decimal, np.longdouble)):
        if value == int(value):
            return int(value)
        if value != sample and Decimal(str(value)) != Decimal(str(sample)):
            raise ValueError(
                f"time series sample {index} loses precision as a time_series float"
            )
    if sample == 0 and value != 0:
        raise ValueError(
            f"time series sample {index} underflows to zero as a time_series float"
        )
    return sample


def _not_finite(index, value):
    return (
        f"time series sample {index} is not finite: time_series must not contain "
        f"NaN or infinite values (first at index {index}): {value!r}"
    )


def _check_reversals(series):
    """Refuse a reversal whose slope product rounds to zero (#5957).

    rainflow tests the product of consecutive slopes. A negative product
    rounded to -0.0 silently erases a reversal.
    """
    previous = 0
    for a, b in pairwise(series):
        delta = b - a
        if delta:
            # An overflowing product keeps its sign; only underflow erases it.
            with np.errstate(over="ignore"):
                lost = previous and (previous < 0) != (delta < 0) and previous * delta == 0
            if lost:
                raise ValueError("rainflow reversal underflows to zero")
            previous = delta


def _exact_trace(time_series):
    """The trace as finite samples whose differences are exact or floats.

    A trace of integers stays integral. In a trace that mixes integers and
    floats, each integer is compared with a float; one that has no exact float
    (beyond 2**53) is refused rather than rounded (#5957 round 4).
    """
    if isinstance(time_series, (str, bytes, bytearray)):
        raise TypeError("time series must contain real stress samples")
    series = [_finite_sample(i, x) for i, x in enumerate(time_series)]
    if any(isinstance(x, float) for x in series):
        for i, x in enumerate(series):
            if isinstance(x, int) and float(x) != x:
                raise ValueError(
                    f"time series sample {i} ({x}) has no exact float; "
                    "give the whole trace as integers or as floats"
                )
        _check_reversals(series)
    return series


# Inputs that already carry a dtype; everything else is materialized as a list.
_ARRAY_TYPES = (
    np.ndarray,
    pd.Series,
    pd.Index,
    pd.DataFrame,
    pd.api.extensions.ExtensionArray,
)


def _cycle_samples(time_series):
    """Return the samples rainflow should count, or raise ValueError.

    Integer and boolean samples become Python ints so that ranges stay exact:
    a float cast rounds 2**53 + 1 to 2**53, and NumPy integer arithmetic wraps
    on overflow. Any input that is not a NumPy or pandas array (a list,
    tuple, deque, range, iterator, ...) becomes a list, and a list of ints is
    checked before numeric dtype inference, because np.asarray
    infers float64 for ints that span the int64 boundary. Floats narrower
    than float64 are widened to float64, because rainflow multiplies
    successive differences and sums neighbours, which underflow or overflow
    in float16 and lose digits in float32.
    Complex samples are refused before any cast, because a cast to float
    discards the imaginary part and with it any NaN or infinity held there.
    Text, bytes, mappings and sets are refused before that list() call:
    bytes iterate as character codes, a mapping iterates its keys and drops
    its values, a set has no sample order, and an empty string would pass
    the integer check vacuously. Mixed histories that need exact arithmetic
    use object arrays to retain the original values.
    """
    if isinstance(time_series, (str, bytes, bytearray)):
        raise _SampleError(
            "time series must contain real stress samples: "
            "time_series must be a sequence of real numbers, not text or bytes"
        )
    if isinstance(time_series, (collections.abc.Mapping, collections.abc.Set)):
        raise ValueError(
            "time_series must be an ordered sequence of samples, "
            f"not a {type(time_series).__name__}"
        )
    if isinstance(time_series, np.ma.MaskedArray) and np.ma.is_masked(time_series):
        bad = np.flatnonzero(np.ma.getmaskarray(time_series))
        raise ValueError(f"time_series has a masked sample (first at index {bad[0]})")
    if not isinstance(time_series, _ARRAY_TYPES):
        try:
            time_series = list(time_series)
        except TypeError as exc:
            raise ValueError("time_series must be a 1-D sequence") from exc
        # Preserve each type until validation, even with mixed ints and floats.
        raw = np.asarray(time_series, dtype=object)
    else:
        raw = np.asarray(time_series)
    if raw.ndim != 1:
        raise ValueError(
            f"time_series must be a 1-D sequence (got {raw.ndim} dimensions)"
        )
    kind = raw.dtype.kind
    if kind == "b" and raw.size:
        # Booleans are not stresses (#5957).
        raise _SampleError(
            f"time series sample 0 is not a number: "
            f"time_series must hold real numbers (got {raw[0]!r} at index 0)"
        )
    if kind in "iub":
        return [int(v) for v in raw.tolist()]
    if kind == "c":
        raise _SampleError(
            "time series sample 0 is not a number: "
            "time_series must hold real numbers, not complex values"
        )
    if kind == "f":
        finite = np.isfinite(raw)
        if not finite.all():
            bad = int(np.flatnonzero(~finite)[0])
            raise ValueError(_not_finite(bad, raw[bad]))
        samples = raw.astype(np.promote_types(raw.dtype, np.float64), copy=False)
        _check_reversals(samples)
        return samples
    # Each sample is checked by _finite_sample (#5957): an exact int, a finite
    # float, or refused. A trace mixing floats with integers that have no
    # exact float is refused, and so is a reversal lost to underflow.
    samples = _exact_trace(list(raw))
    if any(isinstance(v, float) for v in samples):
        needs_exact = any(isinstance(v, int) and abs(v) >= 2**53 for v in samples)
        samples = np.asarray(samples, dtype=object if needs_exact else np.float64)
    return samples


class TimeSeriesComponents:
    # https://plot.ly/python/v3/fft-filters/
    # http://scipy-lectures.org/intro/scipy/auto_examples/plot_fftpack.html
    # https://dsp.stackexchange.com/questions/724/low-pass-filter-and-fft-for-beginners-with-python

    def __init__(self, cfg=None):
        self.cfg = cfg

    def window_averaged_fft(self, cfg):
        """
        Window average fft
        """
        for group_cfg in cfg["data"]["groups"]:
            if cfg["data"]["type"] == "csv":
                analysis_root_folder = cfg["Analysis"]["analysis_root_folder"]
                file_is_valid, valid_file = is_file_valid_func(
                    group_cfg["file_name"], analysis_root_folder
                )
                if not file_is_valid:
                    logging.error(
                        FileNotFoundError(
                            f'Invalid file name/path: {group_cfg["file_name"]}'
                        )
                    )
                    logging.error(
                        f'Please check the file name/path in the input file: {group_cfg["file_name"]}'
                    )
                    logging.error(
                        f"Program {Fore.RED}continues to run ...{Style.RESET_ALL}"
                    )

                else:
                    df = pd.read_csv(valid_file)
                    df = dm.get_filtered_df(group_cfg, df)
                    df = dm.get_transformed_df(group_cfg, df)

                    signal = df[group_cfg["columns"]["signal"]].to_list()
                    time = df[group_cfg["columns"]["time"]].to_list()
                    time_step = time[1] - time[0]
                    average_fft_df = self.fft_window_analysis(cfg, signal, time_step)
                    average_fft_df = self.filter_spectrum(cfg, average_fft_df)
                    signal_dict = {"time_trace": signal, "fft": average_fft_df}
                    filtered_signal_dict = None
                    label = group_cfg["label"]
                    cfg = self.save_fft_results(
                        cfg, signal_dict, filtered_signal_dict, label
                    )

    def sample_window_averaged_fft(self, cfg):
        """
        Sample Window average fft
        """
        time_vector, signal, time_step, peak_period = self.get_sample_time_series(cfg.get("fft"))
        average_fft_df = self.fft_window_analysis(cfg, signal, time_step)
        signal_dict = {"time_trace": signal, "fft": average_fft_df}
        filtered_signal_dict = None
        cfg = self.save_fft_results(cfg, signal_dict, filtered_signal_dict)
        self.plot_fft_results(cfg)

        return signal_dict, filtered_signal_dict

    def sample_fft(self, cfg):
        """
        Sample analysis for time series
        """
        time_vector, signal, time_step, peak_period = self.get_sample_time_series(cfg.get("fft"))
        signal_dict, filtered_signal_dict = self.run_simple_fft_example(
            cfg, signal, time_step
        )

        cfg = self.save_fft_results(cfg, signal_dict, filtered_signal_dict)
        self.plot_fft_results(cfg)

        return signal_dict, filtered_signal_dict

    def save_fft_results(self, cfg, signal_dict, filtered_signal_dict, label=None):

        signal_fft = signal_dict["fft"]
        if label is not None:
            file_name = (
                cfg["Analysis"]["file_name_for_overwrite"]
                + label
                + "_signal_fft"
                + ".csv"
            )
        else:
            file_name = cfg["Analysis"]["file_name_for_overwrite"] + "_signal_fft.csv"
        file_name = os.path.join(cfg["Analysis"]["result_folder"], file_name)
        signal_fft.to_csv(file_name, index=False)
        signal_fft_file_name = file_name

        if filtered_signal_dict is not None:
            filtered_signal_fft = filtered_signal_dict["fft"]
            if label is not None:
                file_name = (
                    cfg["Analysis"]["file_name_for_overwrite"]
                    + label
                    + "_filtered_signal_fft"
                    + ".csv"
                )
            else:
                file_name = (
                    cfg["Analysis"]["file_name_for_overwrite"]
                    + "_filtered_signal_fft.csv"
                )
            file_name = os.path.join(cfg["Analysis"]["result_folder"], file_name)
            filtered_signal_fft.to_csv(file_name, index=False)
            filtered_signal_fft_file_name = file_name
        else:
            filtered_signal_fft_file_name = None

        dict = {
            cfg["basename"]: {
                "csv": {
                    "signal_fft": signal_fft_file_name,
                    "filtered_signal_fft": filtered_signal_fft_file_name,
                }
            }
        }
        cfg.update(dict)

        return cfg

    def plot_fft_results(self, cfg):
        if not cfg.get("default", {}).get("config", {}).get("generate_plots", True):
            return

        plot_yml = viz_templates.get_xy_line_csv(cfg["Analysis"].copy())
        file_name = cfg[cfg["basename"]]["csv"]["signal_fft"]
        csv_groups = [{"file_name": file_name, "label": ""}]

        plot_yml["data"]["groups"] = csv_groups
        columns = {"x": ["fft_freq"], "y": ["power"]}
        plot_yml["master_settings"]["groups"]["columns"] = columns

        settings = {
            "file_name": cfg["Analysis"]["file_name_for_overwrite"] + "_signal_fft",
            "title": "Frequency Analysis",
            "xlabel": "Frequency [Hz]",
            "ylabel": "Power",
        }
        plot_yml["settings"].update(settings)
        au_engine(inputfile=None, cfg=plot_yml, config_flag=False)

    def perform_fft_analysis(self):
        """
        fft or spectral analysis
        """
        for set_index in range(0, len(self.cfg.default["input_data"]["sets"])):
            set_info = self.cfg.default["input_data"]["sets"][set_index]
            df = getattr(self.dbe, "input_data_" + set_info["label"])
            self.fft_analysis_for_df(df, set_info)

    def fft_analysis_for_df(self, df, set_info):
        # Third party imports
        import pandas as pd

        columns = df.columns
        fft_filtered_signal_df = pd.DataFrame(columns=columns)

        for col_index in range(0, len(columns)):
            if col_index == 0:
                fft_filtered_signal_df[columns[col_index]] = df[columns[col_index]]
            else:
                signal = df[columns[col_index]]
                fft_df, filtered_signal = self.fft_analysis(signal)
                average_fft_df = self.fft_window_analysis(signal)
                fft_filtered_signal_df[columns[col_index]] = filtered_signal
                setattr(
                    self,
                    "output_rms_signal" + set_info["label"] + "_" + columns[col_index],
                    signal.std(),
                )
                print(
                    "output_rms_signal"
                    + set_info["label"]
                    + "_"
                    + columns[col_index]
                    + ":"
                    + str(signal.std())
                )
                setattr(
                    self,
                    "output_rms_filtered_signal"
                    + set_info["label"]
                    + "_"
                    + columns[col_index],
                    filtered_signal.std(),
                )
                print(
                    self,
                    "output_rms_filtered_signal"
                    + set_info["label"]
                    + "_"
                    + columns[col_index]
                    + ":"
                    + str(filtered_signal.std()),
                )
                setattr(
                    self,
                    "output_fft_" + set_info["label"] + "_" + columns[col_index],
                    fft_df,
                )
                setattr(
                    self,
                    "output_average_fft_"
                    + set_info["label"]
                    + "_"
                    + columns[col_index],
                    average_fft_df,
                )
        setattr(
            self,
            "output_fft_filtered_signal_" + set_info["label"],
            fft_filtered_signal_df,
        )

    def filter_spectrum(self, cfg, average_fft_df):
        cfg_filter = cfg["fft"].get("filter") or {}
        if not cfg_filter.get("flag", False):
            return average_fft_df  # filter off or absent: unfiltered (#6332)
        min_frequency = cfg_filter.get("min_frequency", None)
        max_frequency = cfg_filter.get("max_frequency", None)
        fft_freq = average_fft_df["fft_freq"]
        index_selected = (fft_freq > min_frequency) & (fft_freq < max_frequency)
        average_fft_df = average_fft_df[index_selected].copy()

        return average_fft_df

    def fft_window_analysis(self, cfg, signal, time_step, time_window=None):
        if cfg is not None:
            cfg_fft = cfg["fft"].copy()
        else:
            cfg_fft = self.cfg["fft"].copy()

        average_fft_df = pd.DataFrame()
        peak_indices = []
        if time_window is None and cfg_fft.__contains__("window"):
            time_window = cfg_fft["window"]["size"]

        if len(signal) < 1.5 * time_window:
            raise Exception("No FFT Analysis performed. Check data")

        number_of_windows = math.floor(len(signal) / time_window)
        for window_index in range(0, number_of_windows):
            windowed_signal = signal[
                window_index * time_window : (window_index + 1) * time_window
            ]
            window_fft_dict, filtered_window_fft_dict = self.fft_analysis(
                cfg, windowed_signal, time_step
            )
            window_fft = window_fft_dict["fft"]
            if window_index == 0:
                sum_window_fft = window_fft.copy()
            else:
                sum_window_fft["power"] = sum_window_fft["power"] + window_fft["power"]
                sum_window_fft["fft"] = sum_window_fft["fft"] + window_fft["fft"]

        average_fft_df = sum_window_fft.copy()
        average_fft_df["power"] = average_fft_df["power"] / number_of_windows
        average_fft_df["fft"] = average_fft_df["fft"] / number_of_windows

        if cfg_fft["window"]["moving_average"]["flag"]:
            rolling_window_size = cfg_fft["window"]["moving_average"]["window_size"]
            average_fft_df["power"] = (
                average_fft_df["power"].rolling(window=rolling_window_size).mean()
            )
            average_fft_df["fft"] = (
                average_fft_df["fft"].rolling(window=rolling_window_size).mean()
            )

        average_fft_df.fillna(value=0, inplace=True)
        if cfg_fft.__contains__("peaks") and cfg_fft["peaks"]["flag"]:
            cfg_peaks = cfg_fft["peaks"].copy()
            frequency = average_fft_df["fft_freq"].to_list()
            power = average_fft_df["power"].to_list()
            peak_indices = self.identify_signal_peaks(frequency, power, cfg_peaks)

        average_fft_df["peak_flag"] = False
        # Third party imports
        with PandasChainedAssignent():
            for peak_index in peak_indices:
                average_fft_df.loc[peak_index, "peak_flag"] = True

        return average_fft_df

    def identify_signal_peaks(self, x_list, y_list, cfg_peaks):
        # Standard library imports
        import math

        # Third party imports
        import numpy as np
        import scipy.signal

        peak_indices = []
        if cfg_peaks["solver"] in ["peaks_cwt"]:
            indexes = scipy.signal.find_peaks_cwt(
                y_list, np.arange(1, 4), max_distances=np.arange(1, 4) * 2
            )
            indexes = np.array(indexes) - 1
            peak_indices = indexes
        elif cfg_peaks["solver"] in ["argrelextrema"]:
            indexes = scipy.signal.argrelextrema(
                np.array(y_list), comparator=np.greater, order=2
            )
            peak_indices = indexes[0]
        elif cfg_peaks["solver"] in ["find_peaks", None]:
            min_height = max(y_list) * cfg_peaks["min_height_percentage"] / 100
            min_distance = math.floor(
                len(x_list) * cfg_peaks["min_distance_index_percentage"] / 100
            )
            indexes, _ = scipy.signal.find_peaks(
                y_list, height=min_height, distance=min_distance
            )
            peak_indices = indexes

        return peak_indices

    def fft_analysis(self, cfg, signal, time_step=None):
        # Third party imports

        if cfg is None and self.cfg is None:
            raise ("Error: FFT Analysis configuration not available")
        elif cfg is None:
            cfg = self.cfg.copy()

        cfg_fft = cfg["fft"].copy()
        if time_step is None:
            time_step = cfg_fft["time_step"]

        sig_fft = scipy.fftpack.fft(signal)
        power = np.abs(sig_fft) ** 2
        if type(signal) is list:
            fft_freq = scipy.fftpack.fftfreq(len(signal), d=time_step)
        else:
            fft_freq = scipy.fftpack.fftfreq(signal.size, d=time_step)

        columns = ["fft", "power", "fft_freq"]
        with PandasChainedAssignent():
            fft_df = pd.DataFrame(columns=columns)
        fft_df["fft"] = sig_fft
        fft_df["power"] = power
        fft_df["fft_freq"] = fft_freq

        signal_dict = {"time_trace": signal, "fft": fft_df}
        filtered_signal_dict = self.get_filtered_signal(cfg_fft, signal_dict)

        signal_dict["fft"] = fft_df[fft_df["fft_freq"] >= 0].copy()

        return signal_dict, filtered_signal_dict

    def get_filtered_signal(self, cfg_fft, signal_dict):

        fft_df = signal_dict["fft"]
        sig_fft = fft_df["fft"]
        power = fft_df["power"]
        fft_freq = fft_df["fft_freq"]

        columns = ["fft", "power", "fft_freq"]
        with PandasChainedAssignent():
            filtered_fft_df = pd.DataFrame(columns=columns)

        filtered_sig_fft = sig_fft.copy()
        if (
            cfg_fft["filter"].__contains__("band_pass")
            and cfg_fft["filter"]["band_pass"]["flag"]
        ):
            min_freq = cfg_fft["filter"]["band_pass"]["frequency_minimum"]
            max_freq = cfg_fft["filter"]["band_pass"]["frequency_maximum"]
            index_selected = (fft_freq > min_freq) & (fft_freq < max_freq)
            filtered_sig_fft[
                (np.abs(fft_freq) <= min_freq) | (np.abs(fft_freq) >= max_freq)
            ] = 0
            filtered_fft_df["fft"] = sig_fft[index_selected]
            filtered_fft_df["power"] = power[index_selected]
            filtered_fft_df["fft_freq"] = fft_freq[index_selected]

            filtered_fft_df.fillna(value=0, inplace=True)
            fft_df_pos_freq = filtered_fft_df[filtered_fft_df["fft_freq"] >= 0].copy()
            try:
                filtered_signal = np.real(scipy.fftpack.ifft(filtered_sig_fft))
            except:
                filtered_signal = None
            filtered_signal_dict = {
                "time_trace": filtered_signal,
                "fft": fft_df_pos_freq,
            }

        else:
            filtered_signal_dict = signal_dict

        return filtered_signal_dict

    def get_RAO(self, signal, excitation, cfg_rao=None):
        # Third party imports
        import numpy as np
        import pandas as pd

        signal_fft_df = self.fft_window_analysis(signal)
        excitation_fft_df = self.fft_window_analysis(excitation)

        columns = ["complex", "amplitude", "phase", "frequency"]
        RAO_raw = pd.DataFrame(columns=columns)
        RAO_raw["complex"] = signal_fft_df["fft"] / excitation_fft_df["fft"]
        RAO_raw["Re"] = 0
        RAO_raw["Im"] = 0
        for row_index in range(0, len(RAO_raw)):
            # Third party imports
            from common.data import PandasChainedAssignent

            with PandasChainedAssignent():
                RAO_raw.loc[row_index, "Re"] = RAO_raw.loc[row_index, "complex"].real
                RAO_raw.loc[row_index, "Im"] = RAO_raw.loc[row_index, "complex"].imag

        RAO_raw["amplitude"] = np.absolute(RAO_raw["complex"])
        if cfg_rao is not None and cfg_rao.__contains__("phase"):
            deg_flag = cfg_rao["phase"].get("deg", False)
            RAO_raw["phase"] = np.angle(RAO_raw["complex"], deg=deg_flag)
        else:
            RAO_raw["phase"] = np.angle(RAO_raw["complex"])

        RAO_raw["frequency"] = signal_fft_df["fft_freq"]

        RAO_filtered = RAO_raw.copy()
        if cfg_rao is not None and cfg_rao.__contains__("filter"):
            max_power = excitation_fft_df["power"].max()
            min_power = max_power * cfg_rao["filter"]["amplitude"]["min_ratio"]

            # Third party imports
            from common.data import PandasChainedAssignent

            with PandasChainedAssignent():
                RAO_filtered.loc[
                    excitation_fft_df["power"] < min_power, "complex"
                ] = complex(0, 0)
                RAO_filtered.loc[
                    excitation_fft_df["power"] < min_power, "amplitude"
                ] = 0
                RAO_filtered.loc[excitation_fft_df["power"] < min_power, "phase"] = 0
                RAO_filtered.loc[excitation_fft_df["power"] < min_power, "Re"] = 0
                RAO_filtered.loc[excitation_fft_df["power"] < min_power, "Im"] = 0

        return RAO_raw, RAO_filtered

    def simple_moving_average(self):
        for set_index in range(0, len(self.cfg.default["input_data"]["sets"])):
            set_info = self.cfg.default["input_data"]["sets"][set_index]
            df = getattr(self.dbe, "input_data_" + set_info["label"])
            setattr(
                self, "output_sma_" + set_info["label"], self.get_sma_for_df(df.copy())
            )

    def get_sma_for_df(self, df):
        """
        Simple moving average for a dataframe
        First column is assumed to be always time/index and is not processed
        """
        # Third party imports
        import pandas as pd

        cfg_moving_avg = self.cfg["default"]["analysis"]["moving_average"].copy()
        columns = df.columns
        moving_avg_df = pd.DataFrame(columns=columns)
        if cfg_moving_avg["settings"].__contains__("by_data_points"):
            window_size = cfg_moving_avg["settings"]["by_data_points"]["window_size"]
            for col_index in range(0, len(columns)):
                if col_index == 0:
                    moving_avg_df[columns[col_index]] = df[columns[col_index]]
                else:
                    moving_avg_df[columns[col_index]] = (
                        df[columns[col_index]].rolling(window=window_size).mean()
                    )

        return moving_avg_df

    def filter_by_value(self):
        """
        Value filtering for a dataframe
        Accepts range and
        """
        for set_index in range(0, len(self.cfg.default["input_data"]["sets"])):
            set_info = self.cfg.default["input_data"]["sets"][set_index]
            df = getattr(self.dbe, "input_data_" + set_info["label"])
            df_statistics = getattr(self, "output_stats_" + set_info["label"])
            df_filter_by_value = self.filter_by_value_for_df(df.copy(), df_statistics)
            setattr(self, "output_f_by_v_" + set_info["label"], df_filter_by_value)

    def filter_by_value_for_df(self, df, df_statistics):
        # Third party imports
        import numpy as np

        cfg_filter = self.cfg["default"]["analysis"]["filter"].copy()
        columns = df.columns
        if cfg_filter.__contains__("range"):
            if "-sigma" in cfg_filter["range"][0]:
                for col_index in range(0, len(columns)):
                    if col_index != 0:
                        floor = (
                            cfg_filter["sigma_range"][0]
                            * df_statistics[df_statistics["statistic"] == "stdev"][
                                columns[col_index]
                            ].values[0]
                        )
                        df[columns[col_index]][df[columns[col_index]] < floor] = np.nan
            if "sigma" in cfg_filter["range"][0]:
                for col_index in range(0, len(columns)):
                    if col_index != 0:
                        ceiling = (
                            cfg_filter["sigma_range"][1]
                            * df_statistics[df_statistics["statistic"] == "stdev"][
                                columns[col_index]
                            ].values[0]
                        )
                        df[columns[col_index]][
                            df[columns[col_index]] > ceiling
                        ] = np.nan

        return df

    def perform_statistics(self):
        for set_index in range(0, len(self.cfg.default["input_data"]["sets"])):
            set_info = self.cfg.default["input_data"]["sets"][set_index]
            df = getattr(self.dbe, "input_data_" + set_info["label"])
            setattr(
                self,
                "output_stats_" + set_info["label"],
                self.get_statistics_for_df(df.copy()),
            )

    def get_statistics_for_df(self, df):
        # Third party imports
        import pandas as pd

        cfg_statistics = self.cfg["default"]["analysis"]["statistics"].copy()
        columns = df.columns
        statistics_df = pd.DataFrame(columns=["statistic"] + columns.to_list())
        statistics_array = ["minimum"] + df[columns.to_list()].min().to_list()
        statistics_df.loc[len(statistics_df)] = statistics_array
        statistics_array = ["maximum"] + df[columns.to_list()].max().to_list()
        statistics_df.loc[len(statistics_df)] = statistics_array
        statistics_array = ["mean", None] + df[columns.to_list()].mean().to_list()
        statistics_df.loc[len(statistics_df)] = statistics_array
        statistics_array = ["stdev", None] + df[columns.to_list()].std().to_list()
        statistics_df.loc[len(statistics_df)] = statistics_array

        return statistics_df

    def prepare_visualizations(self):
        # Third party imports
        from common.visualization_components import VisualizationComponents

        vc = VisualizationComponents(self.cfg)
        vc.prepare_visualizations(self)

    def get_sample_time_series(self, ts_cfg=None, plt_flag=False):
        # Third party imports
        import numpy as np
        from matplotlib import pyplot as plt

        if ts_cfg is None:
            ts_cfg = {
                "seed": 1234,
                "time_step": 0.02,
                "peak_period": 5,
                "time_range": [0, 20],
            }
            random_seed = 1234
            time_step = 0.02
            peak_period = 5
            time_range = [0, 20]
        else:
            random_seed = ts_cfg.get("seed", 1234)
            time_step = ts_cfg.get("time_step", 0.02)
            peak_period = ts_cfg.get("peak_period", 5)
            time_range = ts_cfg.get("time_range", [0, 20])

        np.random.seed(random_seed)
        time_vector = np.arange(time_range[0], time_range[1], time_step)
        signal = np.sin(2 * np.pi / peak_period * time_vector) + 0.5 * np.random.randn(
            time_vector.size
        )

        if plt_flag:
            plt.figure(figsize=(6, 5))
            plt.plot(time_vector, signal, label="Original signal")

        return time_vector, signal, time_step, peak_period

    def run_simple_fft_example(self, cfg, signal, time_step, plt_flag=False):
        signal_dict, filtered_signal_dict = self.fft_analysis(cfg, signal, time_step)

        return signal_dict, filtered_signal_dict

    # def run_window_fft_example(self, signal, plt_flag=False):
    #     average_fft_df = self.fft_window_analysis(signal)
    #
    #     return average_fft_df

    def count_cycles(self, time_series: array) -> pd.DataFrame:
        """
        https://pypi.org/project/rainflow/
        Rainflow cycle counting for fatigue analysis (ASTM E1049-85).
        """
        logging.debug("Rainflow count from time series ... BEGIN")

        # A NaN sample corrupts the ranges that cross it (#5966), so refuse
        # non-finite input as fatigue.rainflow_count does. The input is
        # materialized once: an iterator would be used up by rainflow, leaving
        # nothing for the two-point check below (#5957 round 2). Each sample
        # becomes an exact int or a finite float (#5957 rounds 3-4), see
        # _finite_sample and _exact_trace.
        values = _cycle_samples(time_series)

        df_columns = ["range", "mean", "count", "i_start", "i_end"]
        # Preserve the sample precision when pandas builds the range and mean
        # columns. Its inference on rows can narrow longdouble through float64.
        floating = isinstance(values, np.ndarray) and values.dtype.kind == "f"
        exact = isinstance(values, np.ndarray) and values.dtype == object
        types = [values.dtype, values.dtype, float, int, int] if floating else [
            object, float, float, int, int
        ]
        if not exact:
            try:
                with np.errstate(over="raise", under="raise", invalid="raise"):
                    cycles = rainflow.extract_cycles(values)
                    if floating:
                        cycles = np.fromiter(cycles, dtype=list(zip(df_columns, types)))
                    df = pd.DataFrame(cycles, columns=df_columns)
            except (FloatingPointError, OverflowError):
                # A slope product can underflow or a sum can overflow even
                # when the reversal and its midpoint are representable.
                exact = True
        if exact:
            # A common scale preserves range comparisons. Keep the library's
            # intermediate float mean in bounds, then use the original units.
            scale = 2 ** int(np.finfo(values.dtype).maxexp) if floating else 2
            try:
                scaled = [Fraction(*v.as_integer_ratio()) / scale for v in values]
                rows = []
                for r, _, n, i, j in rainflow.extract_cycles(scaled):
                    if floating:
                        a, b = values[i], values[j]
                        with np.errstate(over="raise", under="ignore"):
                            span = abs(a - b)
                            if max(abs(a), abs(b)) > np.finfo(values.dtype).max / 2:
                                mean = a / 2 + b / 2
                            else:
                                mean = (a + b) / 2
                    else:
                        span = scale * r
                        span = int(span) if span.denominator == 1 else float(span)
                        if r and not span:
                            raise ValueError("time_series range underflows float")
                        mean = float(scaled[i] + scaled[j])
                    rows.append((span, mean, n, i, j))
                # A fractional range in another row must not round a large int.
                df = pd.DataFrame(rows, columns=df_columns, dtype=object)
                df = df.astype(dict(zip(df_columns, types)))
            except (FloatingPointError, OverflowError) as exc:
                raise ValueError("time_series cycle result exceeds float limits") from exc
        # A zero range is no stress cycle, and 0 ** -m has no fatigue life:
        # rainflow 3.2.0 emits one for [5, 5, 5], and 3.3.0 also for [5, 5].
        df = df[df["range"] != 0].reset_index(drop=True)
        if df.empty and len(values) == 2 and values[0] != values[1]:
            # rainflow 3.2.0 reversals() yields the last point only after a
            # third sample, so a two-point series lost its one excursion: a
            # residual half cycle (#5913 follow-up).
            first, last = values[0], values[1]
            with np.errstate(over="ignore", invalid="ignore"):
                row = (abs(last - first), 0.5 * (first + last), 0.5, 0, 1)
            df = pd.DataFrame([row], columns=df_columns, dtype=object)
            df = df.astype(dict(zip(df_columns, types)))
        for r, m in zip(df["range"], df["mean"]):
            if not (isinstance(r, int) or np.isfinite(r)) or not np.isfinite(m):
                raise ValueError(
                    "time_series cycle result exceeds float limits: "
                    "nonfinite rainflow range or mean"
                )
        logging.debug("Rainflow count from time series ... END")

        return df, df.to_dict()

    def perform_custom_calculation_1(self):
        """
        Disys resultant acceleration from orthogonal components
        """
        cfg_cus_calc = self.cfg["default"]["analysis"]["custom_calculation_1"].copy()
        for data_set_index in range(0, len(cfg_cus_calc["sets"])):
            data_set_cfg = cfg_cus_calc["sets"][data_set_index]
            if data_set_cfg["df"] == "input_data_table_statistics":
                df = self.dbe.prepare_input_statistics(data_set_cfg)
                df["resultant"] = (
                    df[data_set_cfg["y"][0]] * df[data_set_cfg["y"][0]]
                    + df[data_set_cfg["y"][1]] * df[data_set_cfg["y"][1]]
                ) ** 0.5
                setattr(self, "output_data_" + data_set_cfg["label"], df)

    def perform_custom_calculation_2(self):
        """
        Disys displacement from angle and also resultant displacement from orthogonal components.
        """
        # Standard library imports
        import math

        cfg_cus_calc = self.cfg["default"]["analysis"]["custom_calculation_2"].copy()
        for data_set_index in range(0, len(cfg_cus_calc["sets"])):
            data_set_cfg = cfg_cus_calc["sets"][data_set_index]
            if data_set_cfg["df"] == "input_data_table_statistics":
                df = self.dbe.prepare_input_statistics(data_set_cfg)
                df["forward_displacement"] = data_set_cfg["arc_length"] * df[
                    data_set_cfg["y"][0]
                ].apply(math.tan)
                df["starboard_displacement"] = data_set_cfg["arc_length"] * df[
                    data_set_cfg["y"][1]
                ].apply(math.tan)
                df["resultant"] = (
                    df["forward_displacement"] ** 2 + df["starboard_displacement"] ** 2
                ) ** 0.5
                setattr(self, "output_data_" + data_set_cfg["label"], df)
            else:
                df = getattr(self.dbe, data_set_cfg["df"])
                df["forward_displacement"] = data_set_cfg["arc_length"] * df[
                    data_set_cfg["y"][0]
                ].apply(math.tan)
                df["starboard_displacement"] = data_set_cfg["arc_length"] * df[
                    data_set_cfg["y"][1]
                ].apply(math.tan)
                df["resultant"] = (
                    df["forward_displacement"] ** 2 + df["starboard_displacement"] ** 2
                ) ** 0.5
                setattr(self, "output_data_" + data_set_cfg["label"], df)

    def perform_integration(self):
        """
        fft or spectral analysis
        """
        for set_index in range(0, len(self.cfg.default["input_data"]["sets"])):
            data_set_info = self.cfg.default["input_data"]["sets"][set_index]
            df = getattr(self.dbe, "input_data_" + data_set_info["label"])
            self.integration_for_df(df, data_set_info)

    def integration_for_df(self, df, data_set_info):
        cfg_integration = self.cfg["default"]["analysis"]["integration"].copy()
        columns = df.columns
        for column_index in range(1, len(columns)):
            dx = df[columns[0]].diff().min().microseconds / 1000000
            column_name = columns[column_index]
            y = df[column_name].to_list()
            if cfg_integration["solver"] in ["trapz"]:
                df["single_integration_" + column_name] = _cumtrapz(
                    y, dx=dx, initial=0
                )
                if cfg_integration.__contains__("double"):
                    y = df["single_integration_" + column_name].to_list()
                    df["double_integration_" + column_name] = _cumtrapz(
                        y, dx=dx, initial=0
                    )

        setattr(self, "output_integration_" + data_set_info["label"], df)
