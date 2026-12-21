# Standard library imports
import copy
import logging

# Third party imports
from assetutilities.common.update_deep import update_deep_dictionary

# Reader imports
from digitalmodel.signal_processing.time_series.time_series_components import (
    TimeSeriesComponents,
)

tca = TimeSeriesComponents()


class TimeSeriesAnalysis:
    def __init__(self):
        pass

    def router(self, cfg: dict) -> dict:
        logging.debug("Time series analysis ... BEGIN")

        cfg = self.get_cfg_with_master_data(cfg)

        if cfg["analysis"]["basic"]["sample_fft"]:
            sig_fft, filtered_signal = tca.sample_fft(cfg)

        if cfg["analysis"]["basic"]["sample_window_averaged_fft"]:
            sig_fft, filtered_signal = tca.sample_window_averaged_fft(cfg)

        if cfg["analysis"]["basic"]["window_averaged_fft"]:
            tca.window_averaged_fft(cfg)

        if cfg["analysis"]["basic"]["rainflow"]:
            rainflow_df, rainflow_dict = tca.count_cycles(
                time_series
            )
        _name_inputs_not_used(cfg)
        logging.debug("Time series analysis ... END")

        return cfg

    def get_cfg_with_master_data(self, cfg):
        if "master_settings" in cfg:
            master_settings = cfg["master_settings"].copy()
            data_settings = cfg["data"]

            for group_index in range(0, len(data_settings["groups"])):
                group = data_settings["groups"][group_index].copy()
                group = update_deep_dictionary(master_settings["groups"], group)
                data_settings["groups"][group_index] = copy.deepcopy(group)

        return cfg


_WINDOW_REASON = (
    "read only by the window-averaged FFT; the single-record sample FFT "
    "transforms the whole signal without windows"
)
_PEAKS_REASON = (
    "peak flags are set only on the window-averaged FFT spectrum; the sample "
    "FFT result carries no peak flags"
)


def _name_inputs_not_used(cfg: dict) -> None:
    """Name the window and peak inputs when no window-averaged FFT ran (#5415)."""
    from digitalmodel.common.workflow_inputs import inputs_not_used

    basic = (cfg.get("analysis") or {}).get("basic") or {}
    if basic.get("sample_window_averaged_fft") or basic.get("window_averaged_fft"):
        return
    fft = cfg.get("fft")
    if not basic.get("sample_fft") or not isinstance(fft, dict):
        return
    window = fft.get("window")
    moving = window.get("moving_average") if isinstance(window, dict) else None
    not_used = inputs_not_used("fft.window", window, {"size": _WINDOW_REASON})
    not_used += inputs_not_used(
        "fft.window.moving_average",
        moving,
        {"flag": _WINDOW_REASON, "window_size": _WINDOW_REASON},
    )
    not_used += inputs_not_used("fft.peaks", fft.get("peaks"), {"flag": _PEAKS_REASON})
    if not_used:
        cfg.setdefault(cfg["basename"], {})["inputs_not_used"] = not_used
