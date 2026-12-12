"""SHEAR7 yearly VIV stress-range histograms shared by the VIV fatigue classes.

Both ``VIVFatigueAnalysisComponents`` and ``FatigueAnalysisComponents`` use this
chain, so a combined histogram has one basis: stress ranges of
2 x sqrt(2) x RMS stress, two rainflow half cycles per period, half-open bins,
and a run rate from the SHEAR7 stress upcrossing frequency (#4274, #4349).
"""

import logging
import os
import re
import statistics
from math import isfinite
from numbers import Real

import numpy as np
import pandas as pd

from digitalmodel.common.histogram_stress_unit import require_bs7910_bins, stress_unit_of
# assetutilities' ReadData has no from_xlsx; the wave histogram read needs this one.
from digitalmodel.infrastructure.utils.data import ReadData


def shear7_cycles_per_year(io):
    """Full cycles in a 365.25-day year for the single responding mode in a SHEAR7 .out file.

    Reads the section 14.2 stress upcrossing frequency (Hz) of the one mode above
    cutoff. Raises ValueError naming the file when that evidence is missing,
    ambiguous or invalid.
    """
    try:
        with open(io) as report:
            lines = [" ".join(line.lower().split()) for line in report]
        lines.append("")  # A table can end at EOF or at a blank line.
        cutoff = "the number of modes above cutoff is:"
        counts = [line for line in lines if line.startswith(cutoff)]
        if counts != [cutoff + " 1"]:
            raise ValueError("a run-wide rate requires exactly one mode above cutoff")
        i = lines.index(counts[0])
        listed = "these modes are:"
        if not lines[i + 1].startswith(listed):
            raise ValueError("expected one listed responding mode")
        # The mode number may follow on the same line or on the next line.
        same_line = lines[i + 1][len(listed):].split()
        if same_line:
            mode_tokens, end = same_line, i + 2
        else:
            mode_tokens, end = lines[i + 2].split(), i + 3
        if len(mode_tokens) != 1 or lines[end] != "":
            raise ValueError("expected one listed responding mode")
        mode = int(mode_tokens[0])
        if mode <= 0:
            raise ValueError(f"invalid responding mode {mode}")

        # Section 14.2 can list a stress upcrossing rate for each excited mode
        # at its maximum-damage location. The row of the single mode above
        # cutoff gives the run-wide rate; other excited-mode rows are ignored.
        header = "mode no. location (x/l) damage rate upcrossing frequency (hz)"
        if lines.count(header) != 1:
            raise ValueError("expected one upcrossing frequency table in Hz")
        i = lines.index(header)
        if not re.fullmatch("-+", lines[i + 1]):
            raise ValueError("expected an upcrossing frequency table rule")
        rows = lines[i + 2:lines.index("", i + 2)]
        matches = []
        for row in rows:
            fields = row.split()
            if len(fields) != 4:
                raise ValueError(f"malformed upcrossing frequency row: {row!r}")
            if int(fields[0]) == mode:
                matches.append(fields[3])
        if len(matches) != 1:
            raise ValueError(
                f"expected one upcrossing row for responding mode {mode}, found {len(matches)}"
            )
        rate = matches[0]
        frequency = float(rate)
        cycles = frequency * (365.25 * 24 * 3600)
        if not np.isfinite(cycles) or cycles <= 0:
            raise ValueError(f"invalid annual cycle count for {frequency} Hz")
        return cycles
    except (OSError, IndexError, ValueError) as exc:
        raise ValueError(f"Could not qualify SHEAR7 response frequency in {io}: {exc}") from exc


def _histogram_upper_edge(histogram_cfg, source):
    where = f"histogram.{source}.range"
    try:
        upper = histogram_cfg[source]["range"][1]
    except (KeyError, IndexError, TypeError) as exc:
        raise ValueError(f"{where} must declare an upper edge") from exc
    if isinstance(upper, bool) or not isinstance(upper, Real) or not isfinite(upper):
        raise ValueError(f"{where} must declare a finite numeric upper edge")
    return upper


def _histogram_stress_units(histogram_cfg):
    """Validate the optional ``stress_unit`` of the wave and SHEAR7 blocks (#4349).

    Each block must be a mapping; a declared unit must be Pa, kPa or MPa; two
    declared units must match; and the combined sheet feeds BS 7910, which
    reads kPa bins, so any declared unit other than kPa raises (no
    conversion). Returns the two units (None when undeclared).
    """
    if histogram_cfg is None:
        histogram_cfg = {}
    units = {
        source: stress_unit_of(
            _block(histogram_cfg, "histogram").get(source), f"histogram.{source}")
        for source in ("wave", "shear7")
    }
    if units["wave"] is not None and units["shear7"] is not None \
            and units["wave"] != units["shear7"]:
        raise ValueError(
            f"Wave and VIV histogram stress units differ: wave {units['wave']}, "
            f"shear7 {units['shear7']}")
    for source, unit in units.items():
        require_bs7910_bins(unit, f"histogram.{source}")
    return units


def _block(value, where):
    from collections.abc import Mapping

    if not isinstance(value, Mapping):
        raise ValueError(f"{where} must be a mapping, got {value!r}")
    return value


def validate_histogram_stress_units(cfg):
    """Load-time check of the histogram stress units; no warning (#4349)."""
    if "histogram" in cfg:
        _histogram_stress_units(cfg["histogram"])


def _check_histogram_stress_units(histogram_cfg):
    """Combine-time check; one warning records an undeclared kPa assumption."""
    units = _histogram_stress_units(histogram_cfg)
    if None in units.values():
        logging.warning(
            "histogram stress_unit not declared for both sources (wave %s, shear7 %s); "
            "the combined sheet assumes kPa bins for BS 7910", units["wave"], units["shear7"])


class Shear7HistogramMixin:
    """Yearly SHEAR7 histogram chain; needs ``cfg``, ``viv_plt_df_array`` and
    ``riser_stack_up_properties`` on the instance."""

    def get_viv_histograms(self):
        self.viv_histogram_df_array = []
        for file_index in range(0, len(self.viv_plt_df_array)):
            histogram_file = self.get_yearly_histogram_object_from_viv_run(file_index)
            self.viv_histogram_df_array.append(histogram_file)

    def get_viv_cummulative_histograms(self):
        self.probability_array = []
        self.simulation_duration_array = []
        self.shear7_bins = list(
            range(
                self.cfg["histogram"]["shear7"]["range"][0],
                self.cfg["histogram"]["shear7"]["range"][1],
                self.cfg["histogram"]["shear7"]["bins"],
            )
        )
        self.viv_cummulative_histograms = pd.DataFrame(
            self.shear7_bins, columns=["bins"]
        )
        for label_index in range(0, len(self.viv_histogram_df_array[0].columns) - 1):
            label = self.histogram_labels[label_index]
            self.viv_cummulative_histograms[label] = pd.Series(
                [0] * len(self.shear7_bins)
            )

        self.viv_file_label_array = []
        for file_index in range(0, len(self.cfg["Shear7_sets"])):
            file_label = "cp_{:02d}".format(file_index)
            self.viv_file_label_array.append(file_label)
            self.probability_array.append(
                self.cfg["Shear7_sets"][file_index]["probability"]
            )
            for label_index in range(
                0, len(self.viv_histogram_df_array[0].columns) - 1
            ):
                label = self.histogram_labels[label_index]
                self.viv_cummulative_histograms[label] = (
                    self.viv_cummulative_histograms[label]
                    + self.viv_histogram_df_array[file_index][label]
                    * self.probability_array[file_index]
                    / 100
                )

        self.viv_file_label_array.append("cummulative_histograms")
        self.viv_histogram_df_array.append(self.viv_cummulative_histograms.copy())

        self.qa_histograms()
        self.viv_file_label_array.append("histograms_qa")
        self.viv_histogram_df_array.append(self.sum_df)

    def qa_histograms(self):
        from digitalmodel.infrastructure.utils.ETL_components import ETL_components

        etl_components = ETL_components(cfg=None)
        self.sum_df = etl_components.get_sum_df_from_df_array(
            self.viv_histogram_df_array
        )

    def save_viv_histograms(self):
        from digitalmodel.infrastructure.utils.data import SaveData

        save_data = SaveData()
        cfg_temp = {
            "FileName": self.cfg["Analysis"]["result_folder"]
            + self.cfg["Analysis"]["file_name"]
            + "_viv_histograms.xlsx",
            "SheetNames": self.viv_file_label_array,
            "thin_border": True,
        }
        save_data.DataFrameArray_To_xlsx_openpyxl(self.viv_histogram_df_array, cfg_temp)

    def get_yearly_histogram_object_from_viv_run(self, file_index):
        self.shear7_bins = list(
            range(
                self.cfg["histogram"]["shear7"]["range"][0],
                self.cfg["histogram"]["shear7"]["range"][1],
                self.cfg["histogram"]["shear7"]["bins"],
            )
        )
        histogram_file = pd.DataFrame(self.shear7_bins, columns=["bins"])
        half_cycles_per_period = {}
        self.histogram_labels = []
        for line_item_index in range(0, len(self.riser_stack_up_properties)):
            if self.riser_stack_up_properties.iloc[line_item_index]["stack_length"] > 0:
                component = self.riser_stack_up_properties.iloc[line_item_index][
                    "component"
                ]
                shear7_x_by_L = self.riser_stack_up_properties.iloc[line_item_index][
                    "shear7_x_by_L_at_max_damage"
                ]
                RadialPos = "Outer"
                component_average_elevation_above_mudline = statistics.mean(
                    [
                        self.riser_stack_up_properties.iloc[line_item_index][
                            "component_bottom_elevation_above_mudline"
                        ],
                        self.riser_stack_up_properties.iloc[line_item_index][
                            "component_top_elevation_above_mudline"
                        ],
                    ]
                )
                label = (
                    component
                    + ", "
                    + RadialPos
                    + "Dia, max_dam, @avg elev {:.1f}".format(
                        component_average_elevation_above_mudline
                    )
                )

                self.histogram_labels.append(label)
                histogram_object = (
                    self.get_histogram_object_at_shear7_x_by_L_from_viv_run(
                        file_index, shear7_x_by_L
                    )
                )
                # Each bin contains half cycles per period.
                half_cycles_per_period[label] = np.asarray(histogram_object)

        # A run with no stress range needs no response rate; zero counts stay zero.
        if any(counts.any() for counts in half_cycles_per_period.values()):
            cycles_per_year = self.get_viv_cycles_per_year(file_index)
        else:
            cycles_per_year = 0
        for label, counts in half_cycles_per_period.items():
            histogram_file[label] = counts * cycles_per_year

        return histogram_file

    def get_histogram_object_at_shear7_x_by_L_from_viv_run(
        self, file_index, shear7_x_by_L
    ):
        x = shear7_x_by_L
        if self.viv_plt_df_array[file_index].empty:
            return [0] * len(self.shear7_bins)

        xp = self.viv_plt_df_array[file_index]["x/L"].tolist()
        fp = self.viv_plt_df_array[file_index]["RMS Stress"].tolist()
        rms_stress = np.interp(x, xp, fp) / 1000
        # A sinusoidal period supplies two rainflow half cycles at the peak-to-peak range.
        stress_range = 2 * np.sqrt(2) * rms_stress
        edges = [*self.shear7_bins, self.cfg["histogram"]["shear7"]["range"][1]]
        if len(edges) < 2:
            raise ValueError("A stress histogram requires at least two bin edges")
        if stress_range == 0:
            return [0] * len(self.shear7_bins)
        if not edges[0] <= stress_range <= edges[-1]:
            raise ValueError(f"Stress range {stress_range} outside histogram bins")

        counts, _ = np.histogram([stress_range, stress_range], bins=edges)
        return counts.tolist()

    def get_viv_cycles_per_year(self, file_index):
        """Full cycles in a 365.25-day year for a single responding SHEAR7 mode."""
        io = os.path.splitext(self.cfg["Shear7_sets"][file_index]["io"])[0] + ".out"
        return shear7_cycles_per_year(io)

    def get_wave_cummulative_histograms(self):
        read_data = ReadData()
        cfg_temp = {"files": {"from_xlsx": [self.cfg["histogram"]["wave"]]}}
        self.wave_cummulative_histograms = read_data.from_xlsx(cfg_temp)

    def get_combined_histograms(self):
        wave = self.wave_cummulative_histograms
        viv = self.viv_cummulative_histograms
        if not np.array_equal(wave["bins"], viv["bins"]):
            raise ValueError("Wave and VIV histogram bins differ")
        unmatched = wave.columns.symmetric_difference(viv.columns)
        if len(unmatched):
            raise ValueError(f"Wave and VIV histogram components differ: {unmatched.tolist()}")
        histogram_cfg = self.cfg.get("histogram") or {}
        _check_histogram_stress_units(histogram_cfg)
        # The cumulative sheets contain only bin starts. Use each source's declared range.
        wave_upper = _histogram_upper_edge(histogram_cfg, "wave")
        viv_upper = _histogram_upper_edge(histogram_cfg, "shear7")
        if wave_upper != viv_upper:
            raise ValueError(f"Wave and VIV histogram bins have incompatible upper edges: {wave_upper}, {viv_upper}")
        if len(wave) and not wave_upper > wave["bins"].iloc[-1]:
            raise ValueError("Histogram upper edge must exceed the final bin start")
        combined = wave.copy()
        for label in wave.columns.drop("bins"):
            combined[label] = wave[label] + viv[label].to_numpy()
        # BS 7910 reads adjacent edges and the count on the lower edge.
        terminal = dict.fromkeys(combined.columns, 0)
        terminal["bins"] = wave_upper
        row_label = len(combined)
        while row_label in combined.index:
            row_label += 1
        combined.loc[row_label] = terminal
        self.combined_histograms = combined

    def save_combined_histograms(self):
        from digitalmodel.infrastructure.utils.data import SaveData

        save_data = SaveData()
        df_array = [
            self.combined_histograms,
            self.wave_cummulative_histograms,
            self.viv_cummulative_histograms,
        ]
        cfg_temp = {
            "FileName": self.cfg["Analysis"]["result_folder"]
            + self.cfg["Analysis"]["file_name"]
            + "_combined_histograms.xlsx",
            "SheetNames": ["combined_fatigue", "wave_fatigue", "viv fatigue"],
            "thin_border": True,
        }
        save_data.DataFrameArray_To_xlsx_openpyxl(df_array, cfg_temp)
