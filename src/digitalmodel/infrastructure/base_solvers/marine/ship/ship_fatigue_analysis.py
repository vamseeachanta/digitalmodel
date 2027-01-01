import os
import logging
import math
import re
import statistics
from decimal import Decimal
import pandas as pd
import numpy as np

from assetutilities.common.utilities import add_cwd_to_filename
from assetutilities.common.data import ReadData
from digitalmodel.common.validate import real
from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis import (
    FatigueAnalysis,
    trace_count,
)

read_data = ReadData()
fatigue_analysis = FatigueAnalysis()

#: Factor from a stated SESAM Xtract stress unit to MPa, the unit of the S-N
#: table (its headings read "Transfer Stress 1 (Mpa)"). SESAM writes stresses
#: in the model's own units, so the caller states the unit (#785).
STRESS_UNIT_TO_MPA = {"Pa": 1.0e-6, "MPa": 1.0}

#: Nodes of a 4-node shell element in the P1 Xtract export.
_P1_NODES = (1, 2, 3, 4)
_P1_COLUMNS = [f"P1({node})" for node in _P1_NODES]
#: Columns that identify an element's material location in one state. A trace
#: is formed only when they agree in every state (follow-up to #5913).
_COORDINATE_COLUMNS = [f"{axis}-coord({node})" for node in _P1_NODES for axis in "XYZ"]
#: The shell face of the file, from its preamble ("Shell surface : Lower").
#: A header token cannot hold a space, so this name never meets a data column.
_SURFACE_COLUMN = "Shell surface"
_IDENTITY_COLUMNS = [_SURFACE_COLUMN, "Superelement"] + _COORDINATE_COLUMNS


def stress_scale_to_mpa(settings):
    """Return the factor that takes the element stresses in ``settings`` to MPa.

    ``settings`` is ``inputs.files.locations.element.settings``. Its
    ``stress_unit`` must be "Pa" or "MPa"; a missing or other unit raises,
    because the S-N curve is in MPa. An unscaled Pa range is 10^6 times too
    large: on one branch of slope m the damage is 10^(6m) times too large, and
    the larger range may also fall on another branch.
    """
    unit = settings.get("stress_unit")
    if unit not in STRESS_UNIT_TO_MPA:
        raise ValueError(
            "inputs.files.locations.element.settings.stress_unit must be one of "
            f"{sorted(STRESS_UNIT_TO_MPA)} (the S-N table is in MPa); got {unit!r}"
        )
    return STRESS_UNIT_TO_MPA[unit]


#: An element number is a whole number written in digits; "1300.0" is
#: accepted as 1300. Anything else (fraction, exponent, inf, text) is refused.
_ELEMENT_TOKEN = re.compile(r"\+?([0-9]+)(?:\.0*)?")
#: A coordinate is a plain decimal number: digits, an optional point and
#: exponent. Underscores, hex and nonfinite words are refused (#5957 round 5).
_DECIMAL_TOKEN = re.compile(r"[+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[eE][+-]?[0-9]+)?")
#: Superelement tokens that name no location: blank, N/A and the float words.
_NO_SUPERELEMENT = re.compile(r"(?:N/A|[+-]?(?:nan|inf(?:inity)?))?", re.IGNORECASE)


def _shell_surface(preamble):
    """The "Shell surface" value of an Xtract preamble (lines 1-5), or None.

    A shell element has two faces: the same element and nodes on the Upper
    and Lower surface are two material locations (#5957 round 5).
    """
    surface = None
    for line in preamble:
        key, sep, value = line.partition(":")
        if sep and key.strip() == _SURFACE_COLUMN:
            if surface is not None or value.strip() not in ("Lower", "Upper"):
                return None
            surface = value.strip()
    return surface


def _read_xtract_tokens(path):
    """Read a P1 Xtract table as text: header on line 6, data from line 7.

    The shared whitespace reader turns a row of numeric tokens into floats, so
    element 9007199254740993 arrived as 9007199254740992, while a row with one
    text field stayed text (#5957 round 4). Here every token stays text and
    ``_xtract_numbers`` parses each column by its own rule.
    """
    with open(path, encoding="utf-8") as handle:
        lines = handle.read().splitlines()
    if len(lines) < 6:
        raise ValueError(f"SESAM Xtract file {path} has no header on line 6")
    header = lines[5].split()
    surface = _shell_surface(lines[:5])
    rows = []
    for number, line in enumerate(lines[6:], start=7):
        tokens = line.split()
        if not tokens:
            continue
        if len(tokens) != len(header):
            raise ValueError(
                f"SESAM Xtract file {path} line {number} has {len(tokens)} fields; "
                f"the header has {len(header)}"
            )
        rows.append(tokens)
    df = pd.DataFrame(rows, columns=header, dtype=object)
    df[_SURFACE_COLUMN] = surface
    return df


def _element_number(token):
    """The exact element number of an Xtract token, or None (see ``_ELEMENT_TOKEN``)."""
    match = _ELEMENT_TOKEN.fullmatch(str(token).strip())
    return int(match.group(1)) if match else None


def _superelement_key(token):
    """The superelement token itself, as text, or None when it names nothing.

    The token is compared exactly: "12" and "1_2" (equal as Decimals, which
    drop underscores) are two superelements (#5957 round 5). Missing ("N/A",
    blank) and nonfinite words ("nan", "inf") give None, so two equal tokens
    of that kind never show the same location (#5957 round 4).
    """
    if token is None:
        return None
    text = str(token).strip()
    return None if _NO_SUPERELEMENT.fullmatch(text) else text


def _decimal_token(token):
    """A coordinate or P1 stress as an exact Decimal, or None for invalid input.

    Compared as binary64, 9007199254740992 and 9007199254740993 (or 301.9 and
    301.90000000000001) are one value and two nodes would match (#5957 round 5).
    """
    text = str(token).strip()
    return Decimal(text) if _DECIMAL_TOKEN.fullmatch(text) else None


def _p1_stress(token):
    """Keep a decimal stress only if it round-trips through the float solver."""
    value = _decimal_token(token)
    if value is None:
        return np.nan
    stress = float(value)
    if not math.isfinite(stress) or (value != Decimal(str(stress)) and value != stress):
        return np.nan
    return stress


def _xtract_numbers(df):
    """Return the token table ``df`` parsed column by column.

    Element: exact Python int, or None (see ``_element_number``).
    Superelement: see ``_superelement_key``. Coordinates: see ``_decimal_token``.
    P1 stress: see ``_p1_stress``.
    Shell surface: text, kept. Every other column: float, with
    "N/A" and text as NaN. A value is parsed alone, never by whole column, so
    one text field cannot leave the rest of a column unparsed (#5957 round 4).
    """
    df = df.copy()
    for column in df.columns:
        tokens = df[column].to_numpy(dtype=object)
        if column == "Element":
            df[column] = pd.Series([_element_number(t) for t in tokens], index=df.index, dtype=object)
        elif column == "Superelement":
            df[column] = pd.Series([_superelement_key(t) for t in tokens], index=df.index, dtype=object)
        elif column in _COORDINATE_COLUMNS:
            df[column] = pd.Series([_decimal_token(t) for t in tokens], index=df.index, dtype=object)
        elif column in _P1_COLUMNS:
            df[column] = [_p1_stress(t) for t in tokens]
        elif column == _SURFACE_COLUMN:
            continue
        else:
            df[column] = pd.to_numeric(pd.Series(tokens, index=df.index), errors="coerce").astype(float)
    return df


def _incomplete_identity(label, identity):
    """Why ``identity`` in state ``label`` cannot fix a location, or None.

    The shell surface and superelement must be stated and all 12 nodal
    coordinates plain finite numbers: two missing values would otherwise
    compare equal (#5957 rounds 2 and 5).
    """
    if identity[_SURFACE_COLUMN] is None:
        return f"shell surface not stated in state {label}"
    if identity["Superelement"] is None:
        return f"superelement missing in state {label}"
    if any(identity[c] is None for c in _COORDINATE_COLUMNS):
        return f"nodal coordinates incomplete in state {label}"
    return None


def _identity_problem(reference, label, identity):
    """Why ``identity`` in state ``label`` is not the element of ``reference``, or None.

    Both identities are complete (see ``_incomplete_identity``).
    """
    ref_label, ref_identity = reference
    if ref_identity[_SURFACE_COLUMN] != identity[_SURFACE_COLUMN]:
        return (
            f"shell surface differs between states {ref_label} "
            f"({ref_identity[_SURFACE_COLUMN]}) and {label} ({identity[_SURFACE_COLUMN]})"
        )
    if ref_identity["Superelement"] != identity["Superelement"]:
        return (
            f"superelement differs between states {ref_label} "
            f"({ref_identity['Superelement']}) and {label} ({identity['Superelement']})"
        )
    # Exact Decimal values: 301.9 equals 301.90, not 301.90000000000001.
    if any(ref_identity[c] != identity[c] for c in _COORDINATE_COLUMNS):
        return f"nodal coordinates differ between states {ref_label} and {label}"
    return None


def _distinct_labels(fatigue_states):
    """Refuse repeated state labels: frames are kept by label, so one would
    silently replace another before any check (#5957 round 2)."""
    labels = [state.get("label") for state in fatigue_states]
    repeated = sorted({str(x) for x in labels if labels.count(x) > 1})
    if repeated:
        raise ValueError(
            f"inputs.files.lcf.fatigue_states labels must be distinct; repeated: {repeated}"
        )


def _element_union(frames):
    """Distinct element ids over all states, in order of first appearance."""
    ids = pd.unique(pd.concat([frame["Element"] for frame in frames], ignore_index=True))
    return [{"element": element} for element in ids]


class ShipFatigueAnalysis:
    def __init__(self):
        pass

    def router(self, cfg):
        if cfg["inputs"]["files"]["lcf"]["file_type"] == "seasam_xtract":
            cfg, stress_output = self.get_fatigue_states_and_stress_timetrace(cfg)
        if cfg["inputs"]["calculation"] == "abs_combined_fatigue":
            if cfg["inputs"]["sesam_extract_type"] == "fast_optimum":
                df = self.get_lcf_timetrace_rainflow_and_fatigue_damage_P1_fast(
                    cfg, stress_output
                )
            else:
                df = self.get_lcf_timetrace_rainflow_and_fatigue_damage(cfg)
                df = self.get_abs_combined_fatigue(df)
            self.save_combined_fatigue_as_csv(cfg, df)
            self.save_combined_fatigue_summary_as_csv(cfg, df)

        return cfg

    def get_lcf_sn_fatigue_damage(self, cfg):
        # TODO Not tested. May not work. DELETE by 01 March 2024.
        logging.info("Calculating LCF fatigue damage by SN cycles ... START")
        df = self.get_fatigue_damage_output_df_for_timetrace(
            cfg["ship_design"]["stress_output"], cfg
        )

        cfg_fat_dam = fatigue_analysis.get_default_sn_cfg()
        for idx in range(0, len(df)):
            cfg_fat_dam["inputs"].update(
                {
                    "SN": [
                        {
                            "s": df.iloc[idx]["stress_timetrace"],
                            "n_cycles": df.iloc[idx]["n_cycles"],
                            "thickness": df.iloc[idx]["thickness"],
                        }
                    ],
                    "fatigue_curve": df.iloc[idx]["fatigue_curve"],
                }
            )
            cfg_fat_dam = fatigue_analysis.router(cfg_fat_dam)
            df.loc[idx, "lcf_damage"] = cfg_fat_dam["fatigue_analysis"]["damage"]

        logging.info("Calculating LCF fatigue damage by SN cycles ... COMPLETE")

        return df

    def get_lcf_timetrace_rainflow_and_fatigue_damage_P1_fast(self, cfg, stress_output):
        logging.info(
            "Calculating LCF fatigue damage by Timetraces ... START    P1 Fast"
        )
        stress_df = self.get_stress_output_df_P1_fast(stress_output, cfg)
        df = pd.DataFrame(columns=["element", "lcf_damage", "status"])
        df["element"] = stress_df["element"]

        settings = cfg["inputs"]["files"]["locations"]["element"]["settings"]
        fatigue_curve = settings["fatigue_curve"]
        # A repetition count multiplies the damage: refuse a negative,
        # infinite, NaN or non-numeric count before any element is summed.
        n_traces = trace_count(
            "inputs.files.locations.element.settings.n_traces", settings["n_traces"]
        )
        thickness = settings["thickness"]
        to_mpa = stress_scale_to_mpa(settings)
        n_states = len(cfg["inputs"]["files"]["lcf"]["fatigue_states"])
        if n_states < 2:
            raise ValueError(
                "inputs.files.lcf.fatigue_states needs at least two fatigue states "
                f"to form a stress range; got {n_states}"
            )

        for idx in range(0, len(stress_df)):
            problem = stress_df.iloc[idx].get("identity_problem")
            if isinstance(problem, str):
                # No trace across different material locations (#5913 follow-up).
                df.loc[idx, "lcf_damage"] = np.nan
                df.loc[idx, "status"] = f"NOT_EVALUATED: {problem}"
                continue
            stresses = stress_df.iloc[idx]["stress_timetrace"]
            if len(stresses) != n_states:
                raise ValueError("stress_timetrace requires one stress per fatigue state")
            s_trace = [real("stress_timetrace", s) * to_mpa for s in stresses]
            # An element with no stress in any state (N/A in the Xtract file)
            # has no damage to report; it is not a zero damage (#785).
            if not all(np.isfinite(s_trace)):
                df.loc[idx, "lcf_damage"] = np.nan
                df.loc[idx, "status"] = "NOT_EVALUATED: stress missing or nonfinite in a fatigue state"
                continue

            if idx % 5000 == 0:
                logging.info(
                    f"   Calculating LCF fatigue damage for elements: {idx} to {idx+1000} ..."
                )

            cfg_fat_dam = fatigue_analysis.get_default_timetrace_cfg()
            if "fatigue_data" in cfg:
                # The S-N table named by the input file, not the default path.
                cfg_fat_dam["fatigue_data"] = dict(cfg["fatigue_data"])
            cfg_fat_dam["inputs"].update(
                {
                    "timetraces": [
                        {
                            "s_trace": s_trace,
                            "n_traces": n_traces,
                            "thickness": thickness,
                        }
                    ],
                    "fatigue_curve": fatigue_curve,
                }
            )

            cfg_fat_dam = fatigue_analysis.router(cfg_fat_dam)

            df.loc[idx, "lcf_damage"] = cfg_fat_dam["fatigue_analysis"]["total_damage"]
            df.loc[idx, "status"] = "evaluated"

        logging.info("Calculating LCF fatigue damage  by Timetraces ... COMPLETE")

        return df

    def get_lcf_timetrace_rainflow_and_fatigue_damage(self, cfg):
        logging.info("Calculating LCF fatigue damage by Timetraces ... START")
        df = self.get_fatigue_damage_output_df_for_timetrace(
            cfg["ship_design"]["stress_output"], cfg
        )

        cfg_fat_dam = fatigue_analysis.get_default_timetrace_cfg()

        for idx in range(0, len(df)):
            if idx % 1000 == 0:
                logging.info(
                    f"   Calculating LCF fatigue damage for elements: {idx} to {idx+1000} ..."
                )
            if cfg["inputs"]["sesam_extract_type"] == "fast_optimum":
                fatigue_curve = cfg["inputs"]["files"]["locations"]["element"][
                    "settings"
                ]["fatigue_curve"]
                n_traces = cfg["inputs"]["files"]["locations"]["element"]["settings"][
                    "n_traces"
                ]
                thickness = cfg["inputs"]["files"]["locations"]["element"]["settings"][
                    "thickness"
                ]
            else:
                df.loc[idx, "fatigue_curve"] = fatigue_curve
                n_traces = df.iloc[idx]["n_traces"]
                thickness = df.iloc[idx]["thickness"]

            cfg_fat_dam["inputs"].update(
                {
                    "timetraces": [
                        {
                            "s_trace": df.iloc[idx]["stress_timetrace"],
                            "n_traces": n_traces,
                            "thickness": thickness,
                        }
                    ],
                    "fatigue_curve": fatigue_curve,
                }
            )
            cfg_fat_dam = fatigue_analysis.router(cfg_fat_dam)
            df.loc[idx, "lcf_damage"] = cfg_fat_dam["fatigue_analysis"]["total_damage"]
            rainflow = [
                timetrace["rainflow"]
                for timetrace in cfg_fat_dam["fatigue_analysis"]["timetraces"]
            ]
            df.loc[idx, "rainflow"] = rainflow

            if not cfg["inputs"]["sesam_extract_type"] == "fast_optimum":
                cfg.update({"fatigue_analysis": cfg_fat_dam["fatigue_analysis"]})

        logging.info("Calculating LCF fatigue damage  by Timetraces ... COMPLETE")

        return df

    def get_abs_combined_fatigue(self, df):
        logging.info("Calculating ABS combined fatigue ... START")
        delta = 0.02
        for idx in range(0, len(df)):
            lcf_damage = df.iloc[idx]["lcf_damage"]
            wave_damage = df.iloc[idx]["wave_damage"]
            combined_damage_numerator = (
                lcf_damage**2
                + wave_damage**2
                + 2 * delta * lcf_damage * wave_damage
            )
            combined_damage_denominator = math.sqrt(lcf_damage**2 + wave_damage**2)
            combined_damage = combined_damage_numerator / combined_damage_denominator
            df.loc[idx, "combined_damage"] = combined_damage

        logging.info("Calculating ABS combined fatigue ... COMPLETE")

        return df

    def save_combined_fatigue_as_csv(self, cfg, df):
        file_name = os.path.join(
            cfg["Analysis"]["result_folder"],
            cfg["Analysis"]["file_name"] + "_combined_fatigue.csv",
        )
        df.to_csv(file_name, index=False)

    def save_combined_fatigue_summary_as_csv(self, cfg, df):
        file_name = os.path.join(
            cfg["Analysis"]["result_folder"],
            cfg["Analysis"]["file_name"] + "_combined_fatigue_summary.csv",
        )
        columns = ["element", "lcf_damage"] + (["status"] if "status" in df else [])
        df_summary = df[columns].copy()
        df_summary.to_csv(file_name, index=False)

    def get_fatigue_states_and_stress_timetrace(self, cfg):
        fatigue_states = cfg["inputs"]["files"]["lcf"]["fatigue_states"]
        if not fatigue_states or (cfg["inputs"].get("sesam_extract_type") == "fast_optimum"
                                  and len(fatigue_states) < 2):
            raise ValueError("inputs.files.lcf.fatigue_states needs at least two fatigue states")
        _distinct_labels(fatigue_states)

        if "directory" in fatigue_states[0]:
            state_files = self.get_state_files_by_directory(fatigue_states)
            fatigue_states_analysis = self.get_fatigue_states_by_directory(state_files)
        elif "file_name" in fatigue_states[0]:
            fatigue_states_analysis = self.get_fatigue_states_by_file_name(
                fatigue_states
            )

        stress_output = self.get_stress_timetrace(cfg, fatigue_states_analysis)

        self.save_stress_output_as_csv(cfg, stress_output)
        if not cfg["inputs"]["sesam_extract_type"] == "fast_optimum":
            cfg.update({"ship_design": {"stress_output": stress_output}})

        return cfg, stress_output

    def get_fatigue_states_by_file_name(self, fatigue_states):
        state_files = []
        for fatigue_state_indx in range(0, len(fatigue_states)):
            valid_file_flag = False

            fatigue_state = fatigue_states[fatigue_state_indx]

            if not os.path.isfile(fatigue_state["file_name"]):
                cwd = os.getcwd()
                fatigue_state["file_name"] = add_cwd_to_filename(
                    fatigue_state["file_name"], cwd
                )
                fatigue_states[fatigue_state_indx] = fatigue_state
            else:
                valid_file_flag = True

            if not valid_file_flag and not os.path.isfile(fatigue_state["file_name"]):
                valid_file_flag = False
                raise ValueError(f"Invalid file: {fatigue_state['file_name']}")

            state_files.append(
                {
                    "state_file": fatigue_state["file_name"],
                    "label": fatigue_state["label"],
                }
            )

        fatigue_states_analysis = [
            {
                "state_files": state_files,
                "basename": None,
            }
        ]

        return fatigue_states_analysis

    def get_state_files_by_directory(self, fatigue_states):
        state_files = []
        for fatigue_state_indx in range(0, len(fatigue_states)):
            valid_directory_flag = False

            fatigue_state = fatigue_states[fatigue_state_indx]

            if not os.path.isdir(fatigue_state["directory"]):
                cwd = os.getcwd()
                fatigue_state["directory"] = add_cwd_to_filename(
                    fatigue_state["directory"], cwd
                )
                fatigue_states[fatigue_state_indx] = fatigue_state
            else:
                valid_directory_flag = True

            if not valid_directory_flag and not os.path.isdir(
                fatigue_state["directory"]
            ):
                valid_directory_flag = False
                raise ValueError(f"Invalid directory: {fatigue_state['directory']}")
            files = self.get_files_in_directory(fatigue_state["directory"])
            files.update({"label": fatigue_state["label"]})
            state_files.append(files)

        return state_files

    def save_stress_output_as_csv(self, cfg, stress_output):
        logging.info("Saving stress output as csv ... START")
        if cfg["inputs"]["sesam_extract_type"] == "fast_optimum":
            df = self.get_stress_output_df_P1_fast(stress_output, cfg)
        else:
            df = self.get_stress_output_df(stress_output, cfg)
        sress_output_file_name = os.path.join(
            cfg["Analysis"]["result_folder"],
            cfg["Analysis"]["file_name"] + "_stress_output.csv",
        )
        df.to_csv(sress_output_file_name, index=False)

        logging.info("Saving stress output as csv ... COMPLETE")

    def get_fatigue_damage_output_df_for_timetrace(self, stress_output, cfg):
        df = self.get_fatigue_df_definition_for_timetrace()

        for fatigue_state_set in stress_output:
            basename = list(fatigue_state_set.keys())[0]

            labels = [
                fatigue_state["label"]
                for fatigue_state in cfg["inputs"]["files"]["lcf"]["fatigue_states"]
            ]
            if fatigue_state_set[basename]["status"] == "Pass":
                for by_type in ["coordinate", "element"]:
                    if by_type in fatigue_state_set[basename].keys():
                        for idx in range(0, len(fatigue_state_set[basename][by_type])):
                            coordinate = fatigue_state_set[basename][by_type][idx][
                                labels[0]
                            ]["coordinate"]
                            if by_type == "coordinate":
                                element = fatigue_state_set[basename][by_type][idx][
                                    labels[0]
                                ]["element"]
                            elif by_type == "element":
                                element = fatigue_state_set[basename][by_type][idx][
                                    labels[0]
                                ]["element"]["element"]
                            stress_timetrace = fatigue_state_set[basename][by_type][
                                idx
                            ]["stress_timetrace"]
                            rainflow = np.nan

                            thickness = fatigue_state_set[basename][by_type][idx][
                                labels[0]
                            ][by_type]["thickness"]
                            stress_method = fatigue_state_set[basename][by_type][idx][
                                labels[0]
                            ][by_type]["stress_method"]
                            fatigue_curve = fatigue_state_set[basename][by_type][idx][
                                labels[0]
                            ][by_type]["fatigue_curve"]
                            n_traces = fatigue_state_set[basename][by_type][idx][
                                labels[0]
                            ][by_type]["n_traces"]
                            wave_damage = fatigue_state_set[basename][by_type][idx][
                                labels[0]
                            ][by_type]["wave_damage"]
                            lcf_damage = np.nan
                            combined_damage = np.nan

                            df.loc[len(df)] = [
                                basename,
                                coordinate,
                                element,
                                stress_timetrace,
                                rainflow,
                                fatigue_state_set[basename]["status"],
                                thickness,
                                stress_method,
                                fatigue_curve,
                                n_traces,
                                lcf_damage,
                                wave_damage,
                                combined_damage,
                            ]

            else:
                coordinate = np.nan
                element = np.nan
                stress_timetrace = np.nan
                rainflow = np.nan
                thickness = np.nan
                stress_method = np.nan
                fatigue_curve = np.nan
                n_cycles = np.nan
                wave_damage = np.nan
                lcf_damage = np.nan
                combined_damage = np.nan

                df.loc[len(df)] = [
                    basename,
                    coordinate,
                    element,
                    stress_timetrace,
                    rainflow,
                    fatigue_state_set[basename]["status"],
                    thickness,
                    stress_method,
                    fatigue_curve,
                    n_cycles,
                    lcf_damage,
                    wave_damage,
                    combined_damage,
                ]

        return df

    def get_stress_output_df_P1_fast(self, stress_output, cfg):
        data = stress_output[0][None]
        if data["status"] != "Pass":
            raise ValueError(f"SESAM Xtract stresses could not be read: {data.get('error')}")

        df = pd.DataFrame(data["element"])

        return df

    def get_stress_output_df(self, stress_output, cfg):
        df = self.get_stress_df_definition()

        labels = [
            fatigue_state["label"]
            for fatigue_state in cfg["inputs"]["files"]["lcf"]["fatigue_states"]
        ]
        for fatigue_state_set in stress_output:
            basename = list(fatigue_state_set.keys())[0]

            if fatigue_state_set[basename]["status"] == "Pass":
                for by_type in ["coordinate", "element"]:
                    if by_type in fatigue_state_set[basename].keys():
                        for idx in range(0, len(fatigue_state_set[basename][by_type])):
                            coordinate = fatigue_state_set[basename][by_type][idx][
                                labels[0]
                            ]["coordinate"]
                            if by_type == "coordinate":
                                element = fatigue_state_set[basename][by_type][idx][
                                    labels[0]
                                ]["element"]
                            elif by_type == "element":
                                element = fatigue_state_set[basename][by_type][idx][
                                    labels[0]
                                ]["element"]["element"]
                            stress_timetrace = fatigue_state_set[basename][by_type][
                                idx
                            ]["stress_timetrace"]
                            thickness = fatigue_state_set[basename][by_type][idx][
                                labels[0]
                            ][by_type]["thickness"]
                            stress_method = fatigue_state_set[basename][by_type][idx][
                                labels[0]
                            ][by_type]["stress_method"]

                            df.loc[len(df)] = [
                                basename,
                                coordinate,
                                element,
                                stress_timetrace,
                                fatigue_state_set[basename]["status"],
                                thickness,
                                stress_method,
                            ]

            else:
                coordinate = np.nan
                element = np.nan
                stress_timetrace = np.nan
                thickness = np.nan
                stress_method = np.nan

                df.loc[len(df)] = [
                    basename,
                    coordinate,
                    element,
                    stress_timetrace,
                    fatigue_state_set[basename]["status"],
                    thickness,
                    stress_method,
                ]

        return df

    def get_stress_df_definition(self):
        columns = (
            ["basename"]
            + ["coordinate", "element"]
            + ["stress_timetrace"]
            + ["status"]
            + ["thickness", "stress_method"]
        )

        df = pd.DataFrame(columns=columns)

        return df

    def get_fatigue_df_definition_for_timetrace(self):
        columns = (
            ["basename"]
            + ["coordinate", "element"]
            + ["stress_timetrace"]
            + ["rainflow"]
            + ["status"]
            + ["thickness", "stress_method", "fatigue_curve", "n_traces"]
            + ["lcf_damage", "wave_damage", "combined_damage"]
        )

        df = pd.DataFrame(columns=columns)

        return df

    def get_stress_timetrace(self, cfg, fatigue_state_sets):
        stress_output = []
        for fatigue_state_set in fatigue_state_sets:
            logging.info(
                f"Getting stress data for fatigue pair: {fatigue_state_set['basename']}"
            )
            try:
                fatigue_state_set = self.read_files_and_get_data_as_df(
                    fatigue_state_set, cfg
                )
                if cfg["inputs"]["sesam_extract_type"] == "fast_optimum":
                    stress_data_by_set = self.get_stress_data_by_set_P1_fast(
                        cfg, fatigue_state_set
                    )
                else:
                    stress_data_by_set = self.get_stress_data_by_set(
                        cfg, fatigue_state_set
                    )
                status = "Pass"

            except Exception as e:
                logging.warning(
                    f"   Could not get stress data for pair: {fatigue_state_set['basename']} due to error: {e}"
                )

                stress_data_by_set = {"error": str(e)}
                status = "Fail"

            stress_data_by_set.update({"status": status})
            stress_output.append({fatigue_state_set["basename"]: stress_data_by_set})

        return stress_output

    def get_stress_data_by_set_P1_fast(self, cfg, fatigue_state_pair):
        stress_data_output_by_pair = {}
        labels = [
            fatigue_state_pair["state_files"][i]["label"]
            for i in range(0, len(fatigue_state_pair["state_files"]))
        ]

        logging.info("   Getting stress data by elements ... START")
        element_data = cfg["inputs"]["files"]["locations"]["element"]["data"]
        if element_data == "All":
            # Every element of every state: one missing from the first state is
            # still reported, not dropped (#5957 round 2).
            element_data = _element_union(
                [fatigue_state_pair[label + "_df"] for label in labels]
            )

        element_output_array = []
        for element_dict in element_data:
            element_output = {}
            stress_timetrace = []
            reference = None
            problem = None
            for label in labels:
                df = fatigue_state_pair[label + "_df"]

                stress_output = self.get_stress_data_for_element_P1_fast(
                    element_dict, df, label
                )
                stress_timetrace.append(stress_output["S"])
                # The element number alone does not fix the material location:
                # require one row per state with the same superelement and nodes.
                if problem is not None:
                    continue
                if stress_output["rows"] != 1:
                    problem = f"element has {stress_output['rows']} rows in state {label}"
                elif _incomplete_identity(label, stress_output["identity"]):
                    problem = _incomplete_identity(label, stress_output["identity"])
                elif reference is None:
                    reference = (label, stress_output["identity"])
                else:
                    problem = _identity_problem(reference, label, stress_output["identity"])

            element_output.update({"stress_timetrace": stress_timetrace})
            element_output.update({"element": element_dict["element"]})
            element_output.update({"identity_problem": problem})
            element_output_array.append(element_output)

        stress_data_output_by_pair.update({"element": element_output_array})
        logging.info("   Getting stress data by elements ... COMPLETE")

        return stress_data_output_by_pair

    def get_stress_data_by_set(self, cfg, fatigue_state_pair):
        stress_data_output_by_pair = {}

        labels = [
            fatigue_state_pair["state_files"][i]["label"]
            for i in range(0, len(fatigue_state_pair["state_files"]))
        ]

        if cfg["inputs"]["files"]["locations"]["coordinate"]["flag"]:
            logging.info("   Getting stress data by coordinates ... START")
            coordinate_data = cfg["inputs"]["files"]["locations"]["coordinate"]["data"]

            coordinate_output_array = []
            for coordinate in coordinate_data:
                coordinate_output = {}
                stress_timetrace = []
                for label in labels:
                    df = fatigue_state_pair[label + "_df"]

                    stress_output = self.get_stress_data_for_coordinate(
                        coordinate, df, label
                    )
                    coordinate_output.update({label: stress_output})
                    if coordinate["stress_method"] == "mean":
                        stress_timetrace.append(stress_output["S_mean"])
                    elif coordinate["stress_method"] == "max":
                        if stress_output["S_max"] < 0:
                            stress_timetrace.append(stress_output["S_min"])
                        else:
                            stress_timetrace.append(stress_output["S_max"])
                    else:
                        raise ValueError(
                            f"Invalid stress method: {coordinate['stress_method']}"
                        )

                coordinate_output.update({"stress_timetrace": stress_timetrace})
                coordinate_output_array.append(coordinate_output)

            stress_data_output_by_pair.update({"coordinate": coordinate_output_array})
            logging.info("   Getting stress data by coordinates ... COMPLETE")

        if cfg["inputs"]["files"]["locations"]["element"]["flag"]:
            logging.info("   Getting stress data by elements ... START")
            element_data = cfg["inputs"]["files"]["locations"]["element"]["data"]
            if element_data == "All":
                df = fatigue_state_pair[labels[0] + "_df"]
                element_data = list(df["Element"])
                element_data = [{"element": element} for element in element_data]

            element_output_array = []
            element_settings = cfg["inputs"]["files"]["locations"]["element"][
                "settings"
            ].copy()
            for element_dict in element_data:
                element_settings.update(element_dict)
                element_dict = element_settings.copy()
                element_output = {}
                stress_timetrace = []
                for label in labels:
                    df = fatigue_state_pair[label + "_df"]

                    stress_output = self.get_stress_data_for_element(
                        element_dict, df, label
                    )
                    element_output.update({label: stress_output})
                    if element_dict["stress_method"] == "mean":
                        stress_timetrace.append(stress_output["S_mean"])
                    elif element_dict["stress_method"] == "max":
                        if stress_output["S_max"] < 0:
                            stress_timetrace.append(stress_output["S_min"])
                        else:
                            stress_timetrace.append(stress_output["S_max"])
                    else:
                        raise ValueError(
                            f"Invalid stress method: {element_dict['stress_method']}"
                        )

                element_output.update({"stress_timetrace": stress_timetrace})
                element_output_array.append(element_output)

            stress_data_output_by_pair.update({"element": element_output_array})
            logging.info("   Getting stress data by elements ... COMPLETE")

        return stress_data_output_by_pair

    def get_stress_data_for_coordinate(self, coordinate, df, label):
        logging.info(
            f"      Getting stress data, state: {label}, coordinate: x {coordinate['x']}, y {coordinate['y']}, x {coordinate['z']}"
        )
        stress_output = {}

        df_filter = df[
            (df["x_min"] <= coordinate["x"])
            & (df["x_max"] >= coordinate["x"])
            & (df["y_min"] <= coordinate["y"])
            & (df["y_max"] >= coordinate["y"])
            & (df["z_min"] <= coordinate["z"])
            & (df["z_max"] >= coordinate["z"])
        ]
        stress_output.update({"coordinate": coordinate.copy()})
        stress_output.update({"element": df_filter["Element"].to_list()})
        stress_output.update({"S_mean": round(float(df_filter["S_mean"].mean()), 0)})
        stress_output.update({"S_max": round(float(df_filter["S_max"].max()), 0)})
        stress_output.update({"S_min": round(float(df_filter["S_min"].min()), 0)})
        stress_output.update({"label": label})

        return stress_output

    def get_stress_data_for_element_P1_fast(self, element_dict, df, label):
        # logging.info(
        #     f"      Getting stress data for state: {label}, element: {element_dict['element']}"
        # )

        element = _element_number(element_dict["element"])
        if element is None:
            raise ValueError("Invalid element number in element selection")
        df_filter = df[df["Element"] == element]
        rows = len(df_filter)

        # Full precision: rounding here, in the input unit, before the scale to
        # MPa turned 31.0132 MPa into 31 MPa (#5913 follow-up).
        stress_output = {
            "S": float(df_filter["S"].iloc[0]) if rows == 1 else np.nan,
            "Element": element_dict["element"],
            "rows": rows,
            "identity": (
                {c: df_filter[c].iloc[0] for c in _IDENTITY_COLUMNS} if rows == 1 else None
            ),
        }
        stress_output.update({"element": element_dict.copy()})

        return stress_output

    def get_stress_data_for_element(self, element_dict, df, label):
        logging.info(
            f"      Getting stress data for state: {label}, element: {element_dict['element']}"
        )
        stress_output = {}

        df_filter = df[df["Element"] == element_dict["element"]]

        x = statistics.mean(df_filter["x_min"].tolist() + df_filter["x_max"].tolist())
        y = statistics.mean(df_filter["y_min"].tolist() + df_filter["y_max"].tolist())
        z = statistics.mean(df_filter["z_min"].tolist() + df_filter["z_max"].tolist())
        coordinate = {
            "x": round(float(x), 2),
            "y": round(float(y), 2),
            "z": round(float(z), 2),
        }
        stress_output.update({"coordinate": coordinate})

        stress_output.update({"element": element_dict.copy()})
        stress_output.update({"S_mean": round(float(df_filter["S_mean"].mean()), 0)})
        stress_output.update({"S_max": round(float(df_filter["S_max"].max()), 0)})
        stress_output.update({"S_min": round(float(df_filter["S_min"].min()), 0)})
        stress_output.update({"label": label})

        return stress_output

    def read_files_and_get_data_as_df(self, fatigue_state_pair, cfg):
        status = {}
        for state_file in fatigue_state_pair["state_files"]:
            if (
                "sesam_extract_type" in cfg["inputs"]
                and cfg["inputs"]["sesam_extract_type"] == "fast_optimum"
            ):
                state_df = _read_xtract_tokens(state_file["state_file"])
                transformed_df = self.transform_df_for_P1_stress_fast_process(
                    state_df, state_file, cfg
                )
            else:
                state_df = self.read_seasam_xtract(state_file["state_file"])
                transformed_df = self.transform_df_for_stress_analysis(
                    state_df, state_file
                )
            fatigue_state_pair.update({(state_file["label"] + "_df"): transformed_df})
            if len(transformed_df) > 0:
                status.update({state_file["label"]: "Pass"})
            else:
                status.update({state_file["label"]: "Fail"})
        fatigue_state_pair.update({"status": status})

        return fatigue_state_pair

    def transform_df_for_P1_stress_fast_process(self, df, state_file, cfg):
        logging.info(
            f"      Transforming data for: {state_file['state_file']} ... START"
        )

        tokens = df
        df = _xtract_numbers(df)

        stress_method = cfg["inputs"]["files"]["locations"]["element"]["settings"][
            "stress_method"
        ]

        # The identity columns are required too: without them two states
        # could not be shown to hold the same material location.
        required = ["Element"] + _P1_COLUMNS + _IDENTITY_COLUMNS
        missing = [c for c in required if c not in df.columns]
        if missing:
            raise ValueError(
                f"SESAM Xtract file {state_file['state_file']} lacks columns {missing}"
            )
        # An infinite id matches itself in every state (#5957 round 3), and a
        # float id joins 2**53 and 2**53 + 1 (#5957 round 4): require an exact
        # whole number, parsed from the token itself.
        invalid = df["Element"].isna()
        if invalid.any():
            raise ValueError(
                f"SESAM Xtract file {state_file['state_file']} has rows without a valid element "
                f"number (a whole number in digits): {tokens.loc[invalid, 'Element'].tolist()[:5]}"
            )
        # A nonfinite nodal stress (N/A, nan, inf, -inf, text) blanks all four
        # before the summary: a finite min or max would otherwise hide an
        # infinite node (#5957 round 3), and skipna=False alone sees only NaN.
        # No rounding: it would act in the input unit, before the scale to MPa.
        df_stress = df[_P1_COLUMNS]
        if stress_method == "mean":
            df["S"] = df_stress.mean(axis=1, skipna=False)
        elif stress_method == "max":
            df["S"] = df_stress.max(axis=1, skipna=False)
        elif stress_method == "min":
            df["S"] = df_stress.min(axis=1, skipna=False)
        else:
            raise ValueError(f"Stress summary method NOT implemented: {stress_method}")

        df = df[["Element", "S"] + _IDENTITY_COLUMNS]

        logging.info(f"      Transforming data for: {state_file['state_file']} ... END")

        return df

    def transform_df_for_stress_analysis(self, df, state_file):
        logging.info(
            f"      Transforming data for: {state_file['state_file']} ... START"
        )

        # Convert columns to float
        if len(df.keys()) == 18:
            number_of_nodes = 4
        else:
            number_of_nodes = 8

        df.replace("N/A", np.nan, inplace=True)
        for column in df.columns:
            try:
                df[column] = df[column].astype(float)
            except:
                logging.debug(f"      Could not convert column {column} to float")

        add_columns = [
            "x_min",
            "x_max",
            "y_min",
            "y_max",
            "z_min",
            "S_mean",
            "S_max",
            "S_min",
        ]
        for column in add_columns:
            df[column] = np.nan

        if number_of_nodes == 4:
            df = self.get_df_with_4_nodes(df)
        elif number_of_nodes == 8:
            df = self.get_df_with_8_nodes(df)

        logging.info(f"      Transforming data for: {state_file['state_file']} ... END")
        return df

    def get_df_with_4_nodes(self, df):
        try:
            for df_row in range(0, len(df)):
                df.loc[df_row, "x_min"] = min(
                    df.iloc[df_row]["X-coord(1)"],
                    df.iloc[df_row]["X-coord(2)"],
                    df.iloc[df_row]["X-coord(3)"],
                    df.iloc[df_row]["X-coord(4)"],
                )
                df.loc[df_row, "x_max"] = max(
                    df.iloc[df_row]["X-coord(1)"],
                    df.iloc[df_row]["X-coord(2)"],
                    df.iloc[df_row]["X-coord(3)"],
                    df.iloc[df_row]["X-coord(4)"],
                )
                df.loc[df_row, "y_min"] = min(
                    df.iloc[df_row]["Y-coord(1)"],
                    df.iloc[df_row]["Y-coord(2)"],
                    df.iloc[df_row]["Y-coord(3)"],
                    df.iloc[df_row]["Y-coord(4)"],
                )
                df.loc[df_row, "y_max"] = max(
                    df.iloc[df_row]["Y-coord(1)"],
                    df.iloc[df_row]["Y-coord(2)"],
                    df.iloc[df_row]["Y-coord(3)"],
                    df.iloc[df_row]["Y-coord(4)"],
                )
                df.loc[df_row, "z_min"] = min(
                    df.iloc[df_row]["Z-coord(1)"],
                    df.iloc[df_row]["Z-coord(2)"],
                    df.iloc[df_row]["Z-coord(3)"],
                    df.iloc[df_row]["Z-coord(4)"],
                )
                df.loc[df_row, "z_max"] = max(
                    df.iloc[df_row]["Z-coord(1)"],
                    df.iloc[df_row]["Z-coord(2)"],
                    df.iloc[df_row]["Z-coord(3)"],
                    df.iloc[df_row]["Z-coord(4)"],
                )

                if "VONMISES(1)" in df.columns:
                    stress_nomenclature = "VONMISES"
                elif "SIGXX(1)" in df.columns:
                    stress_nomenclature = "SIGXX"
                elif "SIGYY(1)" in df.columns:
                    stress_nomenclature = "SIGYY"
                elif "TAUXY(1)" in df.columns:
                    stress_nomenclature = "TAUXY"
                elif "P1(1)" in df.columns:
                    stress_nomenclature = "P1"
                else:
                    raise ValueError("Could not find stress column")

                df.loc[df_row, "S_mean"] = statistics.mean(
                    [
                        df.iloc[df_row][stress_nomenclature + "(1)"],
                        df.iloc[df_row][stress_nomenclature + "(2)"],
                        df.iloc[df_row][stress_nomenclature + "(3)"],
                        df.iloc[df_row][stress_nomenclature + "(4)"],
                    ]
                )

                df.loc[df_row, "S_max"] = max(
                    [
                        df.iloc[df_row][stress_nomenclature + "(1)"],
                        df.iloc[df_row][stress_nomenclature + "(2)"],
                        df.iloc[df_row][stress_nomenclature + "(3)"],
                        df.iloc[df_row][stress_nomenclature + "(4)"],
                    ]
                )

                df.loc[df_row, "S_min"] = min(
                    [
                        df.iloc[df_row][stress_nomenclature + "(1)"],
                        df.iloc[df_row][stress_nomenclature + "(2)"],
                        df.iloc[df_row][stress_nomenclature + "(3)"],
                        df.iloc[df_row][stress_nomenclature + "(4)"],
                    ]
                )
        except Exception as e:
            logging.warning(f"Could not transform data: {e}")

        return df

    def get_df_with_8_nodes(self, df):
        for df_row in range(0, len(df)):
            df.loc[df_row, "x_min"] = min(
                df.iloc[df_row]["X-coord(1)"],
                df.iloc[df_row]["X-coord(2)"],
                df.iloc[df_row]["X-coord(3)"],
                df.iloc[df_row]["X-coord(4)"],
                df.iloc[df_row]["X-coord(5)"],
                df.iloc[df_row]["X-coord(6)"],
                df.iloc[df_row]["X-coord(7)"],
                df.iloc[df_row]["X-coord(8)"],
            )
            df.loc[df_row, "x_max"] = max(
                df.iloc[df_row]["X-coord(1)"],
                df.iloc[df_row]["X-coord(2)"],
                df.iloc[df_row]["X-coord(3)"],
                df.iloc[df_row]["X-coord(4)"],
                df.iloc[df_row]["X-coord(5)"],
                df.iloc[df_row]["X-coord(6)"],
                df.iloc[df_row]["X-coord(7)"],
                df.iloc[df_row]["X-coord(8)"],
            )
            df.loc[df_row, "y_min"] = min(
                df.iloc[df_row]["Y-coord(1)"],
                df.iloc[df_row]["Y-coord(2)"],
                df.iloc[df_row]["Y-coord(3)"],
                df.iloc[df_row]["Y-coord(4)"],
                df.iloc[df_row]["Y-coord(5)"],
                df.iloc[df_row]["Y-coord(6)"],
                df.iloc[df_row]["Y-coord(7)"],
                df.iloc[df_row]["Y-coord(8)"],
            )
            df.loc[df_row, "y_max"] = max(
                df.iloc[df_row]["Y-coord(1)"],
                df.iloc[df_row]["Y-coord(2)"],
                df.iloc[df_row]["Y-coord(3)"],
                df.iloc[df_row]["Y-coord(4)"],
                df.iloc[df_row]["Y-coord(5)"],
                df.iloc[df_row]["Y-coord(6)"],
                df.iloc[df_row]["Y-coord(7)"],
                df.iloc[df_row]["Y-coord(8)"],
            )
            df.loc[df_row, "z_min"] = min(
                df.iloc[df_row]["Z-coord(1)"],
                df.iloc[df_row]["Z-coord(2)"],
                df.iloc[df_row]["Z-coord(3)"],
                df.iloc[df_row]["Z-coord(4)"],
                df.iloc[df_row]["Z-coord(5)"],
                df.iloc[df_row]["Z-coord(6)"],
                df.iloc[df_row]["Z-coord(7)"],
                df.iloc[df_row]["Z-coord(8)"],
            )
            df.loc[df_row, "z_max"] = max(
                df.iloc[df_row]["Z-coord(1)"],
                df.iloc[df_row]["Z-coord(2)"],
                df.iloc[df_row]["Z-coord(3)"],
                df.iloc[df_row]["Z-coord(4)"],
                df.iloc[df_row]["Z-coord(5)"],
                df.iloc[df_row]["Z-coord(6)"],
                df.iloc[df_row]["Z-coord(7)"],
                df.iloc[df_row]["Z-coord(8)"],
            )

            if "VONMISES(1)" in df.columns:
                stress_nomenclature = "VONMISES"
            elif "SIGXX(1)" in df.columns:
                stress_nomenclature = "SIGXX"
            elif "SIGYY(1)" in df.columns:
                stress_nomenclature = "SIGYY"
            elif "TAUXY(1)" in df.columns:
                stress_nomenclature = "TAUXY"
            else:
                raise ValueError("Could not find stress column")

            df.loc[df_row, "S_mean"] = statistics.mean(
                [
                    df.iloc[df_row][stress_nomenclature + "(1)"],
                    df.iloc[df_row][stress_nomenclature + "(2)"],
                    df.iloc[df_row][stress_nomenclature + "(3)"],
                    df.iloc[df_row][stress_nomenclature + "(4)"],
                    df.iloc[df_row][stress_nomenclature + "(5)"],
                    df.iloc[df_row][stress_nomenclature + "(6)"],
                    df.iloc[df_row][stress_nomenclature + "(7)"],
                    df.iloc[df_row][stress_nomenclature + "(8)"],
                ]
            )

            df.loc[df_row, "S_max"] = max(
                [
                    df.iloc[df_row][stress_nomenclature + "(1)"],
                    df.iloc[df_row][stress_nomenclature + "(2)"],
                    df.iloc[df_row][stress_nomenclature + "(3)"],
                    df.iloc[df_row][stress_nomenclature + "(4)"],
                    df.iloc[df_row][stress_nomenclature + "(5)"],
                    df.iloc[df_row][stress_nomenclature + "(6)"],
                    df.iloc[df_row][stress_nomenclature + "(7)"],
                    df.iloc[df_row][stress_nomenclature + "(8)"],
                ]
            )

            df.loc[df_row, "S_min"] = min(
                [
                    df.iloc[df_row][stress_nomenclature + "(1)"],
                    df.iloc[df_row][stress_nomenclature + "(2)"],
                    df.iloc[df_row][stress_nomenclature + "(3)"],
                    df.iloc[df_row][stress_nomenclature + "(4)"],
                    df.iloc[df_row][stress_nomenclature + "(5)"],
                    df.iloc[df_row][stress_nomenclature + "(6)"],
                    df.iloc[df_row][stress_nomenclature + "(7)"],
                    df.iloc[df_row][stress_nomenclature + "(8)"],
                ]
            )

        return df

    def read_seasam_xtract(self, seasam_xtract_file):
        logging.info(f"      Reading file: {seasam_xtract_file} ... START")
        cfg = {
            "io": seasam_xtract_file,
            "start_line": 6,
            "end_line": 6,
            "DataFrame": False,
        }

        column_data = (
            read_data.from_ascii_file_get_structured_data_delimited_white_space(cfg)
        )
        columns = [data[0] for data in column_data]

        cfg = {
            "io": seasam_xtract_file,
            "start_line": 7,
            "columns": columns,
            "DataFrame": True,
        }

        df = read_data.from_ascii_file_get_structured_data_delimited_white_space(cfg)

        logging.info(f"      Reading file: {seasam_xtract_file} ... END")
        return df

    def get_fatigue_states_by_directory(self, state_files):
        fatigue_states_analysis = []

        for state_file_index in range(0, len(state_files[0]["basenames"])):
            basename_first_set = state_files[0]["basenames"][state_file_index]
            state_files_for_basename = []
            for state_file_set in state_files:
                basename_index = state_file_set["basenames"].index(basename_first_set)
                state_file = state_file_set["files"][basename_index]
                state_files_for_basename.append(
                    {"state_file": state_file, "label": state_file_set["label"]}
                )

            fatigue_state = {
                "state_files": state_files_for_basename,
                "basename": basename_first_set,
            }
            fatigue_states_analysis.append(fatigue_state)

        return fatigue_states_analysis

    def get_files_in_directory(self, directory):
        from assetutilities.engine import engine

        cfg_file_management = {
            "basename": "file_management",
            "files": {
                "files_in_current_directory": {"flag": False, "directory": directory},
                "extension": "txt",
            },
        }
        cfg_result = engine(inputfile=None, cfg=cfg_file_management)
        files = cfg_result["file_management"]

        return files
