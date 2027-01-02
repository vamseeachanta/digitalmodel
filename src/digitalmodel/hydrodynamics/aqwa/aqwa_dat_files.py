# Standard library imports
import glob
import logging
import math
import os
import re
from numbers import Integral
from .dat_frequency import parse_frequency_records, parse_frequency_grids
from dataclasses import dataclass, field
from typing import Dict, Iterable, List, Optional, Tuple

# Third party imports
import pandas as pd  # noqa : F401
from assetutilities.common.data import ReadData, SaveData
from assetutilities.common.file_management import FileManagement
from assetutilities.common.utilities import is_file_valid_func
from assetutilities.common.yml_utilities import WorkingWithYAML

# Reader imports
from digitalmodel.common.validate import finite_values, in_range, positive
from digitalmodel.hydrodynamics.aqwa.aqwa_utilities import AqwaUtilities

try:
    import numpy as np
except ImportError:  # pragma: no cover - numpy is required but guard for optional envs
    np = None  # type: ignore[assignment]

wwy = WorkingWithYAML()


fm = FileManagement()
au = AqwaUtilities()
rd = ReadData()
save_data = SaveData()
white_space = " "


_STRUCTURE = re.compile(r"^\s*(?:\S{1,2}\s+)?(ELM|WFS|EL|WF)([0-9]{1,2})(?:\s|$)", re.I)
_STIFFNESS = re.compile(r"ITNK|GMXX|GMYY|LSTF|ASTF", re.I)
_DAMPING = re.compile(r"FIDP|AIDP", re.I)
_TERMINATOR = re.compile(r"(?:\S{1,2}\s+)?(?:FINI|NONE)", re.I)


def _series_end(line: str, kind: str) -> bool:
    """True for a FINI/NONE record that ends a Deck 2 or Deck 7 series.

    The series terminator is a header record with its keyword in columns
    11-14 (Aqwa Reference Manual 2025 R1 §3.4.2). In an ELM block a FINI in
    columns 7-10 only separates internal tanks (§6.14.7) and keeps the block
    open. WFS blocks have no such separator, so any FINI or NONE ends them.
    """
    if kind == "EL":
        return line[10:14].upper() in ("FINI", "NONE") and not line[14:].strip()
    return bool(_TERMINATOR.fullmatch(line.strip()))

_STRC = re.compile(r"^\s*(?:\d+)?\s*STRC\s+(\d+)\s*$", re.I)
# Aqwa accepts up to 99 structures (Aqwa Reference Manual 2025 R1 §6.1).
_MAX_STRUCTURE = 99


@dataclass
class DATFrequencyGrid:
    frequencies: List[float] = field(default_factory=list)
    periods: List[float] = field(default_factory=list)
    directions_deg: List[float] = field(default_factory=list)
    frequency_unit: str = "rad/s"

    def as_array(self) -> "np.ndarray":  # pragma: no cover - thin wrapper
        if np is None:
            raise ImportError("NumPy is required to produce array output")
        return np.asarray(self.frequencies, dtype=float)


@dataclass
class DATDragMatrix:
    matrix: "np.ndarray"
    row_labels: List[str]
    column_labels: List[str]


@dataclass
class DATDeckOneMetadata:
    cog_element: Optional[int]
    cog_coordinates: Optional[Tuple[float, float, float]]
    raw_lines: List[str]


@dataclass
class DATInspectionResult:
    dat_path: str
    decks: Dict[int, List[str]]
    options: Dict[str, bool]
    frequency_grid: DATFrequencyGrid
    drag_matrix: Optional[DATDragMatrix]
    deck_one: DATDeckOneMetadata
    mass: float = 0.0
    inertia: Dict[str, float] = field(default_factory=dict)
    restoring: Dict[str, float] = field(default_factory=dict)
    frequency_grids: Dict[int, DATFrequencyGrid] = field(default_factory=dict)


class AqwaDATFiles:
    def __init__(self):
        pass

    def router(self, cfg):
        self.process_all_data_categories(cfg)

    def process_all_data_categories(self, cfg):
        for dc_cfg in cfg["inputs"]:
            data_category = str(dc_cfg["data"]["category"])
            data_category = data_category.zfill(2)
            dc_data = self.get_dc_data(cfg, dc_cfg, data_category)
            self.write_dc_data(dc_data, data_category, dc_cfg, cfg)

    def get_dc_data(self, cfg, dc_cfg, data_category):

        dc_header = self.get_dc_header(data_category)

        dc_body_func = getattr(self, f"get_dc_{data_category}_body")
        dc_body = dc_body_func(cfg, dc_cfg)

        dc_footer = self.get_dc_footer(data_category)
        dc_data = dc_header + dc_body + dc_footer

        return dc_data

    def write_dc_data(self, dc_data, data_category, dc_cfg, cfg):
        output_directory = cfg["Analysis"]["file_management_output_directory"]
        file_prefix = dc_cfg.get("file_prefix", None)
        if file_prefix is None:
            file_prefix = ""
        file_name = file_prefix + data_category + "." + dc_cfg["file_extension"]
        io = os.path.join(output_directory, file_name)
        save_data_cfg = {"io": io, "data": dc_data}
        save_data.save_ascii_file_from_array(dc_data, io)

    def get_dc_header(self, data_category):
        file_name = f"{data_category}_header.deck"

        library_name = "digitalmodel"
        library_file_cfg = {
            "filename": f"base_configs/modules/aqwa/template_decks/{file_name}",
            "library_name": library_name,
        }

        file_name = wwy.get_library_filename(library_file_cfg)
        rd_cfg = {"io": file_name}
        file_array = rd.from_ascii_file_get_lines_as_string_arrays(rd_cfg)

        return file_array

    def get_dc_footer(self, data_category):
        file_name = f"{data_category}_footer.deck"

        library_name = "digitalmodel"
        library_file_cfg = {
            "filename": f"base_configs/modules/aqwa/template_decks/{file_name}",
            "library_name": library_name,
        }

        file_name = wwy.get_library_filename(library_file_cfg)
        rd_cfg = {"io": file_name}
        file_array = rd.from_ascii_file_get_lines_as_string_arrays(rd_cfg)

        return file_array

    def get_dc_01_body(self, cfg, dc_cfg):
        raw_data = dc_cfg["data"]["raw"]
        body = []
        for body_item_idx in range(0, len(raw_data)):
            body_item = raw_data[body_item_idx]
            structure = body_item["structure"]
            node = body_item["node"]
            X = body_item["X"]
            X = f"{X:.3f}"
            Y = body_item["Y"]
            Y = f"{Y:.3f}"
            Z = body_item["Z"]
            Z = f"{Z:.3f}"

            body_item_str = f"{white_space:>1s}{white_space:>3s}{structure:>2d}{node:>5d}{white_space:>4s}{white_space:>5s}{X:>10s}{Y:>10s}{Z:>10s}"
            body.append(body_item_str)

        return body

    def get_dc_03_body(self, cfg, dc_cfg):
        raw_data = dc_cfg["data"]["raw"]
        body = []
        for body_item_idx in range(0, len(raw_data)):
            body_item = raw_data[body_item_idx]

            structure = body_item["structure"]
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'STRC':>4s}{white_space:>5s}{structure:>5d}"
            body.append(body_item_str)

            node = body_item["node"]
            mass = body_item["mass"]
            mass = f"{mass:.1f}"

            # For units of mass, the unit is in kg?
            # mass = f"{mass:.3e}"

            # For units of mass, the unit is in mT?
            body_item_str = f"{white_space:>1s}{white_space:>3s}{1:>2d}{white_space:>4s}{white_space:>5s}{node:>5d}{mass:>10s}"
            body.append(body_item_str)

            # For units of mass, the unit is in kg?
            # body_item_str = f"{white_space:>1s}{white_space:>3s}{body_item_idx+1:>2d}{white_space:>4s}{white_space:>5s}{node:>5d}{white_space:>4s}{white_space:>5s}{mass:>10s}"
            # body.append(body_item_str)

        return body

    def get_dc_04_body(self, cfg, dc_cfg):
        raw_data = dc_cfg["data"]["raw"]
        element_type = dc_cfg["data"]["element_type"]
        body = []
        for body_item_idx in range(0, len(raw_data)):
            body_item = raw_data[body_item_idx]

            structure = body_item["structure"]
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'STRC':>4s}{white_space:>5s}{structure:>5d}"
            body.append(body_item_str)

            node = body_item["node"]
            Ixx = body_item.get("Ixx", 0)
            Ixx = f"{Ixx:.3e}"
            Ixy = body_item.get("Ixy", 0)
            Ixy = f"{Ixy:.3e}"
            Ixz = body_item.get("Ixz", 0)
            Ixz = f"{Ixz:.3e}"
            Iyy = body_item.get("Iyy", 0)
            Iyy = f"{Iyy:.3e}"
            Iyz = body_item.get("Iyz", 0)
            Iyz = f"{Iyz:.3e}"
            Izz = body_item.get("Izz", 0)
            Izz = f"{Izz:.3e}"

            body_item_str = f"{white_space:>1s}{white_space:>3s}{body_item_idx+1:>2d}{element_type:>4s}{white_space:>5s}{node:>5d}{Ixx:>10s}{Ixy:>10s}{Ixz:>10s}{Iyy:>10s}{Iyz:>10s}{Izz:>10s}"
            body.append(body_item_str)

        return body

    def get_dc_06_body(self, cfg, dc_cfg):
        raw_data = dc_cfg["data"]["raw"]
        element_type = dc_cfg["data"]["element_type"]
        body = []
        period_array = raw_data["period"]
        period_array.sort(reverse=True)
        for body_item_idx in range(0, len(period_array)):
            period = raw_data["period"][body_item_idx]
            frequency = 1 / period
            frequency = f"{frequency:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{body_item_idx+1:>2d}{element_type:>4s}{body_item_idx+1:>5d}{body_item_idx+1:>5d}{frequency:>10s}"
            body.append(body_item_str)

        return body

    def get_dc_07_body(self, cfg, dc_cfg):
        raw_data = dc_cfg["data"]["raw"]
        element_type = dc_cfg["data"]["element_type"]
        for value in raw_data["added_damping"].values():
            if not math.isfinite(float(value)) or float(value) < 0:
                raise ValueError("Additional damping must be finite and nonnegative")
        body = []
        for body_item_idx in range(0, 6):
            if body_item_idx in [0, 1, 2, 5]:
                data_array = [0] * 6
            elif body_item_idx in [3]:
                data_array = [0] * 3 + [raw_data["added_damping"]["rxx"]] + [0] * 2
            elif body_item_idx in [4]:
                data_array = [0] * 4 + [raw_data["added_damping"]["ryy"]] + [0]

            data_array_str = [f"{data:.3e}" for data in data_array]
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{element_type:>4s}{white_space:>5s}{body_item_idx+1:>5d}{data_array_str[0]:>10s}{data_array_str[1]:>10s}{data_array_str[2]:>10s}{data_array_str[3]:>10s}{data_array_str[4]:>10s}{data_array_str[5]:>10s}"
            body.append(body_item_str)

        return body

    def get_dc_10_body(self, cfg, dc_cfg):
        raw_data = dc_cfg["data"]["raw"]
        body = []

        directions = []
        for item in raw_data:
            element_type = item["element_type"]
            csv_file = item["csv"]
            is_file_valid, file_name = is_file_valid_func(csv_file)
            if not is_file_valid:
                logging.error(f"File {file_name} is not valid")
                raise ValueError(f"File {file_name} is not valid")

            df_item = pd.read_csv(file_name)
            directions += list(df_item["Direction"])

        directions = list(set(directions))
        direction_identifier_df = pd.DataFrame(columns=["Direction"], data=directions)
        direction_identifier_df.sort_values(by=["Direction"], inplace=True)
        direction_identifier_df["direction_identifier"] = [
            str(item) for item in list(range(1, len(directions) + 1))
        ]

        self.get_direction_data(body, direction_identifier_df)

        for item in raw_data:
            element_type = item["element_type"]
            csv_file = item["csv"]
            is_file_valid, file_name = is_file_valid_func(csv_file)
            if not is_file_valid:
                logging.error(f"File {file_name} is not valid")
                raise ValueError(f"File {file_name} is not valid")

            df_item = pd.read_csv(file_name)
            res_df = pd.merge(
                df_item, direction_identifier_df, how="inner", on=["Direction"]
            )
            scaling = item["scaling"]

            if element_type == "CFC":
                body = self.get_CFC_data(body, res_df, scaling)

            elif element_type == "WFC":
                body = self.get_WFC_data(body, res_df, scaling)

        return body

    def get_direction_data(self, body, direction_identifier_df):

        direction_index = 0
        for idx in range(0, len(direction_identifier_df)):
            direction_index = direction_index + 1
            direction = f"{direction_identifier_df.iloc[idx]['Direction']:.1f}"
            direction_identifier = direction_identifier_df.iloc[idx][
                "direction_identifier"
            ]
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'DIRN':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{direction:>10s}"
            body.append(body_item_str)

    def get_WFC_data(self, body, df_item, scaling):
        for idx in range(0, len(df_item)):

            direction_identifier = df_item.iloc[idx]["direction_identifier"]

            Cx = f"{df_item.iloc[idx]['Cx'] * scaling['Cx']:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'WIFX':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{Cx:>10s}"
            body.append(body_item_str)

            Cy = f"{df_item.iloc[idx]['Cy'] * scaling['Cy']:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'WIFY':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{Cy:>10s}"
            body.append(body_item_str)

            Cz = f"{df_item.iloc[idx]['Cz'] * scaling['Cz']:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'WIFZ':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{Cz:>10s}"
            body.append(body_item_str)

            Cnx = f"{df_item.iloc[idx]['Cnx'] * scaling['Cnx']:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'WIRX':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{Cnx:>10s}"
            body.append(body_item_str)

            Cny = f"{df_item.iloc[idx]['Cny'] * scaling['Cny']:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'WIRY':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{Cny:>10s}"
            body.append(body_item_str)

            Cnz = f"{df_item.iloc[idx]['Cnz'] * scaling['Cnz']:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'WIRZ':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{Cnz:>10s}"
            body.append(body_item_str)

        return body

    def get_CFC_data(self, body, df_item, scaling):
        for idx in range(0, len(df_item)):

            direction_identifier = df_item.iloc[idx]["direction_identifier"]

            Cx = f"{df_item.iloc[idx]['Cx'] * scaling['Cx']:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'CUFX':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{Cx:>10s}"
            body.append(body_item_str)

            Cy = f"{df_item.iloc[idx]['Cy'] * scaling['Cy']:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'CUFY':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{Cy:>10s}"
            body.append(body_item_str)

            Cz = f"{df_item.iloc[idx]['Cz'] * scaling['Cz']:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'CUFZ':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{Cz:>10s}"
            body.append(body_item_str)

            Cnx = f"{df_item.iloc[idx]['Cnx'] * scaling['Cnx']:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'CURX':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{Cnx:>10s}"
            body.append(body_item_str)

            Cny = f"{df_item.iloc[idx]['Cny'] * scaling['Cny']:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'CURY':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{Cny:>10s}"
            body.append(body_item_str)

            Cnz = f"{df_item.iloc[idx]['Cnz'] * scaling['Cnz']:.3e}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{'CURZ':>4s}{direction_identifier:>5s}{direction_identifier:>5s}{Cnz:>10s}"
            body.append(body_item_str)

        return body

    def get_dc_11_body(self, cfg, dc_cfg):
        raw_data = dc_cfg["data"]["raw"]
        body = []

        for item in raw_data:
            element_type = item["element_type"]

            if element_type == "CPRF":
                depth = item["depth"]
                if depth > 0:
                    logging.error("Depth must be negative")
                    raise ValueError("Depth must be negative")
                depth = f"{depth:.1f}"
                speed = item["speed"]
                speed = f"{speed:.2f}"
                direction = item["direction"]
                direction = f"{direction:.1f}"
                body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{element_type:>4s}{depth:>10s}{speed:>10s}{direction:>10s}"

            elif element_type == "WIND":
                speed = item["speed"]
                speed = f"{speed:.2f}"
                direction = item["direction"]
                direction = f"{direction:.1f}"
                body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{element_type:>4s}{speed:>10s}{direction:>10s}"

            body.append(body_item_str)

        return body

    def get_dc_15_body(self, cfg, dc_cfg):
        if dc_cfg["function"] is None:
            body = self.get_dc_15_body_generic(cfg, dc_cfg)
        else:
            dc_15_body_func = getattr(self, f"get_dc_15_{dc_cfg['function']}")
            body = dc_15_body_func(cfg, dc_cfg)

            body = self.get_dc_15_custom_structures(cfg, dc_cfg)

        return body

    def get_dc_15_body_generic(self, cfg, dc_cfg):
        raw_data = dc_cfg["data"]["raw"]
        analysis_root_folder = cfg["Analysis"]["analysis_root_folder"]
        directory = raw_data["directory"]
        filename_pattern = raw_data["filename_pattern"]
        file_path = os.path.join(analysis_root_folder, directory)
        filenames = glob.glob(file_path + "/" + filename_pattern)
        position_columns = [
            "POSITION OF COG_in X direction",
            "POSITION OF COG_in Y direction",
            "POSITION OF COG_in Z direction",
            "POSITION OF COG_about X axis",
            "POSITION OF COG_about Y axis",
            "POSITION OF COG_about Z axis",
        ]
        all_structure_pos = []
        for filename in filenames:
            df = pd.read_csv(filename)
            df.iloc[-1][position_columns]
            structure_pos = df.iloc[-1][position_columns].values.flatten().tolist()
            all_structure_pos.append(structure_pos)

        body = []
        for pos_idx in range(0, len(all_structure_pos)):
            structure_pos = all_structure_pos[pos_idx]
            structure_tag = f"POS{pos_idx+1}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{structure_tag:>4s}{white_space:>5s}{white_space:>5s}{structure_pos[0]:>10.4f}{structure_pos[1]:>10.4f}{structure_pos[2]:>10.4f}{structure_pos[3]:>10.4f}{structure_pos[4]:>10.4f}{structure_pos[5]:>10.4f}"
            body.append(body_item_str)

        for pos_idx in range(0, len(all_structure_pos)):
            structure_vel = [0] * 6
            structure_tag = f"VEL{pos_idx+1}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{structure_tag:>4s}{white_space:>5s}{white_space:>5s}{structure_vel[0]:>10.4f}{structure_vel[1]:>10.4f}{structure_vel[2]:>10.4f}{structure_vel[3]:>10.4f}{structure_vel[4]:>10.4f}{structure_vel[5]:>10.4f}"
            body.append(body_item_str)

        return body

    def get_dc_15_custom_structures(self, cfg, dc_cfg):
        custom_structures = ["d_4_cog", "d_7_cog"]
        raw_data = dc_cfg["data"]["raw"]
        analysis_root_folder = cfg["Analysis"]["analysis_root_folder"]
        directory = raw_data["directory"]
        filename_pattern = raw_data["filename_pattern"]
        file_path = os.path.join(analysis_root_folder, directory)
        filenames = glob.glob(file_path + "/" + filename_pattern)
        position_columns = [
            "POSITION OF COG_in X direction",
            "POSITION OF COG_in Y direction",
            "POSITION OF COG_in Z direction",
            "POSITION OF COG_about X axis",
            "POSITION OF COG_about Y axis",
            "POSITION OF COG_about Z axis",
        ]
        all_structure_pos = []
        for filename in filenames:
            df = pd.read_csv(filename)
            df.iloc[-1][position_columns]
            structure_pos = df.iloc[-1][position_columns].values.flatten().tolist()
            basename = os.path.basename(filename)
            if any(
                custom_structure in basename for custom_structure in custom_structures
            ):
                structure_pos = structure_pos[0:3] + [0] * 3
            all_structure_pos.append(structure_pos)

        body = []
        for pos_idx in range(0, len(all_structure_pos)):
            structure_pos = all_structure_pos[pos_idx]
            structure_tag = f"POS{pos_idx+1}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{structure_tag:>4s}{white_space:>5s}{white_space:>5s}{structure_pos[0]:>10.4f}{structure_pos[1]:>10.4f}{structure_pos[2]:>10.4f}{structure_pos[3]:>10.4f}{structure_pos[4]:>10.4f}{structure_pos[5]:>10.4f}"
            body.append(body_item_str)

        for pos_idx in range(0, len(all_structure_pos)):
            structure_vel = [0] * 6
            structure_tag = f"VEL{pos_idx+1}"
            body_item_str = f"{white_space:>1s}{white_space:>3s}{white_space:>2s}{structure_tag:>4s}{white_space:>5s}{white_space:>5s}{structure_vel[0]:>10.4f}{structure_vel[1]:>10.4f}{structure_vel[2]:>10.4f}{structure_vel[3]:>10.4f}{structure_vel[4]:>10.4f}{structure_vel[5]:>10.4f}"
            body.append(body_item_str)

        return body

    def get_dc_18_body(self, cfg, dc_cfg):
        raw_data = dc_cfg["data"]["raw"]
        element_type = dc_cfg["data"]["element_type"]
        body = []

        structure = raw_data["structure"]
        node_array = raw_data["nodes"]
        for node in node_array:
            body_item_idx = node_array.index(node)
            node = node_array[body_item_idx]

            body_item_str = f"{white_space:>1s}{white_space:>3s}{body_item_idx+1:>2d}{element_type:>4s}{structure:>5d}{node:>5d}"
            body.append(body_item_str)

        return body

    # ---------------------------------------------------------------------
    # New inspection helpers for viscous damping workflow
    # ---------------------------------------------------------------------

    def inspect_dat_file(self, dat_path: str, *, deck7_structure: int = 1) -> DATInspectionResult:
        """Inspect a text or path-like DAT path for integer structure 1–99.

        The selector applies to Deck 3 mass and Deck 7 damping and restoring metadata.
        """

        decks = self._read_decks_from_file(dat_path)
        options = self._parse_options(decks)
        frequency_grid = self._parse_deck6(decks.get(6, []))
        drag_matrix = self._parse_deck7(decks.get(7, []), deck7_structure)
        deck_one = self._parse_deck1(decks.get(1, []))
        total_mass = self._parse_deck3(decks.get(3, []), deck7_structure)
        inertia_map = self._parse_deck4(decks.get(4, []))
        if total_mass:
            inertia_map.setdefault("I33", total_mass)
        restoring_map = self._parse_restoring(decks.get(2, []) + decks.get(7, []), deck7_structure)

        return DATInspectionResult(
            dat_path=dat_path,
            decks=decks,
            options=options,
            frequency_grid=frequency_grid,
            frequency_grids={key: DATFrequencyGrid(
                frequencies=values[0], periods=[2*math.pi / w for w in values[0]],
                directions_deg=values[1])
                for key, values in parse_frequency_grids(decks.get(6, [])).items()},
            drag_matrix=drag_matrix,
            deck_one=deck_one,
            mass=total_mass,
            inertia=inertia_map,
            restoring=restoring_map,
        )

    def validate_ldrg_option(self, dat_path: str) -> None:
        """Raise an error if OPTIONS LDRG is not enabled in the .dat file."""

        inspection = self.inspect_dat_file(dat_path)
        if not inspection.options.get("LDRG", False):
            raise ValueError(
                f"OPTIONS LDRG not enabled in AQWA input file: {dat_path}"
            )

    def validate_cog_element(self, dat_path: str, expected_element: int = 98000) -> None:
        """Raise an error if the expected CoG element is missing from Deck 1."""

        inspection = self.inspect_dat_file(dat_path)
        metadata = self._parse_deck1(inspection.decks.get(1, []), expected_element)
        if metadata.cog_element != expected_element:
            raise ValueError(
                "CoG element validation failed. "
                f"Expected element {expected_element} not located in Deck 1 for {dat_path}."
            )

        return metadata

    # ------------------------------------------------------------------
    # Private helpers
    # ------------------------------------------------------------------

    def _read_decks_from_file(self, dat_path: str) -> Dict[int, List[str]]:
        """Read a text or path-like DAT path. ELM and WFS delimit Decks 2 and 7."""
        decks: Dict[int, List[str]] = {}
        current_deck: Optional[int] = None
        deck_pattern = re.compile(r"DECK\s+(\d+)", re.IGNORECASE)

        with open(os.fspath(dat_path), "r", encoding="utf-8", errors="replace") as handle:
            for raw_line in handle:
                line = raw_line.rstrip("\n")
                stripped = line.strip()
                if not stripped:
                    continue
                comment = stripped.startswith(("*", "!", "/"))
                # Descriptive headings can label legacy decks but cannot open
                # or interrupt ELM or WFS blocks, even in a structure title.
                if not comment and (header := _STRUCTURE.match(line)):
                    current_deck = 2 if header[1].upper().startswith("EL") else 7
                elif current_deck not in (2, 7) and (label := deck_pattern.search(line)):
                    current_deck = None if int(label[1]) in (2, 7) else int(label[1])
                    continue
                elif comment:
                    continue
                elif modifier := _STIFFNESS.search(line):
                    target = 2 if modifier[0].upper() == "ITNK" else 7
                    if current_deck != target:
                        decks.setdefault(target, []).append(line)
                        continue
                if current_deck is not None:
                    decks.setdefault(current_deck, []).append(line)
                if current_deck in (2, 7) and (line[1:4].upper() == "END" or stripped.upper() == "END"
                                               or _series_end(line, "EL" if current_deck == 2 else "WF")):
                    # FINI or NONE before END ends the series; the block stays
                    # incomplete and cannot absorb later data categories.
                    current_deck = None

        return decks

    def _parse_options(self, decks: Dict[int, List[str]]) -> Dict[str, bool]:
        options: Dict[str, bool] = {}
        for lines in decks.values():
            for line in lines:
                if "OPTIONS" in line.upper():
                    tokens = line.upper().split()
                    for token in tokens:
                        if token in {"OPTIONS", "OPTION"}:
                            continue
                        options[token] = True
        return options

    def _parse_deck6(self, deck_lines: Iterable[str], structure: int = 1) -> DATFrequencyGrid:
        frequencies, directions = parse_frequency_records(deck_lines, structure=structure)
        return DATFrequencyGrid(frequencies=frequencies,
                                periods=[2*math.pi / w for w in frequencies],
                                directions_deg=directions)

    def _parse_deck7(
        self, deck_lines: Iterable[str], structure: int = 1
    ) -> Optional[DATDragMatrix]:
        """Read WFS text records for one integer structure (1–99).

        Only frequency-independent damping matrix rows fit this single matrix.
        FIDP sets a row and AIDP adds to it (Aqwa Reference Manual 2025 R1
        §§11.6.1–2). Each row requires six finite fixed-column values.
        """
        if not isinstance(structure, Integral) or isinstance(deck_lines, (str, bytes)):
            raise TypeError("Expected an integer structure and a sequence of DAT records")
        structure = int(in_range("structure", structure, 1, _MAX_STRUCTURE))

        dof_labels = ["surge", "sway", "heave", "roll", "pitch", "yaw"]
        matrix = np.zeros((len(dof_labels), len(dof_labels)), dtype=float)
        row_labels: List[str] = []
        selected = False

        for line in deck_lines:
            if not isinstance(line, str):
                raise TypeError("Expected text DAT records")
            if line.lstrip().startswith(("*", "!", "/")):
                continue
            if header := _STRUCTURE.match(line):
                selected = header[1].upper().startswith("WF") and int(header[2]) == structure
                continue
            card = line[6:10].upper()
            if selected and _series_end(line, "WF"):
                return None  # Series terminator before END leaves the block incomplete.
            if selected and (damping := _DAMPING.search(line)) and damping.start() != 6:
                return None  # A displaced damping row would leave a partial matrix.
            if selected and card in ("FIDP", "AIDP"):
                index = line[15:20].strip()
                fields = [line[i:i + 10].strip() for i in range(20, 80, 10)]
                if (not re.fullmatch("[1-6]", index) or line[80:].strip()
                        or not all(re.fullmatch(self._NUM, field) for field in fields)):
                    return None
                row = int(index) - 1
                values = [self._to_float(field) for field in fields]
                if card == "AIDP":
                    values = [a + b for a, b in zip(matrix[row].tolist(), values)]
                try:
                    matrix[row] = finite_values(card, values)
                except ValueError:
                    return None
                row_labels.append(f"{line[4:10].strip()}_{index}")
            if line[1:4].upper() == "END" or line.strip().upper() == "END":
                selected = False

        if selected or not row_labels:
            return None

        return DATDragMatrix(matrix=matrix, row_labels=row_labels, column_labels=dof_labels)

    # AQ-12: deck 3/4 records are parsed by their fixed card layout. Comment
    # lines and bare card headers are skipped; any other line is rejected
    # instead of contributing its last number(s) to the mass or inertia.
    _NUM = r"[-+]?(?:\d+\.?\d*|\.\d+)(?:[EeDd][-+]?\d+)?"
    _DECK3_RECORD = re.compile(
        rf"^\s*(\d+)?\s*(PMAS)?\s+(\d+)\s+({_NUM})\s*$", re.IGNORECASE
    )
    _DECK4_PMAS = re.compile(
        r"^\s*(\d+)?\s*PMAS\s+(\d+)" + rf"\s+({_NUM})" * 6 + r"\s*$",
        re.IGNORECASE,
    )
    _CARD_HEADER = re.compile(r"^\s*\d*\s*[A-Z]{3,4}(?:\s+\d+)?\s*$", re.IGNORECASE)
    _CARD_RECORD = re.compile(r"^\s*\d*\s*[A-Z]{4}\b", re.IGNORECASE)

    @staticmethod
    def _to_float(token: str) -> float:
        return float(token.replace("D", "E").replace("d", "e"))

    def _parse_deck3(self, deck_lines: Iterable[str], structure: int = 1) -> float:
        """Total Deck 3 mass of one integer structure (1–99), or 0.0 if unknown.

        A STRC record assigns the following material records to its structure
        (Aqwa Reference Manual 2025 R1 §7.4). Without any STRC record the deck
        is read as one structure. Records before the first STRC of a deck that
        has STRC records are ambiguous, so no DAT mass is returned.
        """
        if not isinstance(structure, Integral) or isinstance(deck_lines, (str, bytes)):
            raise TypeError("Expected an integer structure and a sequence of DAT records")
        structure = int(in_range("structure", structure, 1, _MAX_STRUCTURE))
        lines = list(deck_lines)
        if not all(isinstance(line, str) for line in lines):
            raise TypeError("Expected text DAT records")
        assigned = any(_STRC.match(line) for line in lines)
        owner: Optional[int] = None
        total_mass = 0.0
        found = False
        ambiguous = False
        for line in lines:
            stripped = line.strip()
            if not stripped or stripped.startswith("*"):
                continue
            if strc := _STRC.match(line):
                owner = int(strc[1])
                continue
            record = self._DECK3_RECORD.match(line)
            if record:
                mass_val = self._to_float(record.group(4))
                if not math.isfinite(mass_val) or mass_val <= 0:
                    raise ValueError(f"Deck 3 mass must be finite and positive: {line!r}")
                found = True
                if assigned and owner is None:
                    ambiguous = True
                elif not assigned or owner == structure:
                    total_mass += mass_val
                continue
            if self._CARD_HEADER.match(line):
                continue
            raise ValueError(f"Unrecognised deck 3 line: {line!r}")
        if any(line.strip() and not line.strip().startswith("*") for line in lines):
            if not found:
                raise ValueError("Deck 3 contains no mass record")
        return 0.0 if ambiguous else total_mass

    @classmethod
    def _pmas_coefficients(cls, line: str) -> Optional[List[float]]:
        """Six inertia coefficients of a PMAS card, or ``None`` if malformed.

        The card has a 20-column prefix and six 10-column fields, as written
        by ``get_dc_04_body``. A negative value fills its whole field, so
        adjacent fields need not be separated by a space. Cards whose values
        are separated by spaces but not column-aligned are also accepted.
        """
        record = cls._DECK4_PMAS.match(line)
        if record:
            return [cls._to_float(value) for value in record.groups()[2:]]
        card = line.rstrip()
        if not re.fullmatch(r"\s*(?:\d+)?\s*PMAS\s+\d+", card[:20], re.IGNORECASE):
            return None
        fields = [card[20 + 10 * i : 30 + 10 * i].strip() for i in range(6)]
        if card[80:] or not all(re.fullmatch(cls._NUM, field) for field in fields):
            return None
        return [cls._to_float(field) for field in fields]

    def _parse_deck4(self, deck_lines: Iterable[str]) -> Dict[str, float]:
        inertia_map = {}
        for line in deck_lines:
            stripped = line.strip()
            if not stripped or stripped.startswith("*"):
                continue
            coefficients = self._pmas_coefficients(line)
            if coefficients is not None:
                Ixx, _, _, Iyy, _, Izz = coefficients
                inertia_map["I44"] = inertia_map.get("I44", 0.0) + Ixx
                inertia_map["I55"] = inertia_map.get("I55", 0.0) + Iyy
                inertia_map["I66"] = inertia_map.get("I66", 0.0) + Izz
                continue
            if re.match(r"^\s*\d*\s*PMAS\b", line, re.IGNORECASE):
                raise ValueError(f"Malformed deck 4 PMAS record: {line!r}")
            if self._CARD_HEADER.match(line) or self._CARD_RECORD.match(line):
                # Other geometry cards (e.g. TUBE, DISC) do not carry inertia.
                continue
            raise ValueError(f"Unrecognised deck 4 line: {line!r}")
        return inertia_map

    def _parse_restoring(self, lines: Iterable[str], structure: int) -> Dict[str, float]:
        """Read ELM/WFS text records for one integer structure (1–99).

        Return no DAT totals on ambiguous input. Deck 5 contains global parameters.
        Aqwa Reference Manual 2025 R1 §§3.1, 6.14, 11.3.1–2, 11.3.4.
        """
        if not isinstance(structure, Integral) or isinstance(lines, (str, bytes)):
            raise TypeError("Expected an integer structure and a sequence of DAT records")
        structure = int(in_range("structure", structure, 1, _MAX_STRUCTURE))
        block = None
        seen = set()
        diagonal = {}
        for line in lines:
            if not isinstance(line, str):
                raise TypeError("Expected text DAT records")
            if line.lstrip().startswith(("*", "!", "/")):
                continue
            if header := _STRUCTURE.match(line):
                block_id = (header[1][:2].upper(), int(header[2]))
                if block is not None or block_id in seen:
                    return {}
                seen.add(block_id)
                block = block_id
                continue
            if block and _series_end(line, block[0]):
                return {}  # Series terminator before END leaves the block incomplete.
            # Detect the whole keyword even when it spills past column 10.
            # Only a correctly aligned stiffness row can supply a DAT total.
            if match := _STIFFNESS.search(line):
                card = match[0].upper()
                kind = "EL" if card == "ITNK" else "WF"
                if block is None or block[0] != kind:
                    return {}
                if block[1] == structure:
                    if card not in ("LSTF", "ASTF") or match.start() != 6:
                        return {}
                    fields = [line[i:i + 10].strip() for i in range(20, 80, 10)]
                    index = line[15:20].strip()
                    if (not re.fullmatch("[1-6]", index) or line[80:].strip()
                            or not all(re.fullmatch(self._NUM, field) for field in fields)):
                        return {}
                    row = int(index)
                    if (card, row) in diagonal:
                        return {}
                    try:
                        values = finite_values(card, [self._to_float(v) for v in fields])
                    except ValueError:
                        return {}
                    diagonal[card, row] = float(values[row - 1])
            if line[1:4].upper() == "END" or line.strip().upper() == "END":
                block = None
        if block is not None or ("EL", structure) not in seen:
            return {}
        try:
            return {f"C{i}{i}": positive(f"C{i}{i}", diagonal["LSTF", i] + diagonal.get(("ASTF", i), 0.0))
                    for i in (3, 4, 5)}
        except (KeyError, ValueError):  # Never mix partial DAT rows with configured values.
            return {}

    def _parse_deck1(self, deck_lines, expected_element=98000):
        """Read the package writer's I2 structure / I5 node and F10 coordinates."""
        lines = list(deck_lines)
        for line in lines:
            if not line.strip() or line.lstrip().startswith("*"):
                continue
            try:
                int(line[4:6])
                node = int(line[6:11])
            except ValueError:
                continue
            if node == expected_element:
                try:
                    coords = tuple(float(line[i:i+10]) for i in (20, 30, 40))
                except ValueError as exc:
                    raise ValueError("Invalid CoG coordinate fields") from exc
                if not all(math.isfinite(v) for v in coords):
                    raise ValueError("CoG coordinates must be finite")
                return DATDeckOneMetadata(node, coords, lines)
        return DATDeckOneMetadata(None, None, lines)
