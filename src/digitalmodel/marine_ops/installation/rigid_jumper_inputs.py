"""Editable tables for the four public OrcaFlex rigid jumper exports.

Each sheet has a fixed identity prefix and numeric inputs. Bind the same rows
in both directions so a workbook cannot introduce arbitrary native properties.
"""

from __future__ import annotations

import math
from collections.abc import Callable
from itertools import product
from pathlib import Path

import yaml

from digitalmodel.solvers.orcaflex.yaml_utils import read_compound_table

ROOT = Path(__file__).resolve().parents[4]
LIBRARY = ROOT / "docs/domains/orcaflex/jumper"
DEFAULT_INPUT = ROOT / "examples/demos/gtm/inputs/rigid_jumpers.yml"
ROUTES = ("manifold_to_plet", "plet_to_plem")
PHASES = ("SZ", "DZ_AHCoff")
InputRows = dict[tuple, list]
COATED = '10.75"Jumper_wCoat'

# Fixed columns, then editable columns. Section numbers are one-based.
SHEETS = {
    "Cases": ("route phase wave_type stages_s", "depth_m hs_m regular_h_m period_s"),
    "Pipe": ("line_type", "od_m id_m density_kg_m3 e_gpa poisson_ratio smys_mpa"),
    "Layers": ("coating layer", "thickness_m density_kg_m3"),
    "Geometry": ("route section line_type", "length_m target_m kx_per_m ky_per_m"),
    "Clamps": ("route clamp pick_line", "from_end_a_m"),
    "Rigging": ("route phase line section line_type end_a end_b", "length_m target_m"),
    "Hardware": ("line_type", "od_m id_m mass_te_m ea_kn"),
    "Clumps": ("name", "mass_te volume_m3"),
    "Lift": ("vessel vessel_type motion pedestal spreader",
             "pedestal_x_m pedestal_y_m pedestal_z_m spreader_mass_te"),
}


def source_path(route: str, phase: str) -> Path:
    if route not in ROUTES or phase not in PHASES:
        raise ValueError("Unknown rigid jumper route or phase")
    return LIBRARY / route / "monolithic" / f"{phase}.yml"


def _header(sheet: str) -> list[str]:
    fixed, numeric = SHEETS[sheet]
    return fixed.split() + numeric.split()


def _workbook(path: Path, tables: dict) -> None:
    """Export the same plain input tables that the YAML reader consumes."""
    from openpyxl import Workbook
    from openpyxl.styles import Font, PatternFill
    from openpyxl.utils import get_column_letter

    book = Workbook()
    book.remove(book.active)
    for name, rows in tables.items():
        sheet = book.create_sheet(name)
        sheet.sheet_view.showGridLines = False
        sheet.freeze_panes = "B2"
        for row in rows:
            sheet.append(row)
        sheet.auto_filter.ref = sheet.dimensions
        sheet.row_dimensions[1].height = 24
        for i, column in enumerate(sheet.columns, 1):
            width = max(len(str(cell.value)) for cell in column)
            sheet.column_dimensions[get_column_letter(i)].width = max(14, width + 5)
            column[0].fill = PatternFill("solid", fgColor="16465B")
            column[0].font = Font(color="FFFFFF", bold=True)
            if i > len(SHEETS[name][0].split()):
                for cell in column[1:]:
                    if cell.value is not None:
                        cell.fill = PatternFill("solid", fgColor="EAF5FC")
                        cell.font = Font(color="145DA0")
    book.save(path)


def write_inputs(path: Path, tables: dict) -> None:
    if path.suffix == ".xlsx":
        _workbook(path, tables)
    elif path.suffix in (".yaml", ".yml"):
        path.write_text(yaml.safe_dump(tables, default_flow_style=None, sort_keys=False,
                                       width=160), encoding="utf-8")
    else:
        raise ValueError("Expected .xlsx or YAML input file")


def read_inputs(path: Path) -> InputRows:
    """Read literal numeric inputs keyed by their fixed columns."""
    if path.suffix == ".xlsx":
        from openpyxl import load_workbook

        book = load_workbook(path, read_only=True, keep_links=False)
        try:
            tables = {s.title: list(s.values) for s in book}
        finally:
            book.close()
    else:
        tables = yaml.safe_load(path.read_text(encoding="utf-8"))

    if not isinstance(tables, dict) or tables.keys() != SHEETS.keys():
        raise ValueError("Expected the complete set of rigid jumper tables")
    inputs = {}
    for sheet, rows in tables.items():
        header = _header(sheet)
        if not rows or list(rows[0]) != header:
            raise ValueError(f"Invalid {sheet} header")
        n = len(SHEETS[sheet][0].split())
        for row in rows[1:]:
            key = (sheet, *row[:n])
            if key in inputs or len(row) != len(header):
                raise ValueError(f"Duplicate or malformed row {key}")
            for field, value in zip(header[n:], row[n:]):
                if sheet == "Cases" and field == ("regular_h_m" if row[1] == "SZ" else "hs_m"):
                    if value is not None:
                        raise ValueError(f"{field} is inapplicable to {row[1]}")
                    continue
                if type(value) not in (float, int) or not math.isfinite(value):
                    raise ValueError(f"Expected finite number for {key} {field}")
                if field in ("kx_per_m", "ky_per_m") or field.startswith("pedestal_"):
                    continue
                if value < 0 or (value == 0 and field not in ("id_m", "poisson_ratio")):
                    raise ValueError(f"Invalid {key} {field}")
            inputs[key] = list(row[n:])
    return inputs


def native_rows(obj: dict, *fields: str) -> list[list]:
    _, columns, rows = read_compound_table(obj, set(fields))
    if columns[:len(fields)] != list(fields):
        raise ValueError(f"Unexpected column order for {fields}")
    return rows


def bind_inputs(
    model: dict, route: str, phase: str, *,
    inputs: InputRows | None = None, catalog: InputRows | None = None,
) -> None:
    """Collect shared rows once, or apply the selected rows to a fresh model."""
    if (inputs is None) == (catalog is None):
        raise ValueError("Supply either input rows or an extraction catalog")

    def values(sheet: str, identity: list, *numbers: object) -> list:
        key = (sheet, *identity)
        if inputs is not None:
            if key not in inputs:
                raise ValueError(f"Missing input {key}")
            return inputs[key]
        # Remove binary conversion noise when changing from te and kN to SI.
        clean = [float(f"{float(x):.15g}") if x is not None else None for x in numbers]
        assert catalog is not None
        if catalog.setdefault(key, clean) != clean:
            raise ValueError(f"Inconsistent reference inputs for {key}")
        return clean

    env = model["Environment"]
    if model["General"]["UnitsSystem"] != "SI":
        raise ValueError("Expected native SI units")
    wave, = env["WaveTrains"]
    stages = "+".join(map(str, model["General"]["StageDuration"]))
    period = "WaveTz" if phase == "SZ" else "WavePeriod"
    depth, hs, height, time = values(
        "Cases", [route, phase, wave["WaveType"], stages],
        env["SeabedOriginDepth"], wave.get("WaveHs"), wave.get("WaveHeight"), wave[period],
    )
    env["SeabedOriginDepth"] = depth
    wave[period] = time
    if phase == "SZ":
        wave["WaveHs"] = hs
    else:
        wave["WaveHeight"] = height

    _bind_line_types(model, values)
    _bind_lift(model, values)
    _bind_lines(model, route, phase, values)


def _bind_line_types(model: dict, values: Callable) -> None:
    types = {t["Name"]: t for t in model["LineTypes"]}
    pipe = types[COATED]
    od, bore, density, modulus, nu, smys = values(
        "Pipe", [COATED], pipe["OD"], pipe["ID"], pipe["MaterialDensity"] * 1000,
        float(pipe["E"]) / 1e6, pipe["PoissonRatio"], float(pipe["APIRP2RDSMYS"]) / 1000,
    )
    if not 0 < bore < od or nu >= 0.5:
        raise ValueError("Invalid pipe diameters or Poisson ratio")
    for name, item in types.items():
        if item["Category"] == "Homogeneous pipe":
            item.update(OD=od, ID=bore, MaterialDensity=density / 1000,
                        E=modulus * 1e6, PoissonRatio=nu)
        else:
            item["OD"], item["ID"], item["MassPerUnitLength"], item["EA"] = values(
                "Hardware", [name], item["OD"], item["ID"], item["MassPerUnitLength"], item["EA"],
            )
            if item["ID"] >= item["OD"]:
                raise ValueError(f"Invalid diameters for {name}")
    pipe["APIRP2RDSMYS"] = smys * 1000
    pipe["CoatingThickness"], rho = values(
        "Layers", [COATED, 1], pipe["CoatingThickness"], pipe["CoatingMaterialDensity"] * 1000,
    )
    pipe["CoatingMaterialDensity"] = rho / 1000
    for coating in model["VariableData"]["Coatingsorlinings"]:
        for i, layer in enumerate(native_rows(coating, "LayerThickness", "LayerMaterialDensity"), 1):
            layer[0], rho = values("Layers", [coating["Name"], i], layer[0], layer[1] * 1000)
            layer[1] = rho / 1000


def _bind_lift(model: dict, values: Callable) -> None:
    for clump in model["ClumpTypes"]:
        clump["Mass"], clump["Volume"] = values(
            "Clumps", [clump["Name"]], clump["Mass"], clump["Volume"],
        )
    vessel, = model["Vessels"]
    bodies = {body["Name"]: body for body in model["6DBuoys"]}
    pedestal = bodies["Main Crane Pedestal"]
    spreader = bodies["SpreaderBar_Type24IN_120FT"]
    if pedestal["Connection"] != vessel["Name"]:
        raise ValueError("Unexpected pedestal connection")
    lift = values(
        "Lift", [vessel["Name"], vessel["VesselType"], vessel["SuperimposedMotion"],
                 pedestal["Name"], spreader["Name"]],
        *pedestal["InitialPosition"], spreader["Mass"],
    )
    pedestal["InitialPosition"], spreader["Mass"] = lift[:3], lift[3]


def _bind_lines(model: dict, route: str, phase: str, values: Callable) -> None:
    lines = {line["Name"]: line for line in model["Lines"]}
    jumper = lines["JumperLine"]
    sections = native_rows(jumper, "LineType", "Length", "TargetSegmentLength",
                     "PreBendCurvaturex", "PreBendCurvaturey")
    for i, section in enumerate(sections, 1):
        section[1:] = values("Geometry", [route, i, section[0]], *section[1:])
    length = math.fsum(section[1] for section in sections)
    picks = {}
    for name, line in lines.items():
        if line is jumper:
            continue
        a, b = native_rows(line, "Connection", "ConnectionX", "ConnectionY", "ConnectionZ")
        if name.startswith("Sling") and b[0] == "JumperLine":
            if b[-1] != "End A" or b[3] in picks:
                raise ValueError("Expected distinct sling picks measured from End A")
            picks[b[3]] = (name, b)
        for i, row in enumerate(native_rows(line, "LineType", "Length", "TargetSegmentLength"), 1):
            row[1:] = values("Rigging", [route, phase, name, i, row[0], a[0], b[0]], *row[1:])

    previous = 0
    for i, clamp in enumerate(native_rows(jumper, "AttachmentType", "Attachmentx",
                                     "Attachmenty", "Attachmentz", "AttachmentzRelativeTo"), 1):
        name, pick = picks.pop(clamp[3], ("-", None))
        clamp[3], = values("Clamps", [route, i, name], clamp[3])
        if not previous < clamp[3] < length or clamp[4] != "End A":
            raise ValueError("Clamps must be ordered along JumperLine from End A")
        previous = clamp[3]
        if pick is not None:
            pick[3] = clamp[3]
    if picks:
        raise ValueError("Unmatched sling pick")


def extract_inputs() -> dict:
    catalog: InputRows = {}
    for route, phase in product(ROUTES, PHASES):
        model = yaml.load(source_path(route, phase).read_bytes(),
                          Loader=getattr(yaml, "CSafeLoader", yaml.SafeLoader))
        bind_inputs(model, route, phase, catalog=catalog)
    tables = {name: [_header(name)] for name in SHEETS}
    for (name, *identity), numbers in catalog.items():
        tables[name].append(identity + numbers)
    return tables
