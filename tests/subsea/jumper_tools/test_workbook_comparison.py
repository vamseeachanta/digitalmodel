"""Compare synthetic spreadsheet caches with SI jumper calculations."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest
import xlsxwriter

from digitalmodel.subsea.jumper_tools import (
    SectionInputs,
    calculate_catenary_config,
    calculate_section_properties,
    mesh_polyline,
)
from digitalmodel.subsea.jumper_tools.workbook_formulas import (
    WorkbookExtraction,
    WorkbookFormula,
    extract_formulas,
)


def test_compare_two_cases_per_calculator(tmp_path):
    """Hand-fill formula caches independently of the Python outputs.

    Wall 0.5 m leaves bores 1 and 3 m, so disk subtraction gives
    areas 3π/4 and 7π/4 m². With H/w = 3 m, rises 0 and 2 m suspend
    0 and 4 m of a 10 m line. A 3-4-5 segment gives 5 or 2.5 m chords.
    """
    path = tmp_path / "cases.xlsx"
    calculated = {}
    with xlsxwriter.Workbook(path) as book:
        section = book.add_worksheet("Area")
        line = book.add_worksheet("Touchdown")
        mesh = book.add_worksheet("Chord")
        for row, (diameter, rise, area, grounded) in enumerate(
            [(2, 0, 3 * math.pi / 4, 10), (4, 2, 7 * math.pi / 4, 6)], start=1
        ):
            cell = f"B{row}"
            section.write(f"A{row}", diameter)
            section.write_formula(cell, f"=PI()*(A{row}^2-(A{row}-1)^2)/4", None, area)
            line.write(f"A{row}", rise)
            line.write_formula(cell, f"=10-SQRT((A{row}+3)^2-3^2)", None, grounded)
            mesh.write(f"A{row}", row)
            mesh.write_formula(cell, f"=SQRT(3^2+4^2)/A{row}", None, 5 / row)

            inputs = SectionInputs(diameter, 0.5, 0, 8, 0, 4, 3, 100, 10)
            props = calculate_section_properties(inputs)
            config = calculate_catenary_config(30, 10, rise, 10)
            model = mesh_polyline([(0, 0, 0), (3, 4, 0)], [row])
            calculated["Area", cell] = props.pipe_area_m2
            calculated["Touchdown", cell] = config.grounded_length_m
            calculated["Chord", cell] = model.chord_lengths_m[-1]

    snapshot = extract_formulas(path)
    differences = snapshot.cached_differences(calculated)
    assert differences == pytest.approx(dict.fromkeys(calculated, 0.0), abs=1e-12)
    assert snapshot.comparison_status == "NOT_EVALUATED"


def test_signed_differences_keep_each_address():
    records = tuple(
        WorkbookFormula("Line", cell, "=2+3", 5) for cell in ("A1", "B1", "C1")
    )
    snapshot = WorkbookExtraction("synthetic", records)
    outputs = {("Line", "A1"): np.int32(4), ("Line", "B1"): 5, ("Line", "C1"): 7}
    assert snapshot.cached_differences(outputs) == {
        ("Line", "A1"): -1,
        ("Line", "B1"): 0,
        ("Line", "C1"): 2,
    }


@pytest.mark.parametrize(
    "bad",
    [
        True,
        np.bool_(False),
        np.ma.masked,
        math.nan,
        math.inf,
        None,
        "5",
        "bad",
        5j,
        datetime(2020, 1, 1),
        timedelta(days=1),
        np.timedelta64(1, "D"),
    ],
)
@pytest.mark.parametrize("side", ["cache", "calculation"])
def test_invalid_values(side, bad):
    record = WorkbookFormula("Line", "B1", "=2+3", bad if side == "cache" else 5)
    snapshot = WorkbookExtraction("synthetic", (record,))
    with pytest.raises((TypeError, ValueError)):
        snapshot.cached_differences(
            {("Line", "B1"): bad if side == "calculation" else 5}
        )


@pytest.mark.parametrize(
    "outputs",
    [
        {},
        None,
        "B1",
        {"B1": 5},
        {("Line", "B1"): 5, ("Line", "C1"): 5},
    ],
)
def test_incomplete_mapping(outputs):
    record = WorkbookFormula("Line", "B1", "=2+3", 5)
    with pytest.raises(ValueError):
        WorkbookExtraction("synthetic", (record,)).cached_differences(outputs)


def test_duplicate_formula_address():
    record = WorkbookFormula("Line", "B1", "=2+3", 5)
    with pytest.raises(ValueError, match="duplicate"):
        WorkbookExtraction("synthetic", (record, record)).cached_differences(
            {("Line", "B1"): 5}
        )


def test_difference_overflow():
    record = WorkbookFormula("Line", "B1", "=-1E308", -1e308)
    with pytest.raises(ValueError, match="finite"):
        WorkbookExtraction("synthetic", (record,)).cached_differences(
            {("Line", "B1"): 1e308}
        )
