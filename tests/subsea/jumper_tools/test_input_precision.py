"""Jumper geometry, section and workbook input boundaries."""

from dataclasses import replace
from io import BytesIO
from zipfile import ZipFile

import numpy as np
import openpyxl
import pytest

from digitalmodel.subsea.jumper_tools import f06_example_spool as f06
from digitalmodel.subsea.jumper_tools.jumper_catenary_config import calculate_catenary_config
from digitalmodel.subsea.jumper_tools.jumper_fe_model import mesh_catenary, mesh_polyline
from digitalmodel.subsea.jumper_tools.jumper_section_properties import (
    SectionInputs, calculate_section_properties,
)
from digitalmodel.subsea.jumper_tools.workbook_formulas import extract_formulas


def test_integer_top_tension():
    result = calculate_catenary_config(*map(np.int16, [10000, 500, 150, 200]))
    assert result.top_tension_n == 85000  # H + w h


def test_projected_coordinates():
    vertices = np.array([[0, 6000001, 0], [3, 6000001, 0]], dtype=np.float32)
    assert mesh_polyline(vertices, [6]).chord_lengths_m == pytest.approx([0.5] * 6)


@pytest.fixture
def model(monkeypatch):
    # Modify in-memory copies of the public F06 inputs.
    parts = {key: f06._part(f06.EXAMPLE, key) for key in (
        "01_general.yml", "03_environment.yml", "05_line_types.yml", "07_lines.yml"
    )}
    monkeypatch.setattr(f06, "_part", lambda folder, key: parts[key])
    return parts


def test_coating_displacement(model):
    for pipe in model["05_line_types.yml"]["LineTypes"]:
        pipe.update(CoatingThickness=0.025, CoatingMaterialDensity=1.2)
    inputs = f06.f06_section(f06.read_f06_spool(), gravity_m_s2=9.80665)
    inputs.pop("source")
    props = calculate_section_properties(SectionInputs(0.273, 0.015088, **inputs))
    # Archimedes. Coating adds pi * 0.025 * 0.298 * (1200 - 1025) * g.
    assert props.submerged_weight_n_m == pytest.approx(858.399, abs=0.001)


@pytest.mark.parametrize("value", [-0.781, True, 0, np.inf])
def test_spool_length(model, value):
    line = f06._named(model["07_lines.yml"]["Lines"], "Spool")
    line[f06._SECTIONS_KEY][0][1] = value
    with pytest.raises(ValueError, match="length"):
        f06.read_f06_spool()


@pytest.mark.parametrize("od", [0, True, 0.24])
def test_spool_diameter(model, od):
    for pipe in model["05_line_types.yml"]["LineTypes"]:
        pipe["OD"] = od
    with pytest.raises(ValueError, match="OD"):
        f06.read_f06_spool()


def test_stale_workbook_dimensions(tmp_path):
    path = tmp_path / "stale.xlsx"
    book = openpyxl.Workbook()
    book.active.append([1, 2, 3, "=A1+B1*C1"])
    book.save(path)
    with ZipFile(BytesIO(path.read_bytes())) as original, ZipFile(path, "w") as updated:
        for member in original.infolist():
            data = original.read(member)
            if member.filename == "xl/worksheets/sheet1.xml":
                data = data.replace(b'A1:D1', b'A1:A1')
            updated.writestr(member, data)
    (entry,) = extract_formulas(path).formulas
    assert (entry.cell, entry.formula) == ("D1", "=A1+B1*C1")


def test_exact_suspended_length():
    # Catenary Curve (2019), eq. 9. sqrt(5 * (5 + 40)) = 15.
    config = calculate_catenary_config(10000, 500, 5, 15)
    assert config.suspended_length_m == 15 and config.grounded_length_m == 0
    with pytest.raises(ValueError):
        calculate_catenary_config(10000, 500, 5, 14.999)


def test_boolean_mesh():
    with pytest.raises(ValueError):
        mesh_polyline([(0, 0, 0), (True, 0, 0)], [1])
    config = calculate_catenary_config(1000, 100, 1, 20)
    for key in ("parameter_m", "suspended_length_m"):
        with pytest.raises(ValueError):
            mesh_catenary(replace(config, **{key: True}), 2)


def test_boolean_si_inputs():
    with pytest.raises(ValueError, match="gravity"):
        calculate_section_properties(SectionInputs(
            0.273, 0.015088, 0, 7850, 0, 1025, 1025, 212e9, np.bool_(True)
        ))
    with pytest.raises(ValueError, match="rise_m"):
        calculate_catenary_config(1000, 100, np.bool_(True), 20)
