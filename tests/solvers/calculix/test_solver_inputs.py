"""Synthetic CalculiX input fidelity cases."""

import numpy as np
import pytest

from digitalmodel.solvers.calculix.inp_writer import INPWriter
from digitalmodel.solvers.calculix.nozzle import boundary_cards
from digitalmodel.solvers.calculix.plasticity import plastic_table_from_engineering
from digitalmodel.solvers.calculix.stress_linearization import elastic_checks, linearize


def solid():
    nodes = np.zeros((20, 3))
    nodes[:2, 1] = [6000000, 6000000.016]
    writer = INPWriter(nodes, {"Hexahedron 20": {"connectivity": np.arange(20)[None]}})
    writer.add_material("STEEL", 200000, .3)
    return writer


def test_plastic_fields_fit_solver(tmp_path):
    table = plastic_table_from_engineering([.002, .002001], [350, 350.05], 200000, 350)
    writer = solid()
    writer.add_plasticity("STEEL", table.rows)
    lines = writer.write(tmp_path / "bar.inp").read_text().splitlines()
    fields = lines[lines.index("*PLASTIC") + 2].split(", ")
    # ln(1.002001/1.002) - (350.75045005 - 350.7)/E
    assert [float(x[:20]) for x in fields] == pytest.approx([350.75045005, 7.45753244e-7])


def test_short_edge_at_large_northing(tmp_path):
    lines = solid().write(tmp_path / "mesh.inp").read_text().splitlines()
    start = lines.index("*NODE") + 1
    a, b = [float(line.split(",")[2]) for line in lines[start:start + 2]]
    assert b - a == pytest.approx(.016)


def test_hex_continuation(tmp_path):
    lines = solid().write(tmp_path / "mesh.inp").read_text().splitlines()
    start = next(i for i, line in enumerate(lines) if line.startswith("*ELEMENT")) + 1
    assert lines[start].endswith(",") and len(lines[start].split(",")) == 17
    assert list(map(int, lines[start + 1].split(","))) == [16, 17, 18, 19, 20]


def test_shell_sets_ignore_case(tmp_path):
    writer = INPWriter(np.zeros((8, 3)), {"Quadrilateral 4": {"connectivity": np.arange(8).reshape(2, 4)}})
    writer.add_material("STEEL", 200000, .3)
    for i, name in enumerate(("Skin", "SKIN")):
        writer.add_element_set(name, [i])
        writer.add_shell_section(name, "STEEL", i + 1)
    with pytest.raises(ValueError, match="disjoint"):
        writer.write(tmp_path / "skin.inp")


def test_nonzero_load_requires_direction():
    with pytest.raises(ValueError):
        solid().add_load("TIP", "cload", 1000, (0, 0, 0))


def test_uts_requires_complete_measurements():
    with pytest.raises(ValueError):
        plastic_table_from_engineering([0, .002, .01, .1, .15], [0, 300, 410, np.nan, 400], 200000, 300)


@pytest.mark.parametrize("value", [np.nan, 2, .5])
def test_unknown_restraint(value):
    with pytest.raises(ValueError):
        list(boundary_cards(np.array([[0., value, 0.]])))


def test_boolean_stress():
    with pytest.raises(ValueError):
        linearize([0, 10], [[False, 0, 0, 0, 0, 0]] * 2)


def test_boolean_limit():
    line = linearize([0, 10], [[.5, 0, 0, 0, 0, 0]] * 2)
    with pytest.raises(ValueError):
        elastic_checks(line, line, line, allowable=True, s_ps=300)
