# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""B32R export for PIPE sections; offline text checks only, no solver is run."""

import numpy as np
import pytest

from digitalmodel.solvers.calculix.inp_writer import INPWriter

NODES = np.array([[0., 0, 0], [2, 0, 0], [1, 0, 0], [4, 0, 0], [3, 0, 0]])
GMSH_ROWS = np.array([[0, 1, 2], [1, 3, 4]])  # start, end, midpoint


def writer_for(elements, **options):
    writer = INPWriter(NODES, elements, quadratic_beam_type="B32R", **options)
    writer.add_material("STEEL", 2.1e11, 0.3)
    return writer


def test_pipe_on_b32r_is_written_in_calculix_order(tmp_path):
    writer = writer_for({"Line 3": {"connectivity": GMSH_ROWS}}, beam_node_order="gmsh")
    writer.add_beam_section("EBEAM_B32R", "STEEL", "PIPE", (0.1, 0.01))
    text = writer.write(tmp_path / "pipe.inp").read_text()
    # One-based start, midpoint, end: (0, 2, 1) -> 1, 3, 2 and (1, 4, 3) -> 2, 5, 4.
    assert "*ELEMENT, TYPE=B32R, ELSET=EBEAM_B32R\n1, 1, 3, 2\n2, 2, 5, 4\n" in text
    assert ("*BEAM SECTION, ELSET=EBEAM_B32R, MATERIAL=STEEL, SECTION=PIPE\n"
            "0.1, 0.01\n0.0, 0.0, 1.0\n") in text
    assert "TYPE=B32," not in text and "*SOLID SECTION" not in text
    np.testing.assert_array_equal(GMSH_ROWS, [[0, 1, 2], [1, 3, 4]])


def test_default_order_rows_pass_through(tmp_path):
    writer = writer_for({"Line 3": {"connectivity": np.array([[0, 2, 1]])}})
    writer.add_element_set("LEG", [0])
    writer.add_beam_section("LEG", "STEEL", "pipe", (0.1, 0.01))
    assert "1, 1, 3, 2\n" in writer.write(tmp_path / "pipe.inp").read_text()


def test_circ_is_accepted_on_b32r(tmp_path):
    writer = writer_for({"Line 3": {"connectivity": np.array([[0, 2, 1]])}})
    writer.add_beam_section("EBEAM_B32R", "STEEL", "CIRC", (0.1,))
    assert "SECTION=CIRC\n0.1\n" in writer.write(tmp_path / "circ.inp").read_text()


def test_pipe_on_linear_beams_is_still_rejected(tmp_path):
    """The option changes quadratic beams only; Line 2 stays B31."""
    writer = writer_for({"Line 2": {"connectivity": np.array([[0, 1]])}})
    writer.add_beam_section("EBEAM_B31", "STEEL", "PIPE", (0.1, 0.01))
    with pytest.raises(ValueError, match="requires B32R; found exported type.*B31"):
        writer.write(tmp_path / "pipe.inp")
    assert not (tmp_path / "pipe.inp").exists()


def test_bad_gmsh_rows_are_rejected_for_b32r(tmp_path):
    writer = writer_for({"Line 3": {"connectivity": np.array([[0, 0, 2]])}}, beam_node_order="gmsh")
    with pytest.raises(ValueError, match="three distinct node IDs"):
        writer.write(tmp_path / "beam.inp")


def test_each_writer_keeps_its_own_element_type(tmp_path):
    rows = {"Line 3": {"connectivity": np.array([[0, 2, 1]])}}
    reduced, default = writer_for(rows), INPWriter(NODES, rows)
    assert "TYPE=B32R" in reduced.write(tmp_path / "a.inp").read_text()
    assert "TYPE=B32," in default.write(tmp_path / "b.inp").read_text()


@pytest.mark.parametrize("value", ["B31", "b32r", "", None, 32, []])
def test_unknown_quadratic_beam_type_is_rejected(value):
    with pytest.raises(ValueError, match="quadratic_beam_type"):
        INPWriter(NODES, {}, quadratic_beam_type=value)
