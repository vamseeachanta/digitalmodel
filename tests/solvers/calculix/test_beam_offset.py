"""OFFSET1 and OFFSET2 on *BEAM SECTION (CalculiX 2.22 manual, 7.3; used by #9477)."""

import numpy as np
import pytest

from digitalmodel.solvers.calculix.inp_writer import INPWriter


def _writer():
    nodes = np.array([[0.0, 0.0, 0.0], [1.0, 0.0, 0.0]])
    writer = INPWriter(nodes, {"Line 2": {"connectivity": np.array([[0, 1]])}})
    writer.add_material("STEEL", 2.0e11, 0.3)
    return writer


def _section_head(writer, tmp_path):
    lines = writer.write(tmp_path / "b.inp").read_text().splitlines()
    return [line for line in lines if line.startswith("*BEAM SECTION")]


def test_offsets_are_written_as_parameters(tmp_path):
    writer = _writer()
    writer.add_beam_section("EBEAM_B31", "STEEL", "RECT", (0.2, 0.01), (0.0, 0.0, 1.0),
                            offset1=0.53, offset2=-0.25)
    assert _section_head(writer, tmp_path) == [
        "*BEAM SECTION, ELSET=EBEAM_B31, MATERIAL=STEEL, SECTION=RECT, OFFSET1=0.53, OFFSET2=-0.25"
    ]


def test_zero_offsets_leave_the_card_unchanged(tmp_path):
    writer = _writer()
    writer.add_beam_section("EBEAM_B31", "STEEL", "RECT", (0.2, 0.01), (0.0, 0.0, 1.0))
    assert _section_head(writer, tmp_path) == [
        "*BEAM SECTION, ELSET=EBEAM_B31, MATERIAL=STEEL, SECTION=RECT"
    ]


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True, "0.5"])
def test_non_finite_offsets_are_refused(bad):
    with pytest.raises(ValueError, match="offset"):
        _writer().add_beam_section("EBEAM_B31", "STEEL", "RECT", (0.2, 0.01), offset1=bad)
