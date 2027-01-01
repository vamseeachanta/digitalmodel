"""Load and boundary values in at most 20 characters per field (#6788).

CalculiX 2.23 refused the deck_patch card ``PED12,3,-1.043964670300677E-13``
(22 characters) with ``*ERROR reading *CLOAD``: a pure-moment pedestal load
gave tiny nodal force components whose ``repr`` is longer than 20 characters.
"""

import numpy as np
import pytest

from digitalmodel.solvers.calculix.inp_writer import INPWriter

_LONG = -1.043964670300677e-13     # 22 characters as repr


def _writer():
    nodes = np.array([[0, 0, 0], [1, 0, 0], [1, 1, 0], [0, 1, 0]], float)
    w = INPWriter(nodes, {"Quadrilateral 4": {"connectivity": np.array([[0, 1, 2, 3]])}})
    w.add_material("STEEL", 210000.0, 0.3)
    w.add_element_set("ALL", [0])
    w.add_shell_section("ALL", "STEEL", 10.0)
    w.add_node_set("TIP", [2])
    w.add_node_set("BASE", [0])
    return w


def _cards(text, keyword):
    block = text.split(keyword + "\n")[1]
    return [line for line in block.split("*")[0].strip().splitlines()]


def test_cload_dload_and_boundary_fields_fit_20_characters(tmp_path):
    w = _writer()
    w.add_step("static")
    w.add_boundary_condition("BASE", 1, 2.0 / 3.0 * 1e-7)
    w.add_load("TIP", "cload", 1.0, (_LONG, 1234.5678901234567e-9, 10.0))
    w.add_pressure("ALL", 1.0 / 3.0 * 1e-5)
    text = w.write(tmp_path / "d.inp").read_text(encoding="utf-8")
    rows = _cards(text, "*CLOAD") + _cards(text, "*DLOAD") + _cards(text, "*BOUNDARY")
    values = [row.split(",")[-1].strip() for row in rows]
    assert all(len(v) <= 20 for v in values), values
    expected = [_LONG, 1234.5678901234567e-9, 10.0, 1.0 / 3.0 * 1e-5, 2.0 / 3.0 * 1e-7]
    # abs=0.0: pytest.approx adds abs=1e-12 by default, which would accept 0.0
    # or +1e-13 for the -1.04e-13 component (follow-up to #8426).
    assert [float(v) for v in values] == pytest.approx(expected, rel=5e-13, abs=0.0)


def test_short_values_keep_their_repr(tmp_path):
    w = _writer()
    w.add_step("static")
    w.add_load("TIP", "cload", 10.0, (0.0, 1.0, 0.0))
    text = w.write(tmp_path / "s.inp").read_text(encoding="utf-8")
    assert "*CLOAD\nTIP, 2, 10.0\n" in text
