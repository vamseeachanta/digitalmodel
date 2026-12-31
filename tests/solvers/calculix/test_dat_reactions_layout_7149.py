"""DAT reaction totals: read only the observed layout, refuse the rest (#7149)."""

import pytest

from digitalmodel.solvers.calculix.result_parser import CalculiXResultParser

HEAD = " total force (fx,fy,fz) for set {} and time  0.1000000E+01\n\n"
ROW = "        -1.000000E+03  2.000000E-10  0.000000E+00\n"


def reactions(tmp_path, text):
    (tmp_path / "job.dat").write_text(text, encoding="utf-8")
    return CalculiXResultParser("job", tmp_path).parse_dat_file()["reactions"]


def test_observed_layout_reads_each_set_in_order(tmp_path):
    text = HEAD.format("A") + ROW + HEAD.format("B") + "  1 2 3\n"
    assert reactions(tmp_path, text) == [
        {"set": "A", "fx": -1000.0, "fy": 2e-10, "fz": 0.0},
        {"set": "B", "fx": 1.0, "fy": 2.0, "fz": 3.0},
    ]


def test_no_totals_block_is_an_empty_list(tmp_path):
    assert reactions(tmp_path, " displacements (vx,vy,vz) for set N\n\n 1 0 0 0\n") == []


def test_missing_values_do_not_borrow_the_next_set(tmp_path):
    # Old DOTALL regex returned set A with set B's forces.
    text = HEAD.format("A") + " garbled\n" + HEAD.format("B") + ROW
    with pytest.raises(ValueError, match="set A"):
        reactions(tmp_path, text)


@pytest.mark.parametrize("row", [
    "",                                   # header is the last line
    "  1 2\n",                            # too few values
    "  1 2 3 4\n",                        # too many values
    "  nan 0 0\n",                        # not finite
    "  1 inf 0\n",
    "  1 x 0\n",                          # malformed text
    "  True 0 0\n",
])
def test_unobserved_value_rows_are_refused(tmp_path, row):
    with pytest.raises(ValueError, match="set A"):
        reactions(tmp_path, HEAD.format("A") + row)


def test_last_set_then_trailing_blank_lines(tmp_path):
    text = HEAD.format("A") + ROW + HEAD.format("LAST") + ROW + "\n\n"
    assert [r["set"] for r in reactions(tmp_path, text)] == ["A", "LAST"]


def test_overflow_and_fortran_exponent(tmp_path):
    assert reactions(tmp_path, HEAD.format("A") + " -1.5D+03 0.5d-1 0\n")[0]["fx"] == -1500.0
    with pytest.raises(ValueError, match="set A"):
        reactions(tmp_path, HEAD.format("A") + " 1E+999 0 0\n")
