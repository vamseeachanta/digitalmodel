"""#2134 (S07): a stress row the MYSTRAN parser cannot place is refused.

main skipped such rows, so the element or grid dropped out and a lower
maximum von Mises was reported. The header copies the captured HEXA8 layout
of test_result_parser.py; the values are written for this test.
"""

import pytest

from digitalmodel.solvers.mystran.result_parser import MystranResultParser

HEADER = """\
                                E L E M E N T   S T R E S S E S   I N   M A T E R I A L   C O O R D I N A T E   S Y S T E M
                                                       F O R   E L E M E N T   T Y P E   H E X A  8
    Elem  Location            Sigma-xx      Sigma-yy      Sigma-zz       Tau-xy        Tau-yz        Tau-zx       von Mises
     ID
"""
VALUES = "{sx}  0.0E+00  0.0E+00  0.0E+00  0.0E+00  0.0E+00  {sx}"
ELEM1 = (
    "        1  CENTER            " + VALUES.format(sx="1.0E+01") + "\n"
    "           GRD       1       " + VALUES.format(sx="2.0E+02") + "\n"
)
END = "                            -------------\n"


def _parse(tmp_path, text):
    parser = MystranResultParser("job", tmp_path)
    parser.parse_f06_text(text)
    return parser


def test_recognised_rows_hand_case(tmp_path):
    # Uniaxial rows: von Mises = |sigma-xx|. Element 2's grid 5 holds 300,
    # above element 1's 200, so the maximum is 300.
    text = HEADER + ELEM1 + (
        "        2  CENTER            " + VALUES.format(sx="1.0E+01") + "\n"
        "           GRD       5       " + VALUES.format(sx="3.0E+02") + "\n"
    ) + END
    parser = _parse(tmp_path, text)
    assert parser.get_max_von_mises() == 300.0
    assert sorted(parser.summary()["element_stresses"]["HEXA8"]) == [1, 2]


@pytest.mark.parametrize(
    "row, reason",
    [
        # Location other than CENTER: main skipped element 2 and its grids.
        ("        2  CORNER            " + VALUES.format(sx="3.0E+02"), "element row"),
        # Location missing: same loss.
        ("        2  " + VALUES.format(sx="3.0E+02"), "element row"),
        # Overflowed element ID: main skipped it, then filed its grid rows
        # under element 1.
        ("   ******  CENTER            " + VALUES.format(sx="3.0E+02"), "element row"),
        # Non-ASCII digit: isdigit() is true, int() fails.
        ("        \u00b2  CENTER            " + VALUES.format(sx="3.0E+02"), "element row"),
        # Overflowed or missing grid ID: main skipped the grid.
        ("           GRD  ******       " + VALUES.format(sx="3.0E+02"), "grid row"),
        ("           GRD               " + VALUES.format(sx="3.0E+02"), "grid row"),
    ],
)
def test_unplaceable_row_is_refused(tmp_path, row, reason):
    text = HEADER + ELEM1 + row + "\n" + END
    with pytest.raises(ValueError, match=f"unrecognised F06 HEXA8 {reason}"):
        _parse(tmp_path, text)


def test_grid_row_before_any_element_is_refused(tmp_path):
    # main skipped a GRD row with no CENTER row above it: 300 was lost and 200
    # reported.
    text = HEADER + "           GRD       9       " + VALUES.format(sx="3.0E+02") + "\n" + ELEM1 + END
    with pytest.raises(ValueError, match="grid 9 has no element row above it"):
        _parse(tmp_path, text)


def test_last_row_of_the_block_is_checked(tmp_path):
    # The unplaceable row is the last line of the text, with no end marker.
    text = HEADER + ELEM1 + "           GRD  ******       " + VALUES.format(sx="3.0E+02")
    with pytest.raises(ValueError, match="grid row"):
        _parse(tmp_path, text)


def test_blank_and_id_lines_are_still_accepted(tmp_path):
    text = HEADER + "\n" + ELEM1 + "\n" + END
    assert _parse(tmp_path, text).get_max_von_mises() == 200.0


@pytest.mark.parametrize("text", [None, b"F06", 1, True, float("nan")])
def test_non_text_input_is_refused(tmp_path, text):
    with pytest.raises(TypeError, match="F06 text must be str"):
        MystranResultParser("job", tmp_path).parse_f06_text(text)
