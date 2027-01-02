"""PRO-83 (#2134): MYSTRAN F06 rows must not pass on a lower or zero result.

The stress layout copies the captured HEXA8 header of test_result_parser.py;
the values are written for this test.
"""

import pytest

from digitalmodel.solvers.mystran.result_parser import MystranResultParser

HEADER = """\
                                E L E M E N T   S T R E S S E S   I N   M A T E R I A L   C O O R D I N A T E   S Y S T E M
                                                       F O R   E L E M E N T   T Y P E   H E X A  8
    Elem  Location            Sigma-xx      Sigma-yy      Sigma-zz       Tau-xy        Tau-yz        Tau-zx       von Mises
     ID
"""
CENTER = "        1  CENTER            1.0E+01  0.0E+00  0.0E+00  0.0E+00  0.0E+00  0.0E+00  {vm}\n"
GRD = "           GRD       1       2.0E+02  0.0E+00  0.0E+00  0.0E+00  0.0E+00  0.0E+00  {vm}\n"
END = "                            -------------\n"


def _parse(tmp_path, text):
    parser = MystranResultParser("job", tmp_path)
    parser.parse_f06_text(text)
    return parser


def test_max_von_mises_hand_case(tmp_path):
    # Uniaxial rows: von Mises equals |sigma-xx|, 10 at the centre, 200 at grid 1.
    text = HEADER + CENTER.format(vm="1.0E+01") + GRD.format(vm="2.0E+02") + END
    assert _parse(tmp_path, text).get_max_von_mises() == 200.0


@pytest.mark.parametrize("vm", ["2.0-102", "*********", "nan"])
def test_unreadable_von_mises_is_refused(tmp_path, vm):
    # main stopped at the bad token and dropped von Mises for grid 1, then
    # reported the centre's 10.0 instead of the grid's 200.
    text = HEADER + CENTER.format(vm="1.0E+01") + GRD.format(vm=vm) + END
    with pytest.raises(ValueError, match="F06 stress value"):
        _parse(tmp_path, text)


def test_short_stress_row_is_refused(tmp_path):
    text = HEADER + CENTER.format(vm="") + END
    with pytest.raises(ValueError, match="6 values for 7 columns"):
        _parse(tmp_path, text)


def test_second_listing_with_other_values_is_refused(tmp_path):
    # Subcase 1 has 200 at grid 1, subcase 2 has 50: main kept the later 50.
    first = HEADER + CENTER.format(vm="1.0E+01") + GRD.format(vm="2.0E+02") + END
    second = HEADER + CENTER.format(vm="1.0E+01") + GRD.format(vm="5.0E+01") + END
    with pytest.raises(ValueError, match="grid 1 listed twice with different values"):
        _parse(tmp_path, " OUTPUT FOR SUBCASE 1\n" + first + " OUTPUT FOR SUBCASE 2\n" + second)


def test_missing_blocks_are_not_zero(tmp_path):
    # An F06 with no result blocks: main returned 0.0, 0.0 and six zero reactions.
    parser = _parse(tmp_path, " OUTPUT FOR SUBCASE 1\n")
    with pytest.raises(ValueError, match="no von Mises"):
        parser.get_max_von_mises()
    with pytest.raises(ValueError, match="no displacement rows"):
        parser.get_max_displacement("t3")
    with pytest.raises(ValueError, match="no SPC force rows"):
        parser.get_reaction_sum()


DISP = """\
                                                       D I S P L A C E M E N T S
           GRID     COORD      T1            T2            T3            R1            R2            R3
              1        0  0.0           0.0           0.0           0.0           0.0           0.0
              2        0  0.0           {t2}           0.0           0.0           0.0           0.0
              3        0  0.0           3.0E-04       0.0           0.0           0.0           0.0
                         ------------- ------------- ------------- ------------- ------------- -------------
"""


def test_displacement_hand_case(tmp_path):
    assert _parse(tmp_path, DISP.format(t2="1.0E-04")).get_max_displacement("t2") == 3.0e-4


def test_unreadable_displacement_row_is_refused(tmp_path):
    # main ended the block at grid 2 and lost grid 3 (3.0E-04), reporting 0.0.
    with pytest.raises(ValueError, match="grid 2 has a non-numeric value"):
        _parse(tmp_path, DISP.format(t2="1.0-104"))


def test_failed_reparse_leaves_no_result_to_read(tmp_path):
    # PRO-87 (review note on #5403): a reused parser that raised on its second
    # listing used to return the partial 10 from that listing instead of refusing.
    parser = _parse(tmp_path, HEADER + CENTER.format(vm="1.0E+01") + GRD.format(vm="2.0E+02") + END)
    with pytest.raises(ValueError, match="F06 stress value"):
        parser.parse_f06_text(HEADER + CENTER.format(vm="1.0E+01") + GRD.format(vm="*********") + END)
    with pytest.raises(FileNotFoundError):  # no parsed result: it reparses the (absent) file
        parser.get_max_von_mises()


def test_short_vector_row_cannot_hide_later_peak(tmp_path):
    data = "D I S P L A C E M E N T S\n1 0 0 0 1 0 0 0\n2 0 0 0 3 0 0\n3 0 0 0 9 0 0 0\n"
    with pytest.raises(ValueError, match="grid 2"):
        _parse(tmp_path, data)
