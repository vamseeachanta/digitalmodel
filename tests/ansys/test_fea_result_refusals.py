"""PRO-83 (#2134): ANSYS listings must not pass on a lower stress.

Each listing below is a small text written for the test. On main, each
refused case returned a value lower than the listing holds, or zero for a
missing result.
"""

import math

import pandas as pd
import pytest

from digitalmodel.ansys.results_extractor import ResultsExtractor

TWO_SETS = """\
 LOAD STEP= 1  SUBSTEP= 1
 MAXIMUM SEQV =  120.5  AT NODE=  7
 MAXIMUM USUM =  0.300  AT NODE=  9
 LOAD STEP= 2  SUBSTEP= 1
 MAXIMUM SEQV =  250.0  AT NODE=  12
 MAXIMUM USUM =  0.125  AT NODE=  4
"""


def test_summary_keeps_the_largest_maximum_line():
    # Two MAXIMUM SEQV lines: 120.5 (node 7) and 250.0 (node 12); 250.0 > 120.5.
    # main read only the first line and reported 120.5.
    summary = ResultsExtractor().extract_summary(TWO_SETS)
    assert (summary.max_von_mises_mpa, summary.max_von_mises_node) == (250.0, 12)
    # USUM 0.300 (node 9) > 0.125 (node 4): the first line is the larger here.
    assert (summary.max_displacement_mm, summary.max_displacement_node) == (0.3, 9)


def test_stress_and_displacement_summaries_keep_the_largest_line():
    extractor = ResultsExtractor()
    stress = extractor.extract_stress_summary(TWO_SETS)
    assert (stress.max_von_mises_mpa, stress.location_node) == (250.0, 12)
    disp = extractor.extract_displacements(TWO_SETS)
    assert (disp.max_total_mm, disp.location_node) == (0.3, 9)


def test_ambiguous_exponent_in_maximum_line_is_refused():
    # 0.25+03 has no exponent letter: 250 or 0.25? It is refused, not guessed.
    with pytest.raises(ValueError, match="ambiguous"):
        ResultsExtractor().extract_summary(" MAXIMUM SEQV =  0.25+03  AT NODE=  12\n")


def test_comparison_keeps_a_missing_stress_missing():
    # No MAXIMUM lines: main reported 0.0 MPa and 0.0 mm for this case.
    (row,) = ResultsExtractor().compare_load_cases([("Empty", " SOLUTION IS CONVERGED\n")])
    assert row.max_stress_mpa is None
    assert row.max_displacement_mm is None


def test_max_values_refuse_a_missing_node_value():
    # pandas skips NaN: main reported max 20.0 with node 3's value unknown.
    frame = pd.DataFrame({"node_id": [1, 2, 3], "value": [10.0, 20.0, math.nan]})
    with pytest.raises(ValueError, match="missing"):
        ResultsExtractor().extract_max_values(frame)


PRETAB = """\
  ELEM    SMISES    SMAX
     1    120.5     150.2
     2    {row2}
     3    200.1     250.4
"""


def test_element_table_hand_case():
    table = ResultsExtractor().parse_element_table(PRETAB.format(row2="95.3  110.0"))
    assert table["element_id"].tolist() == [1, 2, 3]
    assert table["SMAX"].max() == 250.4


@pytest.mark.parametrize(
    "row2, match",
    [
        ("**********  110.0", "ambiguous"),  # overflowed field
        ("0.4123+03  110.0", "ambiguous"),  # exponent letter dropped
        ("95.3", "column count"),  # truncated row
    ],
)
def test_element_table_refuses_a_row_it_cannot_read(row2, match):
    # main skipped the overflowed and truncated rows, so element 2 dropped out
    # of the table; it raised a bare float error for the dropped exponent.
    with pytest.raises(ValueError, match=match):
        ResultsExtractor().parse_element_table(PRETAB.format(row2=row2))


def test_element_table_refuses_a_repeated_element():
    text = PRETAB.format(row2="95.3  110.0") + "     1    300.0     310.0\n"
    with pytest.raises(ValueError, match="duplicate element 1"):
        ResultsExtractor().parse_element_table(text)
