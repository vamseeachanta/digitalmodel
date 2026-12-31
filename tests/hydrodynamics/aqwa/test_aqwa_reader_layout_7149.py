"""AqwaReader stdout parsers accept only the layout they were written for (#7149).

The layout is the one named in ``aqwa_reader.STDOUT_LAYOUT``. No native
AqwaReader output is held in the repository, so the rows here are stand-ins
built to that layout, not native output.
"""

import pytest

from digitalmodel.hydrodynamics.aqwa.aqwa_reader import AqwaReader

TITLE = {
    "timeresponse": "x:Time history",
    "equilibrium": "x:Equilibrium",
    "frequency": "x:STRUCTURE 1 PARAMETERS VERSUS FREQUENCY",
}
PARSE = {
    "timeresponse": "process_timeresponse_result",
    "equilibrium": "process_equilibrium_result",
    "frequency": "process_frequency_result",
}
AXIS = {"timeresponse": "time", "equilibrium": "time", "frequency": "frequency"}
LABELS = ["x:Structure Number 1", "x:Motion", "x:Heave", "t,v"]
DATA = ["0,1", "1,2", "2,3"]
TRAILER = ["end,end"]


def _parse(category, lines):
    reader = AqwaReader()
    text = "\n".join(lines).encode()
    return getattr(reader, PARSE[category])("a.plt", text)


def _lines(category):
    return [TITLE[category]] + LABELS + DATA + TRAILER


@pytest.mark.parametrize("category", list(PARSE))
def test_known_layout_is_read(category):
    result = _parse(category, _lines(category))
    assert result[AXIS[category]] == [0.0, 1.0, 2.0]
    assert result["Motion_Heave"] == [1.0, 2.0, 3.0]


@pytest.mark.parametrize("category", list(PARSE))
def test_missing_trailer_row_is_refused_not_dropped(category):
    lines = _lines(category)[:-1]
    with pytest.raises(ValueError, match="trailer"):
        _parse(category, lines)


@pytest.mark.parametrize("category", list(PARSE))
def test_missing_column_header_row_is_refused(category):
    lines = [TITLE[category]] + LABELS[:3] + DATA + TRAILER
    with pytest.raises(ValueError, match="column header"):
        _parse(category, lines)


@pytest.mark.parametrize("category", ["timeresponse", "equilibrium"])
def test_missing_structure_number_is_refused(category):
    lines = _lines(category)
    lines[1] = "x:Body 1"
    with pytest.raises(ValueError, match="Structure Number"):
        _parse(category, lines)


def test_frequency_title_without_marker_is_refused():
    lines = _lines("frequency")
    lines[0] = "x:Time history"
    with pytest.raises(ValueError, match="PARAMETERS VERSUS FREQUENCY"):
        _parse("frequency", lines)


@pytest.mark.parametrize("category", list(PARSE))
@pytest.mark.parametrize("row", [2, 3])
def test_empty_label_is_refused(category, row):
    lines = _lines(category)
    lines[row] = 'x:""'
    with pytest.raises(ValueError, match="label"):
        _parse(category, lines)


@pytest.mark.parametrize("category", list(PARSE))
@pytest.mark.parametrize("bad", ["nan", "inf", "-inf"])
@pytest.mark.parametrize("column", [0, 1])
def test_nonfinite_value_is_refused(category, bad, column):
    lines = _lines(category)
    row = ["1", "2"]
    row[column] = bad
    lines[6] = ",".join(row)
    with pytest.raises(ValueError, match="finite"):
        _parse(category, lines)


@pytest.mark.parametrize("category", list(PARSE))
@pytest.mark.parametrize("bad", ["True", "1+2j", "0:00:01", "abc", ""])
def test_malformed_value_is_refused(category, bad):
    lines = _lines(category)
    lines[6] = f"1,{bad}"
    with pytest.raises(ValueError):
        _parse(category, lines)


@pytest.mark.parametrize("category", list(PARSE))
@pytest.mark.parametrize("stdout", [None, "0,1", 7, b""])
def test_output_that_is_not_bytes_or_empty_is_refused(category, stdout):
    with pytest.raises((TypeError, ValueError)):
        getattr(AqwaReader(), PARSE[category])("a.plt", stdout)


# After-merge read of #7189: a header or trailer row that is really a data
# row with one unreadable cell (Fortran overflow ``********``, MSVC
# ``1.#INF``) or one missing cell must be refused, not dropped.
UNREADABLE_LAST = ["2,1.#INF", "2,********", "********,3", "2"]
UNREADABLE_FIRST = ["0,********", "********,1", "0,1.#INF", "0"]


@pytest.mark.parametrize("category", list(PARSE))
@pytest.mark.parametrize("last", UNREADABLE_LAST)
def test_last_data_row_with_unreadable_cell_is_not_taken_as_trailer(category, last):
    lines = [TITLE[category]] + LABELS + ["0,1", "1,2", last]
    with pytest.raises(ValueError, match="trailer"):
        _parse(category, lines)


@pytest.mark.parametrize("category", list(PARSE))
@pytest.mark.parametrize("first", UNREADABLE_FIRST)
def test_first_data_row_with_unreadable_cell_is_not_taken_as_header(category, first):
    lines = [TITLE[category]] + LABELS[:3] + [first, "1,2", "2,3"] + TRAILER
    with pytest.raises(ValueError, match="column header"):
        _parse(category, lines)


@pytest.mark.parametrize("category", list(PARSE))
@pytest.mark.parametrize("trailer", [",", "nan,nan", "1,end", "inf,"])
def test_trailer_holding_a_number_or_nothing_is_refused(category, trailer):
    lines = _lines(category)[:-1] + [trailer]
    with pytest.raises(ValueError, match="trailer"):
        _parse(category, lines)


@pytest.mark.parametrize("category", list(PARSE))
@pytest.mark.parametrize("header", ["t", "Time,", '"t","v"'])
@pytest.mark.parametrize("trailer", ["end", "end,", "********,********"])
def test_text_only_header_and_trailer_keep_every_data_point(category, header, trailer):
    lines = [TITLE[category]] + LABELS[:3] + [header] + DATA + [trailer]
    result = _parse(category, lines)
    assert result[AXIS[category]] == [0.0, 1.0, 2.0]
    assert result["Motion_Heave"] == [1.0, 2.0, 3.0]


@pytest.mark.parametrize("category", list(PARSE))
def test_fully_missing_value_column_is_refused(category):
    lines = [TITLE[category]] + LABELS + ["0", "1", "2"] + TRAILER
    with pytest.raises((TypeError, ValueError)):
        _parse(category, lines)


@pytest.mark.parametrize("category", list(PARSE))
def test_numpy_inputs(category):
    import numpy as np

    with pytest.raises(TypeError):
        getattr(AqwaReader(), PARSE[category])("a.plt", np.int64(7))
    text = np.bytes_("\n".join(_lines(category)).encode())
    result = getattr(AqwaReader(), PARSE[category])("a.plt", text)
    assert result["Motion_Heave"] == [1.0, 2.0, 3.0]
