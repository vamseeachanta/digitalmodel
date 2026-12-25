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
