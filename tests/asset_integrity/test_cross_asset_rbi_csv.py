"""CSV loader for the cross-asset RBI register (#5947)."""

import io

import numpy as np
import pytest

from digitalmodel.asset_integrity.cross_asset_rbi import (
    load_asset_register,
    prioritize_backlog,
)

HEADER = (
    "asset_id,asset_class,condition_rating,consequence_class,"
    "years_since_inspection,statutory_interval_yr,est_cost"
)
ROWS = [
    "BR-1,bridge,4,D,1.0,2.0,50",
    "PL-1,pipeline,7,E,3.0,2.0,30",
    "VS-1,vessel,6,B,2.5,5.0,10",
    "WT-1,turbine,3,C,0.5,1.0,80",
]


def _csv(rows=ROWS, header=HEADER):
    return io.StringIO("\n".join([header, *rows]) + "\n")


def test_csv_round_trip_matches_frame_ranking():
    out = prioritize_backlog(load_asset_register(_csv()), budget=100.0)
    # Same register as test_cross_asset_rbi: overdue PL-1 first, then risk.
    assert list(out["asset_id"]) == ["PL-1", "BR-1", "WT-1", "VS-1"]
    assert list(out["funded"]) == [True, True, False, True]


def test_csv_preserves_risk_overdue_and_funding_at_decimal_edges():
    # Hand check: rating below 4 gives PoF 5, class D gives CoF 4.
    # The inspection is past 3 years and the cost exceeds the budget by 1.
    row = "A,pipe,3.9999999999999999,D,3.0000000000000001,3,9007199254740993"
    out = prioritize_backlog(load_asset_register(_csv([row])), budget=9007199254740992)
    assert out.loc[0, "risk_score"] == 5 * 4
    assert out.loc[0, "statutory_overdue"]
    assert not out.loc[0, "funded"]


@pytest.mark.parametrize("row,field", [
    ("A,pipe,9.0000000000000001,D,1,3,10", "condition_rating"),
    ("A,pipe,4,D,1,3,-1e-400", "est_cost"),
])
def test_csv_rounding_cannot_hide_invalid_measurements(row, field):
    with pytest.raises(ValueError, match=field):
        prioritize_backlog(load_asset_register(_csv([row])))


def test_path_source_and_numeric_dtypes(tmp_path):
    path = tmp_path / "register.csv"
    path.write_text(_csv().getvalue())
    df = load_asset_register(path)
    assert df["condition_rating"].dtype == np.float64
    assert df["est_cost"].tolist() == [50.0, 30.0, 10.0, 80.0]


def test_ids_kept_as_text_and_extra_columns_kept():
    df = load_asset_register(_csv(["007,bridge,4,D,1,2,50,city"], HEADER + ",owner"))
    assert df.loc[0, "asset_id"] == "007"
    assert df.loc[0, "owner"] == "city"


def test_header_and_cell_whitespace_stripped():
    header = " " + HEADER.replace(",", " , ")
    rows = [" BR-1 , bridge , 4 , d , 1 , 2 , 50 "]
    df = load_asset_register(_csv(rows, header))
    assert df.loc[0, "asset_id"] == "BR-1"
    assert df.loc[0, "consequence_class"] == "D"


def test_numeric_consequence_class_accepted():
    df = load_asset_register(_csv(["BR-1,bridge,4,4,1,2,50"]))
    out = prioritize_backlog(df)
    assert out.loc[0, "cof_category"] == 4
    assert out.loc[0, "cof_class"] == "D"


def test_missing_column_named():
    header = HEADER.replace(",est_cost", "")
    rows = [r.rsplit(",", 1)[0] for r in ROWS]
    with pytest.raises(ValueError, match="est_cost"):
        load_asset_register(_csv(rows, header))


def test_no_rows_refused():
    with pytest.raises(ValueError, match="no rows"):
        load_asset_register(_csv([]))


@pytest.mark.parametrize(
    "cell", ["", "nan", "NaN", "inf", "-inf", "True", "abc", "4 5", "1,5"]
)
def test_malformed_number_refused_with_asset_and_column(cell):
    rows = list(ROWS)
    rows[2] = f'VS-1,vessel,"{cell}",B,2.5,5.0,10'
    with pytest.raises(ValueError, match=r"VS-1.*condition_rating"):
        load_asset_register(_csv(rows))


@pytest.mark.parametrize("cls", ["", "F", "6", "0", "x", "\u00b2", "05x"])
def test_bad_consequence_class_refused(cls):
    rows = list(ROWS)
    rows[0] = f"BR-1,bridge,4,{cls},1.0,2.0,50"
    with pytest.raises(ValueError, match=r"BR-1.*consequence"):
        load_asset_register(_csv(rows))


def test_blank_and_duplicate_asset_id_refused():
    with pytest.raises(ValueError, match="asset_id"):
        load_asset_register(_csv([",bridge,4,D,1,2,50"]))
    with pytest.raises(ValueError, match="duplicate.*BR-1"):
        load_asset_register(_csv([ROWS[0], ROWS[0]]))


def test_non_text_source_refused():
    with pytest.raises(TypeError):
        load_asset_register(None)
    with pytest.raises(TypeError):
        load_asset_register(True)


# Follow-up to #6657 (after-merge read): header names equal after the strip.
@pytest.mark.parametrize(
    "extra, rows",
    [
        # Repro from the read: two BR-1 rows, ids differ only in the hidden column.
        ("asset_id ", ["BR-1,bridge,4,D,1,2,50,a", "BR-1,bridge,4,D,1,2,50,b"]),
        ("est_cost ", ["BR-1,bridge,4,D,1,2,abc,50"]),
        (" consequence_class", ["BR-1,bridge,4,Z,1,2,50,D"]),
        ("condition_rating ", ["BR-1,bridge,nan,D,1,2,50,4"]),
    ],
)
def test_columns_equal_after_strip_refused(extra, rows):
    with pytest.raises(ValueError, match=r"duplicate columns \['" + extra.strip()):
        load_asset_register(_csv(rows, HEADER + "," + extra))


def test_same_extra_column_twice_after_strip_refused():
    with pytest.raises(ValueError, match=r"duplicate columns \['owner'\]"):
        load_asset_register(_csv(["BR-1,bridge,4,D,1,2,50,a,b"], HEADER + ",owner, owner"))


def test_trailing_comma_on_every_row_requires_a_matching_header():
    rows = [r + "," for r in ROWS]
    with pytest.raises(ValueError, match="more fields than the header"):
        load_asset_register(_csv(rows))
    df = load_asset_register(_csv(rows, HEADER + ",owner"))
    assert list(df["asset_id"]) == ["BR-1", "PL-1", "VS-1", "WT-1"]
    assert df["condition_rating"].tolist() == [4.0, 7.0, 6.0, 3.0]
    assert df["est_cost"].tolist() == [50.0, 30.0, 10.0, 80.0]
    assert df["owner"].tolist() == [""] * len(rows)


def test_non_empty_field_past_header_refused_not_dropped():
    with pytest.raises(ValueError, match="more fields than the header"):
        load_asset_register(_csv([ROWS[0] + ",x", *ROWS[1:]]))


# Follow-up to #6691 (after-merge read): read_csv renames an exact repeat to
# "X.1" before the strip, so the second column's cells skipped every check.
@pytest.mark.parametrize(
    "extra, rows",
    [
        ("est_cost", ["BR-1,bridge,4,D,1,2,50,abc"]),
        # Duplicate ids only in the second asset_id column (#6657 repro shape).
        ("asset_id", ["a,bridge,4,D,1,2,50,BR-1", "b,bridge,4,D,1,2,50,BR-1"]),
        ("consequence_class", ["BR-1,bridge,4,D,1,2,50,Z"]),
        ("condition_rating", ["BR-1,bridge,4,D,1,2,50,nan"]),
        # Repeat that also carries a space: read_csv makes "est_cost .1".
        ("est_cost ,est_cost ", ["BR-1,bridge,4,D,1,2,50,1,abc"]),
    ],
)
def test_exact_repeat_of_required_column_refused(extra, rows):
    with pytest.raises(ValueError, match=r"duplicate columns \['" + extra.split(",")[0].strip()):
        load_asset_register(_csv(rows, HEADER + "," + extra))


def test_exact_repeat_of_extra_column_refused():
    with pytest.raises(ValueError, match=r"duplicate columns \['owner'\]"):
        load_asset_register(_csv(["BR-1,bridge,4,D,1,2,50,a,b"], HEADER + ",owner,owner"))
    # Repeat with a space: read_csv makes "owner ", "owner .1"; both strip apart.
    with pytest.raises(ValueError, match=r"duplicate columns \['owner'\]"):
        load_asset_register(_csv(["BR-1,bridge,4,D,1,2,50,a,b"], HEADER + ",owner ,owner "))


def test_three_repeats_and_numeric_names_refused():
    with pytest.raises(ValueError, match=r"duplicate columns \['asset_id'\]"):
        load_asset_register(
            _csv(["BR-1,bridge,4,D,1,2,50,x,y"], HEADER + ",asset_id,asset_id")
        )
    # "1,1" -> "1", "1.1": numeric header names are text to the loader.
    with pytest.raises(ValueError, match=r"duplicate columns \['1'\]"):
        load_asset_register(_csv(["BR-1,bridge,4,D,1,2,50,5,6"], HEADER + ",1,1"))


def test_lone_dotted_name_and_blank_headers_kept():
    df = load_asset_register(_csv(["BR-1,bridge,4,D,1,2,50,k"], HEADER + ",v.1"))
    assert df.loc[0, "v.1"] == "k"
    # ",," gives distinct "Unnamed: 7", "Unnamed: 8": not a repeat.
    df = load_asset_register(_csv(["BR-1,bridge,4,D,1,2,50,p,q"], HEADER + ",,"))
    assert df.shape == (1, 9)


def test_missing_column_and_numpy_sources():
    with pytest.raises(ValueError, match=r"missing columns \['est_cost'\]"):
        load_asset_register(
            _csv(["BR-1,bridge,4,D,1,2"], HEADER.rsplit(",", 1)[0])
        )
    for bad in (np.int64(3), np.float64("nan")):
        with pytest.raises(TypeError):
            load_asset_register(bad)


def test_short_csv_row_names_missing_cost():
    with pytest.raises(ValueError, match="BR-1.*est_cost"):
        load_asset_register(_csv(["BR-1,bridge,4,D,1,2"]))


# Second-reader round 2, point 2: the Python parser skipped a record holding
# one quoted empty or blank field as a blank line, losing it silently.
@pytest.mark.parametrize("record", ['""', '" "', '"\t"', '"",""'])
def test_quoted_blank_record_refused_not_dropped(record):
    import csv

    f = io.StringIO()
    csv.writer(f).writerows([HEADER.split(","), ["A", "pipe", 7, "E", 2, 1, 10]])
    f.write(record + "\r\n")
    f.seek(0)
    with pytest.raises(ValueError, match="CSV line 3: asset_id is blank"):
        load_asset_register(f)


@pytest.mark.parametrize("line", [" ", "\t", "  \t "])
def test_unquoted_whitespace_line_skipped(line):
    # As on main: a line of only spaces or tabs holds no field and is skipped.
    reg = load_asset_register(_csv([ROWS[0], line, ROWS[1]]))
    assert list(reg["asset_id"]) == ["BR-1", "PL-1"]


def test_empty_lines_skipped():
    reg = load_asset_register(_csv([ROWS[0], "", ROWS[1], "", ""]))
    assert list(reg["asset_id"]) == ["BR-1", "PL-1"]
    # Skipped empty lines are not counted: header line 1, BR-1 line 2.
    with pytest.raises(ValueError, match="CSV line 3: asset_id is blank"):
        load_asset_register(_csv([ROWS[0], "", ",bridge,4,D,1,2,50"]))
    with pytest.raises(ValueError, match="no rows"):
        load_asset_register(_csv(["", ""]))


# Second-reader round 4, point 2: a leading empty line was read as the header.
@pytest.mark.parametrize("lead", ["\n", "\n\n", "\r\n"])
def test_leading_empty_lines_skipped(lead):
    reg = load_asset_register(io.StringIO(lead + _csv(ROWS[:1]).getvalue()))
    assert list(reg["asset_id"]) == ["BR-1"]
    assert reg["est_cost"].tolist() == [50.0]


# An unquoted decimal comma can turn a missing cost into a funded cost of 1.
@pytest.mark.parametrize("extra", [",", ',""', ",x"])
@pytest.mark.parametrize("position", ["only", "first", "later"])
def test_over_wide_record_refused(extra, position):
    bad = "B,pipe,3,E,1,5,1" + extra
    good = "A,pipe,7,E,1,5,10"
    rows = {"only": [bad], "first": [bad, good], "later": [good, bad]}[position]
    line = 3 if position == "later" else 2
    with pytest.raises(ValueError, match=f"Expected 7 fields in line {line}, saw 8"):
        load_asset_register(_csv(rows))


def test_width_counts_csv_fields_across_quoted_commas_and_newlines():
    row = 'A,"pipe, north\n\nsection",7,E,1,5,10'
    text = "\t \r\n" + HEADER + "\r\n" + row + "\r\n"
    with pytest.raises(ValueError, match="more fields than the header"):
        load_asset_register(io.StringIO(text + 'B,pipe,3,E,1,5,1,""\r\n'))
    df = load_asset_register(io.StringIO(text))
    assert df.loc[0, "asset_class"] == "pipe, north\n\nsection"


def test_malformed_quoted_field_refused():
    with pytest.raises(ValueError, match="invalid CSV"):
        load_asset_register(_csv(['A,"pipe"x,7,E,1,5,10']))


@pytest.mark.parametrize("text", ["7\x00bad", "7\x00", "\x00"])
def test_embedded_nul_refused(text, tmp_path):
    rows = [ROWS[0], f"VS-1,vessel,{text},B,2.5,5.0,10"]
    with pytest.raises(ValueError, match="NUL character on line 3"):
        load_asset_register(_csv(rows))
    path = tmp_path / "reg.csv"
    path.write_text(_csv(rows).getvalue(), encoding="utf-8")
    with pytest.raises(ValueError, match="NUL character on line 3"):
        load_asset_register(path)


def test_binary_handle_read_as_utf8():
    reg = load_asset_register(io.BytesIO(_csv().getvalue().encode("utf-8")))
    assert list(reg["asset_id"]) == ["BR-1", "PL-1", "VS-1", "WT-1"]
