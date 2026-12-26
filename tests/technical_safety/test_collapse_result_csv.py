"""CSV form of the solver-neutral collapse-result document (#3840 item 4).

One long-form CSV with the header ``section,id,value`` carries the same
content as the JSON document. The comparator is the JSON reader itself: the
CSV converted to a document must equal the hand-written JSON document, and
both must give the same summary. All inputs are synthetic.
"""

import pytest

from digitalmodel.technical_safety.collapse_result_reader import (
    SCHEMA,
    collapse_document_from_csv,
    read_collapse_result,
)

SOURCE = "synthetic required FOS for the test, not a code value"

CSV = """section,id,value
schema,,digitalmodel.collapse_result/1
reference_base_shear_n,,10.0e6
design_base_shear_n,,8.0e6
load_factor_curve,0,0.0
load_factor_curve,1,1.2
load_factor_curve,2,2.4
load_factor_curve,3,2.6
load_factor_curve,4,2.1
member_uc,M101,0.82
member_uc,M102,1.07
member_uc,M103,1.31
joint_uc,J11,0.64
joint_uc,J12,0.91
uc_limit,,1.0
pile_axial_compression_kn,A1,1000.0
pile_axial_compression_kn,A2,1500.0
pile_axial_tension_kn,A3,400.0
"""

DOC = {
    "schema": SCHEMA,
    "load_factor_curve": {
        "steps": [0.0, 1.0, 2.0, 3.0, 4.0],
        "load_factors": [0.0, 1.2, 2.4, 2.6, 2.1],
        "reference_base_shear_n": 10.0e6,
        "design_base_shear_n": 8.0e6,
    },
    "member_uc": {"M101": 0.82, "M102": 1.07, "M103": 1.31},
    "joint_uc": {"J11": 0.64, "J12": 0.91},
    "uc_limit": 1.0,
    "pile_axial_compression_kn": {"A1": 1000.0, "A2": 1500.0},
    "pile_axial_tension_kn": {"A3": 400.0},
}


def _write(tmp_path, text, name="collapse.csv"):
    path = tmp_path / name
    path.write_text(text, encoding="utf-8")
    return path


def test_csv_converts_to_the_json_document(tmp_path):
    assert collapse_document_from_csv(_write(tmp_path, CSV)) == DOC


def test_csv_path_gives_the_same_summary_as_the_document(tmp_path):
    kwargs = dict(pile_capacities={"A1": 2500.0, "A2": 2500.0}, required_fos=1.5,
                  required_fos_source=SOURCE, pile_tension_capacities={"A3": 1000.0},
                  required_tension_fos=1.5, required_tension_fos_source=SOURCE)
    from_csv = read_collapse_result(_write(tmp_path, CSV), **kwargs)
    from_doc = read_collapse_result(DOC, **kwargs)
    assert from_csv == from_doc
    # RSR = 2.6 x 10 MN / 8 MN = 3.25; FOS A2 = 2500 / 1500; tension A3 = 1000 / 400.
    assert from_csv.load_factor.reserve_strength_ratio == pytest.approx(3.25, rel=1e-12)
    assert from_csv.piles.governing_fos == pytest.approx(2500.0 / 1500.0, rel=1e-12)
    assert from_csv.tension_piles.governing_fos == pytest.approx(2.5, rel=1e-12)
    assert from_csv.not_evaluated == ()


def test_schema_row_is_optional_and_sections_may_be_absent(tmp_path):
    doc = collapse_document_from_csv(_write(tmp_path, "section,id,value\nmember_uc,M1,0.5\n"))
    assert doc == {"schema": SCHEMA, "member_uc": {"M1": 0.5}}


@pytest.mark.parametrize(
    "text, message",
    [
        ("section,id\nmember_uc,M1\n", "header"),
        ('section,id,value\nmember_uc,"M1,1.31\nmember_uc,"M2",0.5\n', "CSV"),
        ("section,id,value\nmember_uc,M1,0.5\n,,\n", "unknown section"),
        ("section,id,value\nmember_uc,M1,0.5\n,,,\n", "3 fields"),
        ("section,id,value\nmember_ucs,M1,0.5\n", "unknown section"),
        ("section,id,value\nmember_uc,M1,0.5\nmember_uc,M1,0.6\n", "repeated"),
        ("section,id,value\nmember_uc,,0.5\n", "needs an id"),
        ("section,id,value\nuc_limit,X,1.0\n", "takes no id"),
        ("section,id,value\nmember_uc,M1,nan\n", "finite"),
        ("section,id,value\nmember_uc,M1,inf\n", "finite"),
        ("section,id,value\nmember_uc,M1,\n", "finite"),
        ("section,id,value\nmember_uc,M1,0.5,extra\n", "3 fields"),
        ("section,id,value\nload_factor_curve,x,1.0\n", "step"),
        ("section,id,value\nschema,,other/1\nmember_uc,M1,0.5\n", "schema"),
        ("section,id,value\nreference_base_shear_n,,1.0\nmember_uc,M1,0.5\n",
         "load_factor_curve rows"),
        ("section,id,value\n", "no rows"),
    ],
)
def test_csv_refusals(tmp_path, text, message):
    with pytest.raises(ValueError, match=message):
        collapse_document_from_csv(_write(tmp_path, text))


def test_curve_rows_without_base_shears_reach_the_reader_refusal(tmp_path):
    path = _write(tmp_path, "section,id,value\nload_factor_curve,0,0.0\nload_factor_curve,1,1.0\n")
    with pytest.raises(ValueError, match="reference_base_shear_n"):
        read_collapse_result(path)


def test_csv_pile_capacity_requires_exact_id(tmp_path):
    path = _write(tmp_path, 'section,id,value\n\npile_axial_compression_kn," P1",100\n')
    assert collapse_document_from_csv(path)["pile_axial_compression_kn"] == {" P1": 100}
    with pytest.raises(ValueError, match="P1"):
        read_collapse_result(path, pile_capacities={"P1": 150}, required_fos=1.5,
                             required_fos_source=SOURCE)
