"""One-page structural calculation (#6791): synthetic inputs only, no solver runs."""
import math
import re
import shutil
from dataclasses import replace
from fractions import Fraction
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.code_sensitivity.structural_calc import (
    Check, Exclusion, Receipt, overall_status, render_structural_calc, write_structural_calc)

STD = dict(standard="AISC 360-16 (fixture)", edition="2016", clause="J2.4")


def _checks():
    rows = []
    for case in ("LC1 operating", "LC2 storm", "LC3 lift", "LC4 transit"):
        rows += [Check(case, "Pedestal shell von Mises", code=0.41, fe=0.52, status="PASS", **STD),
                 Check(case, "Deck plate buckling", code=0.63, fe=None, status="PASS", **STD),
                 Check(case, "Fillet weld", code=0.35, fe=0.38, status="PASS", **STD)]
    return rows


def _page1(html):
    return html.split('<section class="appendix">')[0]


def test_all_pass_answer_names_governing_case():
    html = render_structural_calc("Pedestal on deck patch (synthetic)", _checks())
    # governing = largest of code/FE utilisations: 0.63 (plate buckling, first case listed)
    assert "Answer: PASS" in html and "0.63" in _page1(html)
    assert "LC1 operating, Deck plate buckling" in _page1(html)


@pytest.mark.parametrize("status", ["FAIL", "NOT_EVALUATED"])
def test_failed_or_unevaluated_check_never_reads_as_pass(status):
    rows = _checks() + [Check("LC2 storm", "Stiffener tripping", code=None, fe=None, status=status,
                              standard="DNV-RP-C201 (fixture)", edition=None, clause=None)]
    html = render_structural_calc("t", rows)
    answer = re.search(r'<p class="answer">(.*?)</p>', html).group(1)
    assert f"Answer: {status}" in answer and "PASS" not in answer
    assert "Stiffener tripping" in answer
    assert overall_status(rows) == status


def test_long_failure_list_is_capped_in_answer():
    rows = [Check(f"LC{i}", "weld", code=1.5, status="FAIL", **STD) for i in range(40)]
    answer = re.search(r'<p class="answer">(.*?)</p>', render_structural_calc("t", rows)).group(1)
    assert "FAIL (40 of 40)" in answer and "and 35 more in the table" in answer and "LC39" not in answer


def test_fail_outranks_not_evaluated():
    rows = [Check("a", "x", code=1.2, fe=None, status="FAIL", **STD),
            Check("b", "y", code=None, fe=None, status="NOT_EVALUATED", **STD)]
    assert overall_status(rows) == "FAIL"


def test_code_and_fe_side_by_side_not_forced_to_agree():
    rows = [Check("LC1", "Shell", code=0.41, fe=0.97, status="PASS", **STD)]
    p1 = _page1(render_structural_calc("t", rows))
    assert "<td>0.41</td><td>0.97</td>" in p1


def test_missing_receipt_and_twin_stated_missing():
    html = render_structural_calc("t", _checks(), receipts=[Receipt("LC1", None, "MAPDL 2024 R2", None)])
    app = html.split('<section class="appendix">')[1]
    assert "Twin comparison: missing" in app
    assert "Model: missing" in app and "Drawing revision: missing" in app
    assert re.search(r"<td>LC1</td><td>missing</td><td>MAPDL 2024 R2</td><td>missing</td>", app)
    assert "Run receipts: missing" in render_structural_calc("t", _checks())


def test_signoff_fields_render_empty_and_no_api_fills_them():
    p1 = _page1(render_structural_calc("t", _checks()))
    assert "<td></td><td></td><td></td><td></td>" in p1
    assert "Prepared" in p1 and "Approved" in p1
    with pytest.raises(TypeError):
        render_structural_calc("t", _checks(), prepared_by="someone")


def test_exclusions_listed_and_reason_required():
    html = render_structural_calc("t", _checks(), exclusions=[Exclusion("weld toe node 1201", 812.0, "singular re-entrant corner")])
    assert "singular re-entrant corner" in html and "812" in html
    with pytest.raises(ValueError):
        Exclusion("node 3", 500.0, "  ")


@pytest.mark.parametrize("bad", [math.nan, math.inf, -0.1, True, "0.5", np.nan])
def test_bad_utilisation_refused(bad):
    with pytest.raises(ValueError):
        Check("LC1", "x", code=bad, fe=None, status="PASS", **STD)


def test_numpy_scalars_accepted_and_inconsistent_pass_refused():
    c = Check("LC1", "x", code=np.float64(0.5), fe=np.int64(0), status="PASS", **STD)
    assert c.governing == 0.5
    for bad in (dict(code=1.01, fe=None), dict(code=None, fe=None)):
        with pytest.raises(ValueError):
            Check("LC1", "x", status="PASS", **bad, **STD)
    with pytest.raises(ValueError):
        Check("LC1", "x", code=0.5, fe=None, status="ok", **STD)
    with pytest.raises(ValueError):
        Check("LC1", "x", code=0.5, fe=None, status="PASS", standard="s", edition=None, clause="c")


@pytest.mark.parametrize("rows", [[], None, ["not a check"]])
def test_empty_or_wrong_checks_refused(rows):
    with pytest.raises((ValueError, TypeError)):
        render_structural_calc("t", rows)


@pytest.mark.parametrize("long_names", [False, True])
def test_page1_fits_one_a4_page(long_names):
    pw = pytest.importorskip("playwright.sync_api")
    rows = _checks()
    if long_names:
        rows = [replace(c, load_case=c.load_case + " with extreme transverse loading at the upper operating limit",
                        check=c.check + " for combined axial compression and lateral pressure",
                        status="FAIL") for c in rows]
    html = render_structural_calc("Pedestal on deck patch (synthetic)", rows,
                                  receipts=[Receipt("LC1", "ab" * 32, "MAPDL 2024 R2", 412.0)])
    with pw.sync_playwright() as p:
        try:
            browser = p.chromium.launch()
        except pw.Error:
            try:
                browser = p.chromium.launch(executable_path=shutil.which("chromium") or "/opt/pw-browsers/chromium")
            except pw.Error as exc:
                pytest.skip(f"chromium not available: {exc}")
        page = browser.new_page(viewport={"width": 703, "height": 1000})  # 186 mm printable width
        page.emulate_media(media="print")
        page.set_content(html)
        height = page.eval_on_selector(".summary", "e => e.getBoundingClientRect().height")
        browser.close()
    assert height <= 273 / 25.4 * 96  # A4 297 mm less 2 x 12 mm margins, at 96 px/in


# --- second-reader round 2 -------------------------------------------------------------------

def test_overall_status_of_no_checks_is_not_evaluated_and_map_keeps_later_groups():
    p = Check("a", "x", code=0.5, status="PASS", **STD)
    f = Check("b", "y", code=1.2, status="FAIL", **STD)
    assert overall_status([]) == "NOT_EVALUATED" and overall_status(()) == "NOT_EVALUATED"
    # a StopIteration inside map() would end the iteration silently and drop the FAIL group
    assert list(map(overall_status, [[p], [], [f]])) == ["PASS", "NOT_EVALUATED", "FAIL"]


def test_generator_exclusions_and_receipts_are_kept():
    p = [Check("LC1", "Shell", code=0.5, status="PASS", **STD)]
    e = Exclusion("node 812", 812.0, "re-entrant corner singularity")
    r = Receipt("LC1", "ab" * 32, "solver 1.0", 12.5)
    html = render_structural_calc("t", p, exclusions=(x for x in [e]), receipts=iter([r]))
    assert "node 812" in html and "re-entrant corner singularity" in html and "solver 1.0" in html
    assert "<tbody></tbody>" not in html


def test_none_exclusions_and_receipts_read_as_none_and_missing():
    html = render_structural_calc("t", [Check("LC1", "Shell", code=0.5, status="PASS", **STD)],
                                  exclusions=None, receipts=None)
    assert "No peak is excluded." in html and "Run receipts: missing." in html


@pytest.mark.parametrize("key", ["inputs", "convergence", "equilibrium", "twin"])
def test_header_only_table_reads_missing(key):
    html = render_structural_calc("t", [Check("LC1", "Shell", code=0.5, status="PASS", **STD)],
                                  **{key: (("Quantity", "FE", "Twin", "Tol."),)})
    assert "<tbody></tbody>" not in html
    assert "Tolerances fixed before the run." not in html if key == "twin" else True
    title = {"inputs": "Input values", "convergence": "Mesh and convergence",
             "equilibrium": "Equilibrium and other checks", "twin": "Twin comparison"}[key]
    assert f"{title}: missing." in html


@pytest.mark.parametrize("rev, shown", [(0, "0"), (np.int32(0), "0"), (np.int64(3), "3"), ("A", "A"),
                                        (None, "missing"), ("  ", "missing"), ("", "missing"),
                                        (float("nan"), "missing"), (np.float32("nan"), "missing"),
                                        (np.nan, "missing")])
def test_drawing_revision_and_load_source_show_value_or_missing(rev, shown):
    html = render_structural_calc("t", [Check("LC1", "Shell", code=0.5, status="PASS", **STD)],
                                  drawing_revision=rev, load_source=rev, model=rev)
    assert f"Drawing revision: {shown}. Load source: {shown}." in html
    assert f"Model: {shown}." in html


def test_pandas_missing_values_read_missing():
    pd = pytest.importorskip("pandas")
    for v in (pd.NA, pd.NaT):
        html = render_structural_calc("t", [Check("LC1", "Shell", code=0.5, status="PASS", **STD)],
                                      drawing_revision=v)
        assert "Drawing revision: missing." in html


def test_receipt_and_reference_fields_use_the_same_missing_rule():
    rows = [Check("LC1", "Shell", code=None, status="FAIL", standard="DNV-RP-C201 (fixture)",
                  edition=2016, clause=float("nan"))]
    html = render_structural_calc("t", rows, receipts=[Receipt("LC1", "  ", float("nan"), None)])
    assert "DNV-RP-C201 (fixture), 2016, not established" in html
    assert "<td>LC1</td><td>missing</td><td>missing</td><td>missing</td>" in html


@pytest.mark.parametrize("field", ["code", "fe"])
def test_pass_compares_exact_input_before_float_conversion(field):
    over = Fraction(2**60 + 1, 2**60)
    assert float(over) == 1 and over > 1
    assert Check("LC", "x", status="PASS", **{field: 1}, **STD).governing == 1
    with pytest.raises(ValueError):
        Check("LC", "x", status="PASS", **{field: over}, **STD)


@pytest.mark.parametrize("bad", [np.timedelta64(1, "ns"), 10**400, Fraction(1, 10**400)],
                         ids=["duration", "overflow", "underflow"])
def test_non_numeric_or_unrepresentable_measurement_refused(bad):
    with pytest.raises(ValueError, match="code"):
        Check("LC", "x", code=bad, **STD)
    with pytest.raises(ValueError, match="wall time"):
        Receipt("LC", None, None, bad)


@pytest.mark.parametrize("clause", ["missing", " Not established "])
def test_pass_requires_established_reference(clause):
    with pytest.raises(ValueError, match="clause"):
        Check("LC", "x", "s", "2016", clause, code=0, status="PASS")


def test_status_must_be_scalar_text():
    with pytest.raises(ValueError, match="status"):
        Check("LC", "x", code=0, status=np.array(["PASS"]), **STD)


def test_unvalidated_row_cannot_be_ignored_in_overall_pass():
    with pytest.raises(TypeError, match="Check"):
        overall_status([_checks()[0], SimpleNamespace(status="UNKNOWN")])


def test_exclusion_needs_a_peak():
    with pytest.raises(ValueError, match="peak"):
        Exclusion("toe", None, "singularity")


def test_fractional_peak_uses_report_number_style():
    peak = Exclusion("toe", Fraction(3, 2), "singularity")
    assert "<td>1.5</td>" in render_structural_calc("t", _checks(), exclusions=[peak])


def test_appendix_marks_missing_cells_and_preserves_zero():
    table = (("FE", "Twin", "Margin"), (0, None, math.nan), (" ", 0))
    html = render_structural_calc("t", _checks(), twin=table)
    assert "<td>0</td><td>missing</td><td>missing</td>" in html
    assert "<td>missing</td><td>0</td><td>missing</td>" in html


def test_twin_table_does_not_certify_when_tolerances_were_set():
    html = render_structural_calc("t", _checks(), twin=(("FE", "Twin"), (0, 0)))
    assert "Tolerances fixed before the run" not in html


def test_large_revision_is_text_without_float_conversion():
    html = render_structural_calc("t", _checks(), drawing_revision=10**400)
    assert f"Drawing revision: {10**400}." in html


@pytest.mark.parametrize("table", ["text", ("Header", "data"), (("FE",), (1, 2))])
def test_malformed_table_does_not_invent_columns(table):
    with pytest.raises(ValueError, match="Twin comparison"):
        render_structural_calc("t", _checks(), twin=table)


@pytest.mark.parametrize("value", [math.nextafter(1, 0), math.nextafter(1, 2)])
def test_display_stays_on_supplied_side_of_unity(value):
    row = Check("LC", "x", code=value, status="FAIL" if value > 1 else "PASS", **STD)
    front = _page1(render_structural_calc("t", [row]))
    assert f"utilisation {value} " in front and f"<td>{value}</td>" in front


@pytest.mark.parametrize("filename, mode", [("calc.html", "invalid"), ("calc.pdf", "off")])
def test_invalid_output_request_preserves_existing_report(tmp_path, filename, mode):
    path = tmp_path / filename
    path.write_text("original")
    with pytest.raises(ValueError):
        write_structural_calc(path, "t", _checks(), pdf=mode)
    assert path.read_text() == "original"


@pytest.mark.parametrize("field", range(3))
@pytest.mark.parametrize("missing", ["NaT", " nat ", "NAT"])
def test_missing_date_token_cannot_pass(missing, field):
    # second reader, round 2, point 3: str() of a missing pandas or NumPy datetime is "NaT"
    from digitalmodel.code_sensitivity.structural_calc import Check

    refs = ["DNV-OS-E301", "2021", "2"]
    refs[field] = missing
    with pytest.raises(ValueError, match="standard"):
        Check("LC1", "bearing", *refs, code=.9, status="PASS")
    assert Check("LC1", "bearing", "DNV-OS-E301", "2021", "2", code=.9, status="PASS").governing == .9


@pytest.mark.parametrize("missing", ["nan", " N/A ", "#N/A", "NULL", "None"])
def test_missing_reference_tokens_cannot_pass(missing):
    from digitalmodel.code_sensitivity.structural_calc import Check

    with pytest.raises(ValueError, match="standard"):
        Check("LC1", "bearing", missing, missing, missing, code=.9, status="PASS")
