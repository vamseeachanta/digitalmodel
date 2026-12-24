"""One-page structural calculation (#6791): synthetic inputs only, no solver runs."""
import math
import re

import numpy as np
import pytest

from digitalmodel.code_sensitivity.structural_calc import (
    Check, Exclusion, Receipt, overall_status, render_structural_calc)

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


def test_page1_fits_one_a4_page():
    pw = pytest.importorskip("playwright.sync_api")
    html = render_structural_calc("Pedestal on deck patch (synthetic)", _checks(),
                                  receipts=[Receipt("LC1", "ab" * 32, "MAPDL 2024 R2", 412.0)])
    try:
        with pw.sync_playwright() as p:
            try:
                browser = p.chromium.launch()
            except Exception:  # Python package newer than the host's browser build
                browser = p.chromium.launch(executable_path="/opt/pw-browsers/chromium")
            page = browser.new_page(viewport={"width": 703, "height": 1000})  # 186 mm printable width
            page.emulate_media(media="print")
            page.set_content(html)
            height = page.eval_on_selector(".summary", "e => e.getBoundingClientRect().height")
            browser.close()
    except Exception as exc:  # no browser on this host
        pytest.skip(f"chromium not available: {exc}")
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
