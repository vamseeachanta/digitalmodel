"""code_sensitivity for the working limit of one berth mooring line.

Hand values: an 80 t line, MBL 80 x 9.80665 = 784.532 kN, synthetic, dry; ship design MBL 640 kN
(IMO MSC.1/Circ.1175/Rev.2, appendix A, 3.2.1 at 2900 m2 side area); steady tension 300 kN; pretension 7.5 % MBL.

OCIMF MEG4 (2018), pp. 97 and 153 (paraphrased in berth_limits): 0.50 x 640 = 320 kN, passes.
UFC 4-159-03, Moorings, Digital UFC version 12/04/2026 (published 4 Dec 2026), 3-2.8, Table 3-4: factor of safety
  3.0 on new line, 784.532 / 3 = 261.511 kN, fails (unchanged from the 12 March 2020 PDF, Table 3-7, p. 23).
  Wet nylon (Table 3-4 note b): 0.85 x 261.511 = 222.284 kN. Wire: MEG4 0.55 x 640 = 352 kN; UFC 261.511 kN.
PIANC MarCom WG 153B (2022), assumed brake setting (7.5, p. 7-171) of 0.60 x 640 = 384.0 kN.
  The example uses the midpoint of the assumed pretension range (p. 7-166), (5 + 10) / 2 = 7.5 %.
"""
from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.report import input_assessments, render_report

MEG4, UFC, PIANC = "OCIMF MEG4 (2018)", "UFC 4-159-03 (2026)", "PIANC MarCom WG 153B (2022)"
MBL = 80 * 9.80665
CASE = dict(tension_kn=300.0, line_mbl_kn=784.5, ship_design_mbl_kn=640.0, pretension_percent_mbl=7.5)


def row(res, code):
    return next(r for r in res["codes"] if r["code"] == code)


def run(**over):
    return code_sensitivity("berth_line_limit", {**CASE, "line_mbl_kn": MBL, **over}, MEG4)


def test_registered_with_bs_6349_4_not_established():
    entry = REGISTRY["berth_line_limit"]
    assert [c.code for c in entry.codes] == [MEG4, UFC, PIANC]
    assert any(o.code.startswith("BS 6349-4") and "not established" in o.reason for o in entry.other_codes)


def test_same_line_by_hand():
    res = run()
    m, u, p = row(res, MEG4), row(res, UFC), row(res, PIANC)
    assert m["value"] == pytest.approx(320, abs=1e-3)
    assert u["value"] == pytest.approx(261.511, abs=1e-3)
    assert p["value"] == pytest.approx(384.0)
    assert m["verdict"] is True and u["verdict"] is False
    assert res["verdict_changes"] and res["codes_with_another_verdict"] == [UFC]
    assert res["spread_ratio"] == pytest.approx(320 / (MBL / 3))
    assert res["most_onerous_code"] == UFC
    assert u["ratio_to_chosen"] == pytest.approx(MBL / 3 / 320)


def test_the_spread_is_the_safety_factor():
    u = row(run(), UFC)
    assert u["main_cause"] == "line working fraction of MBL"
    assert u["main_cause_kind"] == "load or safety factor"
    d = next(d for d in u["differences"] if d["step"] == "line working fraction of MBL")
    assert (d["chosen"], d["this_code"]) == pytest.approx((0.5, 1 / 3))


def test_pianc_is_shown_but_left_out_of_the_spread():
    res = run()
    p = row(res, PIANC)
    assert p["available"] and not p["comparable"] and "brake" in p["reason"]
    assert res["lowest"]["code"] == UFC and res["highest"]["code"] == MEG4
    assert p["steps"]["pretension, low end of the typical range"]["value"] == 5.0
    assert p["steps"]["pretension, high end of the typical range"]["value"] == 10.0
    assert any("7.5 % of MBL is inside 5 to 10 %" in n for n in p["notes"])


def test_pianc_assumed_brake_and_pretension():
    # The fitted line stays at 784.532 kN. Only the ship design MBL sets the brake.
    for ship_mbl, expected_kn in ((640.0, 384.0), (1000.0, 600.0)):
        p = row(run(ship_design_mbl_kn=ship_mbl), PIANC)
        assert p["value"] == p["steps"]["brake holding load"]["value"] == expected_kn
        assert expected_kn == 0.60 * ship_mbl
        assert "7.5, p. 7-171" in p["basis"] and "assumed" in p["basis"]
        assert any("5 to 10 % of MBL" in n and "p. 7-166, assumed" in n for n in p["notes"])


def test_wet_nylon_and_wire():
    wet = run(wet_nylon=True)
    assert row(wet, UFC)["value"] == pytest.approx(0.85 * MBL / 3)
    assert row(wet, UFC)["value"] == pytest.approx(222.284, abs=1e-3)
    assert row(wet, MEG4)["value"] == pytest.approx(320, abs=1e-3)
    assert any("wet-strength" in n and "not established" in n for n in row(wet, MEG4)["notes"])
    wire = run(material="wire")
    assert row(wire, MEG4)["value"] == pytest.approx(352, abs=1e-3)
    assert row(wire, UFC)["value"] == pytest.approx(261.511, abs=1e-3)


def test_brake_note_and_sources_carry_clause_and_page():
    res = run()
    m, u = row(res, MEG4), row(res, UFC)
    assert m["steps"]["brake holding load"]["value"] == pytest.approx(384.0)
    assert any("0.489 of the line MBL" in n for n in m["notes"])
    assert "3-2.8, Table 3-4" in u["basis"] and "version 12/04/2026" in u["basis"]
    notes = " ".join(u["notes"])
    assert "Table 3-7, p. 23" in notes and "unchanged" in notes and "SUPERSEDED" not in notes
    # Guidance the 2026 UFC moved to UFS 4-159-03, which is not public: kept as 2020 values and marked so.
    assert any("11-4.2, p. 181" in n and "not established" in n for n in u["notes"])
    assert "7.5, p. 7-171" in row(res, PIANC)["basis"]


@pytest.mark.parametrize("bad", [dict(material="chain"), dict(wet_nylon=True, material="wire"),
                                 dict(tension_kn=-1.0), dict(pretension_percent_mbl=120.0), dict(line_mbl_kn=0.0)])
def test_bad_inputs_are_refused(bad):
    with pytest.raises(ValueError):
        run(**bad)


def test_report_renders_one_page_and_appendix():
    res = code_sensitivity("berth_line_limit", CASE, MEG4)
    assert not any(a["unusual"] for a in input_assessments(res))
    html = render_report(res)
    assert "Sign-off" in html and "Appendix" in html and "BS 6349-4:2014" in html


def test_meg4_weak_fitted_line_fails():
    # Line MBL 450 kN below a 1000 kN ship design MBL: MEG4 limit 0.5 x 450 = 225 kN, so 480 kN fails.
    m = row(code_sensitivity("berth_line_limit", {**CASE, "tension_kn": 480.0, "line_mbl_kn": 450.0,
                                                  "ship_design_mbl_kn": 1000.0}, MEG4), MEG4)
    assert m["value"] == pytest.approx(225.0) and m["verdict"] is False


def test_unconfirmed_ufc_and_pianc_locators_are_marked_assumed():
    # The second reader confirmed the factor of 3 and the 15 % wet-nylon cut in the 2020 UFC, Table 3-7, but not the
    # 2026 Table 3-4 locator, nor the PIANC WG 153B brake setting (7.5, p. 7-171) or pretension range (p. 7-166).
    from digitalmodel.code_sensitivity.registry import BERTH_LINE_LIMIT
    from digitalmodel.subsea.mooring_analysis.berth_limits import PIANC_WG153B_LIMITS, UFC_4_159_03_LIMITS

    for limit in (*UFC_4_159_03_LIMITS.values(), *PIANC_WG153B_LIMITS.values()):
        assert "assumed" in limit.source, limit.source
    res = run()
    assert "assumed" in row(res, UFC)["basis"] and "assumed" in row(res, PIANC)["basis"]
    assert BERTH_LINE_LIMIT.note.count("assumed") >= 2
    doc = (Path(__file__).resolve().parents[2] / "docs/domains/mooring/line-limit-code-spread.md").read_text(encoding="utf-8")
    for cell in ("Table 3-4, assumed", "Table 3-4, note b, assumed", "7.5, p. 7-171, assumed",
                 "p. 7-166, assumed"):
        assert cell in doc, cell
