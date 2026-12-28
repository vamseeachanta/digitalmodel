"""Key numbers of the berth worked example (examples/mooring/berth_worked_example.py).

Hand values are worked here from the inputs of the example; solver values are pinned with a tolerance.
"""

import importlib.util
import math
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[3]
SCRIPT = ROOT / "examples" / "mooring" / "berth_worked_example.py"
DOC = ROOT / "docs" / "domains" / "mooring" / "berth-worked-example.md"


@pytest.fixture(scope="module")
def ex():
    spec = importlib.util.spec_from_file_location("berth_worked_example", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def res(ex):
    return ex.compute()


def _case(res, rope, case):
    return next(c for c in res["cases"] if c.rope == rope and c.case == case)


def test_ship_design_mbl_and_line_count_from_the_imo_rule(res):
    # IMO MSC.1/Circ.1175/Rev.2, annex, appendix A, 3.2.1 (p. 11): 0.1 x 2900 + 350 = 640 kN.
    # Bulk carrier, 3.3.2 (p. 12): 8.3e-4 x 2900 + 4 = 2.407 + 4 = 6.407; 3.3.3 rounds it to 6.
    # 3.3.1 (other ships, + 6) would give 8.407 and is not the rule for this ship.
    assert res["ship_design_mbl_kn"] == pytest.approx(640.0)
    assert res["lines_required"] == pytest.approx(6.407)


def test_assumed_pretension_midpoint(ex, res):
    assert ex.PRETENSION_RANGE_PERCENT == (5.0, 10.0)
    assert ex.PRETENSION_TARGET_PERCENT == sum(ex.PRETENSION_RANGE_PERCENT) / 2 == 7.5
    for html in (ex.render(res), ex.REPORT.read_text(encoding="utf-8")):
        assert "5 to 10 % of MBL (PIANC MarCom WG 153B (2022), p. 7-166, assumed), target 7.5 %" in html


def test_80_t_ropes_from_the_catalogue(res):
    pp, none = res["ropes"]["PP/PET 80 t"]
    hm, tail = res["ropes"]["HMPE 80 t + tail"]
    assert none is None
    assert (pp.label, round(pp.mbl_kn, 1)) == ("megaflex 60 mm", 795.3)
    assert (hm.label, round(hm.mbl_kn, 1)) == ("force_8 36 mm", 784.5)
    assert tail.mbl_kn >= 1.25 * hm.mbl_kn and tail.material == "pp_pet"
    # Same strength, about 5.5 times the axial stiffness per unit length. Samson gives 0.70 % at 10 % of the
    # AVERAGE break strength, 88,900 kg for force_8 36 mm (minimum 80,000 kg = catalogue MBL), so
    # EA = 0.10 x 88900 x 9.8065e-3 / 0.0070 = 12454.2550 kN; megaflex 60 mm 2249.38986 kN.
    assert hm.ea_kn == pytest.approx(0.10 * 88900 * 9.8065e-3 / 0.0070, rel=1e-8)
    assert hm.ea_kn / hm.mbl_kn == pytest.approx(88900 / 80000 / 0.070, rel=1e-8)
    assert not hm.ea_is_estimate
    assert hm.ea_kn / pp.ea_kn == pytest.approx(12454.2550 / 2249.38986, rel=1e-6)


def test_wind_load_by_hand(res):
    v = 60 * 0.514444
    assert res["wind_kn"] == pytest.approx(0.5 * 1.225 * 0.9 * 2900 * v * v / 1000, rel=1e-12)
    assert res["wind_kn"] == pytest.approx(1523.1, abs=0.1)


def test_steepest_line_by_hand(res):
    # Aft breast chock (-88, 15.5, 18.7) above keel, ballast draft 6.0 m with 0.5 deg trim by the stern, to the
    # aft barge bitt at (-95, 36), 2.0 m above the water (2.5 m draft, bitt 4.5 m above keel).
    s, c = math.sin(math.radians(0.5)), math.cos(math.radians(0.5))
    x = c * -88.0 - s * 18.7
    z = s * -88.0 + c * 18.7 - 6
    plan = math.hypot(-95.0 - x, 36.0 - 15.5)
    angle = math.degrees(math.atan2(z - 2.0, plan))
    g = res["governing_angle"]
    assert g.name == "Aft breast"
    assert g.vertical_angle_deg == pytest.approx(angle, abs=1e-9)
    assert angle == pytest.approx(24.68, abs=0.005)
    # The chock schematic gives the same angle from drop and plan length.
    assert res["lead"].vertical_angle_deg == pytest.approx(angle, abs=1e-9)


def test_lines_to_the_dolphins_steepen_with_tide_and_lines_to_barges_do_not(res):
    sw = res["sweep"]
    assert sw.governing["Forward spring"].water_level_m == 2.0
    by = {}
    for c in sw.cases:
        by.setdefault((c.name, c.conditions["ship"].draft_m), set()).add(round(c.vertical_angle_deg, 9))
    assert len(by[("Head", 6.0)]) == 1
    assert len(by[("Forward spring", 6.0)]) == 3


def test_only_the_alternative_spring_lead_touches_the_hull(res):
    touching = [n for n, h in res["hull"].items() if h.contact]
    assert touching == ["Forward spring led from the breast chock"]
    assert res["hull"]["Forward spring led from the breast chock"].inside_length_m == pytest.approx(25.28, abs=0.01)


@pytest.mark.parametrize("rope", ["PP/PET 80 t", "HMPE 80 t + tail"])
@pytest.mark.parametrize("case", ["ballast, MHWS", "laden, LAT"])
def test_pretension_balanced_in_range_and_ship_in_equilibrium(res, rope, case):
    c = _case(res, rope, case)
    b = c.balance
    assert all(5.0 - 1e-9 <= p <= 10.0 + 1e-9 for p in b.percent_mbl.values())
    assert b.load.along_kn == pytest.approx(0.0, abs=1e-6)
    assert b.load.moment_knm == pytest.approx(0.0, abs=1e-4)
    # Everything the ship does not hold goes to the berth: lines and fenders together carry the external load.
    fx, fy = c.static.berth_load_total_kn
    assert fx == pytest.approx(100.0, abs=1e-4)
    assert fy == pytest.approx(-res["wind_kn"], abs=1e-4)


def test_key_results(res):
    pp = _case(res, "PP/PET 80 t", "ballast, MHWS")
    hm = _case(res, "HMPE 80 t + tail", "ballast, MHWS")
    assert pp.balance.load.toward_berth_kn == pytest.approx(326.6, abs=0.1)
    worst = max(pp.checks, key=lambda k: k.line_utilisation)
    assert worst.name == "Forward breast"
    assert worst.line_utilisation == pytest.approx(0.965, abs=0.002)
    # Utilisation is tension over 0.50 x 640 kN; brake holding load 0.60 x 640 = 384 kN.
    assert worst.line_utilisation == pytest.approx(worst.tension_kn / (0.5 * 640), rel=1e-12)
    assert worst.brake_utilisation == pytest.approx(worst.tension_kn / 384.0, rel=1e-12)
    assert [(c.rope, c.case, k.name) for c in res["cases"] for k in c.checks if not k.passes] == [
        ("HMPE 80 t + tail", "ballast, MHWS", "Forward breast")
    ]
    assert pp.static.sway_m == pytest.approx(-3.93, abs=0.02)
    assert hm.static.sway_m == pytest.approx(-1.62, abs=0.02)
    # The stiffer rope moves the ship less but carries the same order of peak tension.
    assert max(k.line_utilisation for k in hm.checks) == pytest.approx(1.008, abs=0.002)


def test_highest_utilisation_over_all_cases_is_the_headline(ex, res):
    # The headline maximum is taken over every rope and design case, not within one case.
    every = [(k.line_utilisation, k.name, c.rope, c.case) for c in res["cases"] for k in c.checks]
    assert len(res["cases"]) == 4
    top = max(every)
    assert top[1:] == ("Forward breast", "HMPE 80 t + tail", "ballast, MHWS")
    assert top[0] == pytest.approx(1.008, abs=0.0005)
    case, check = ex.highest_line_utilisation(res)
    assert (check.line_utilisation, check.name, case.rope, case.case) == top
    # The rendered summary and the committed report quote that value, and the docs headline states it.
    line = (f'Highest line utilisation of all cases: {top[0]:.3f} (Forward breast, HMPE 80 t + tail, '
            'ballast, MHWS)')
    summary = ex.render(res).split('class="appendix"')[0]
    assert line in summary
    assert line in ex.REPORT.read_text(encoding="utf-8").split('class="appendix"')[0]
    headline = DOC.read_text(encoding="utf-8").split("\n\n")[1]
    assert (f"The highest line utilisation of all four cases is {top[0]:.3f} (forward breast, HMPE 80 t + tail, "
            "ballast at high water)") in headline
    # No other line in any case reaches it.
    assert sum(u == top[0] for u, *_ in every) == 1


def test_spud_stiffness_by_hand(res):
    s = res["spuds"][0]  # PP/PET, ballast at MHWS, forward barge
    length = 2.0 - 2.5 + 4.0 + 14.0 + 5.0
    i = math.pi / 64 * (1.2**4 - 1.12**4)
    assert s["free_length_m"] == pytest.approx(length)
    assert s["stiffness_kn_per_m"] == pytest.approx(3 * 2.0e8 * i / length**3, rel=1e-12)
    assert s["deflection_m"] == pytest.approx(0.05 + s["load_kn"] / s["stiffness_kn_per_m"], rel=1e-12)
    assert s["stress_mpa"] == pytest.approx(s["load_kn"] * length / (i / 0.6) / 1000, rel=1e-12)


def test_stiffness_matrix_matches_a_small_static_offset(ex):
    """Cross-check berth_stiffness against berth_static: a small load moves the ship by K^-1 F."""
    import numpy as np

    from digitalmodel.subsea.mooring_analysis.berth_static import ExternalLoad, solve_berth
    from digitalmodel.subsea.mooring_analysis.berth_stiffness import berth_stiffness

    m = ex.build_case("PP/PET 80 t", "MHWS", "ballast")
    base = solve_berth(m.solver_lines, m.solver_fenders, ExternalLoad(), ship_side_y_m=ex.SIDE_Y_M)
    # Balanced pretension and fender deflection hold the ship at its design position.
    assert max(map(abs, base.initial_imbalance)) < 1e-3
    assert max(abs(base.surge_m), abs(base.sway_m)) < 1e-6
    # Both modules take the line's tangent stiffness EA / L0 at the pretension and a frictionless fender whose
    # reaction is normal to the ship's side, so the matrix needs no correction. Central differences of +-load cancel
    # the second-order terms, so what is left is round-off and the solver tolerance.
    k = berth_stiffness(m.stiff_lines, m.stiff_fenders, ship_side_y_m=ex.SIDE_Y_M).matrix
    for load in ([1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 10.0]):
        out = []
        for sign in (1.0, -1.0):
            moved = solve_berth(m.solver_lines, m.solver_fenders, ExternalLoad(*(sign * np.array(load))),
                                ship_side_y_m=ex.SIDE_Y_M)
            out.append(np.array([moved.surge_m, moved.sway_m, math.radians(moved.yaw_deg)]))
        dq = (out[0] - out[1]) / 2
        assert dq == pytest.approx(np.linalg.solve(k, load), rel=1e-6, abs=1e-12)
    # The linearised matrix is symmetric: the fender preload couples surge and yaw both ways.
    np.testing.assert_allclose(k, k.T, rtol=0, atol=1e-9 * abs(k).max())


def test_report_has_one_summary_page_sign_off_and_appendix(ex, res):
    html = ex.render(res)
    assert html.count('class="summary"') == 1 and html.count('class="appendix"') == 1
    assert "Sign-off" in html and "<svg" in html
    assert "Forward breast (HMPE 80 t + tail, ballast, MHWS, line)" in html
    committed = ex.REPORT.read_text(encoding="utf-8")
    assert "Forward breast (HMPE 80 t + tail, ballast, MHWS, line)" in committed and "Sign-off" in committed


def test_line_count_cites_the_bulk_carrier_clause_and_the_rounding(ex, res):
    expected = ("IMO rule for a bulk carrier (appendix A, 3.3.2) gives 6.407 head, stern and breast "
                "lines; 3.3.3 rounds that to 6 required lines")
    for text in (ex.render(res), ex.REPORT.read_text(encoding="utf-8"), DOC.read_text(encoding="utf-8")):
        assert expected in text
        assert "rule (3.3.1)" not in text


def test_docs_page_quotes_the_script_numbers():
    text = DOC.read_text(encoding="utf-8")
    for number in ("640.0", "1523", "24.68", "0.965", "326.6", "25.28"):
        assert number in text, number
