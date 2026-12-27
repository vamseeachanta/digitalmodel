"""Known answers for the one-command S-lay report (synthetic case, hand calculations)."""

import copy
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.installation.pipelay import lay_report
from digitalmodel.installation.pipelay.lay_report import (
    MissingInputError,
    UnitError,
    load_case,
    run_case,
)

CASE_PATH = (Path(__file__).resolve().parents[2] / "examples" / "workflows"
             / "pipelay-lay-table" / "C98-SLAY-SYN-01.yml")
G = 9.80665


@pytest.fixture(scope="module")
def raw():
    return yaml.safe_load(CASE_PATH.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def result(raw):
    return run_case(load_case(raw))


def test_hand_wet_weight_empty_and_flooded(result):
    # OD 0.3239 m, ID 0.2921 m, OD over coating 0.4039 m; pi/4 = 0.785398.
    steel = 7850 * 0.785398 * (0.3239**2 - 0.2921**2)  # 0.0153851 m2 -> 120.772 kg/m
    coating = 2400 * 0.785398 * (0.4039**2 - 0.3239**2)  # 0.0457290 m2 -> 109.750 kg/m
    water = 1025 * 0.785398 * 0.4039**2  # 131.329 kg/m
    assert steel == pytest.approx(120.772, abs=1e-3)
    assert coating == pytest.approx(109.750, abs=1e-3)
    assert water == pytest.approx(131.329, abs=1e-3)
    assert result.weights["empty"] == pytest.approx((120.772 + 109.750 - 131.329) * G, rel=1e-5)
    # Flooded: add seawater in the bore, 1025 x 0.785398 x 0.2921^2 = 68.687 kg/m.
    assert result.weights["flooded"] == pytest.approx(
        result.weights["empty"] + 68.687 * G, rel=1e-5)
    assert result.weights["empty"] == pytest.approx(972.75, abs=0.01)


def test_hand_catenary_at_base_touchdown(result):
    base = result.limits.base
    w, h = result.weights["empty"], 100.0  # 120 m depth less 20 m stinger tip depth
    a = base.values["sagbend_radius_m"]
    assert a == pytest.approx(158.832, abs=1e-3)
    # Touchdown x = a asinh(sqrt(h (h + 2a)) / a) = 158.832 x asinh(1.28669) = 170.0 m.
    assert a * math.asinh(math.sqrt(h * (h + 2 * a)) / a) == pytest.approx(170.0, abs=1e-3)
    # H = w a = 154.504 kN; T = H + w h = 154.504 + 97.275 = 251.779 kN.
    assert base.values["horizontal_tension_kn"] == pytest.approx(w * a / 1e3, rel=1e-9)
    assert base.values["horizontal_tension_kn"] == pytest.approx(154.504, abs=2e-3)
    assert base.values["top_tension_kn"] == pytest.approx(251.779, abs=2e-3)
    # Overbend: D/(2R) + T/EA = 0.3239/300 + 251779/(207e9 x 0.0153851) = 0.0011587.
    over = base.checks[1]
    assert over.demand == pytest.approx(0.0010797 + 0.0000791, rel=1e-3)
    assert over.limit == 0.00250


def test_flooded_load_case_fails_on_tension_and_says_why(result):
    lc, row = result.load_cases[1]
    assert lc.contents == "flooded" and not row.passes
    assert row.failed == ("Top tension",)
    # Same touchdown, same a: T = w_flooded (a + h) = 1646.34 x 258.832 = 426.13 kN.
    assert row.values["top_tension_kn"] == pytest.approx(1646.34 * 258.832 / 1e3, rel=1e-4)
    assert row.governing.utilisation == pytest.approx(426.13 / 350.0, rel=1e-4)
    assert "LC2" in lay_report.answer(result) and "exceeds the limit 350.0 kN" in \
        lay_report.answer(result)


def test_limits_and_lay_table(result):
    lim = result.limits
    assert (lim.near.position_m, lim.far.position_m) == (120.0, 220.0)
    assert lim.beyond_near.failed == ("Sagbend equivalent stress",)
    assert lim.beyond_far.failed == ("Top tension",)
    assert len(result.table) == 7 and all(r.passes for r in result.table)
    # Sagbend limit 0.87 x 450 MPa = 391.5 MPa, DNV-OS-F101 (2012) simplified criteria.
    assert lim.near.checks[0].limit == pytest.approx(391.5)


def test_unit_error_is_caught(raw):
    bad = copy.deepcopy(raw)
    bad["pipe"]["wall_thickness"]["unit"] = "in"
    with pytest.raises(UnitError, match=r"pipe.wall_thickness: unit 'in' is not a length unit"):
        load_case(bad)


def test_missing_input_is_caught(raw):
    bad = copy.deepcopy(raw)
    del bad["vessel"]["tensioner_capacity"]
    with pytest.raises(MissingInputError, match="missing input vessel.tensioner_capacity"):
        load_case(bad)


def test_missing_source_is_caught(raw):
    bad = copy.deepcopy(raw)
    bad["environment"]["water_depth"]["source"] = " "
    with pytest.raises(MissingInputError, match="missing source for environment.water_depth"):
        load_case(bad)


def test_smys_must_match_grade(raw):
    bad = copy.deepcopy(raw)
    bad["pipe"]["smys"]["value"] = 415
    with pytest.raises(lay_report.CaseInputError, match="does not match grade X65"):
        load_case(bad)


def test_no_solver_results_are_claimed(result):
    assert len(result.not_evaluated) == 5
    # The sagbend helper models an empty pipe, so the flooded case has no sagbend check.
    assert "Sagbend stress, LC2" in result.not_evaluated[-1][0]
    assert [c.name for c in result.load_cases[1][1].checks] == ["Overbend strain", "Top tension"]
    payload = lay_report.result_payload(result)
    assert {item["status"] for item in payload["not_evaluated"]} == {"NOT EVALUATED"}


def test_one_command_writes_the_report(tmp_path, capsys):
    assert lay_report.main([str(CASE_PATH), "--out", str(tmp_path)]) == 0
    html = (tmp_path / "C98-SLAY-SYN-01.html").read_text(encoding="utf-8")
    for text in ("Answer", "NOT EVALUATED", "FAIL", "Continual improvement", "#4823",
                 "#3312", "#479", "DNV-OS-F101", "This run took"):
        assert text in html
    assert html.index("Answer") < html.index("Lay table") < html.index("Continual improvement")
    assert (tmp_path / "C98-SLAY-SYN-01_results.json").exists()
    assert "between 120.0 m and 220.0 m" in capsys.readouterr().out


def test_command_reports_input_errors(tmp_path, raw, capsys):
    bad = copy.deepcopy(raw)
    bad["pipe"]["outer_diameter"]["unit"] = "inch"
    path = tmp_path / "bad.yml"
    path.write_text(yaml.safe_dump(bad), encoding="utf-8")
    assert lay_report.main([str(path), "--out", str(tmp_path / "out")]) == 2
    assert "pipe.outer_diameter" in capsys.readouterr().err


def test_review_density_controls_sagbend(raw):
    data = copy.deepcopy(raw)
    data["environment"]["water_depth"]["value"] = 1200
    data["environment"]["seawater_density"]["value"] = 1035
    data["vessel"]["tensioner_capacity"]["value"] = 2000
    case = load_case(data)
    checks, _ = lay_report.checks(case, lay_report.submerged_weight(case, "empty"), 296.02)
    # p = 12.17986 MPa, axial plus bending = 314.686 MPa, hoop = -124.058 MPa.
    assert checks[0].demand == pytest.approx(391.736, abs=.001)
    assert not checks[0].passes


def test_review_flooded_range(raw):
    result = run_case(load_case(dict(raw, load_cases=raw["load_cases"][1:])))
    assert "empty pipe only" in lay_report.answer(result).lower()
    assert not result.load_cases[0][1].passes


def test_review_empty_hand_check(raw):
    result = run_case(load_case(dict(raw, load_cases=raw["load_cases"][:1])))
    assert "426.1 kN" in str(lay_report.build_spec(result, CASE_PATH.read_bytes(), 0))


@pytest.mark.parametrize("helper", ["checks", "submerged_weight"])
def test_review_unknown_contents(raw, helper):
    args = (972.748, 170) if helper == "checks" else ()
    with pytest.raises(ValueError, match="contents"):
        getattr(lay_report, helper)(load_case(raw), *args, contents="Flooded")


def test_review_touchdown_precision(raw):
    data = copy.deepcopy(raw)
    data["lay_table"]["base_touchdown_distance"]["value"] = 170.06
    data["vessel"]["tensioner_capacity"]["value"] = 347.6
    result = run_case(load_case(data))
    assert result.limits.far.passes
    assert "220.06 m" in lay_report.answer(result)
    assert "220.06" in str(lay_report.build_spec(result, CASE_PATH.read_bytes(), 0))
