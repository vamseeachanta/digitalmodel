"""CLI regression cases from the hand calculations in tests/code_sensitivity."""

import json
import math
from pathlib import Path
import subprocess
import sys

import pytest

from scripts.reusable import code_spread


ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "examples/code_sensitivity"
TOWLINE = EXAMPLES / "towline.json"
PIPE = EXAMPLES / "corroded_pipe.json"


def test_towline_cli_and_repeat(tmp_path):
    # test_towline_codes.py: required loads of 120 t and 160.8 t at 60 t pull.
    script = ROOT / "scripts/reusable/code_spread.py"
    metadata = json.loads(script.with_suffix(".json").read_text(encoding="utf-8"))
    command = [sys.executable, *metadata["example"].split()[1:]]
    report = tmp_path / "case.md"
    first = subprocess.run(command + ["-o", str(report), "--dry"], cwd=ROOT,
                           capture_output=True, check=True, timeout=60)
    assert not report.exists()
    subprocess.run(command + ["-o", str(report)], cwd=ROOT, check=True, timeout=60)
    subprocess.run(command + ["-o", str(report)], cwd=ROOT, check=True, timeout=60)
    assert first.stdout.decode("utf-8").splitlines() == report.read_text(encoding="utf-8").splitlines()
    text = report.read_text(encoding="utf-8")
    assert "34%" in text
    assert "DNV Rules for Ships Pt.5 Ch.7 (2010) | 160.8 | FAIL" in text
    assert "class factor on the design load" in text
    assert "Table D1" in text
    bars = text.split("```text\n")[1].split("```")[0].splitlines()
    assert [line.count("#") for line in bars] == [27, 32, 24]


def test_corroded_pipe_lower_capacity_governs(capsys):
    # test_corroded_pipe_codes.py, hand values for the single 5.08 mm defect.
    code_spread.main([str(PIPE), "--json"])
    result = json.loads(capsys.readouterr().out)
    assert [r["value"] for r in result["codes"]] == pytest.approx(
        [11.47434, 11.70240, 11.42955], abs=1e-5
    )
    assert result["governing_codes"] == ["DNV-RP-F101 (2010), Part B"]
    # DNV-RP-F101 (Oct 2010), Part B, pp. 24-25. Sec. 7.2 defines F1 and F2,
    # Sec. 8.2 applies their product to the single-defect failure pressure.
    # https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/RP-F101.pdf#page=24
    dnv = result["codes"][2]
    q = math.sqrt(1 + 0.31 * 254**2 / (508 * 12.7))
    capacity = 2 * 12.7 * 460 / (508 - 12.7) * (1 - 0.4) / (1 - 0.4 / q)
    assert dnv["steps"]["modelling factor"]["value"] == 0.9
    assert dnv["steps"]["design factor"]["value"] == 0.72
    assert dnv["value"] == pytest.approx(0.9 * 0.72 * capacity, rel=1e-12)
    assert dnv["verdict"] is False  # 11.429554 MPa < 11.45 MPa
    assert "lowest" in result["reason"] and "metal-loss area ratio" in result["reason"]
    assert result["spread_percent"] == pytest.approx(2.387, abs=0.001)
    assert result["verdict_changes"] is True


def test_reference_can_govern():
    # DNV (Jan 2010) Pt.5 Ch.7 Sec.2 D104 Table D1, p. 9, continuous bollard pull.
    # https://rules.dnv.com/docs/pdf/dnvpm/rulesship/2010-01/ts507.pdf#page=9
    # DNVGL (2020) Pt.5 Ch.10 Sec.11 [3.6.3] assumed for both pulls (force in kN).
    case = code_spread.read_case(TOWLINE)
    dnv_2020, dnv_2010, _ = code_spread.compare(case)["codes"]
    assert dnv_2020["value"] == pytest.approx(60 * (2.625 - 60 * 9.80665 / 1600), rel=1e-12)
    assert dnv_2010["value"] == pytest.approx(60 * (3.64 - 0.8 * 60 / 50), rel=1e-12)
    # At 100 t the assumed factor is 2.012084375. Table D1 gives 2.2 above 90 t.
    case["inputs"]["bollard_pull_t"] = 100.0
    case["code"] = "DNV Rules for Ships Pt.5 Ch.7 (2010)"
    result = code_spread.compare(case)
    assert [r["steps"]["class factor on the design load"]["value"] for r in result["codes"]] == pytest.approx(
        [2.012084375, 2.2, 2.0], rel=1e-12
    )
    assert [r["value"] for r in result["codes"]] == pytest.approx(
        [201.2084375, 220.0, 200.0], abs=1e-9
    )
    assert result["governing_codes"] == [case["code"]]
    assert "class factor" in result["reason"]


def test_unavailable_edition_is_explained_and_cannot_create_a_spread():
    # test_mooring_line_fatigue_codes.py, studless chain, 2018 factor unavailable.
    case = dict(module="mooring_line_fatigue", code="API RP 2SK (2005)",
                inputs=dict(component="studless_chain", diameter_mm=84.0, tension_range_kn=100.0,
                            cycles_per_year=1e6, service_life_years=20.0, inspected_ashore=False,
                            adjacent_damage_ratio=0.9))
    result = code_spread.compare(case)
    api, dnv, _ = result["codes"]
    # API RP 2SK (2005) 6.2.1 and 7.5 assumed, including the ORQ basis and life factor.
    # Studless m = 3 and K = 316 also appear in https://www.mdpi.com/1996-1073/18/2/264 (4.3.5).
    strength_kn = 0.0211 * 84**2 * (44 - 0.08 * 84)
    api_usage = 3 * 20e6 * (100 / strength_kn) ** 3 / 316
    # DNV-OS-E301 (2008, amended 2009) Ch.2 Sec.2 F102, F201 Table F1 and F401-402,
    # printed pp. 36 and 38. https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2009-10/Os-E301.pdf#page=35
    stress_mpa = 100_000 / (2 * math.pi * 84**2 / 4)
    gamma = 5 + 3 * (0.9 - 0.8) / 0.2
    dnv_usage = gamma * 20e6 * stress_mpa**3 / 6e10
    assert api["steps"]["curve slope"]["value"] == 3
    assert api["steps"]["curve intercept"]["value"] == 316
    assert api["steps"]["fatigue safety factor"]["value"] == 3
    assert api["value"] == pytest.approx(api_usage, rel=1e-12)
    assert dnv["steps"]["fatigue safety factor"]["value"] == pytest.approx(6.5)
    assert dnv["value"] == pytest.approx(dnv_usage, rel=1e-12)
    assert result["spread_percent"] == pytest.approx(43.29907269, abs=1e-8)
    assert result["codes"][-1]["value"] is None
    text = code_spread.markdown(result)
    assert "not evaluated | excluded" in text and "gamma_f_dnvgl_2018" in text
    assert len(text.split("```text\n")[1].split("```")[0].splitlines()) == 2
    # DNVGL-OS-E301 (2018) Table 4 curve assumed. The caller supplies the factor.
    case["inputs"]["gamma_f_dnvgl_2018"] = dnv["steps"]["fatigue safety factor"]["value"]
    tied = code_spread.compare(case)
    assert tied["governing_codes"] == [r["code"] for r in tied["codes"][1:]]
    del case["inputs"]["gamma_f_dnvgl_2018"]
    del case["inputs"]["adjacent_damage_ratio"]
    with pytest.raises(ValueError, match="fewer than two comparable"):
        code_spread.compare(case)


def test_riser_result_cannot_govern_pipeline():
    # test_code_sensitivity.py, 508 mm X65 containment study with explicit
    # shared material and load assumptions from the wall registry.
    case = dict(module="pressure_containment", code="API RP 1111",
                inputs=dict(outside_diameter_m=0.508, wall_thickness_m=0.0222,
                            corrosion_allowance_m=0.0, fabrication_tolerance=1.0 / 22.2,
                            smys_mpa=450.0, smts_mpa=531.0, youngs_modulus_mpa=207000.0,
                            poissons_ratio=0.3, fabrication_type="uoe", safety_class="medium",
                            internal_pressure_mpa=10.0, external_pressure_mpa=0.0, zone="pipeline"))
    result = code_spread.compare(case)
    # DNV-OS-F101 Sec. 5, burst term at incidental pressure, t1 = 22.200 - 1.000 mm.
    # 2005 amendment, Tables 5-1, 5-4, 5-5 and Eqs. 5.14 to 5.17
    # https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2005-10/OS-F101.pdf#page=37
    # 2013, Tables 5-2 to 5-4 and Eqs. 5.6, 5.8 and 5.9
    # https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2013-10/OS-F101.pdf#page=68
    strength = 0.96 * min(450, 531 / 1.15)
    burst = 4 * 21.2 * strength / (math.sqrt(3) * (508 - 21.2))
    dnv = 10 * 1.138 * 1.15 / burst
    # API, ASME, PD and ISO design-factor clauses assumed. Joint and temperature
    # factors are unity here. ISO uses a divisor of 1.39, distinct from 1/0.72.
    hoop_ratio = 10 * 508 / (2 * 22.2 * 450)
    api_burst = 0.90 * (450 + 531) * 22.2 / (508 - 22.2)
    expected = {
        "DNV-ST-F101 (factors of DNV-OS-F101, 2013)": dnv,
        "DNV-OS-F101 (January 2000, amended October 2005)": dnv,
        "API RP 1111": 10 / (0.90 * 0.80 * api_burst),
        "ASME B31.8": hoop_ratio / 0.72,
        "ASME B31.4": hoop_ratio / 0.72,
        "ISO 13623": hoop_ratio * 1.39,
        "PD 8010-2": hoop_ratio / 0.72,
    }
    comparable = {r["code"]: r["value"] for r in result["codes"] if r["comparable"]}
    assert comparable == pytest.approx(expected, rel=1e-12)
    assert result["spread_percent"] == pytest.approx(17.33060995, abs=1e-8)
    assert result["governing_codes"] == ["ISO 13623"]
    assert len(result["codes"]) == 10
    riser = next(r for r in result["codes"] if r["code"] == "API RP 2RD")
    # Assumed operating factor 2/3 on 0.45 * (450 + 531) * ln(508 / 463.6).
    assert riser["value"] == pytest.approx(0.37151957, abs=1e-8)
    assert riser["value"] > result["highest"]["value"]
    table, chart = code_spread.markdown(result).split("```text")
    assert "riser code" in table and "API RP 2RD" not in chart.split("```")[0]


@pytest.mark.parametrize("bad, message", [
    ("{}", "module, code and inputs"),
    ('{"module":"a","module":"b"}', "duplicate key"),
    ("null", "bollard_pull_t"),
    ("true", "bollard_pull_t"),
    ("-1", "positive"),
    ("NaN", "finite"),
    ("1e999", "finite"),
])
def test_bad_input_never_writes(tmp_path, capsys, bad, message):
    path = tmp_path / "bad.json"
    output = tmp_path / "report.md"
    raw = TOWLINE.read_text(encoding="utf-8")
    path.write_text(bad if bad.startswith("{") else raw.replace("60.0", bad), encoding="utf-8")
    with pytest.raises(SystemExit) as exc:
        code_spread.main([str(path), "-o", str(output)])
    assert exc.value.code != 0 and message in capsys.readouterr().err
    assert not output.exists()


def test_no_clobber(tmp_path):
    path = tmp_path / "case.json"
    original = TOWLINE.read_bytes()
    path.write_bytes(original)
    with pytest.raises(SystemExit):
        code_spread.main([str(path), "-o", str(path)])
    assert path.read_bytes() == original
