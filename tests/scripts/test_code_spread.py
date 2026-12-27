"""CLI regression cases from the hand calculations in tests/code_sensitivity."""

import json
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
    assert "lowest" in result["reason"] and "metal-loss area ratio" in result["reason"]
    assert result["spread_percent"] == pytest.approx(2.387, abs=0.001)
    assert result["verdict_changes"] is True


def test_reference_can_govern():
    # test_towline_codes.py at 100 t: DNV 2010 factor 2.2 (220 t, above 90 t) governs.
    # DNV 2020 factor is 2.625 - 100 * 9.80665 / 1600 = 2.012084375 (201.2084375 t),
    # not 2; ABS factor is 2 (200 t). The two are close but not tied.
    case = code_spread.read_case(TOWLINE)
    case["inputs"]["bollard_pull_t"] = 100.0
    case["code"] = "DNV Rules for Ships Pt.5 Ch.7 (2010)"
    result = code_spread.compare(case)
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
    assert result["codes"][-1]["value"] is None
    text = code_spread.markdown(result)
    assert "not evaluated | excluded" in text and "gamma_f_dnvgl_2018" in text
    assert len(text.split("```text\n")[1].split("```")[0].splitlines()) == 2
    case["inputs"]["gamma_f_dnvgl_2018"] = result["codes"][1]["steps"]["fatigue safety factor"]["value"]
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
    assert result["governing_codes"] == ["ISO 13623"]
    assert len(result["codes"]) == 10
    riser = next(r for r in result["codes"] if r["code"] == "API RP 2RD")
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
