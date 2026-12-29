# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the topsides cost report (#7104)."""

from decimal import ROUND_HALF_EVEN, Decimal
import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_cost_estimation_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_cost_estimation"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
CENT = Decimal("0.01")


def builder():
    spec = importlib.util.spec_from_file_location("field_development_cost_estimation_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_oracle(data):
    # Invented inputs written out independently of the builder.
    assert Decimal(data["base"]["total_usd"]) == Decimal("10") * Decimal("20") * Decimal("1.5")
    assert data["base"]["total_usd"] == "300.00"
    assert data["base"]["price_base_year"] == 2024
    assert data["base"]["citations"] == ["complexity_factor", "usd_per_tonne"]
    assert data["exact_decimal"]["total_usd"] == "0.06"
    assert data["exact_decimal"]["float_product"] != "0.06"
    assert data["half_even"] == {
        "0.125": str(Decimal("0.125").quantize(CENT, rounding=ROUND_HALF_EVEN)),  # 0.12
        "0.135": str(Decimal("0.135").quantize(CENT, rounding=ROUND_HALF_EVEN)),  # 0.14
    }
    assert data["half_even"] == {"0.125": "0.12", "0.135": "0.14"}
    r = data["refusals"]
    assert r["missing_citation"].startswith("CitationResolutionError")
    assert "units" in r["rate_units_usd_per_t"]
    assert "price_base_year" in r["future_base_year"]
    assert "weight_tonnes" in r["boolean_weight"]
    assert "total_usd" in r["rounds_to_zero"]


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["half_even"]["0.125"] = "0.13"  # the half-up answer
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


@pytest.mark.parametrize("cli", [False, True])
def test_empty_output_preserves_existing_files(tmp_path, monkeypatch, cli):
    monkeypatch.chdir(tmp_path)
    original = {name: f"existing {name}".encode() for name in ARTIFACTS}
    for name, content in original.items():
        Path(name).write_bytes(content)
    module = builder()
    if cli:
        monkeypatch.setattr("sys.argv", [str(SCRIPT), "--output-dir", ""])
        with pytest.raises(SystemExit) as error:
            module.main()
        assert error.value.code == 2
    else:
        with pytest.raises(ValueError, match="output"):
            module.build("")
    assert {name: Path(name).read_bytes() for name in ARTIFACTS} == original
