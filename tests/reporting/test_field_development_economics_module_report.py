# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the economics report (#7104)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_economics_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_economics"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("field_development_economics_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_oracle(data):
    one, two = data["cases"]
    assert one["life_years"] == 1 and two["life_years"] == 2
    assert one["cashflows_usd_mm"] == pytest.approx([-3, 10 - 7 - 1])
    assert two["cashflows_usd_mm"] == pytest.approx([-3, 10 - 5, 5 - 2 - 1])
    assert one["npv_usd_mm"] == pytest.approx(-3 + 2 / 1.1, abs=1e-10)
    assert two["npv_usd_mm"] == pytest.approx(-3 + 5 / 1.1 + 2 / 1.21, abs=1e-10)
    assert one["decision"] == "Below limit"
    assert two["decision"] == "At or above limit"
    assert one["irr"] == pytest.approx(-1 / 3, abs=1e-10)
    assert two["irr"] == pytest.approx(1, abs=1e-10)
    assert data["money_year"]["basis"] == 2024
    assert data["money_year"]["factor"] == 1
    assert data["money_year"]["index_adjustment"] == "NOT_EVALUATED"

    # NumPy Financial 1.0.0, npv and irr, Examples. Half the last printed digit.
    for name, expected in (("npv", 3065.22267), ("irr", 0.28095)):
        record = data["published"][name]
        assert record["reference"] == expected
        assert record["computed"] == pytest.approx(expected, abs=5e-6, rel=0)


def test_hand_and_published_values():
    assert_oracle(builder().calculate())
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


@pytest.mark.parametrize("value", [0, 1, True, None, "1", float("nan")])
def test_builder_refuses_wrong_or_missing_result(tmp_path, monkeypatch, value):
    module = builder()
    data = module.calculate()
    data["cases"][0]["npv_usd_mm"] = value
    monkeypatch.setattr(module, "calculate", lambda: data)
    with pytest.raises(ValueError):
        module.build(tmp_path)
    assert not (tmp_path / "index.html").exists()


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_report_limits_fiscal_capital_to_revenue_years():
    # test_full_capital_on_every_path records [8] and [5, 3] million USD.
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "cash flows and USD schedule include all capital through shutdown" in page
    assert "fiscal calculator skips years without revenue" in page
    assert "excludes the initial 3 million USD" in page
    assert "8 million USD in the one-year case and 5 then 3 million USD" in page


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
    assert "Below limit" in text and "NOT_EVALUATED" in text
    assert "NumPy Financial 1.0.0" in text
    for name in builder().public_names():
        assert f"<code>{name}</code>" in text
    for key, filename in (("calculation", "results.json"), ("changes", "changes.json")):
        embedded = text.split(f'id="{key}" type="application/json">')[1].split("</script>")[0]
        assert json.loads(embedded) == json.loads((REPORT / filename).read_text(encoding="utf-8"))
