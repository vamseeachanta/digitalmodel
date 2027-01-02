# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-sum oracle and delivery-integrity checks for the riser BOM report (#7996).

Method: OpenStax, Prealgebra 2e (2020), section 5.6 (unit rate times quantity).
Rates are the invented public fixture 2, 3, 5, 7, 11 TEST per unit.
"""

from decimal import Decimal
from fractions import Fraction
import hashlib
import importlib.util
import json
from pathlib import Path
import sys

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_riser_bom_module_report.py"
REPORT = ROOT / "docs/reports/modules/riser_bom"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
RATES = (2, 3, 5, 7, 11)


def builder():
    spec = importlib.util.spec_from_file_location("riser_bom_module_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def joints(length, joint):
    """Least whole number of joints covering the length, by integer arithmetic."""
    ratio = Fraction(length) / Fraction(joint)
    whole = ratio.numerator // ratio.denominator
    return whole if whole == ratio else whole + 1


def hand(length, joint, coated, modules, ancillaries, days):
    quantities = [Decimal(joints(length, joint)), Decimal(coated), Decimal(modules),
                  Decimal(ancillaries), Decimal(days)]
    subtotals = [q * r for q, r in zip(quantities, RATES)]
    return quantities, subtotals, sum(subtotals)


ORDER = ("riser_joints", "coating", "buoyancy_modules", "ancillaries", "installation_spread")
UNIT = ("joint", "m", "module", "item", "day")
SWEEP = ("10", "10.001", "20", "25", "30", "30.5")
SWEEP_JOINTS = (1, 2, 2, 3, 3, 4)


def assert_case(result, expected):
    quantities, subtotals, total = expected
    rows = zip(result["breakdown"], ORDER, UNIT, RATES, quantities, subtotals, strict=True)
    for row, component, unit, rate, q, s in rows:
        assert row["component"] == component
        assert row["unit"] == unit, component
        assert Decimal(row["unit_rate"]) == rate, component
        assert Decimal(row["quantity"]) == q, component
        assert Decimal(row["subtotal"]) == s, component
    assert Decimal(result["total"]) == total


def assert_oracle(data):
    assert [data["rates"][c]["value"] for c in ORDER] == ["2", "3", "5", "7", "11"]
    assert_case(data["worked"], hand("25", "10", "25", 4, 2, "1.5"))
    assert Decimal(data["worked"]["total"]) == Decimal("131.5")
    assert tuple(row["riser_length_m"] for row in data["length_sweep"]) == SWEEP
    for row, length, count in zip(data["length_sweep"], SWEEP, SWEEP_JOINTS, strict=True):
        assert Decimal(row["breakdown"][0]["quantity"]) == count
        assert_case(row, hand(length, "10", length, 4, 2, "1.5"))
    assert Decimal(data["adapter"]["installed_length_m"]) == Decimal("1335")
    assert_case(data["adapter"], hand("1335", "12", "1335", 40, 6, "3.5"))
    assert Decimal(data["adapter"]["total"]) == Decimal("4509.5")


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["length_sweep"][1]["breakdown"][0]["quantity"] = "1"
    with pytest.raises(AssertionError):
        assert_oracle(data)


def _skip_sweep_length(data, length="10.001"):
    data["length_sweep"] = [r for r in data["length_sweep"] if r["riser_length_m"] != length]


def _reorder_sweep(data):
    data["length_sweep"][0], data["length_sweep"][1] = (
        data["length_sweep"][1], data["length_sweep"][0])


def _wrong_worked_joint_rate(data):
    data["worked"]["breakdown"][0]["unit_rate"] = "999"


def _wrong_adapter_unit(data):
    data["adapter"]["breakdown"][1]["unit"] = "ft"


def _wrong_component(data):
    data["length_sweep"][2]["breakdown"][3]["component"] = "coating"


def _extra_sweep_length(data):
    data["length_sweep"].append(dict(data["length_sweep"][-1]))


@pytest.mark.parametrize(
    "mutate",
    [_skip_sweep_length, lambda d: _skip_sweep_length(d, "10"), lambda d: _skip_sweep_length(d, "30.5"),
     _reorder_sweep, _extra_sweep_length, _wrong_worked_joint_rate, _wrong_adapter_unit,
     _wrong_component, lambda d: d.update(length_sweep=[])],
    ids=["skip-10.001", "skip-10", "skip-30.5", "reorder", "extra", "worked-rate-999",
         "adapter-unit", "component", "empty-sweep"],
)
def test_review_mutations_fail_oracle(mutate):
    """After-merge read of #8018, point 2: each mutation passed the old oracle."""
    data = builder().calculate()
    mutate(data)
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


@pytest.mark.parametrize("destination", ["", "   "])
@pytest.mark.parametrize("cli", [False, True])
def test_blank_destination_preserves_working_directory(tmp_path, monkeypatch, destination, cli):
    monkeypatch.chdir(tmp_path)
    original = b"unrelated contents"
    Path("README.md").write_bytes(original)
    module = builder()
    monkeypatch.setattr(sys, "argv", [str(SCRIPT), "--output-dir", destination])
    with pytest.raises(ValueError, match="output_dir"):
        if cli:
            module.main()
        else:
            module.build(destination)
    assert list(tmp_path.iterdir()) == [tmp_path / "README.md"]
    assert Path("README.md").read_bytes() == original


@pytest.mark.parametrize("name", ARTIFACTS)
@pytest.mark.parametrize("symbolic", [True, False])
def test_linked_target_stops_all_writes(tmp_path, name, symbolic):
    outside = tmp_path / "outside"
    outside.write_bytes(b"unrelated contents")
    output = tmp_path / "report"
    output.mkdir()
    target = output / name
    if symbolic:
        target.symlink_to(outside)
    else:
        target.hardlink_to(outside)
    with pytest.raises(ValueError, match="link"):
        builder().build(output)
    assert outside.read_bytes() == b"unrelated contents"
    assert list(output.iterdir()) == [target]
