# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""The issue 2020 report: published example and the two hulls of the issue."""

import hashlib
import importlib.util
from pathlib import Path

import pytest


SCRIPT = (
    Path(__file__).resolve().parents[2]
    / "scripts/validation/reproduce_holtrop_discrepancy.py"
)


def load_script():
    spec = importlib.util.spec_from_file_location("holtrop_reproduction", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.mark.parametrize(
    "froude, hull, expected_ct",
    [
        (None, "series60_cb060", 0.002637459881),
        (None, "tanker_cb080", 0.002653758365),
        (0.20, "series60_cb060", 0.002507386210),
        (0.20, "tanker_cb080", 0.003128843239),
    ],
)
def test_issue_hull_ct_matches_independent_transcription(froude, hull, expected_ct):
    """CT from a separate transcription of H82 pp. 166-168, rounded to 12 places.

    These are arithmetic expectations of the 1982 equations, not measured
    values: the issue hulls have no published resistance.
    """
    module = load_script()
    speed = 7.72 if froude is None else None
    rows = module.compare_hulls(speed=speed, froude=froude)["rows"]
    row = next(row for row in rows if row["id"] == hull)
    assert row["ct"] == pytest.approx(expected_ct, rel=0, abs=5e-13)
    assert row["ct"] == pytest.approx(row["viscous_ct"] + row["wave_ct"] + row["ca"])


def test_near_equal_totals_at_one_speed_are_a_coincidence():
    """At 7.72 m/s the component differences cancel; at equal Fn they do not.

    CT x 1000, tanker minus Series 60: viscous +0.185, wave -0.043,
    correlation -0.125, sum +0.016 (0.6 %). At Fn = 0.25 CT differs by 91 %.
    """
    module = load_script()
    fine, full = module.compare_hulls(speed=7.72)["rows"]
    delta = {k: 1000 * (full[k] - fine[k]) for k in ("viscous_ct", "wave_ct", "ca", "ct")}
    assert delta == pytest.approx(
        {"viscous_ct": 0.1847, "wave_ct": -0.0430, "ca": -0.1254, "ct": 0.0163},
        abs=1e-4,
    )
    equal_fn = module.compare_hulls(froude=0.25)
    assert equal_fn["tanker_relative_to_series60_pct"] == pytest.approx(91.3, abs=0.05)


def test_common_froude_comparison_uses_length_specific_speed():
    for pair in load_script().build_report()["common_froude"]:
        left, right = pair["rows"]
        assert left["froude_number"] == pytest.approx(pair["froude_number"])
        assert right["froude_number"] == pytest.approx(pair["froude_number"])
        assert right["speed_ms"] > left["speed_ms"]


def test_report_holds_the_published_comparison():
    report = load_script().build_report()
    rows = report["published_example"]["holtrop_mennen_1982_example"]
    total = next(row for row in rows if row["quantity"] == "rtotal_kn")
    assert total["paper"] == 1793.26
    assert abs(total["difference_pct"]) < 0.1
    assert "Holtrop-regression" in report["ct_normalization"]


def test_source_digests_use_portable_keys_and_normalized_text(tmp_path, monkeypatch):
    module = load_script()
    paths = [
        module.FIXTURE,
        Path(module.hm.__file__),
        Path(module.hc.__file__),
        Path(module.hd.__file__),
        Path(module.__file__),
    ]
    expected = {}
    for path in paths:
        relative = path.relative_to(module.ROOT)
        normalized = path.read_text(encoding="utf-8").encode("utf-8")
        target = tmp_path / relative
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(normalized)
        expected[relative.as_posix()] = hashlib.sha256(normalized).hexdigest()
    monkeypatch.setattr(module, "FIXTURE", tmp_path / paths[0].relative_to(module.ROOT))
    for source, path in zip((module.hm, module.hc, module.hd, module), paths[1:]):
        monkeypatch.setattr(
            source, "__file__", str(tmp_path / path.relative_to(module.ROOT))
        )
    monkeypatch.setattr(module, "ROOT", tmp_path)
    lf_report = module.build_report()
    for path in paths:
        target = tmp_path / path.relative_to(SCRIPT.parents[2])
        target.write_bytes(target.read_bytes().replace(b"\n", b"\r\n"))
    crlf_report = module.build_report()
    assert lf_report["source_sha256"] == crlf_report["source_sha256"] == expected
    assert all("\\" not in key for key in crlf_report["source_sha256"])
    assert (
        crlf_report["source_sha256_basis"]
        == "UTF-8 text with newlines normalized to LF"
    )
