# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the NDE report (#7997).

Travel-time basis: OpenStax, College Physics 2e (2022), section 2.3, equation 2.5
(constant speed: elapsed time = distance / speed). Inputs are synthetic fixtures.
"""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_nde_module_report.py"
REPORT = ROOT / "docs/reports/modules/nde"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("nde_module_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_oracle(data):
    i = data["inputs"]
    assert (i["distance_m"], i["speed_m_s"], i["emission_s"]) == (6.0, 2.0, 1.0)
    # 1 s + 6 m / (2 m/s) = 4 s; the sample at 4.0 s is the unique |p| = 1.
    assert data["worked"]["arrival_s"] == 4.0
    assert data["worked"]["peak_time_s"] == 4.0
    # 0.5 s + 6.06 m / (2 m/s) = 3.53 s.
    assert data["sweep_arrival_s"] == pytest.approx(3.53, rel=1e-15)
    expected = {0.5: 3.5, 0.25: 3.5, 0.1: 3.5, 0.05: 3.55, 0.01: 3.53}
    rows = data["sampling_sweep"]
    assert [r["dt_s"] for r in rows] == list(expected)
    for row in rows:
        dt = row["dt_s"]
        # Independent nearest-sample search on the same grid.
        grid = [k * dt for k in range(round(6.0 / dt) + 1)]
        nearest = min(grid, key=lambda t: abs(t - 3.53))
        assert row["samples"] == len(grid)
        assert row["peak_time_s"] == nearest
        assert row["peak_time_s"] == pytest.approx(expected[dt], abs=1e-12)
        assert abs(row["error_s"]) <= dt / 2 + 1e-12
    kwargs = data["loader_kwargs"]
    assert kwargs["basic"]["well_dataset_name"] == "acoustic_scattering_discontinuous"
    assert kwargs["maze"]["well_dataset_name"] == "acoustic_scattering_maze"
    assert kwargs["inclusions"]["well_dataset_name"] == "acoustic_scattering_inclusions"
    assert {k["well_split_name"] for k in kwargs.values()} == {"train"}


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["sampling_sweep"][3]["peak_time_s"] = 3.5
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


def test_half_interval_bound_is_specific_to_gaussian_fixture():
    from digitalmodel.nde.pulse_timing import pulse_peak_time

    # A symmetric pulse with side lobes has |p(6)| > |p(4)| despite a 4.6 us peak.
    times = range(0, 11, 2)
    u2 = [(t - 4.6) ** 2 for t in times]
    peak = pulse_peak_time([t * 1e-6 for t in times], [(1 - 2 * x) * math.exp(-x) for x in u2])
    assert peak == pytest.approx(6e-6)
    assert peak - 4.6e-6 > 1e-6
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "For the Gaussian fixture" in page
    assert "For a pulse with one symmetric maximum" not in page


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text
