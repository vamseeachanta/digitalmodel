# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7986)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest
from scipy.integrate import quad

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_current_loads_module_report.py"
REPORT = ROOT / "docs/reports/modules/current_loads"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
K = 0.5 * 1025.0 * 0.65 * 1.0  # N s^2/m^3, D = 1 m, Cd = 0.65


def builder():
    spec = importlib.util.spec_from_file_location("current_loads_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-12):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-12)


def sum_speed(s):
    """Independent of the module: 1.0 m/s 1/7 power law plus 0.3 m/s wind current to 50 m."""
    return (1.0 - s / 100.0) ** (1 / 7) + 0.3 * max(1.0 - s / 50.0, 0.0)


def assert_oracle(data):
    i = data["inputs"]
    assert (i["diameter_m"], i["surface_speed_m_s"], i["water_depth_m"]) == (1.0, 1.0, 100.0)
    rows = {(r["code"], r["profile"], r["surface"]): r for r in data["spread"]}
    slab = rows[("API RP 2A-WSD", "slab", "smooth")]["load"]
    close(slab["force_N"], 33312.5)
    close(slab["moment_seabed_Nm"], 1665625.0)
    power = rows[("DNV-RP-C205", "power_1_7", "smooth")]["load"]
    close(power["force_N"], K * 700.0 / 9.0)
    close(power["moment_seabed_Nm"], K * 1e4 * 7.0 / 16.0)
    close(power["lever_above_seabed_m"], 56.25)
    wind = rows[("DNV-RP-C205", "dnv_wind_linear_d0", "smooth")]["load"]
    close(wind["force_N"], K * 50.0 / 3.0)
    close(wind["moment_seabed_Nm"], K * (100.0 * 50.0 / 3.0 - 2500.0 / 12.0))
    assert rows[("API RP 2SK", "slab", "not established")]["load"] is None
    close(data["summary"]["force_ratio"], (1.05 * 100.0) / (0.65 * 700.0 / 9.0))
    close(data["by_step"]["cd"]["force"], 1.05 / 0.65)
    close(data["by_step"]["profile"]["force"], 9.0 / 7.0)
    assert data["reynolds"]["below_range"] is True and data["reynolds_warnings"] == 1
    close(data["reynolds"]["reynolds"], 1.0 / 1.19e-6)
    # Closed form of I0: 700/9 + 0.09 x 50/3 + cross term 0.6 int_0^50 (1 - s/100)^(1/7) (1 - s/50) ds.
    cross = 100 ** (-1 / 7) / 50 * (7 / 15 * (100 ** (15 / 7) - 50 ** (15 / 7))
                                    - 50 * 7 / 8 * (100 ** (8 / 7) - 50 ** (8 / 7)))
    i0 = 700 / 9 + 0.09 * 50 / 3 + 0.6 * cross
    close(i0, quad(lambda s: sum_speed(s) ** 2, 0.0, 100.0, points=[50.0], epsabs=0, epsrel=1e-13)[0])
    i1 = quad(lambda s: s * sum_speed(s) ** 2, 0.0, 100.0, points=[50.0], epsabs=0, epsrel=1e-13)[0]
    # Finding F7: the module's Gauss-Legendre sum is about 3e-8 off near the seabed kink of h^(2/7).
    close(data["sum"]["I0"], i0, rel=1e-7)
    close(data["sum"]["I1"], i1, rel=1e-7)
    close(data["sum"]["load"]["force_N"], K * i0, rel=1e-7)
    for v, row in zip(i["sweep_speed_m_s"], data["speed_sweep"], strict=True):
        close(row["force_N"], K * v * v * 100.0)
    for h, row in zip(i["sweep_depth_m"], data["depth_sweep"], strict=True):
        close(row["force_N"], K * h * 7.0 / 9.0)
        close(row["lever_above_seabed_m"], 0.5625 * h)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["spread"][0]["load"]["force_N"] *= 1.001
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
