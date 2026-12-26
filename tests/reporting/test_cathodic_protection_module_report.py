# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7101)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_cathodic_protection_module_report.py"
REPORT = ROOT / "docs/reports/modules/cathodic_protection"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("cathodic_protection_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected):
    assert actual == pytest.approx(expected, rel=1e-12, abs=1e-15)


def long_form(rho, L, r):
    return rho / (2 * math.pi * L) * (math.log(4 * L / r) - 1)


def short_form(rho, L, r):
    q = r / (2 * L)
    s = math.sqrt(1 + q * q)
    return rho / (2 * math.pi * L) * (math.log(2 * L / r * (1 + s)) + q - s)


# Synthetic anode design, written out by hand (section 5 of the report).
RADIUS = math.sqrt(200.0 / (math.pi * 2.0 * 2700.0))
R_FREE = long_form(0.30, 2.0, RADIUS)
HAND = {
    "breakdown_mean": 0.05 + 0.02 * 20 / 2,
    "breakdown_final": 0.05 + 0.02 * 20,
    "demand_mean_A": 2000 * 0.070 * 0.25,
    "demand_final_A": 2000 * 0.090 * 0.45,
    "net_mass_kg": 35 * 20 * 8760 / (0.90 * 2000),
    "consumed_mass_kg": 35 * 20 * 8760 / 2000,
    "equivalent_radius_m": RADIUS,
    "resistance_free_ohm": R_FREE,
    "resistance_close_ohm": 1.3 * R_FREE,
    "anode_output_A": 0.25 / R_FREE,
    "long_flush_ohm": 0.30 / (2 * (1.0 + 0.2) / 2),
    "bracelet_ohm": 0.315 * 0.30 / math.sqrt(0.5),
    "pipe_steel_area_m2": math.pi * 0.025 * (0.5 - 0.025),
    "pipe_line_resistance_ohm_m": 2.0e-7 / (math.pi * 0.025 * 0.475),
    "pipe_metallic_drop_V": 2.0e-7 / (math.pi * 0.025 * 0.475) * 0.0034 * 100**2,
}
COUNTS = {"count_by_mass": 18, "count_by_mass_even": 18,
          "count_by_final_current": 26, "count_check_anodes": 3}


def assert_oracle(data):
    i, w = data["inputs"], data["worked"]
    assert (i["area_m2"], i["life_years"], i["capacity_Ah_kg"], i["utilisation"]) == (
        2000.0, 20.0, 2000.0, 0.90)
    assert (i["resistivity_ohm_m"], i["driving_voltage_V"], i["alloy_density_kg_m3"]) == (
        0.30, 0.25, 2700.0)
    for key, value in HAND.items():
        close(w[key], value)
    for key, value in COUNTS.items():
        assert w[key] == value, key
    # Hand-rounded values quoted in the report text.
    assert w["net_mass_kg"] == pytest.approx(3406.667, abs=5e-4)
    assert w["resistance_free_ohm"] == pytest.approx(0.078775, abs=5e-7)
    assert w["anode_output_A"] == pytest.approx(3.1736, abs=5e-5)
    for row in data["resistivity_sweep"]:
        rho = row["resistivity_ohm_m"]
        close(row["resistance_ohm"], long_form(rho, 2.0, RADIUS))
        close(row["output_A"], 0.25 / long_form(rho, 2.0, RADIUS))
        assert row["count"] == math.ceil(81.0 / (0.25 / long_form(rho, 2.0, RADIUS)) - 1e-9)
    for row in data["shape_sweep"]:
        L = row["length_over_radius"] * 0.10
        form = long_form if row["length_over_radius"] >= 4 else short_form
        assert row["form"] == ("long" if form is long_form else "short")
        close(row["selected_ohm"], form(0.30, L, 0.10))
    close(data["boundary_check"]["long_ohm"], long_form(0.30, 0.4, 0.10))
    close(data["boundary_check"]["short_form_ohm"], short_form(0.30, 0.4, 0.10))
    bc = data["breakdown_check"]
    close(bc["kernel_mean"], 0.85)
    # Capped model bare at (1 - 0.1) / 0.05 = 18 yr; average (1.8 + 8.1 + 12) / 30.
    close(bc["time_average_capped"], (0.1 * 18 + 0.05 * 18**2 / 2 + 12) / 30)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["worked"]["resistance_free_ohm"] *= 1.001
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


def test_finding_labels_agree_with_summary():
    # Section 1 and the README call F3 answered and F2, F4, F5, F6 open;
    # the section 8 labels must say the same (second read of #7756, point 1).
    import re

    text = (REPORT / "index.html").read_text(encoding="utf-8")
    labels = dict(re.findall(r"<b>(F[1-6]), (open|fixed|answered)\.</b>", text))
    assert labels == {"F1": "fixed", "F2": "open", "F3": "answered",
                      "F4": "open", "F5": "open", "F6": "open"}
    assert "F3 is answered from DNV-RP-B401 (2010) 6.4.5; F2, F4, F5 and F6 are open" in text
    readme = " ".join((REPORT / "README.md").read_text(encoding="utf-8").split())
    assert "one finding answered from DNV-RP-B401 (2010) 6.4.5 and four open findings" in readme


def test_api_rp_1632_statement_matches_code(monkeypatch):
    # Section 2 says api_rp_1632 computes its own demand, resistance and output
    # dE / (2 R), half the kernel's dE / R, and takes only the count from the
    # kernel (second read of #7756, point 2).
    from digitalmodel.cathodic_protection import _kernels as kernel
    from digitalmodel.cathodic_protection import api_rp_1632 as api

    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "<code>api_rp_1632</code> is the exception" in text
    r = api.anode_resistance_vertical_rod(10.0, 1.5, 0.05)
    close(r, 10.0 / (2 * math.pi * 1.5) * (math.log(240.0) - 1))  # 4.754106 ohm
    own = api.current_per_anode("zinc", 10.0, 1.5, 0.05)
    close(own, 0.25 / (2 * r))  # 0.026293 A
    close(kernel.anode_current_output(0.25, r), 2 * own)  # 0.052586 A

    calls = []

    def spy(name, fn):
        def wrapped(*args, **kwargs):
            calls.append(name)
            return fn(*args, **kwargs)
        return wrapped

    for name in kernel.__all__:
        fn = getattr(kernel, name)
        if callable(fn):
            monkeypatch.setattr(kernel, name, spy(name, fn))
    api.number_of_anodes(10, 21.5, "zinc", 10, 1.5, 0.05)
    assert calls == ["anodes_for_current"]
