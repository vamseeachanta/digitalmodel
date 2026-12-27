# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#3320)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_vertical_riser_module_report.py"
REPORT = ROOT / "docs/reports/modules/vertical_riser"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
# NIST SP 811, Appendix B.8: 1 in = 0.0254 m (exact); 1 lbf = 4.448222 N.
IN = 0.0254
LBF_KN = 4.448222e-3
LB_CODED = 0.4536  # the module's pound-to-kilogram factor (finding F6)


def builder():
    spec = importlib.util.spec_from_file_location("vertical_riser_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand():
    """Closed form for the synthetic joints, written out with numbers."""
    rho_w, rho_s, e_psi = 1025.0, 0.2817929, 30e6  # base-configuration values
    od, idm = 21 * IN, 19.25 * IN
    a_in2 = math.pi / 4 * (21**2 - 19.25**2)
    i_in4 = math.pi / 64 * (21**4 - 19.25**4)
    aux_bore = 3.5 * IN
    aux_area = 2 * math.pi / 4 * aux_bore**2
    dry = a_in2 * rho_s * LB_CODED / IN
    length = 75 * 0.3048
    m_dry, m_wet = 30 * LB_CODED * 1000 / length, 5 * LB_CODED * 1000 / length
    return {
        "aux": aux_area,
        "bare": {
            "MassPerUnitLength": dry,
            "wet_weight_per_unit_length": dry - rho_w * math.pi / 4 * (od**2 - idm**2),
            "ID": idm, "buoyancy_diameter": od, "drag_diameter": od,
            "internal_fluid_ID": math.sqrt(idm**2 + 2 * aux_bore**2),
            "EA": e_psi * a_in2 * LBF_KN, "EI": e_psi * i_in4 * LBF_KN * IN**2,
        },
        "buoy": {
            "MassPerUnitLength": m_dry, "wet_weight_per_unit_length": m_wet,
            "buoyancy_diameter": math.sqrt((m_dry - m_wet) * 4 / math.pi / rho_w + idm**2),
            "drag_diameter": 54 * IN,
        },
    }


def assert_oracle(data):
    expected = hand()
    assert data["bare_assembly_kg_m"] == pytest.approx(
        {"dry": 341.6343, "wet": 296.7408}, abs=0.0001
    )
    assert data["auxiliary_bore_area_m2"] == pytest.approx(expected["aux"], rel=1e-12)
    bare, buoy = data["joints"][0], data["joints"][1]
    assert (bare["Name"], buoy["Name"]) == ("Bare joint", "Buoyancy joint")
    for got, want in ((bare, expected["bare"]), (buoy, expected["buoy"])):
        for key, value in want.items():
            rel = 1e-6 if key in ("EA", "EI") else 1e-12  # NIST lbf has 7 figures
            assert got[key] == pytest.approx(value, rel=rel), key


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["joints"][0]["internal_fluid_ID"] *= 1.01
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_coded_pound_factor_is_within_finding_f6_bound():
    assert LB_CODED / 0.45359237 - 1 == pytest.approx(1.68e-5, abs=1e-7)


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
