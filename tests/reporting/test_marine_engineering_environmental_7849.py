# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Revision L checks of the marine_engineering module report (#7849): environmental loading.

H7 and H8 are worked here from the synthetic linear laws of the public
moored-vessel benchmark, never from builder output. These checks live in this
file because the manifest binds the report test byte for byte and the reviewed
revision on main (fcba79c8) must keep holding those bytes (#9643). The
manifest does not bind this file.
"""
import json
import math
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/marine_engineering"


def builder():
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        "marine_engineering_report_env", ROOT / "scripts/reports/build_marine_engineering_module_report.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_environmental_hand_values(env):
    """H7/H8 from the public moored-vessel benchmark's synthetic linear laws.

    Oh, Ham & Ku (2020), Eqs. (5)–(8), as cited by cases.yaml. LOA = LBP
    is assumed here. Eq. (7) refers surge to length times draft.
    """
    assert env["refusals"] == dict.fromkeys(
        ("wind_speed", "current_speed", "draft", "heading", "displacement"), "ValueError")
    for label, wind, hw, speed, hc in (("H7", 30, 45, 1, 90), ("H8", 0, 0, 1.5, 45)):
        row = env[label]
        assert row["displacement_t"] == 150000
        assert row["geometry"] == {
            "loa": 320, "beam": 58, "draft": 20, "frontal_area_wind": 1000,
            "lateral_area_wind": 5000, "frontal_area_current": 6400, "lateral_area_current": 6400,
        }
        assert row["conditions"] == {
            "wind_speed": wind, "wind_direction": hw, "current_speed": speed,
            "current_direction": hc, "air_density": 1.225, "water_density": 1025,
        }
        for key, h in (("coefficients", hw), ("current_coefficients", hc)):
            assert row[key] == pytest.approx({
                "heading": h, "table_heading": h, "displacement": 150000, "CXw": 1 - h / 90, "CXc": 1 - h / 90,
                "CYw": h / 180, "CMw": 0.1 - h / 900, "CYc": h / 180 * 1.15, "CMc": 0.05,
            }, rel=1e-12)
        qw = 1.225 * wind**2 / 2
        qc_area = 1025 * speed**2 / 2 * 320 * 20
        wind_load = (qw * 1000 * (1 - hw / 90), qw * 5000 * hw / 180,
                     qw * 5000 * 320 * (0.1 - hw / 900))
        current_load = (qc_area * (1 - hc / 90), qc_area * hc / 180 * 1.15, qc_area * 320 * 0.05)
        for key, w, c in zip(("fx", "fy", "mz"), wind_load, current_load):
            assert row[f"wind_{key}"] == pytest.approx(w, rel=1e-9)
            assert row[f"current_{key}"] == pytest.approx(c, rel=1e-9)
            assert row[f"total_{key}"] == pytest.approx(w + c, rel=1e-9)

    # Public reference values in benchmarks/moored_vessel_loads/cases.yaml.
    assert env["H7"]["case"] == "ocimf-total-wind-45-current-90"
    assert env["H7"]["total_fy"] == pytest.approx(2_575_062.5, rel=1e-9)
    assert env["H7"]["total_mz"] == pytest.approx(96_580_000, rel=1e-9)
    assert env["H8"]["case"] == "ocimf-current-45deg-1p5ms-default-areas"
    assert env["H8"]["current_fx"] == pytest.approx(3_690_000, rel=1e-9)
    assert env["H8"]["current_fy"] == pytest.approx(2_121_750, rel=1e-9)


def test_calculated_environmental_loads_match_hand_values():
    assert_environmental_hand_values(builder().environmental_loading())


def test_delivered_environmental_loads_match_hand_values_exactly():
    """results.json keeps the closed-form H7/H8 block as computed (not rounded to 10 digits)."""
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_environmental_hand_values(data["environmental_loading"])
    module = builder()
    assert data["environmental_loading"] == module.kit.canonical(module.environmental_loading())


@pytest.fixture(scope="module")
def environmental_example():
    import yaml

    from digitalmodel.marine_ops.marine_engineering.environmental_loading import OCIMFDatabase

    module = builder()
    path = ROOT / module.BENCH
    cases = yaml.safe_load((path / "cases.yaml").read_text(encoding="utf-8"))["cases"]
    inputs = next(row["inputs"] for row in cases if row["id"] == module.CASES["H7"])
    return module, OCIMFDatabase(path / module.TABLE), inputs


@pytest.mark.parametrize("field,bad", [
    ("displacement", 99999), ("displacement", 200001), ("displacement", True),
    ("wind_direction", -1), ("wind_direction", "45"), ("current_direction", 181),
    ("current_direction", math.nan), ("current_direction", None), ("wind_speed", -1),
    ("current_speed", math.inf), ("frontal_area_wind", None), ("lateral_area_wind", False),
    ("air_density", 0), ("water_density", "1025"), ("draft", -1), ("beam", None),
    ("wind_direction", np.timedelta64(45, "s")), ("displacement", np.bool_(True)),
    ("current_speed", 1 + 0j),
])
def test_environmental_example_refuses_invalid_input(environmental_example, field, bad):
    module, db, inputs = environmental_example
    with pytest.raises(ValueError, match=field):
        module.environmental_case(db, {**inputs, field: bad})


def test_environmental_example_accepts_numpy_integers(environmental_example):
    module, db, inputs = environmental_example
    plain = module.environmental_case(db, inputs)
    typed = module.environmental_case(db, {**inputs, "wind_direction": np.int32(45),
                                           "displacement": np.int64(150000)})
    assert typed["total_fy"] == plain["total_fy"]


def test_interpolation_failure_cannot_be_reported_as_zero(environmental_example, monkeypatch):
    module, db, inputs = environmental_example

    def failed_lookup(point):
        raise ValueError("invalid coefficient")

    monkeypatch.setitem(db.interpolators, "CYc", failed_lookup)
    with pytest.raises(UserWarning, match="Interpolation failed for CYc"):
        module.environmental_case(db, inputs)


def test_report_stops_on_benchmark_disagreement(monkeypatch):
    module = builder()
    original = module.environmental_case

    def wrong(db, inputs):
        result = original(db, inputs)
        result["total_fy"] = 0.0
        return result

    monkeypatch.setattr(module, "environmental_case", wrong)
    with pytest.raises(ValueError, match="disagrees with benchmark for total_fy"):
        module.environmental_loading()


def test_wrong_current_lookup_fails_hand_check():
    env = builder().environmental_loading()
    env["H7"]["current_coefficients"] = env["H7"]["coefficients"]
    with pytest.raises(AssertionError):
        assert_environmental_hand_values(env)


@pytest.mark.parametrize("bad", [math.nan, None, "2575062.5", True, np.timedelta64(1, "s"), 1j])
def test_sections_refuse_invalid_environmental_values(bad):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data["environmental_loading"]["H7"]["total_fy"] = bad
    with pytest.raises((ValueError, TypeError), match="total_fy"):
        builder().sections(data)


def test_sections_require_environmental_block():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    del data["environmental_loading"]
    with pytest.raises(KeyError, match="environmental_loading"):
        builder().sections(data)


def test_rendered_environmental_steps_match_hand_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for text in ("2,575,062.5 N", "96,580,000 N·m", "3,690,000 N", "2,121,750 N"):
        assert text in page, text


def test_environmental_report_limits_and_sources():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "OCIMFDatabase.get_coefficients" in page
    assert "EnvironmentalForces.calculate_total_forces" in page
    assert "F7 (open)" in page
    assert "OCIMF compliance are NOT_EVALUATED" in page
    assert "Design limits and margins are NOT_EVALUATED" in page
    assert "H7 total sway</td><td>2575062.500</td><td>N</td><td>[E, B, H7]" in page
    assert "H8 current surge</td><td>3690000.000</td><td>N</td><td>[E, B, H8]" in page
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for path in ("src/digitalmodel/marine_ops/marine_engineering/environmental_loading/ocimf.py",
                 "benchmarks/moored_vessel_loads/cases.yaml", "benchmarks/moored_vessel_loads/ocimf_linear_table.csv"):
        assert path in manifest["sources"]
    assert "tests/reporting/test_marine_engineering_environmental_7849.py" not in manifest["sources"]


def test_environmental_texts_name_revision_l_and_port_sign_fix():
    """Revision L texts: K is main's #9649 change, and #6079 (#5974) reverses port signs."""
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    changelog = (ROOT / "changelog.d/7849-environmental-loading-report.md").read_text(encoding="utf-8")
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert [row["revision"] for row in changes][-2:] == ["K", "L"]
    assert changes[-1]["change"].startswith("Adds environmental_loading")
    assert "in revision L, the <code>environmental_loading</code>" in page
    assert "revision K checks wind" not in changelog and "revision L checks wind" in changelog
    for text in (page, changelog):
        assert "without reversing" not in text
        assert "port-side signs" not in text
    assert "reverse sway and yaw (#6079, #5974)" in page


def test_bound_report_test_keeps_reviewed_revision_bytes():
    """The manifest digest of the bound report test must equal main's reviewed bytes (#9643)."""
    import hashlib
    import subprocess

    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    test_path = module.SPEC.report_test
    try:
        reviewed = subprocess.run(["git", "show", f"{module.SPEC.reviewed_revision}:{test_path}"],
                                  cwd=ROOT, capture_output=True, check=True).stdout
    except (OSError, subprocess.CalledProcessError):
        pytest.skip("reviewed revision is not in this clone")
    assert (ROOT / test_path).read_bytes() == reviewed
    digest = manifest["sources"][test_path]
    digest = digest if isinstance(digest, str) else json.dumps(digest)
    assert hashlib.sha256(reviewed).hexdigest() in digest
