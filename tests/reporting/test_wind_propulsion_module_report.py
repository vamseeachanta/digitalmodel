# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the wind_propulsion module report (#7994).

Expected values are the hand calculations H1 to H6 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_wind_propulsion_module_report.py"
REPORT = ROOT / "docs/reports/modules/wind_propulsion"
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("wind_propulsion_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: U(z) = U10 (min(z, 300)/10)^(1/9).
    wz = data["wind_at_height_mps"]
    assert wz["10"] == pytest.approx(10.0, **EXACT)
    assert wz["30"] == pytest.approx(10 * 3 ** (1 / 9), **EXACT)
    assert wz["400"] == pytest.approx(10 * 30 ** (1 / 9), **EXACT)
    # H2: u = 6, v = U(30); AWS, AWA.
    t = 10 * 3 ** (1 / 9)
    aws = math.hypot(6.0, t)
    aw = data["apparent_wind"]
    assert aw["aws_mps"] == pytest.approx(aws, **EXACT)
    assert aw["awa_deg"] == pytest.approx(math.degrees(math.atan2(t, 6.0)), **EXACT)
    # H3, H4: q A (CL sin - CD cos), q A (CL cos + CD sin), CFx route.
    q, area, s, c = 0.5 * 1.225 * aws**2, 1000.0, t / aws, 6.0 / aws
    w = data["wing"]
    assert w["lift_n"] == pytest.approx(q * area * 1.5, **EXACT)
    assert w["drag_n"] == pytest.approx(q * area * 0.3, **EXACT)
    assert w["thrust_n"] == pytest.approx(q * area * (1.5 * s - 0.3 * c), **EXACT)
    assert w["side_force_n"] == pytest.approx(q * area * (1.5 * c + 0.3 * s), **EXACT)
    assert w["heel_moment_nm"] == pytest.approx(25 * q * area * (1.5 * c + 0.3 * s), **EXACT)
    assert w["cfx"] == pytest.approx(1.5 * s - 0.3 * c, **EXACT)
    assert w["thrust_from_cfx_n"] == pytest.approx(w["thrust_n"], **EXACT)
    assert w["thrust_per_m2"] == pytest.approx(q * (1.5 * s - 0.3 * c), **EXACT)
    assert data["stowed"]["operating"] is False and data["stowed"]["thrust_n"] == 0.0
    # H5: rotor at spin ratio 2: CL 5, CD 0.7, CP 0.1; AWS 10, AWA 90.
    r = data["rotor"]
    assert (r["cl"], r["cd"], r["area_m2"]) == (pytest.approx(5.0, **EXACT), pytest.approx(0.7, **EXACT), 150.0)
    assert r["thrust_n"] == pytest.approx(45937.5, **EXACT)
    assert r["side_force_n"] == pytest.approx(6431.25, **EXACT)
    assert r["drive_power_w"] == pytest.approx(9187.5, **EXACT)
    # H6: asin(M / (Delta g GM)).
    m = 25 * q * area * (1.5 * c + 0.3 * s)
    assert data["heel_deg"] == pytest.approx(math.degrees(math.asin(m / (2.0e7 * 9.80665 * 1.5))), **EXACT)
    # F1.
    assert data["f1_refused"] == ["sail_forces aws = nan", "sail_forces rho = inf",
                                  "heel_angle_deg displacement = nan", "Rig area = nan"]


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["wing"]["thrust_n"] *= 1.01
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_rendered_hand_figures_match_the_closed_forms():
    t = 10 * 3 ** (1 / 9)
    aws = math.hypot(6.0, t)
    q = 0.6125 * aws**2
    steps = (REPORT / "index.html").read_text(encoding="utf-8").split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    assert f"U(30) = {t:.6f} m/s" in steps
    assert f"U = {10 * 30 ** (1 / 9):.6f} m/s" in steps
    assert f"AWA = atan2({t:.6f}, 6) = {math.degrees(math.atan2(t, 6.0)):.6f}°" in steps
    assert f"= {q:.3f} Pa" in steps


def test_sources_match_the_reviewed_revision_except_the_f4_correction():
    # Provenance: the manifest binds the corrected bytes. Revision B reviews the
    # main commit that holds fix F1; every bound source is byte-identical there
    # except the three files of fix F4.
    import hashlib
    import subprocess

    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    revision = manifest["reviewed_source_revision"]
    assert revision == module.SPEC.reviewed_revision
    if subprocess.run(["git", "-C", str(ROOT), "cat-file", "-e", f"{revision}^{{commit}}"],
                      capture_output=True).returncode:
        pytest.skip(f"{revision} is not in this checkout")
    corrected = {"src/digitalmodel/wind_propulsion/aero.py",
                 "src/digitalmodel/wind_propulsion/performance.py",
                 "tests/naval_architecture/test_wind_propulsion_side_sign_7994.py"}
    changed = set()
    for path in module.SPEC.sources:
        shown = subprocess.run(["git", "-C", str(ROOT), "show", f"{revision}:{path}"], capture_output=True)
        if shown.returncode or hashlib.sha256(shown.stdout).hexdigest() != manifest["sources"][path]:
            changed.add(path)
    assert changed == corrected
