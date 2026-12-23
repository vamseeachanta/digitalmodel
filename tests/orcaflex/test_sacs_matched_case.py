"""SACS2OrcaFlex matched case (#6070): tripod sacinp vs converted OrcaFlex data.

The data checks of the committed files always run. The converter re-run
skips unless SACS2ORCAFLEX_SCRIPT names a local copy of SACS2OrcaFlex.py
(github.com/Maurina98/SACS2OrcaFlex, commit 2978783b). The PyNite frame
analysis skips without PyNiteFEA.
"""

import json
import math
import os
import shutil
import subprocess
import sys
from pathlib import Path

import pytest
import yaml

from digitalmodel.orcaflex.sacs_input import SacsInputError, parse_sacinp
from digitalmodel.orcaflex.sacs_matched_case import (
    all_passed,
    check_converted_model,
    converted_line_mass_t,
    load_orcaflex_yml,
)

CASE = Path(__file__).resolve().parents[2] / "src/digitalmodel/orcaflex/data/sacs_examples/tripod_test"
SACINP = CASE / "sacinp.tripod_test"
YML = CASE / "tripod_test.yml"


def test_reader_matches_hand_values():
    model = parse_sacinp(SACINP)
    assert len(model.joints) == 6 and len(model.members) == 9 and len(model.plates) == 1
    # LEG tube OD 1.200 m, WT 0.035 m: A = pi/4 (1.2^2 - 1.13^2)
    leg = model.groups["LEG"]
    assert leg.section["A"] == pytest.approx(math.pi / 4 * (1.2**2 - 1.13**2))
    # leg 101-201: dx -7.5 m, dz 57 m
    assert model.member_length(model.members[0]) == pytest.approx(math.hypot(7.5, 57.0))
    # offset brace 201-202 is 1.2 m shorter than joint to joint (2 x 60 cm)
    brace = model.find_member("201", "202")
    joint_len = math.dist(model.joints["201"], model.joints["202"])
    assert model.member_length(brace) == pytest.approx(joint_len - 1.2, abs=1e-4)
    # triangular plate: area of the leg-top triangle x 25 mm x 7.849 t/m3
    sw = model.self_weight()
    assert sw["plate_mass_t"] == pytest.approx(model.plate_area_m2(model.plates[0]) * 0.025 * 7.849)
    assert sw["mass_t"] == pytest.approx(210.6541, abs=1e-4)
    assert model.load_resultant("1")[0] == pytest.approx((0.0, 0.0, -1500.0))
    # 0.5 kN/m over base brace 101-102
    base = math.dist(model.joints["101"], model.joints["102"])
    assert model.load_resultant("2")[0][2] == pytest.approx(-0.5 * base)
    assert model.load_resultant("3")[0] == pytest.approx((120.0, 0.0, 0.0))


def test_committed_conversion_matches_sacinp():
    checks = check_converted_model(SACINP, YML)
    failed = [c for c in checks if not c.passed]
    assert not failed, failed
    assert all_passed(checks) and len(checks) == 18


def test_converted_line_mass_equals_member_mass():
    doc = load_orcaflex_yml(YML)
    assert converted_line_mass_t(doc) == pytest.approx(parse_sacinp(SACINP).self_weight()["member_mass_t"],
                                                       rel=1e-6)


def test_horizontal_loads_are_a_reported_gap():
    gap = [c for c in check_converted_model(SACINP, YML) if c.tolerance == "known gap"]
    assert len(gap) == 1 and gap[0].expected == 120.0 and gap[0].actual == 0.0


@pytest.mark.parametrize(
    "card, message",
    [
        ("LDOPT         +Y", "vertical axis"),
        ("GRUP LEG W24X55 120.00 3.500 20.00 8.00", "named section"),
        ("MEMBER2 101 201 LEG", "local axes"),
        ("LOAD    201       0.000  0.000-500.00                       LOCL JOIN   TOPS", "GLOB only"),
    ],
)
def test_reader_refuses_unsupported_cards(card, message):
    text = SACINP.read_text().replace("OPTIONS MN  CD     DY           YES", card, 1)
    with pytest.raises(SacsInputError, match=message):
        parse_sacinp(text)


def _converter_script():
    path = os.environ.get("SACS2ORCAFLEX_SCRIPT")
    if not path or not Path(path).is_file():
        pytest.skip("SACS2ORCAFLEX_SCRIPT does not name SACS2OrcaFlex.py")
    return Path(path)


def test_converter_reproduces_committed_model(tmp_path):
    script = _converter_script()
    shutil.copy(SACINP, tmp_path / SACINP.name)
    env = {"HOME": str(tmp_path), "PATH": os.defpath}
    run = subprocess.run([sys.executable, "-I", str(script), SACINP.name, "-o", "out.yml"], cwd=tmp_path,
                         env=env, capture_output=True, text=True, timeout=120)
    assert run.returncode == 0, run.stderr
    produced = yaml.safe_load((tmp_path / "out.yml").read_text())
    assert produced == yaml.safe_load(YML.read_text())
    assert all_passed(check_converted_model(SACINP, tmp_path / "out.yml"))


def test_frame_reactions_balance_applied_loads():
    pytest.importorskip("Pynite", reason="optional PyNiteFEA is not installed")
    from digitalmodel.orcaflex.sacs_frame_analysis import summary

    result = summary(SACINP)
    for case, applied in result["applied_resultant_kn"].items():
        reaction = result["cases"][case]["base_reaction_kn"]
        assert reaction == pytest.approx([-f for f in applied], abs=1e-3), case
    # self-weight reaction = structural mass x g = converted line + plate buoy mass x g
    doc = load_orcaflex_yml(YML)
    plate = sum(b["Mass"] for b in doc["6DBuoys"] if b["Name"].startswith("PLATE_"))
    assert result["cases"]["SW"]["base_reaction_kn"][2] == pytest.approx(
        (converted_line_mass_t(doc) + plate) * 9.80665, rel=1e-6)
    # case 3: 120 kN at z = 12 m -> 1440 kN m overturning about the origin
    assert result["cases"]["3"]["base_moment_about_origin_knm"][1] == pytest.approx(-1440.0, abs=1e-2)
    committed = json.loads((CASE / "frame_analysis.json").read_text())
    for case, row in committed["cases"].items():
        assert result["cases"][case]["base_reaction_kn"] == pytest.approx(row["base_reaction_kn"], abs=1e-3)
