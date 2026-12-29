# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the added_resistance module report (#7868).

Expected values come from section 5 hand calculations and the public M7
head-sea tow, independently summed below.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_added_resistance_module_report.py"
REPORT = ROOT / "docs/reports/modules/added_resistance"
EXACT = {"rel": 1e-12, "abs": 0}
RHO, G, LPP, B, LBWL = 1025.0, 9.81, 100.0, 16.0, 20.0
HS, TP, W_MIN, W_MAX = 1.5, 8.0, 0.4, 3.0


def builder():
    spec = importlib.util.spec_from_file_location("added_resistance_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def stawave_c():
    return RHO * G * B * math.sqrt(B / LBWL) / 16


def assert_hand_values(data):
    c = stawave_c()
    # H1: ITTC G-1, R = C*Hs^2 inside every gate.
    assert data["stawave_coefficient_n_m2"] == pytest.approx(c, **EXACT)
    assert data["stawave_resistance_n"] == pytest.approx(c * HS**2, **EXACT)
    assert data["stawave_status"] == "EVALUATED"
    assert data["gate_heading_60_status"] == "NOT_EVALUATED"
    assert data["gate_heading_60_resistance_n"] is None
    assert data["gate_hs_limit_m"] == pytest.approx(2.25 * math.sqrt(LPP / 100), **EXACT)
    assert data["gate_hs_2p3_status"] == "NOT_EVALUATED"
    # H2: equivalent regular response K = 8C and its transfer.
    assert data["equivalent_k_n_m2"] == pytest.approx(8 * c, **EXACT)
    assert data["equivalent_transfer"] == pytest.approx(8 * c / (RHO * G * B**2 / LPP), **EXACT)
    # H3: the spectral mean of the constant response returns G-1.
    assert data["pm_variance_m2"] == pytest.approx(HS**2 / 16, rel=1e-12)
    wp = 2 * math.pi / TP
    omitted = math.exp(-1.25 * (wp / W_MIN) ** 4) + 1 - math.exp(-1.25 * (wp / W_MAX) ** 4)
    assert data["pm_omitted_fraction"] == pytest.approx(omitted, rel=1e-12)
    assert data["spectral_mean_n"] == pytest.approx(c * HS**2, rel=1e-12)
    # H4: added shaft power and constant-power speed loss.
    ra = c * HS**2
    assert data["added_shaft_power_w"] == pytest.approx(ra * 6.0 / 0.7, **EXACT)
    root = (-(ra - 100e3) + math.sqrt((ra - 100e3) ** 2 + 4 * 50e3 * 1.2e6)) / (2 * 50e3)
    assert data["speed_loss_status"] == "EVALUATED"
    assert data["reduced_speed_m_s"] == pytest.approx(root, abs=1e-9)
    assert data["speed_loss_m_s"] == pytest.approx(6.0 - root, abs=1e-9)
    # F1 (fixed in revision B): booleans are refused, not read as 1.
    assert "boolean" in data["f1_boolean_shaft_power_refusal"]
    assert "f1_boolean_shaft_power_w" not in data
    # H5: Bordogna (2013) A.52–53, A.55–57. I=36 W or 31 W, omega_e=3.
    hand = data["sectional_hand_case"]
    assert (hand["omega_rad_s"], hand["encounter_rad_s"]) == (2, 3)
    assert hand["velocity_real_m_s"] == [1, 0, -1]
    assert hand["velocity_imag_m_s"] == [0, 2, 0]
    assert hand["mean_power_w"] == 18
    assert hand["energy_per_cycle_j"] == pytest.approx(12 * math.pi, **EXACT)
    assert hand["zero_mass_resistance_n"] == pytest.approx(6, **EXACT)
    assert hand["linear_mass_resistance_n"] == pytest.approx(31 / 6, **EXACT)
    assert_m7(data["sailsim_m7"])
    # H7: solve the two local power quadratics in kW (R in kN).
    roots = ((60 + math.sqrt(60**2 + 4*18*1000)) / 36,
             (-32 + math.sqrt(32**2 + 4*14*1000)) / 28)
    for state, force, speed in zip(data["example"]["sea_states"], [20000, 80000], roots, strict=True):
        assert state["reflection_n"] == pytest.approx(force, **EXACT)
        assert state["spectral_reflection_n"] == pytest.approx(force, **EXACT)
        assert state["added_shaft_power_w"] == pytest.approx(20 * force, **EXACT)
        assert state["reduced_speed_m_s"] == pytest.approx(speed, abs=1e-8)
        assert state["speed_loss_m_s"] == pytest.approx(10 - speed, abs=1e-8)
        assert state["radiated_energy_status"] == "NOT_EVALUATED"
        assert state["radiated_energy_n"] is None


def assert_m7(case):
    """SailSim 0ecfde7, docs/m7_bericht.md, 5 kn head tow, Energie column."""
    assert (case["wavelength_m"], case["amplitude_m"], case["heading_deg"]) == (12, 0.1, 0)
    assert case["speed_m_s"] == pytest.approx(2.572)
    assert case["gravity_m_s2"] == 9.81
    assert case["section_x_m"] == [-4.125 + 0.75*i for i in range(12)]
    # Sum mean power over centres directly. No gradient or trapezoid library,
    # harmonic conversion or intermediate force from the package.
    mass = [0, *case["added_mass_kg_m"], 0]
    assert len(mass) == 14
    power = sum(0.75 * q * (b - 2.572 * (right - left) / 1.5)
                for b, q, left, right in zip(case["damping_n_s_m2"],
                                             case["mean_square_velocity_m2_s2"],
                                             mass[:-2], mass[2:], strict=True))
    assert power == pytest.approx(2062.064401, abs=1e-6)
    k = math.pi / 6
    expected = power / (math.sqrt(9.81/k) + 2.572)
    assert case["resistance_n"] == pytest.approx(expected, **EXACT)
    assert case["published_n"] == 299
    assert case["difference_n"] == pytest.approx(expected - 299, abs=1e-9)
    assert abs(case["resistance_n"] - 299) < 0.5


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_m7_outside_published_precision_stops_report(tmp_path):
    module = builder()
    data = module.calculate(tmp_path / "scratch")
    data["sailsim_m7"]["resistance_n"] = 299.5
    with pytest.raises(ValueError, match="M7"):
        module.sections(data)


def test_reviewed_sources_match_commit():
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    try:
        module.kit.check_reviewed_revision(module.SPEC, manifest)
    except LookupError as exc:
        pytest.skip(str(exc))


def test_reviewed_revision_is_on_main_history():
    """#9204: a branch-only revision is absent from a main-only CI checkout."""
    module = builder()
    revision = module.SPEC.reviewed_revision
    if module.kit._git("cat-file", "-e", f"{revision}^{{commit}}").returncode:
        shallow = module.kit._git("rev-parse", "--is-shallow-repository").stdout.strip()
        if shallow == b"true":
            pytest.skip(f"{revision} is not in this shallow checkout")
    ancestor = module.kit._git("merge-base", "--is-ancestor", revision, "HEAD")
    assert ancestor.returncode == 0, f"{revision} is not an ancestor of HEAD"


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["stawave_resistance_n"] = 2.0 * data["stawave_resistance_n"]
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


def test_rendered_hand_steps_match_independent_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    c = stawave_c()
    for text in (
        f"0.894427 = {c:.3f} N/m²",
        f"R = {c:.3f} × 1.5² = {c * HS**2:.3f} N",
        f"K = 8C = {8 * c:.3f} N/m²",
        "31/6 = 5.166667 N",
        "298.829221 N",
        "9.304293 and 7.385607 m/s",
    ):
        assert text in section, text


def test_m7_mean_squares_are_marked_assumed():
    """The M7 q values and the sail/drag clause come from the writer's own run."""
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    h6 = page.split("<p>[H6]", 1)[1].split("</p>", 1)[0]
    assert "The q values are assumed" in h6
    m7 = page.split("<li>[M7]", 1)[1].split("</li>", 1)[0]
    assert "identical diagnostics (assumed: writer's own run" in m7
    assert "mean-square velocities q are assumed" in page


def test_higher_height_limit_requires_measured_spectrum():
    from digitalmodel.hydrodynamics.added_resistance import OperatingPoint, Ship, Status
    from digitalmodel.hydrodynamics.added_resistance.reflection import ReflectionEvidence, stawave1

    # ITTC 2024 sections 6.3 and 7.6.5. At 100 m the two limits are 1.5 and 2.25 m.
    ship = Ship(100, 16, 20, 6, 1025, 9.81)
    point = OperatingPoint(6, 0)
    sea = ReflectionEvidence(2, 0.2, "measured", True)
    assert stawave1(ship, point, sea).status == Status.NOT_EVALUATED
    confirmed = ReflectionEvidence(2, 0.2, "measured", True, spectrum_measured=True)
    assert stawave1(ship, point, confirmed).resistance_n == pytest.approx(35974.756)
    with pytest.raises(ValueError, match="spectrum"):
        ReflectionEvidence(2, 0.2, "measured", True, spectrum_measured="no")
