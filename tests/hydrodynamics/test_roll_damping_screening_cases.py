"""Regression tests for inverse targets and screening inputs."""

import json
import math
import warnings
from pathlib import Path
import pytest
import yaml

from digitalmodel.hydrodynamics import roll_damping_components as rc
from digitalmodel.hydrodynamics import roll_damping_screening as rs

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "examples/hydrodynamics/roll_damping/generic_barge_screening.yml"
CITATIONS = ROOT / "tests/citations/fixtures"


@pytest.fixture
def data():
    example = rs.load_input(EXAMPLE)
    return {key: example[key] for key in ("schema", "hull", "mass", "base")}


def test_keel_target_amplitudes_recover_total_damping(data):
    data["appendages"] = {"bilge_keel_breadth": 0.6, "bilge_keel_length": 50}
    data["targets"] = {"damping_pct": 10, "roll_period_s": 8}
    results = rs.screening(data, CITATIONS)
    hull, base = rs.build_hull(data)
    period = results["target_roll_period"]
    for amplitude, kxx in (
        (results["target_damping"]["amplitude_deg"], base["kxx"]),
        (period["case"]["amplitude_for_target_deg"], rs.Quantity(period["kxx_m"])),
    ):
        case = rs.run_case(hull, dict(base, roll_amplitude_deg=amplitude, kxx=kxx), CITATIONS)
        assert case["pct_critical"] == pytest.approx(10, rel=1e-10)


@pytest.mark.parametrize("target", [0, 200])
def test_unreachable_damping_target_is_rejected(data, target):
    data["targets"] = {"damping_pct": target}
    with pytest.raises(rs.ScreeningInputError, match="damping_pct"):
        rs.screening(data, CITATIONS)


@pytest.mark.parametrize("period", [-8, 0])
def test_target_period_must_be_positive(data, period):
    data["targets"] = {"roll_period_s": period}
    with pytest.raises(rs.ScreeningInputError, match="roll_period_s"):
        rs.screening(data, CITATIONS)


@pytest.mark.parametrize("radius", [0, -10.5])
@pytest.mark.parametrize("where", ["mass", "sensitivity_grid", "cases"])
def test_kxx_is_checked_in_each_case(data, where, radius):
    if where == "mass":
        data["mass"]["kxx"] = radius
    elif where == "sensitivity_grid":
        data[where] = {"kxx": [radius]}
    else:
        data[where] = {"invalid": {"kxx": radius}}
    with pytest.raises(rs.ScreeningInputError, match="kxx"):
        rs.screening(data, CITATIONS)


@pytest.mark.parametrize("length", [{"fraction_of_length": 5}, 101, -1])
def test_resolved_bilge_keel_length_within_hull(data, length):
    data["appendages"] = {"bilge_keel_breadth": 0.3, "bilge_keel_length": length}
    with pytest.raises(rs.ScreeningInputError, match="bilge_keel_length"):
        rs.screening(data, CITATIONS)


def test_sweep_and_grid_flags_follow_each_value(data):
    data["amplitude_sweep_deg"] = [10, 12, 15]
    data["sensitivity_grid"] = {"bilge_radius": [0, 0.6]}
    data["targets"] = {"roll_period_s": 8}
    results = rs.screening(data, CITATIONS)
    for section in (results, results["target_roll_period"]):
        assert section["amplitude_sweep_flags"] == {
            "10": [], "12": [rc.FLAG_AMPLITUDE_ABOVE_PAPER_EXAMPLES],
            "15": [rc.FLAG_AMPLITUDE_ABOVE_PAPER_EXAMPLES],
        }
    assert [row["flags"] for row in results["grid"]] == [[], [rc.FLAG_EQ35_WITH_ROUNDED_BILGE]]


def test_adjacent_sweep_amplitudes_keep_distinct_values_and_flags(data):
    data["amplitude_sweep_deg"] = [10, 10.00001]
    results = rs.screening(data, CITATIONS)
    assert results["amplitude_sweep"]["10"] < results["amplitude_sweep"]["10.00001"]
    assert results["amplitude_sweep_flags"] == {"10": [], "10.00001": [rc.FLAG_AMPLITUDE_ABOVE_PAPER_EXAMPLES]}


def test_calculation_input_digest_tracks_mass_and_excludes_report_settings(data):
    digest = rs.screening(data, CITATIONS)["calculation_input_sha256"]
    data["report"] = {"title": "Renamed figure"}
    assert rs.calculation_input_digest(data) == digest
    data["mass"]["kxx"] = 11.55
    assert rs.calculation_input_digest(data) != digest


@pytest.mark.parametrize("by_volume", [False, True])
def test_box_gm_uses_displaced_volume(data, by_volume):
    if by_volume:
        data["hull"].pop("block_coefficient")
        data["hull"]["displaced_volume"] = 13500.0
    else:
        data["hull"]["block_coefficient"] = 0.9
    result = rs.screening(data, CITATIONS)
    # Rectangular waterplane: BM = L B^3 / (12 V); assumed KB = T/2.
    assert result["base"]["GM_m"] == pytest.approx(73 / 6)
    assert "rectangular waterplane" in result["hull"]["gm_basis"]
    assert "KB = T/2" in result["hull"]["gm_basis"]


def test_implicit_box_gm_basis_is_recorded(data):
    data["mass"].pop("gm")
    assert "rectangular waterplane" in rs.screening(data, CITATIONS)["hull"]["gm_basis"]
    data["mass"]["gm"] = 8
    assert rs.screening(data, CITATIONS)["hull"]["gm_basis"] == "specified GM at base KG"


def test_case_sweep_grid_and_cli_retain_calculator_warnings(data, monkeypatch, tmp_path):
    original = rc.barge_roll_damping

    def with_warning(**kwargs):
        warnings.warn("screening validity probe", UserWarning)
        return original(**kwargs)

    monkeypatch.setattr(rc, "barge_roll_damping", with_warning)
    data["amplitude_sweep_deg"] = [5, 10]
    data["sensitivity_grid"] = {"kg": [7, 8]}
    data["cases"] = {"higher": {"kg": 8}}
    data["targets"] = {"damping_pct": 10}
    expected = ["UserWarning: screening validity probe"]
    # Recording shall survive a caller's warning filter, including the CLI.
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", UserWarning)
        results = rs.screening(data, CITATIONS)
        inp, out = tmp_path / "input.yml", tmp_path / "output.json"
        inp.write_text(yaml.safe_dump(data), encoding="utf-8")
        rs.main([str(inp), "--out", str(out), "--citation-root", str(CITATIONS)])
    assert results["base"]["warnings"] == expected
    assert results["cases"]["higher"]["warnings"] == expected
    assert all(row["warnings"] == expected for row in results["grid"])
    assert results["amplitude_sweep_warnings"] == {"5": expected, "10": expected}
    assert results["target_damping"]["warnings"] == expected
    assert json.loads(out.read_text())["base"]["warnings"] == expected


@pytest.mark.parametrize("section, field, value", [
    ("environment", "rho", 0), ("environment", "rho", -1),
    ("environment", "nu", 0), ("environment", "nu", -1),
    ("environment", "g", 0), ("environment", "g", -1),
    ("hull", "block_coefficient", 0), ("hull", "block_coefficient", -0.1),
    ("hull", "block_coefficient", 1.1),
    ("hull", "displaced_volume", 0), ("hull", "displaced_volume", -1),
    ("hull", "length", 0), ("hull", "draft", 0),
    ("mass", "added_inertia_fraction", -1),
    ("mass", "added_inertia_fraction", -1.1),
    ("base", "roll_amplitude_deg", -1), ("base", "roll_amplitude_deg", 0),
])
def test_invalid_physical_inputs_name_the_field(data, section, field, value):
    if field == "displaced_volume":
        data["hull"].pop("block_coefficient")
    data.setdefault(section, {})[field] = value
    with pytest.raises(rs.ScreeningInputError, match=field):
        rs.screening(data, CITATIONS)


@pytest.mark.parametrize("where, field, value", [
    ("cases", "added_inertia_fraction", -1),
    ("sensitivity_grid", "added_inertia_fraction", -1),
    ("cases", "roll_amplitude_deg", -1),
    ("sensitivity_grid", "roll_amplitude_deg", -1),
    ("amplitude_sweep_deg", "roll_amplitude_deg", -1),
])
def test_case_physical_ranges_are_checked(data, where, field, value):
    if where == "amplitude_sweep_deg":
        data[where] = [value]
    elif where == "cases":
        data[where] = {"invalid": {field: value}}
    else:
        data[where] = {field: [value]}
    with pytest.raises(rs.ScreeningInputError, match=field):
        rs.screening(data, CITATIONS)


def test_hand_worked_base_and_period_inverse(data):
    # S. Chakrabarti (2001), Empirical calculation of roll damping for ships
    # and barges, Ocean Engineering 28, 915-932, eqs. 8-10 and 35.
    # Hydrostatics and the uncoupled roll oscillator are evaluated directly;
    # no calculator helpers or stored output supply the expected values.
    rho, g, nu = 1025.0, 9.80665, 1.19e-6
    length, beam, draft, kg, kxx, added_fraction = 100, 30, 5, 7, 10.5, 0.25
    volume = length * beam * draft
    gm = draft / 2 + beam**2 / (12 * draft) - kg
    c44 = rho * g * volume * gm
    total_inertia = rho * volume * kxx**2 * (1 + added_fraction)
    omega = math.sqrt(c44 / total_inertia)
    period = 2 * math.pi / omega
    critical = 2 * math.sqrt(c44 * total_inertia)
    amplitude = math.radians(10)
    og = draft - kg
    h0 = beam / (2 * draft)
    eddy = (2 / math.pi * rho * length * draft**4
            * (h0**2 + 1 - og / draft)
            * (h0**2 + (1 - og / draft)**2) * amplitude * omega)
    area = length * (1.7 * draft + beam)  # eq. 9, C_B = 1
    radius = ((0.887 + 0.145) * area / length - 2 * og) / math.pi  # eq. 8
    friction = (0.787 * rho * area * radius**2 * math.sqrt(omega * nu)
                * (1 + 0.00814 * (radius**2 * amplitude**2 * omega / nu)**0.386))  # eq. 10
    data["targets"] = {"roll_period_s": 8}
    result = rs.screening(data, CITATIONS)
    hull, base = rs.build_hull(data)
    state = rs._state(hull, base)
    assert state["stiff"] == pytest.approx(c44)
    assert state["inertia"] + state["added"] == pytest.approx(total_inertia)
    for key, expected in {"GM_m": gm, "wn_rad_s": omega, "Tn_s": period,
                          "critical_MNms": critical / 1e6,
                          "eddy_pct": 100 * eddy / critical,
                          "friction_pct": 100 * friction / critical,
                          "pct_critical": 100 * (eddy + friction) / critical}.items():
        assert result["base"][key] == pytest.approx(expected, rel=1e-12), key
    expected_kxx = math.sqrt(c44 * (8 / (2 * math.pi))**2
                             / ((1 + added_fraction) * rho * volume))
    assert result["target_roll_period"]["kxx_m"] == pytest.approx(expected_kxx)


def test_rounded_section_sigma_and_prismatic_basis(data, monkeypatch):
    data["hull"]["block_coefficient"] = 0.9
    data["rounded_bilge_sectional"] = {"bilge_radii": [0.6]}
    original = rc.eddy_damping_section
    seen = []

    def inspect_section(rho, beam, draft, sigma, *args):
        seen.append(sigma)
        warnings.warn("section validity probe", UserWarning)
        return original(rho, beam, draft, sigma, *args)

    monkeypatch.setattr(rc, "eddy_damping_section", inspect_section)
    result = rs.screening(data, CITATIONS)
    # Two quarter-circle cut-outs: area removed = (4-pi) r^2 / 2.
    assert seen == pytest.approx([1 - (4 - math.pi) * 0.6**2 / (2 * 30 * 5)])
    assert "prismatic" in result["rounded_bilge_sectional_basis"]
    assert result["rounded_bilge_sectional_warnings"] == {"0.6 m": ["UserWarning: section validity probe"]}
