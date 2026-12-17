"""Regression tests for inverse targets and screening inputs."""

from pathlib import Path
import pytest

from digitalmodel.hydrodynamics import roll_damping_components as rc
from digitalmodel.hydrodynamics import roll_damping_screening as rs

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "examples/hydrodynamics/roll_damping/generic_barge_screening.yml"
CITATIONS = ROOT / "tests/citations/fixtures"
pytestmark = pytest.mark.filterwarnings("ignore")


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
