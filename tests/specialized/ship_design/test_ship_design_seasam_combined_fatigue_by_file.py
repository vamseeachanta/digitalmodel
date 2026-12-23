"""ship_design SESAM combined-fatigue workflow run end to end on restored fixtures (#785).

The inputs under ``examples/workflows/ship-design-seasam/`` are the reduced
SESAM Xtract fixtures, the input file and the S-N table restored from history
(see that folder's README). The expected damage is a hand calculation of the same
Miner sum, written out below, not a value captured from the code.
"""
import csv
from pathlib import Path

import pytest

from digitalmodel.infrastructure.base_solvers.marine.ship.ship_fatigue_analysis import (
    stress_scale_to_mpa,
)

REPO = Path(__file__).resolve().parents[3]
DATA = REPO / "examples/workflows/ship-design-seasam"
INPUT = DATA / "input.yml"


def _mean(values):
    return sum(values) / len(values)


# P1 at the four nodes of element 1300, Pa, from the two Xtract fixtures.
MIN_DRAFT_P1 = [3.49153e07, 3.50074e07, 2.56363e07, 2.84938e07]
MAX_DRAFT_P1 = [6.33149e07, 2.24001e06, 7.45299e06, 2.41407e07]


def _hand_damage_element_1300():
    """Miner damage of element 1300 by hand.

    The workflow takes the rounded nodal mean of P1 in each of six states
    (Min, Max, Min, Max, Min, Max draft), converts Pa to MPa and counts
    cycles. Six alternating points are five reversals: five half cycles,
    2.5 cycles of one range. The range is below the 10^4-cycle knee of
    533.6 MPa, so the m = 3 branch of the table row applies:
    N = 1.51949753540689e12 / dS^3. The trace is repeated n_traces = 200 times.
    """
    s_min = round(_mean(MIN_DRAFT_P1)) * 1e-6
    s_max = round(_mean(MAX_DRAFT_P1)) * 1e-6
    stress_range = abs(s_min - s_max)
    cycles_to_failure = 1.51949753540689e12 / stress_range**3
    return 200 * 2.5 / cycles_to_failure


def _read_csv(path):
    with open(path, newline="", encoding="utf-8") as handle:
        return list(csv.DictReader(handle))


@pytest.fixture
def workflow_input(tmp_path):
    """The restored input file with its data paths made absolute in a scratch folder."""
    text = INPUT.read_text(encoding="utf-8")
    relative = "examples/workflows/ship-design-seasam/"
    assert relative in text
    text = text.replace(relative, str(REPO / relative) + "/")
    path = tmp_path / INPUT.name
    path.write_text(text, encoding="utf-8")
    return path


def test_ship_design_runs_end_to_end(workflow_input):
    from digitalmodel.engine import engine

    engine(str(workflow_input))

    results = workflow_input.parent / "results"
    stem = workflow_input.stem
    for suffix in ("_combined_fatigue.csv", "_combined_fatigue_summary.csv", "_stress_output.csv"):
        assert (results / f"{stem}{suffix}").is_file(), suffix

    rows = {float(r["element"]): r for r in _read_csv(results / f"{stem}_combined_fatigue.csv")}
    assert set(rows) == {1300.0, 1488.0}

    expected = _hand_damage_element_1300()
    assert expected == pytest.approx(1.0012678e-07, rel=1e-6)  # pins the hand value itself
    assert float(rows[1300.0]["lcf_damage"]) == pytest.approx(expected, rel=1e-9)
    assert rows[1300.0]["status"] == "evaluated"

    # Element 1488 is N/A in both Xtract files: reported, not given zero damage.
    assert rows[1488.0]["lcf_damage"] == ""
    assert rows[1488.0]["status"].startswith("NOT_EVALUATED")

    summary = {float(r["element"]): r for r in _read_csv(results / f"{stem}_combined_fatigue_summary.csv")}
    assert float(summary[1300.0]["lcf_damage"]) == pytest.approx(expected, rel=1e-9)


def test_restored_fixtures_are_the_history_blobs():
    """The restored stress fixtures keep the blob ids named on #785.

    fatigue_data.csv is blob 19f34f54 less three unused titanium rows (see the README).
    """
    import subprocess

    expected = {
        "seasam_test/MinDraft/SigXX-Lower_P1.txt": "7b25e802f3bf90f5eff39e0d9e58df54473d91e7",
        "seasam_test/MaxDraft/SigXX-Lower_P1.txt": "ce109f595a50a2764efb660d50af086bda740543",
    }
    for name, blob in expected.items():
        out = subprocess.run(["git", "hash-object", str(DATA / name)], capture_output=True, text=True, check=True)
        assert out.stdout.strip() == blob, name


@pytest.mark.parametrize("unit, factor", [("Pa", 1e-6), ("MPa", 1.0)])
def test_stated_stress_unit_scales_to_mpa(unit, factor):
    assert stress_scale_to_mpa({"stress_unit": unit}) == factor


@pytest.mark.parametrize("settings", [{}, {"stress_unit": None}, {"stress_unit": "kPa"}, {"stress_unit": "pa"}])
def test_missing_or_unknown_stress_unit_refuses(settings):
    with pytest.raises(ValueError, match="stress_unit"):
        stress_scale_to_mpa(settings)

