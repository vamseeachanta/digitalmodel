"""ship_design SESAM combined-fatigue workflow run end to end on restored fixtures (#785).

The inputs under ``examples/workflows/ship-design-seasam/`` are the reduced
SESAM Xtract fixtures, the input file and one legacy S-N row (see that folder's
README). The expected damage is a hand calculation of the same Miner sum,
written out below, not a value captured from the code.

The restored MinDraft and MaxDraft files place element 1300 at different
nodes, so that pair is the mismatch case. The positive cases use
``MaxDraft-matched``: the MaxDraft P1 values on the MinDraft geometry
(follow-up to #5913).
"""
import csv
import math
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis import (
    FatigueAnalysis,
)
from digitalmodel.infrastructure.base_solvers.marine.ship.ship_fatigue_analysis import (
    ShipFatigueAnalysis,
    stress_scale_to_mpa,
)
from digitalmodel.signal_processing.time_series.time_series_components import (
    TimeSeriesComponents,
)

REPO = Path(__file__).resolve().parents[3]
DATA = REPO / "examples/workflows/ship-design-seasam"
INPUT = DATA / "input.yml"
MIN_DRAFT = DATA / "seasam_test/MinDraft/SigXX-Lower_P1.txt"
MAX_DRAFT = DATA / "seasam_test/MaxDraft/SigXX-Lower_P1.txt"
MAX_DRAFT_MATCHED = DATA / "seasam_test/MaxDraft-matched/SigXX-Lower_P1.txt"
CURVE = "LEGACY-TEST archive D-Mod In Air"


def _mean(values):
    return sum(values) / len(values)


# P1 at the four nodes of element 1300, Pa, from the two Xtract fixtures.
MIN_DRAFT_P1 = [3.49153e07, 3.50074e07, 2.56363e07, 2.84938e07]
MAX_DRAFT_P1 = [6.33149e07, 2.24001e06, 7.45299e06, 2.41407e07]

#: Intercept of the m = 3 branch of the shipped S-N row (its 'Log a2~' is 12.1817).
A_M3 = 10**12.1817


def _range_mpa():
    """31.0132 - 24.28715 = 6.72605 MPa, nodal means at full precision."""
    return abs(_mean(MIN_DRAFT_P1) - _mean(MAX_DRAFT_P1)) * 1e-6


def _hand_damage_element_1300(cycles_per_trace=2.5):
    """Miner damage of element 1300 by hand.

    The workflow takes the nodal mean of P1 in each state, converts Pa to MPa
    and counts cycles. Six alternating points are five reversals: five half
    cycles, 2.5 cycles of one range; two points are one half cycle. The range is
    below the 10^4-cycle knee, so the m = 3 branch of the row applies:
    N = 10^12.1817 / dS^3. The trace is repeated n_traces = 200 times.
    """
    cycles_to_failure = A_M3 / _range_mpa() ** 3
    return 200 * cycles_per_trace / cycles_to_failure


def _read_csv(path):
    with open(path, newline="", encoding="utf-8") as handle:
        return list(csv.DictReader(handle))


def _edit_fixture(src, dst, edit):
    """Copy an Xtract fixture, applying ``edit(header, rows)`` to its tokens."""
    lines = src.read_text(encoding="utf-8").splitlines()
    header = lines[5].split()
    rows = [line.split() for line in lines[6:] if line.strip()]
    header, rows = edit(header, rows)
    dst.parent.mkdir(parents=True, exist_ok=True)
    text = lines[:5] + ["\t".join(header)] + ["\t".join(row) for row in rows]
    dst.write_text("\n".join(text) + "\n", encoding="utf-8")
    return dst


def _p1_to_mpa(header, rows):
    """Divide only the numeric P1 fields by 10^6, as exact decimal text."""
    columns = [i for i, name in enumerate(header) if name.startswith("P1(")]
    for row in rows:
        for i in columns:
            if row[i] != "N/A":
                row[i] = format(Decimal(row[i]).scaleb(-6), "f")
    return header, rows


def _cfg(state_files, **settings):
    cfg = yaml.safe_load(INPUT.read_text(encoding="utf-8"))
    cfg["inputs"]["files"]["lcf"]["fatigue_states"] = [
        {"label": f"2-{i:02d}", "file_name": str(path)} for i, path in enumerate(state_files)
    ]
    cfg["inputs"]["files"]["locations"]["element"]["settings"].update(settings)
    cfg["fatigue_data"]["io"] = str(DATA / "fatigue_data.csv")
    return cfg


def _run(tmp_path, state_files, **settings):
    """Run the engine on a scratch input; return the combined rows by element."""
    from digitalmodel.engine import engine

    tmp_path.mkdir(parents=True, exist_ok=True)
    path = tmp_path / "case.yml"
    path.write_text(yaml.safe_dump(_cfg(state_files, **settings), sort_keys=False), encoding="utf-8")
    engine(str(path))
    rows = _read_csv(tmp_path / "results" / "case_combined_fatigue.csv")
    return {float(r["element"]): r for r in rows}


def _alternating(min_file, max_file, n_states=6):
    return [min_file if i % 2 == 0 else max_file for i in range(n_states)]


@pytest.fixture
def workflow_input(tmp_path):
    """The example input file with its data paths made absolute in a scratch folder."""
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
    assert expected == pytest.approx(1.0012678665e-07, rel=1e-9)  # pins the hand value itself
    assert float(rows[1300.0]["lcf_damage"]) == pytest.approx(expected, rel=1e-9)
    assert rows[1300.0]["status"] == "evaluated"

    # Element 1488 is N/A in both Xtract files: reported, not given zero damage.
    assert rows[1488.0]["lcf_damage"] == ""
    assert rows[1488.0]["status"].startswith("NOT_EVALUATED")

    summary = {float(r["element"]): r for r in _read_csv(results / f"{stem}_combined_fatigue_summary.csv")}
    assert float(summary[1300.0]["lcf_damage"]) == pytest.approx(expected, rel=1e-9)


# --- 1. Element identity between states --------------------------------------------


def test_restored_pair_places_element_1300_at_different_nodes():
    """The mismatch fixture itself: Z spans 17.3-18.25 against 4.55342-4.95."""
    def z_values(path):
        tokens = path.read_text(encoding="utf-8").splitlines()[6].split()
        return [float(tokens[i]) for i in (4, 8, 12, 16)]

    assert (min(z_values(MIN_DRAFT)), max(z_values(MIN_DRAFT))) == (17.3, 18.25)
    assert (min(z_values(MAX_DRAFT)), max(z_values(MAX_DRAFT))) == (4.55342, 4.95)


def test_element_at_different_geometry_between_states_is_not_evaluated(tmp_path):
    rows = _run(tmp_path, _alternating(MIN_DRAFT, MAX_DRAFT))
    assert rows[1300.0]["status"].startswith("NOT_EVALUATED")
    assert "coordinates" in rows[1300.0]["status"]
    assert rows[1300.0]["lcf_damage"] == ""


def test_element_in_another_superelement_is_not_evaluated(tmp_path):
    def to_r2(header, rows):
        for row in rows:
            row[0] = "R2"
        return header, rows

    other = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "r2/max.txt", to_r2)
    rows = _run(tmp_path, _alternating(MIN_DRAFT, other))
    assert rows[1300.0]["status"].startswith("NOT_EVALUATED")
    assert "superelement" in rows[1300.0]["status"]


def test_element_number_twice_in_a_state_is_not_evaluated(tmp_path):
    def duplicate(header, rows):
        extra = list(rows[0])
        extra[0] = "R2"
        return header, rows + [extra]

    twice = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "twice/max.txt", duplicate)
    rows = _run(tmp_path, _alternating(MIN_DRAFT, twice))
    assert rows[1300.0]["status"].startswith("NOT_EVALUATED")
    assert "2 rows" in rows[1300.0]["status"]


def test_matched_fixture_is_maxdraft_stress_on_mindraft_geometry():
    def tokens(path):
        return path.read_text(encoding="utf-8").splitlines()[6].split()

    matched, original, mesh = tokens(MAX_DRAFT_MATCHED), tokens(MAX_DRAFT), tokens(MIN_DRAFT)
    stress = (5, 9, 13, 17)
    assert len(matched) == len(original) == len(mesh) == 18
    for i in range(len(matched)):
        assert matched[i] == (original[i] if i in stress else mesh[i]), i


def test_numpy_integer_element_id_matches(tmp_path):
    cfg = _cfg(_alternating(MIN_DRAFT, MAX_DRAFT_MATCHED))
    cfg["inputs"]["files"]["locations"]["element"]["data"] = [{"element": np.int64(1300)}]
    cfg["Analysis"] = {"result_folder": str(tmp_path), "file_name": "np"}
    ShipFatigueAnalysis().router(cfg)
    rows = _read_csv(tmp_path / "np_combined_fatigue.csv")
    assert len(rows) == 1 and rows[0]["status"] == "evaluated"
    assert float(rows[0]["lcf_damage"]) == pytest.approx(_hand_damage_element_1300(), rel=1e-9)


# --- 2. Stress precision across units --------------------------------------------------


def test_mpa_fixtures_give_the_pa_damage(tmp_path):
    """The same stresses in MPa (P1 / 10^6) give the Pa damage; no rounding to 31 and 24 MPa."""
    mpa_min = _edit_fixture(MIN_DRAFT, tmp_path / "mpa/min.txt", _p1_to_mpa)
    mpa_max = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "mpa/max.txt", _p1_to_mpa)
    assert "34.9153" in mpa_min.read_text(encoding="utf-8")

    pa = _run(tmp_path / "pa", _alternating(MIN_DRAFT, MAX_DRAFT_MATCHED), stress_unit="Pa")
    mpa = _run(tmp_path / "mpa", _alternating(mpa_min, mpa_max), stress_unit="MPa")
    assert float(mpa[1300.0]["lcf_damage"]) == pytest.approx(float(pa[1300.0]["lcf_damage"]), rel=1e-9)
    assert float(mpa[1300.0]["lcf_damage"]) == pytest.approx(_hand_damage_element_1300(), rel=1e-9)


# --- 3. Two states: one half cycle ------------------------------------------------------


def test_count_cycles_keeps_the_half_cycle_of_two_points():
    df, _ = TimeSeriesComponents().count_cycles([31.0132, 24.28715])
    assert len(df) == 1
    assert df.loc[0, "count"] == 0.5
    assert df.loc[0, "range"] == pytest.approx(6.72605, rel=1e-12)
    assert df.loc[0, "mean"] == pytest.approx((31.0132 + 24.28715) / 2, rel=1e-12)


@pytest.mark.parametrize("series", [[5.0], [], [5.0, 5.0]])
def test_count_cycles_no_range_no_cycle(series):
    df, _ = TimeSeriesComponents().count_cycles(series)
    assert df.empty


def test_two_state_trace_counts_its_half_cycle(tmp_path):
    rows = _run(tmp_path, [MIN_DRAFT, MAX_DRAFT_MATCHED])
    expected = _hand_damage_element_1300(cycles_per_trace=0.5)
    assert expected == pytest.approx(2.002535733e-08, rel=1e-9)
    assert float(rows[1300.0]["lcf_damage"]) == pytest.approx(expected, rel=1e-9)


def test_single_fatigue_state_is_refused(tmp_path):
    with pytest.raises(ValueError, match="at least two fatigue states"):
        _run(tmp_path, [MIN_DRAFT])


# --- 4. Repetition count ---------------------------------------------------------------


@pytest.mark.parametrize("n_traces", [-200, float("nan"), float("inf"), "200"])
def test_invalid_n_traces_is_refused(tmp_path, n_traces):
    with pytest.raises((ValueError, TypeError), match="n_traces"):
        _run(tmp_path, _alternating(MIN_DRAFT, MAX_DRAFT_MATCHED), n_traces=n_traces)


def _timetrace_damage(n_traces):
    cfg = FatigueAnalysis().get_default_timetrace_cfg()
    cfg["fatigue_data"]["io"] = str(DATA / "fatigue_data.csv")
    cfg["inputs"]["fatigue_curve"] = CURVE
    cfg["inputs"]["timetraces"] = [{"s_trace": [31.0132, 24.28715] * 3, "n_traces": n_traces, "thickness": 15}]
    return FatigueAnalysis().router(cfg)["fatigue_analysis"]["total_damage"]


def test_timetrace_n_traces_accepts_numpy_integers():
    assert _timetrace_damage(np.int64(200)) == pytest.approx(_hand_damage_element_1300(), rel=1e-9)
    assert _timetrace_damage(0) == 0.0


@pytest.mark.parametrize("n_traces", [np.int64(-200), -1e-9, math.nan, True, None])
def test_timetrace_n_traces_refuses_invalid(n_traces):
    with pytest.raises((ValueError, TypeError), match="n_traces"):
        _timetrace_damage(n_traces)


# --- Unusual stress inputs -------------------------------------------------------------


def test_one_missing_nodal_stress_makes_the_element_not_evaluated(tmp_path):
    """A nodal mean over three of four nodes is not the stated nodal mean."""
    def drop_node_2(header, rows):
        rows[0][header.index("P1(2)")] = "N/A"
        return header, rows

    partial = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "partial/max.txt", drop_node_2)
    rows = _run(tmp_path, _alternating(MIN_DRAFT, partial))
    assert rows[1300.0]["status"].startswith("NOT_EVALUATED")
    assert rows[1300.0]["lcf_damage"] == ""


def test_missing_stress_column_is_refused(tmp_path):
    def drop_p1_4(header, rows):
        i = header.index("P1(4)")
        return header[:i] + header[i + 1:], [row[:i] + row[i + 1:] for row in rows]

    no_col_min = _edit_fixture(MIN_DRAFT, tmp_path / "nocol/min.txt", drop_p1_4)
    no_col_max = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "nocol/max.txt", drop_p1_4)
    with pytest.raises(ValueError, match=r"P1\(4\)"):
        _run(tmp_path, _alternating(no_col_min, no_col_max))


# --- 5. Shipped S-N table ----------------------------------------------------------------


def test_shipped_sn_table_is_the_one_exercised_legacy_row():
    rows = _read_csv(DATA / "fatigue_data.csv")
    assert [r["Curve Label"] for r in rows] == [CURVE]
    text = (DATA / "fatigue_data.csv").read_text(encoding="utf-8")
    assert "Second Edition, Apr 1994" not in text
    row = rows[0]
    assert float(row["a1"]) == 3.51e10 and float(row["m1"]) == 2.4
    assert float(row["Log a2~"]) == 12.1817 and float(row["m2"]) == 3


# --- Provenance and unit settings --------------------------------------------------------


def test_restored_fixtures_are_the_history_blobs():
    """The restored stress fixtures keep the blob ids named on #785."""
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
