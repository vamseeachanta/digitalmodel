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
import warnings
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


def _cfg(state_files, labels=None, **settings):
    cfg = yaml.safe_load(INPUT.read_text(encoding="utf-8"))
    labels = labels or [f"2-{i:02d}" for i in range(len(state_files))]
    cfg["inputs"]["files"]["lcf"]["fatigue_states"] = [
        {"label": label, "file_name": str(path)} for label, path in zip(labels, state_files)
    ]
    cfg["inputs"]["files"]["locations"]["element"]["settings"].update(settings)
    cfg["fatigue_data"]["io"] = str(DATA / "fatigue_data.csv")
    return cfg


def _run_raw(tmp_path, state_files, labels=None, **settings):
    """Run the engine on a scratch input; return the combined CSV rows as written."""
    from digitalmodel.engine import engine

    tmp_path.mkdir(parents=True, exist_ok=True)
    path = tmp_path / "case.yml"
    cfg = _cfg(state_files, labels=labels, **settings)
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    engine(str(path))
    return _read_csv(tmp_path / "results" / "case_combined_fatigue.csv")


def _run(tmp_path, state_files, labels=None, **settings):
    """As ``_run_raw``, by element (a repeated element id would collapse here)."""
    rows = _run_raw(tmp_path, state_files, labels=labels, **settings)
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
    assert expected == pytest.approx(1.0012678665e-07, rel=1e-9, abs=0)  # pins the hand value itself
    assert float(rows[1300.0]["lcf_damage"]) == pytest.approx(expected, rel=1e-9, abs=0)
    assert rows[1300.0]["status"] == "evaluated"

    # Element 1488 is N/A in both Xtract files: reported, not given zero damage.
    assert rows[1488.0]["lcf_damage"] == ""
    assert rows[1488.0]["status"].startswith("NOT_EVALUATED")

    summary = {float(r["element"]): r for r in _read_csv(results / f"{stem}_combined_fatigue_summary.csv")}
    assert float(summary[1300.0]["lcf_damage"]) == pytest.approx(expected, rel=1e-9, abs=0)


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
    assert float(rows[0]["lcf_damage"]) == pytest.approx(_hand_damage_element_1300(), rel=1e-9, abs=0)


# --- 2. Stress precision across units --------------------------------------------------


def test_mpa_fixtures_give_the_pa_damage(tmp_path):
    """The same stresses in MPa (P1 / 10^6) give the Pa damage; no rounding to 31 and 24 MPa."""
    mpa_min = _edit_fixture(MIN_DRAFT, tmp_path / "mpa/min.txt", _p1_to_mpa)
    mpa_max = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "mpa/max.txt", _p1_to_mpa)
    assert "34.9153" in mpa_min.read_text(encoding="utf-8")

    pa = _run(tmp_path / "pa", _alternating(MIN_DRAFT, MAX_DRAFT_MATCHED), stress_unit="Pa")
    mpa = _run(tmp_path / "mpa", _alternating(mpa_min, mpa_max), stress_unit="MPa")
    assert float(mpa[1300.0]["lcf_damage"]) == pytest.approx(float(pa[1300.0]["lcf_damage"]), rel=1e-9, abs=0)
    assert float(mpa[1300.0]["lcf_damage"]) == pytest.approx(_hand_damage_element_1300(), rel=1e-9, abs=0)


# --- 3. Two states: one half cycle ------------------------------------------------------


def test_count_cycles_keeps_the_half_cycle_of_two_points():
    df, _ = TimeSeriesComponents().count_cycles([31.0132, 24.28715])
    assert len(df) == 1
    assert df.loc[0, "count"] == 0.5
    assert df.loc[0, "range"] == pytest.approx(6.72605, rel=1e-12, abs=0)
    assert df.loc[0, "mean"] == pytest.approx((31.0132 + 24.28715) / 2, rel=1e-12, abs=0)


@pytest.mark.parametrize("series", [[5.0], [], [5.0, 5.0]])
def test_count_cycles_no_range_no_cycle(series):
    df, _ = TimeSeriesComponents().count_cycles(series)
    assert df.empty


def test_two_state_trace_counts_its_half_cycle(tmp_path):
    rows = _run(tmp_path, [MIN_DRAFT, MAX_DRAFT_MATCHED])
    expected = _hand_damage_element_1300(cycles_per_trace=0.5)
    assert expected == pytest.approx(2.002535733e-08, rel=1e-9, abs=0)
    assert float(rows[1300.0]["lcf_damage"]) == pytest.approx(expected, rel=1e-9, abs=0)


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
    assert _timetrace_damage(np.int64(200)) == pytest.approx(_hand_damage_element_1300(), rel=1e-9, abs=0)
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


# --- Round 2 of the second reader's read (#5957) -----------------------------------------


def _keep_columns(indices):
    def edit(header, rows):
        return [header[i] for i in indices], [[row[i] for i in indices] for row in rows]
    return edit


def _set_field(column, value, row=0):
    def edit(header, rows):
        rows[row][header.index(column)] = value
        return header, rows
    return edit


def test_files_without_identity_columns_are_refused(tmp_path):
    """The reader's repro: Element and the four P1 columns only (zero-based 1, 5, 9, 13, 17).

    The original MinDraft/MaxDraft pair is the coordinate-mismatch case, so a
    pass here would be an unverified location match.
    """
    keep = _keep_columns([1, 5, 9, 13, 17])
    bare_min = _edit_fixture(MIN_DRAFT, tmp_path / "bare/min.txt", keep)
    bare_max = _edit_fixture(MAX_DRAFT, tmp_path / "bare/max.txt", keep)
    with pytest.raises(ValueError, match=r"lacks columns \['Superelement', 'X-coord\(1\)'"):
        _run(tmp_path, [bare_min, bare_max])


def test_file_without_superelement_column_is_refused(tmp_path):
    keep = _keep_columns(list(range(1, 18)))
    no_se_min = _edit_fixture(MIN_DRAFT, tmp_path / "nose/min.txt", keep)
    no_se_max = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "nose/max.txt", keep)
    with pytest.raises(ValueError, match=r"lacks columns \['Superelement'\]"):
        _run(tmp_path, [no_se_min, no_se_max])


@pytest.mark.parametrize(
    "column, value",
    [("Z-coord(3)", "N/A"), ("X-coord(1)", "nan"), ("Y-coord(4)", "inf"), ("Superelement", "N/A")],
)
def test_same_missing_identity_in_both_states_is_not_evaluated(tmp_path, column, value):
    """Matching N/A (or nonfinite) identities do not show the same location."""
    edit = _set_field(column, value)
    a = _edit_fixture(MIN_DRAFT, tmp_path / "ida/min.txt", edit)
    b = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "ida/max.txt", edit)
    rows = _run(tmp_path, [a, b])
    assert rows[1300.0]["status"].startswith("NOT_EVALUATED")
    assert "missing" in rows[1300.0]["status"] or "incomplete" in rows[1300.0]["status"]
    assert rows[1300.0]["lcf_damage"] == ""


def test_row_without_element_number_is_refused(tmp_path):
    a = _edit_fixture(MIN_DRAFT, tmp_path / "noel/min.txt", _set_field("Element", "N/A", row=1))
    with pytest.raises(ValueError, match="without a valid element number"):
        _run(tmp_path, [a, MAX_DRAFT_MATCHED])


@pytest.mark.parametrize("state_files", [[MIN_DRAFT, MAX_DRAFT_MATCHED], [MIN_DRAFT, MAX_DRAFT]])
def test_repeated_state_labels_are_refused(tmp_path, state_files):
    """The reader's repro: both labels 2-00. Before, the last file replaced the first:
    zero damage for the matched pair and a hidden mismatch for the original pair."""
    with pytest.raises(ValueError, match=r"labels must be distinct; repeated: \['2-00'\]"):
        _run(tmp_path, state_files, labels=["2-00", "2-00"])


def _drop_element(element):
    def edit(header, rows):
        return header, [row for row in rows if row[1] != element]
    return edit


@pytest.mark.parametrize("first", ["without", "with"])
def test_all_elements_of_every_state_are_reported(tmp_path, first):
    """An element absent from one state is reported once, whichever state is first."""
    without = _edit_fixture(MIN_DRAFT, tmp_path / "drop/min.txt", _drop_element("1300"))
    states = [without, MAX_DRAFT_MATCHED] if first == "without" else [MAX_DRAFT_MATCHED, without]
    rows = _run_raw(tmp_path, states)
    assert sorted(float(r["element"]) for r in rows) == [1300.0, 1488.0]
    row = next(r for r in rows if float(r["element"]) == 1300.0)
    assert row["status"].startswith("NOT_EVALUATED")
    assert "0 rows" in row["status"]


def test_element_twice_in_the_first_state_is_reported_once(tmp_path):
    def duplicate(header, rows):
        extra = list(rows[0])
        extra[0] = "R2"
        return header, rows + [extra]

    twice = _edit_fixture(MIN_DRAFT, tmp_path / "twice1/min.txt", duplicate)
    rows = _run_raw(tmp_path, [twice, MAX_DRAFT_MATCHED])
    assert sorted(float(r["element"]) for r in rows) == [1300.0, 1488.0]
    row = next(r for r in rows if float(r["element"]) == 1300.0)
    assert "2 rows" in row["status"]


def test_count_cycles_counts_an_iterator_like_its_list():
    """The reader's repro: an iterator was used up before the two-point check."""
    from_list, _ = TimeSeriesComponents().count_cycles([31.0132, 24.28715])
    from_iter, _ = TimeSeriesComponents().count_cycles(iter([31.0132, 24.28715]))
    assert len(from_iter) == 1
    assert from_iter.to_dict() == from_list.to_dict()


def test_count_cycles_accepts_numpy_int32():
    df, _ = TimeSeriesComponents().count_cycles(np.array([31, 24], dtype=np.int32))
    assert len(df) == 1
    assert df.loc[0, "range"] == 7.0 and df.loc[0, "count"] == 0.5


@pytest.mark.parametrize("series", [[5.0, 5.0, 5.0], np.array([5, 5, 5], dtype=np.int32)])
def test_count_cycles_drops_zero_ranges(series):
    """rainflow 3.2.0 emits a zero-range half cycle for [5, 5, 5]."""
    df, _ = TimeSeriesComponents().count_cycles(series)
    assert df.empty


def test_count_cycles_drops_a_zero_range_from_a_newer_rainflow(monkeypatch):
    """rainflow 3.3.0 emits (0, 5, 0.5, 0, 1) for [5, 5]; emulated here."""
    import digitalmodel.signal_processing.time_series.time_series_components as tsc

    monkeypatch.setattr(tsc.rainflow, "extract_cycles", lambda series: iter([(0.0, 5.0, 0.5, 0, 1)]))
    df, _ = TimeSeriesComponents().count_cycles([5.0, 5.0])
    assert df.empty


def test_equal_states_give_zero_damage_not_an_error():
    """A trace of equal stresses reached 0.0 ** -m before zero ranges were dropped."""
    cfg = FatigueAnalysis().get_default_timetrace_cfg()
    cfg["fatigue_data"]["io"] = str(DATA / "fatigue_data.csv")
    cfg["inputs"]["fatigue_curve"] = CURVE
    cfg["inputs"]["timetraces"] = [{"s_trace": [5.0, 5.0, 5.0], "n_traces": 200, "thickness": 15}]
    assert FatigueAnalysis().router(cfg)["fatigue_analysis"]["total_damage"] == 0.0


# --- Round 3 of the second reader's read (#5957) -----------------------------------------


def _trace_damage(s_trace, n_traces=200):
    cfg = FatigueAnalysis().get_default_timetrace_cfg()
    cfg["fatigue_data"]["io"] = str(DATA / "fatigue_data.csv")
    cfg["inputs"]["fatigue_curve"] = CURVE
    cfg["inputs"]["timetraces"] = [{"s_trace": s_trace, "n_traces": n_traces, "thickness": 15}]
    return FatigueAnalysis().router(cfg)["fatigue_analysis"]["total_damage"]


@pytest.mark.parametrize("dtype", [np.int16, np.int32, np.int64, np.float32])
def test_numpy_trace_damage_equals_the_list_damage(dtype):
    """The reader's repro: int16 200 x -200 wrapped to +25,536 and lost the peak.

    Two half cycles at 200 MPa (mean 100); 200 MPa is below the 10^4-cycle
    knee, so N = 10^12.1817 / 200^3 and damage = 200 x 200^3 / 10^12.1817.
    """
    expected = 200 * 200**3 / A_M3
    assert expected == pytest.approx(0.00105297966118, rel=1e-11, abs=0)
    assert _trace_damage([0, 200, 0]) == pytest.approx(expected, rel=1e-12, abs=0)
    assert _trace_damage(np.array([0, 200, 0], dtype=dtype)) == pytest.approx(expected, rel=1e-12, abs=0)


@pytest.mark.parametrize("dtype", [np.int16, np.int32])
def test_count_cycles_of_a_numpy_integer_peak(dtype):
    """int32 at 50,000: -2,500,000,000 wrapped to +1,794,967,296."""
    peak = 200 if dtype is np.int16 else 50_000
    df, _ = TimeSeriesComponents().count_cycles(np.array([0, peak, 0], dtype=dtype))
    assert df[["range", "mean", "count"]].to_dict("records") == [
        {"range": peak, "mean": peak / 2, "count": 0.5},
        {"range": peak, "mean": peak / 2, "count": 0.5},
    ]


@pytest.mark.parametrize(
    "series",
    [
        [5.0, math.nan, 5.0],
        [5.0, math.inf, 5.0],
        [5.0, -math.inf],
        np.array([5.0, np.nan, 5.0], dtype=np.float32),
        [5.0, 10**400, 5.0],
    ],
)
def test_count_cycles_refuses_a_nonfinite_sample(series):
    """A missing reading is no zero range: NaN compares false and gave zero damage."""
    with pytest.raises(ValueError, match="sample 1 is not finite"):
        TimeSeriesComponents().count_cycles(series)
    with pytest.raises(ValueError, match="sample 1 is not finite"):
        _trace_damage(series)


@pytest.mark.parametrize("bad", [None, "5", True, np.bool_(True), 1 + 2j])
def test_count_cycles_refuses_a_non_number(bad):
    with pytest.raises(TypeError, match="sample 1 is not a number"):
        TimeSeriesComponents().count_cycles([5.0, bad, 5.0])


@pytest.mark.parametrize("value", ["inf", "-inf", "1e400", "E1300"])
def test_nonfinite_or_text_element_number_is_refused(tmp_path, value):
    """The reader's repro: Element inf in row 0 of both states was evaluated at 2.0025e-08."""
    edit = _set_field("Element", value)
    a = _edit_fixture(MIN_DRAFT, tmp_path / "elinf/min.txt", edit)
    b = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "elinf/max.txt", edit)
    with pytest.raises(ValueError, match="without a valid element number"):
        _run_raw(tmp_path, [a, b])


@pytest.mark.parametrize(
    "method, column, value, hidden_damage",
    [
        # min: 25.6363 - 2.24001 = 23.39629 MPa; 100 x 23.39629^3 / 10^12.1817
        ("min", "P1(1)", "inf", 8.4283194444e-07),
        # max: 63.3149 - 35.0074 = 28.3075 MPa; 100 x 28.3075^3 / 10^12.1817
        ("max", "P1(2)", "-inf", 1.4928100423e-06),
        ("mean", "P1(3)", "inf", None),
        ("min", "P1(4)", "nan", None),
    ],
)
def test_nonfinite_nodal_stress_is_not_hidden_by_the_summary(tmp_path, method, column, value, hidden_damage):
    """Every P1 value is checked before the min, max or mean of the four nodes."""
    if hidden_damage is not None:
        # The damage the summary used to report: the finite nodes alone.
        maxdraft = list(MAX_DRAFT_P1)
        maxdraft[int(column[3]) - 1] = float(value)
        pick = min if method == "min" else max
        stress_range = abs(pick(MIN_DRAFT_P1) - pick(maxdraft)) * 1e-6
        assert 100 * stress_range**3 / A_M3 == pytest.approx(hidden_damage, rel=1e-9, abs=0)
    edited = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "p1inf/max.txt", _set_field(column, value))
    rows = _run(tmp_path, [MIN_DRAFT, edited], stress_method=method)
    assert rows[1300.0]["status"] == "NOT_EVALUATED: stress missing or nonfinite in a fatigue state"
    assert rows[1300.0]["lcf_damage"] == ""


# --- Round 4 of the second reader's read (#5957) -----------------------------------------


@pytest.mark.parametrize(
    "bad", [np.complex128(complex(5.0, math.nan)), np.complex64(5 + 2j), 5 + 0j, np.array(5 + 2j)]
)
def test_complex_sample_is_refused_with_warnings_nonfatal(bad):
    """The reader's repro: NumPy float() of a complex scalar warns and keeps 5,
    so [5, 5 + nan j, 5] counted as three fives and gave zero damage."""
    with warnings.catch_warnings():
        warnings.simplefilter("default")
        with pytest.raises(TypeError, match="sample 1 is not a number"):
            TimeSeriesComponents().count_cycles([5.0, bad, 5.0])
        with pytest.raises(TypeError, match="sample 1 is not a number"):
            _trace_damage([5.0, bad, 5.0])


_B = 2**53


@pytest.mark.parametrize(
    "trace",
    [
        [_B, _B + 1, _B],
        np.array([_B, _B + 1, _B], dtype=np.int64),
        np.array([2**64 - 2, 2**64 - 1, 2**64 - 2], dtype=np.uint64),
    ],
)
def test_integers_beyond_2_53_keep_their_cycle(trace):
    """The reader's repro: 2**53 and 2**53 + 1 are one binary64 value, so the two
    half cycles of range 1 vanished. Range 1 MPa on the m = 3 branch:
    damage = 200 x 2 x 0.5 x 1^3 / 10^12.1817."""
    expected = 200 * 1**3 / A_M3
    assert expected == pytest.approx(1.31622457648e-10, rel=1e-11, abs=0)
    df, _ = TimeSeriesComponents().count_cycles(trace)
    assert df[["range", "count"]].to_dict("records") == [{"range": 1, "count": 0.5}] * 2
    assert _trace_damage(trace) == pytest.approx(expected, rel=1e-12, abs=0)


def test_integer_without_exact_float_in_a_float_trace_is_refused():
    with pytest.raises(ValueError, match="sample 1 .* has no exact float"):
        TimeSeriesComponents().count_cycles([float(_B), _B + 1, float(_B)])


def test_element_numbers_beyond_2_53_stay_distinct(tmp_path):
    """The reader's repro: both ids became 9007199254740992.0 and were evaluated
    as one location at 2.0025e-08; each is absent from one state."""
    a = _edit_fixture(MIN_DRAFT, tmp_path / "big/min.txt", _set_field("Element", str(_B)))
    b = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "big/max.txt", _set_field("Element", str(_B + 1)))
    rows = {r["element"]: r for r in _run_raw(tmp_path, [a, b])}
    assert set(rows) == {str(_B), str(_B + 1), "1488"}
    for element in (str(_B), str(_B + 1)):
        assert rows[element]["status"].startswith("NOT_EVALUATED")
        assert "0 rows" in rows[element]["status"]
        assert rows[element]["lcf_damage"] == ""


@pytest.mark.parametrize("value", ["1300.0000000000001", "1300.5", "1.3e3"])
def test_fractional_or_exponent_element_number_is_refused(tmp_path, value):
    """'1300.0000000000001' read as the float 1300.0 and matched element 1300."""
    b = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "frac/max.txt", _set_field("Element", value))
    with pytest.raises(ValueError, match="without a valid element number"):
        _run_raw(tmp_path, [MIN_DRAFT, b])


def test_element_number_with_a_zero_fraction_is_the_whole_number(tmp_path):
    b = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "zero/max.txt", _set_field("Element", "1300.0"))
    rows = _run(tmp_path, [MIN_DRAFT, b])
    assert rows[1300.0]["status"] == "evaluated"
    assert float(rows[1300.0]["lcf_damage"]) == pytest.approx(
        _hand_damage_element_1300(cycles_per_trace=0.5), rel=1e-9, abs=0
    )


@pytest.mark.parametrize("value", ["inf", "nan", "-Infinity"])
def test_nonfinite_superelement_in_a_text_row_is_not_evaluated(tmp_path, value):
    """The reader's repro: an extra text field kept the rows as text, the column
    stayed unparsed and two 'inf' superelements compared equal (2.0025e-08)."""
    def edit(header, rows):
        rows[0][header.index("Superelement")] = value
        return header + ["Zone"], [row + ["A"] for row in rows]

    a = _edit_fixture(MIN_DRAFT, tmp_path / "seinf/min.txt", edit)
    b = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "seinf/max.txt", edit)
    rows = _run(tmp_path, [a, b])
    assert rows[1300.0]["status"] == "NOT_EVALUATED: superelement missing in state 2-00"
    assert rows[1300.0]["lcf_damage"] == ""


def test_text_field_in_a_row_does_not_unparse_the_coordinates(tmp_path):
    """A Zone column of text leaves the numeric columns parsed: same damage as without it."""
    def edit(header, rows):
        return header + ["Zone"], [row + ["A"] for row in rows]

    a = _edit_fixture(MIN_DRAFT, tmp_path / "zone/min.txt", edit)
    b = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "zone/max.txt", edit)
    rows = _run(tmp_path, [a, b])
    assert rows[1300.0]["status"] == "evaluated"
    assert float(rows[1300.0]["lcf_damage"]) == pytest.approx(
        _hand_damage_element_1300(cycles_per_trace=0.5), rel=1e-9, abs=0
    )


def test_row_with_more_fields_than_the_header_is_refused(tmp_path):
    def edit(header, rows):
        rows[0].append("extra")
        return header, rows

    a = _edit_fixture(MIN_DRAFT, tmp_path / "wide/min.txt", edit)
    with pytest.raises(ValueError, match="line 7 has 19 fields; the header has 18"):
        _run_raw(tmp_path, [a, MAX_DRAFT_MATCHED])


def test_file_without_element_column_is_refused(tmp_path):
    keep = _keep_columns([0] + list(range(2, 18)))
    a = _edit_fixture(MIN_DRAFT, tmp_path / "noelcol/min.txt", keep)
    b = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "noelcol/max.txt", keep)
    with pytest.raises(ValueError, match=r"lacks columns \['Element'\]"):
        _run_raw(tmp_path, [a, b])


# --- Round 5 of the second reader's read (#5957) -----------------------------------------


def _with_surface(src, dst, surface):
    """Copy an Xtract fixture with its 'Shell surface' preamble line set (None drops it)."""
    lines = src.read_text(encoding="utf-8").splitlines()
    assert lines[3] == "Shell surface : Lower"
    if surface is None:
        lines[3] = ""
    else:
        lines[3] = f"Shell surface : {surface}"
    dst.parent.mkdir(parents=True, exist_ok=True)
    dst.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return dst


def test_opposite_shell_surfaces_are_not_evaluated(tmp_path):
    """The reader's repro: Upper in one state, Lower in the other gave the
    lower/lower damage 2.0025e-08; the range then crosses the plate thickness."""
    upper = _with_surface(MAX_DRAFT_MATCHED, tmp_path / "upper/max.txt", "Upper")
    rows = _run(tmp_path, [MIN_DRAFT, upper])
    assert rows[1300.0]["status"] == (
        "NOT_EVALUATED: shell surface differs between states 2-00 (Lower) and 2-01 (Upper)"
    )
    assert rows[1300.0]["lcf_damage"] == ""


def test_same_upper_surface_is_evaluated(tmp_path):
    a = _with_surface(MIN_DRAFT, tmp_path / "up2/min.txt", "Upper")
    b = _with_surface(MAX_DRAFT_MATCHED, tmp_path / "up2/max.txt", "Upper")
    rows = _run(tmp_path, [a, b])
    assert rows[1300.0]["status"] == "evaluated"
    assert float(rows[1300.0]["lcf_damage"]) == pytest.approx(
        _hand_damage_element_1300(cycles_per_trace=0.5), rel=1e-9, abs=0
    )


def test_unstated_shell_surface_is_not_evaluated(tmp_path):
    a = _with_surface(MIN_DRAFT, tmp_path / "nosurf/min.txt", None)
    b = _with_surface(MAX_DRAFT_MATCHED, tmp_path / "nosurf/max.txt", None)
    rows = _run(tmp_path, [a, b])
    assert rows[1300.0]["status"] == "NOT_EVALUATED: shell surface not stated in state 2-00"
    assert rows[1300.0]["lcf_damage"] == ""


@pytest.mark.parametrize(
    "column, first, second, reason",
    [
        ("Superelement", "1_2", "12", "superelement differs"),
        ("Superelement", "12", "12.0", "superelement differs"),
        ("X-coord(1)", "9007199254740992", "9007199254740993", "nodal coordinates differ"),
        ("X-coord(1)", "301.9", "301.90000000000001", "nodal coordinates differ"),
    ],
)
def test_distinct_location_tokens_are_not_evaluated(tmp_path, column, first, second, reason):
    """The reader's repro: Decimal drops underscores, and binary64 joins the two
    integers and the two decimals, so each pair gave the evaluated 2.0025e-08."""
    a = _edit_fixture(MIN_DRAFT, tmp_path / "tok/min.txt", _set_field(column, first))
    b = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "tok/max.txt", _set_field(column, second))
    rows = _run(tmp_path, [a, b])
    assert rows[1300.0]["status"].startswith(f"NOT_EVALUATED: {reason} between states 2-00")
    assert rows[1300.0]["lcf_damage"] == ""


def test_equal_coordinate_values_in_other_spellings_match(tmp_path):
    """301.9, 301.90 and 3.019e2 are one decimal value: the element is evaluated."""
    b = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "spell/max.txt", _set_field("X-coord(1)", "3.019e2"))
    b = _edit_fixture(b, tmp_path / "spell/max2.txt", _set_field("X-coord(2)", "301.90"))
    rows = _run(tmp_path, [MIN_DRAFT, b])
    assert rows[1300.0]["status"] == "evaluated"


@pytest.mark.parametrize("value", ["30_1.9", "0x12d", "\u0663\u0660\u0661.9"])
def test_unsupported_coordinate_spelling_is_incomplete(tmp_path, value):
    """Underscores, hex and non-ASCII digits are no plain decimal coordinate."""
    edit = _set_field("X-coord(1)", value)
    a = _edit_fixture(MIN_DRAFT, tmp_path / "odd/min.txt", edit)
    b = _edit_fixture(MAX_DRAFT_MATCHED, tmp_path / "odd/max.txt", edit)
    rows = _run(tmp_path, [a, b])
    assert rows[1300.0]["status"] == "NOT_EVALUATED: nodal coordinates incomplete in state 2-00"
    assert rows[1300.0]["lcf_damage"] == ""


def test_zero_dimensional_integer_arrays_keep_their_cycle():
    """The reader's repro: float() of a 0-D int64 array rounded 2**53 + 1 to
    2**53 and gave 0.0; the same integers in one vector give 200 / 10^12.1817."""
    expected = 200 * 1**3 / A_M3
    trace = [np.array(x, dtype=np.int64) for x in (_B, _B + 1, _B)]
    assert _trace_damage(trace) == pytest.approx(expected, rel=1e-12, abs=0)
    assert _trace_damage(np.array([_B, _B + 1, _B], dtype=np.int64)) == pytest.approx(
        expected, rel=1e-12, abs=0
    )


@pytest.mark.parametrize("bad", [np.array(True), np.array("5"), np.array([1, 2])])
def test_array_wrapped_non_numbers_are_refused(bad):
    """[0, np.array(True), 0] gave 1.3162e-10 and [5, np.array('5'), 5] gave 0.0."""
    with pytest.raises(TypeError, match="sample 1 is"):
        TimeSeriesComponents().count_cycles([5.0, bad, 5.0])
    with pytest.raises(TypeError, match="sample 1 is"):
        _trace_damage([0, bad, 0])


def test_exact_float_integer_beyond_2_53_mixes_with_floats():
    """2**53 + 2 has an exact float: range 2, two halves, 200 x 2^3 / 10^12.1817."""
    expected = 200 * 2**3 / A_M3
    assert expected == pytest.approx(1.0529796611822412e-09, rel=1e-12, abs=0)
    assert _trace_damage([float(_B), _B + 2, float(_B)]) == pytest.approx(expected, rel=1e-12, abs=0)


@pytest.mark.parametrize("surface", ["N/A", "nan", "inf", "unknown", "Lower\nShell surface : Upper"])
def test_ambiguous_or_invalid_surface_cannot_identify_a_location(tmp_path, surface):
    # Use the spare preamble line for a second, contradictory surface.
    def copy(src, name):
        text = src.read_text(encoding="utf-8")
        value = surface + ("" if "\n" in surface else "\n")
        dst = tmp_path / name
        dst.write_text(text.replace("Lower\n\n", value + "\n"), encoding="utf-8")
        return dst

    row = _run(tmp_path, [copy(MIN_DRAFT, "a.txt"), copy(MAX_DRAFT_MATCHED, "b.txt")])[1300]
    assert row["status"].startswith("NOT_EVALUATED: shell surface")
    assert row["lcf_damage"] == ""


@pytest.mark.parametrize("selector", [True, np.bool_(True)])
def test_boolean_does_not_select_element_one(tmp_path, selector):
    files = [
        _edit_fixture(src, tmp_path / f"{i}.txt", _set_field("Element", "1"))
        for i, src in enumerate([MIN_DRAFT, MAX_DRAFT_MATCHED])
    ]
    cfg = _cfg(files)
    cfg["inputs"]["files"]["locations"]["element"]["data"] = [{"element": selector}]
    cfg["Analysis"] = {"result_folder": str(tmp_path), "file_name": "case"}
    with pytest.raises(ValueError, match="element number"):
        ShipFatigueAnalysis().router(cfg)


def test_empty_fatigue_states_are_refused_before_reading(tmp_path):
    with pytest.raises(ValueError, match="at least two fatigue states"):
        _run(tmp_path, [])


@pytest.mark.parametrize("trace", [[], [0], iter([1])])
def test_damage_requires_two_readings(trace):
    with pytest.raises(ValueError, match="at least two"):
        _trace_damage(trace)


@pytest.mark.parametrize("trace", [b"565", [5, bytearray(b"5"), 5], [5, np.timedelta64(5, "ns"), 5]])
def test_non_stress_values_cannot_be_counted_as_numbers(trace):
    with pytest.raises(TypeError, match="time series"):
        TimeSeriesComponents().count_cycles(trace)


def test_decimal_integer_peak_is_not_rounded_away():
    assert _trace_damage([_B, Decimal(_B + 1), _B]) == pytest.approx(200 / A_M3, rel=1e-12, abs=0)


@pytest.mark.parametrize("trace", [[-1e308, 1e308], [1e308, 1.1e308], [0, 1e-190, 0]])
def test_unrepresentable_rainflow_arithmetic_is_refused(trace):
    with pytest.raises(ValueError, match="rainflow"):
        TimeSeriesComponents().count_cycles(trace)


@pytest.mark.parametrize("peak, repeats", [(1e6, 1e308), (1e-102, 1), (1e308, 1)])
def test_unrepresentable_fatigue_result_is_refused(peak, repeats):
    with pytest.raises(ValueError, match="damage|cycles to failure"):
        _trace_damage([0, peak, 0], n_traces=repeats)


def test_negative_count_cannot_underflow_to_zero():
    with pytest.raises(ValueError, match="n_traces"):
        _timetrace_damage(Decimal("-1e-400"))


@pytest.mark.parametrize("trace", [[True, 5], ["5", 5], [0, 1, 0]])
def test_direct_ship_trace_requires_one_real_stress_per_state(trace):
    cfg = _cfg([MIN_DRAFT, MAX_DRAFT_MATCHED])
    row = {"element": 1300, "stress_timetrace": trace, "identity_problem": None}
    output = [{None: {"status": "Pass", "element": [row]}}]
    with pytest.raises((TypeError, ValueError), match="stress_timetrace"):
        ShipFatigueAnalysis().get_lcf_timetrace_rainflow_and_fatigue_damage_P1_fast(cfg, output)


def test_decimal_samples_cannot_lose_a_reversal():
    with pytest.raises(ValueError, match="precision"):
        _trace_damage([Decimal(1), Decimal("1.00000000000000001"), Decimal(1)])


def test_all_decimal_integers_keep_unit_range():
    assert _trace_damage([Decimal(x) for x in (_B, _B + 1, _B)]) == pytest.approx(
        200 / A_M3, rel=1e-12, abs=0
    )


def test_empty_timetrace_collection_is_not_zero_damage():
    cfg = _cfg([MIN_DRAFT, MAX_DRAFT_MATCHED])
    cfg["inputs"].update(fatigue_curve=CURVE, timetraces=[])
    with pytest.raises(ValueError, match="timetraces"):
        FatigueAnalysis().damage_from_timetrace(cfg)


@pytest.mark.parametrize("peak", ["0.00000000000000001", "9007199254740993", "1e-400"])
def test_p1_decimal_text_cannot_silently_lose_a_range(tmp_path, peak):
    def state(src, name, value):
        def edit(header, rows):
            for i in (5, 9, 13, 17):
                rows[0][i] = value
            return header, rows

        return _edit_fixture(src, tmp_path / name, edit)

    a = state(MIN_DRAFT, "a.txt", str(_B) if peak == str(_B + 1) else "0")
    b = state(MAX_DRAFT_MATCHED, "b.txt", peak)
    row = _run(tmp_path, [a, b], stress_unit="MPa")[1300]
    if peak == "0.00000000000000001":
        assert float(row["lcf_damage"]) == pytest.approx(100 * 1e-51 / A_M3, rel=1e-12, abs=0)
    else:
        assert row["status"].startswith("NOT_EVALUATED")
        assert row["lcf_damage"] == ""
