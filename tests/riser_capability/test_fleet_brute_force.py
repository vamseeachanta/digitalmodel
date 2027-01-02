"""Fleet brute-force riser study: case matrix, committed results and the report."""

import importlib
import math
from pathlib import Path
import sys

import numpy as np
import pandas as pd
import pytest

ROOT = Path(__file__).resolve().parents[2]
FOLDER = ROOT / "scripts/riser_capability/fleet_brute_force"
DATA = ROOT / "data/riser_fleet_study"


@pytest.fixture(scope="module")
def study():
    """Import the study scripts as a package, without leaving the path changed."""
    sys.path.insert(0, str(FOLDER.parent))
    try:
        names = ("matrix", "tools", "run", "report")
        yield {n: importlib.import_module(f"fleet_brute_force.{n}") for n in names}
    finally:
        sys.path.remove(str(FOLDER.parent))


@pytest.fixture(scope="module")
def cases(study):
    return study["matrix"].build_cases()


@pytest.fixture(scope="module")
def table():
    return pd.read_parquet(DATA / "results.parquet")


def test_matrix_respects_every_rig_rating(cases):
    rigs = pd.read_csv(DATA / "rigs.csv").set_index("host_id")
    drilling = [c for c in cases if c["family"] == "drilling"]
    assert {c["host_id"] for c in drilling} == set(rigs.index)
    for case in drilling:
        rating = rigs.rating_ft[case["host_id"]]
        if math.isnan(rating):
            assert case["water_depth_m"] is None
        else:
            assert case["water_depth_m"] <= round(rating * 0.3048, 1)
    assert len({c["case_id"] for c in cases}) == len(cases)


def test_no_rig_or_project_name_is_published(table):
    """The parquet file is not readable by the identifier gate, so its columns are pinned here."""
    for name in ("rigs.csv", "hosts.csv", "rig-summary.csv"):
        assert not [c for c in pd.read_csv(DATA / name).columns if "name" in c or "operator" in c or "url" in c]
    assert not [c for c in table.columns if "name" in c or "operator" in c]
    assert table.host_id.str.fullmatch(r"[RH]\d{3}|G-(fpso|semi|spar|tlp)").all()


def test_every_case_has_a_result_row(cases, table):
    assert set(table.case_id) == {c["case_id"] for c in cases}
    assert (table.status == "exception").sum() == 0
    stopped = table[table.status.isin(["escalate", "missing_input", "out_of_range", "not_implemented"])]
    assert stopped.reason.str.len().min() > 0


def test_flexible_touchdown_reports_missing_fatigue_inputs(study):
    tools = study["tools"]
    row = tools.guarded(tools.touchdown_fatigue, {"pipe": "flex-10in"}, {}, {})
    assert row["status"] == "missing_input"
    assert row["reason"] == "data/flexible_pipe provides neither S-N data nor layer stress factors"


def test_touchdown_rejects_invalid_measurements_before_arithmetic(study):
    tools = study["tools"]
    sea = {"hs_m": np.int32(3), "return_period_yr": np.int32(1)}
    case = {"pipe": "10in", "riser_type": "SCR", "host_type": "fpso",
            "tp_s": np.int32(10), "long_term": sea}
    line = {"od": tools.study()["production"]["pipes"]["10in"]["outer_diameter_m"]}
    settings = {"water_depth_m": np.int32(1000), "grounded_length_m": np.int32(500),
                "submerged_weight_n_m": np.int32(500), "hangoff_angle_deg": np.int32(12)}
    keep = {"mean": {}, "settings": settings}
    assert tools.touchdown_fatigue(case, line, keep)["status"] in {"pass", "fail"}
    for inputs, fields in ((line, ["od"]), (case, ["tp_s"]), (sea, list(sea)), (settings, list(settings))):
        for field in fields:
            original = inputs[field]
            for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                        np.datetime64("2026-01-01"), 1 + 0j, "bad", 0):
                inputs[field] = bad
                row = tools.guarded(tools.touchdown_fatigue, case, line, keep)
                assert row["status"] == "out_of_range" and field in row["reason"], (field, bad, row)
            inputs[field] = original


def test_sample_of_cases_reproduces_the_committed_rows(study, cases, table):
    """Re-run cases spread over the matrix; pins results to the code in this checkout."""
    families = {f: [c for c in cases if c["family"] == f] for f in ("drilling", "production", "workover")}
    sample = [rows[i * len(rows) // n] for f, n in (("drilling", 8), ("production", 8), ("workover", 2))
              for rows in [families[f]] for i in range(n)]
    committed = table.set_index(["case_id", "tool"])
    for case in sample:
        inputs = study["run"].tool_inputs(case)
        _, outcome, _ = study["run"].evaluate((study["run"].digest(inputs), inputs))
        for tool, row in outcome.items():
            old = committed.loc[(case["case_id"], tool)]
            assert old.status == row["status"], (case["case_id"], tool)
            assert old.inputs_sha256 == study["run"].digest(inputs)
            if row["utilisation"] is not None and math.isfinite(row["utilisation"]):
                assert old.utilisation == pytest.approx(row["utilisation"], rel=1e-6, abs=1e-12)


def test_varying_tension_angle_matches_a_beam_solution(study, table):
    """The report's main finding rests on this formula: check it against a numerical beam."""
    from scipy.integrate import solve_bvp

    case = "R002-MDR-2500m-west_africa_swell-mud1200-foam0-uniform"
    rows = table[table.case_id == case].set_index("tool")
    static, stack = rows.loc["drilling_riser.static_response"], rows.loc["drilling_riser.stackup"]
    length, offset = 2500.0, 0.02 * 2500.0
    stiffness = 207e9 * math.pi / 64 * (0.5334**4 - 0.4953**4)
    load = 0.5 * 1025 * 1.2 * 0.5334 * 0.9**2
    low, high = stack.bottom_tension_kn * 1000, stack.top_tension_kn * 1000

    def slope(z, y):
        tension = low + (high - low) * z / length
        return np.vstack([y[1], y[2] / stiffness, y[3] + tension * y[1], np.full_like(z, load)])

    grid = np.concatenate([[0], np.geomspace(0.01, length / 2, 300), length - np.geomspace(length / 2, 0.01, 300)[1:], [length]])
    guess = np.vstack([offset * grid / length, np.full_like(grid, offset / length), 0 * grid, 0 * grid])
    beam = solve_bvp(slope, lambda a, b: np.array([a[0], b[0] - offset, a[2], b[2]]), grid, guess, tol=1e-6, max_nodes=100000)
    assert beam.status == 0
    angle = math.degrees(math.atan(beam.y[1][0]))
    assert static.lower_angle_varying_tension_deg == pytest.approx(angle, rel=0.03)
    # Revision 3 (#4860): the tool itself solves the varying-tension beam; it
    # reports the slope in radians as degrees (small-angle model), not atan.
    assert static.lower_angle_deg == pytest.approx(math.degrees(beam.y[1][0]), rel=1e-3)
    assert angle / static.lower_angle_constant_tension_deg > 2.0


def test_report_and_summaries_match_the_result_table(study, table):
    import json

    manifest = json.loads((DATA / "manifest.json").read_text(encoding="utf-8"))
    assert manifest["tool_runs"] == len(table)
    assert manifest["cases"] == table.case_id.nunique()
    for path, text in study["report"].outputs(table, manifest).items():
        assert path.read_text(encoding="utf-8") == text, path.name


def test_an_empty_selection_is_an_error(study, table):
    with pytest.raises(ValueError, match="empty selection"):
        study["report"].some(table[table.tool == "no such tool"])
