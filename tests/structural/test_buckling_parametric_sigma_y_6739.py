# ABOUTME: #6739 - the parametric plate sweep carries a nonzero sigma_y as not evaluated.
# ABOUTME: Rows, cases.csv, results.json and curves flag it; no utilization changes.
"""check_plate_buckling has no biaxial interaction, so a nonzero sigma_y is
listed in ``BucklingResult.not_evaluated``. The sweep rows and curves used to
drop that flag and read as a full pass (#6739)."""

import json
import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.buckling_parametric import (
    BucklingSweepConfig,
    run_sweep,
    utility_curves,
    write_outputs,
)


def _cfg(load_cases):
    return BucklingSweepConfig(
        thicknesses=[12.0],
        widths=[800.0],
        plate_lengths=[2400.0],
        load_cases=load_cases,
        grades=["AH36"],
        gamma_m=1.15,
    )


def test_rows_flag_nonzero_sigma_y_and_keep_utilization():
    rows = run_sweep(_cfg([(120.0, 0.0, 0.0), (120.0, 60.0, 0.0)]))
    assert rows[0]["not_evaluated"] == ""
    assert rows[1]["not_evaluated"] == "sigma_y"
    # No number changes: sigma_y still does not enter the utilization.
    assert rows[0]["utilization"] == rows[1]["utilization"]
    assert rows[0]["status"] == rows[1]["status"]


def test_tiny_sigma_y_is_preserved_and_flagged():
    rows = run_sweep(_cfg([(120.0, 0.001, 0.0)]))
    assert rows[0]["sigma_y"] == 0.001
    assert rows[0]["not_evaluated"] == "sigma_y"


def test_numpy_integer_sigma_y_is_flagged():
    rows = run_sweep(_cfg([(np.int32(120), np.int32(60), np.int32(0))]))
    assert rows[0]["not_evaluated"] == "sigma_y"


@pytest.mark.parametrize(
    "bad", [float("nan"), float("inf"), True, np.bool_(True), None, "60", 1j]
)
def test_bad_sigma_y_is_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        run_sweep(_cfg([(120.0, bad, 0.0)]))
    with pytest.raises((TypeError, ValueError)):
        utility_curves(_cfg([(120.0, 0.0, 0.0)]), ref_load=(120.0, bad, 0.0))


def test_curves_flag_nonzero_reference_sigma_y():
    cfg = _cfg([(120.0, 0.0, 0.0)])
    plain = utility_curves(cfg, ref_load=(120.0, 0.0, 0.0))
    biaxial = utility_curves(cfg, ref_load=(120.0, 60.0, 0.0))
    assert plain["reference"]["not_evaluated"] == []
    assert biaxial["reference"]["not_evaluated"] == ["sigma_y"]
    assert (
        plain["grades"]["AH36"]["utilization"]
        == biaxial["grades"]["AH36"]["utilization"]
    )


def test_outputs_carry_flag_to_csv_and_json(tmp_path):
    cfg = _cfg([(120.0, 0.0, 0.0), (120.0, 60.0, 0.0)])
    rows = run_sweep(cfg)
    paths = write_outputs(rows, utility_curves(cfg), tmp_path)
    df = pd.read_csv(paths["cases_csv"], keep_default_na=False)
    assert list(df["not_evaluated"]) == ["", "sigma_y"]
    payload = json.loads(paths["results_json"].read_text())
    assert [r["not_evaluated"] for r in payload["lookup"]] == ["", "sigma_y"]
    assert payload["meta"]["n_not_evaluated"] == 1
    assert all(math.isfinite(r["utilization"]) for r in payload["lookup"])


def test_index_keeps_evaluated_and_unevaluated_loads_distinct(tmp_path):
    cfg = _cfg([(100, 0, 0), (100, 0.004, 0)])
    paths = write_outputs(run_sweep(cfg), utility_curves(cfg), tmp_path)
    data = json.loads(paths["results_json"].read_text())
    assert len(data["index"]) == len(data["index_status"]) == 2
    assert [r["sigma_y"] for r in data["lookup"]] == [0, 0.004]
