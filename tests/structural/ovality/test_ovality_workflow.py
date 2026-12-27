from pathlib import Path

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.engine import engine


def test_pipe_ovality_workflow_writes_geometry_check_next_to_input(tmp_path):
    cfg = {
        "basename": "pipe_ovality",
        "pipe_ovality": {
            "nominal_OD": 323.85,
            "max_OD": 325.0,
            "min_OD": 322.7,
            "allowable": 0.03,
            "output_dir": "results",
        },
        "default": {"log_level": "INFO", "config": {"overwrite": {"output": True}}},
    }
    input_path = tmp_path / "case.yml"
    input_path.write_text(yaml.safe_dump(cfg, sort_keys=False))

    result = engine(inputfile=str(input_path))

    summary = result["pipe_ovality"]
    results_csv = Path(summary["results_csv"])
    table = pd.read_csv(results_csv)

    expected_out_of_roundness = (325.0 - 322.7) / 323.85
    assert (
        results_csv.resolve() == (tmp_path / "results" / "case_ovality.csv").resolve()
    )
    assert summary["out_of_roundness"] == pytest.approx(expected_out_of_roundness)
    assert summary["ovality_percent"] == pytest.approx(
        expected_out_of_roundness * 100.0
    )
    assert summary["passes"] is True
    assert len(table) == 1
    assert table.loc[0, "out_of_roundness"] == pytest.approx(expected_out_of_roundness)


def test_updated_fraction_on_rerun(tmp_path):
    from digitalmodel.structural.ovality.workflow import router

    cfg = {"pipe_ovality": {"nominal_OD": 100, "ovality_fraction": .02,
                            "allowable": .03, "output_dir": str(tmp_path)}}
    first = router(cfg)["pipe_ovality"]
    assert first["passes"] and first["max_OD"] == 101
    first["ovality_fraction"] = .04
    second = router(cfg)["pipe_ovality"]
    assert not second["passes"]
    assert (second["max_OD"], second["min_OD"]) == (102, 98)
    assert pd.read_csv(first["results_csv"]).loc[0, "ovality_percent"] == 4


def _measured_result(tmp_path):
    from digitalmodel.structural.ovality.workflow import router

    cfg = {"pipe_ovality": {"nominal_OD": 100, "max_OD": 102, "min_OD": 98,
                            "allowable": .03, "output_dir": str(tmp_path)}}
    return cfg, router(cfg)["pipe_ovality"]


def test_conflicting_rerun_measurements_rejected(tmp_path):
    # Review round 2, point 1: (103 - 97) / 100 = 6 % FAIL, not 2 % PASS.
    from digitalmodel.structural.ovality.workflow import router

    cfg, first = _measured_result(tmp_path)
    assert first["out_of_roundness"] == pytest.approx(.04)
    first.update(max_OD=103, min_OD=97, ovality_fraction=.02)
    with pytest.raises(ValueError, match="conflict|agree"):
        router(cfg)


def test_new_measurements_only_on_rerun(tmp_path):
    from digitalmodel.structural.ovality.workflow import router

    cfg, first = _measured_result(tmp_path)
    first.update(max_OD=103, min_OD=97)
    second = router(cfg)["pipe_ovality"]
    assert second["out_of_roundness"] == pytest.approx(.06)
    assert not second["passes"]


def test_fraction_only_rerun_after_measurement(tmp_path):
    from digitalmodel.structural.ovality.workflow import router

    cfg, first = _measured_result(tmp_path)
    first["ovality_fraction"] = .02
    second = router(cfg)["pipe_ovality"]
    assert (second["max_OD"], second["min_OD"]) == (101, 99)
    assert second["passes"]


def test_first_run_conflict_and_agreement(tmp_path):
    from digitalmodel.structural.ovality.workflow import router

    base = {"nominal_OD": 100, "max_OD": 102, "min_OD": 98, "output_dir": str(tmp_path)}
    with pytest.raises(ValueError, match="agree"):
        router({"pipe_ovality": {**base, "ovality_fraction": .02}})
    agreed = router({"pipe_ovality": {**base, "ovality_fraction": .04}})["pipe_ovality"]
    assert agreed["out_of_roundness"] == pytest.approx(.04)


@pytest.mark.parametrize("bad", [float("nan"), True, np.bool_(False), "0.02",
                                 np.timedelta64(1, "s"), 1 + 0j, float("inf")])
def test_unusual_fraction_rejected(tmp_path, bad):
    from digitalmodel.structural.ovality.workflow import router

    with pytest.raises(ValueError):
        router({"pipe_ovality": {"nominal_OD": 100, "ovality_fraction": bad,
                                 "output_dir": str(tmp_path)}})


def test_numpy_integer_diameters(tmp_path):
    from digitalmodel.structural.ovality.workflow import router

    result = router({"pipe_ovality": {"nominal_OD": np.int32(100), "max_OD": np.int32(102),
                                      "min_OD": np.int64(98), "output_dir": str(tmp_path)}})
    assert result["pipe_ovality"]["out_of_roundness"] == pytest.approx(.04)


def test_updated_diameters_keeping_spread_rejected(tmp_path):
    # Review round 3, point 1: (102.5 - 98.5) / 100 = 4 % FAIL, not 2 % PASS.
    from digitalmodel.structural.ovality.workflow import router

    cfg, first = _measured_result(tmp_path)
    first.update(max_OD=102.5, min_OD=98.5, ovality_fraction=.02)
    with pytest.raises(ValueError, match="agree"):
        router(cfg)


def test_updated_diameters_alone_keeping_spread(tmp_path):
    from digitalmodel.structural.ovality.workflow import router

    cfg, first = _measured_result(tmp_path)
    first.update(max_OD=102.5, min_OD=98.5)
    second = router(cfg)["pipe_ovality"]
    assert second["out_of_roundness"] == pytest.approx(.04)
    assert not second["passes"]


def test_returned_block_without_record_refuses_conflict(tmp_path):
    from digitalmodel.structural.ovality.workflow import router

    cfg, first = _measured_result(tmp_path)
    del first["returned_values"]
    first["ovality_fraction"] = .02
    with pytest.raises(ValueError, match="agree"):
        router(cfg)


@pytest.mark.parametrize("record", [{"max_OD": 102, "min_OD": 98},
                                    {"max_OD": 102, "min_OD": float("nan"), "out_of_roundness": .04},
                                    [102, 98, .04]])
def test_malformed_returned_record_rejected(tmp_path, record):
    from digitalmodel.structural.ovality.workflow import router

    cfg, first = _measured_result(tmp_path)
    first["returned_values"] = record
    with pytest.raises(ValueError, match="returned_values"):
        router(cfg)


def test_conflicting_fraction_aliases_rejected(tmp_path):
    # Review round 3, point 2: out_of_roundness 0.04 and ovality 0.02 disagree.
    from digitalmodel.structural.ovality.workflow import router

    with pytest.raises(ValueError, match="supply one fraction"):
        router({"pipe_ovality": {"nominal_OD": 100, "allowable": .03, "out_of_roundness": .04,
                                 "ovality": .02, "output_dir": str(tmp_path)}})
    assert not list(tmp_path.iterdir())


def test_agreeing_fraction_aliases_accepted(tmp_path):
    from digitalmodel.structural.ovality.workflow import router

    result = router({"pipe_ovality": {"nominal_OD": 100, "allowable": .03, "out_of_roundness": .04,
                                      "ovality": np.float64(.04), "ovality_fraction": .04,
                                      "output_dir": str(tmp_path)}})["pipe_ovality"]
    assert result["ovality_percent"] == pytest.approx(4) and not result["passes"]


def test_edited_out_of_roundness_on_rerun_counts(tmp_path):
    from digitalmodel.structural.ovality.workflow import router

    cfg, first = _measured_result(tmp_path)
    first.update(out_of_roundness=.02, ovality=.04)
    with pytest.raises(ValueError, match="supply one fraction"):
        router(cfg)
    first.pop("ovality")
    second = router(cfg)["pipe_ovality"]
    assert (second["max_OD"], second["min_OD"]) == (101, 99) and second["passes"]


def test_rerun_without_diameters_uses_returned_fraction(tmp_path):
    from digitalmodel.structural.ovality.workflow import router

    cfg, first = _measured_result(tmp_path)
    del first["max_OD"], first["min_OD"]
    second = router(cfg)["pipe_ovality"]
    assert second["out_of_roundness"] == pytest.approx(.04) and not second["passes"]
