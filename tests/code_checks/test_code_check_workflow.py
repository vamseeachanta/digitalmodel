import math
from pathlib import Path

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.engine import engine
from digitalmodel.code_checks.workflow import router


def test_api_rp_2rd_code_check_workflow_writes_results_and_summary(tmp_path):
    cfg = {
        "basename": "code_check",
        "code_check": {
            "code": "api-rp-2rd",
            "inputs": {
                "outer_diameter": 0.2731,
                "wall_thickness": 0.0254,
                "smys": 448e6,
                "smts": 531e6,
                "design_factor": 0.67,
                "temperature_derating": 1.0,
                "arc_lengths": [0.0, 50.0, 100.0],
                "effective_tension_kN": [900.0, 1200.0, 1500.0],
                "bending_moment_kNm": [120.0, 180.0, 220.0],
                "pressure_diff_MPa": [0.0, 1.0, 2.0],
            },
            "output_dir": "results",
        },
        "default": {"log_level": "INFO", "config": {"overwrite": {"output": True}}},
    }
    input_path = tmp_path / "case.yml"
    input_path.write_text(yaml.safe_dump(cfg, sort_keys=False))

    result = engine(inputfile=str(input_path))

    summary = result["code_check"]
    results_csv = Path(summary["results_csv"])
    table = pd.read_csv(results_csv)

    assert results_csv.resolve() == (
        tmp_path / "results" / "case_code_check.csv"
    ).resolve()
    assert summary["code"] == "API_RP_2RD"
    assert summary["pass"] is True
    assert summary["governing_utilisation"] > 0.0
    assert math.isfinite(summary["governing_utilisation"])
    assert summary["governing_result"]["arc_length"] == pytest.approx(100.0)
    assert len(table) == 3
    assert table["utilisation"].max() == pytest.approx(
        summary["governing_utilisation"]
    )


def test_code_check_workflow_unknown_code_fails_closed(tmp_path):
    cfg = {
        "basename": "code_check",
        "code_check": {
            "code": "unknown-code",
            "inputs": {},
            "output_dir": "results",
        },
        "default": {"log_level": "INFO", "config": {"overwrite": {"output": True}}},
    }
    input_path = tmp_path / "case.yml"
    input_path.write_text(yaml.safe_dump(cfg, sort_keys=False))

    with pytest.raises(ValueError, match="Unsupported code_check code"):
        engine(inputfile=str(input_path))


@pytest.mark.parametrize("capacity", [{}, {"mbl_kN": math.inf}])
def test_api_2sk_requires_finite_line_capacity(tmp_path, capacity):
    settings = {
        "code": "api-rp-2sk",
        "inputs": {"max_tension_kN": 3800.0, **capacity},
        "output_dir": str(tmp_path),
    }
    with pytest.raises(ValueError, match="mbl_kN"):
        router({"code_check": settings})
    assert not list(tmp_path.glob("*.csv"))


def test_api_2sk_rejects_boolean_line_capacity_before_writing_csv(tmp_path):
    settings = {
        "code": "api-rp-2sk",
        "inputs": yaml.safe_load("mbl_kN: true\nmax_tension_kN: 0.5"),
        "output_dir": str(tmp_path),
    }
    with pytest.raises(ValueError, match="mbl_kN"):
        router({"code_check": settings})
    assert not list(tmp_path.glob("*.csv"))


@pytest.mark.parametrize(
    "measurement", ["max_tension_kN: false", "maximum_tension_kN: true"]
)
def test_api_2sk_rejects_boolean_tension_before_writing_csv(tmp_path, measurement):
    settings = {
        "code": "api-rp-2sk",
        "inputs": yaml.safe_load(f"mbl_kN: 3800\n{measurement}"),
        "output_dir": str(tmp_path),
    }
    with pytest.raises(ValueError, match="max_tension_kN"):
        router({"code_check": settings})
    assert not list(tmp_path.glob("*.csv"))


@pytest.mark.parametrize(
    "field, value",
    [("mbl_kN", np.array(True)), ("tension_kN", np.array(False)),
     ("tension_kN", np.complex128(1+9000j)), ("tension_kN", [3800])],
)
def test_api_2sk_rejects_invalid_loads_before_csv(tmp_path, field, value):
    settings = {
        "code": "api-rp-2sk",
        "inputs": {"mbl_kN": 7000, "tension_kN": 0.5, field: value},
        "output_dir": str(tmp_path),
    }
    with pytest.raises(ValueError, match=field):
        router({"code_check": settings})
    assert not list(tmp_path.glob("*.csv"))


@pytest.mark.parametrize(
    "tension, safety_factor, passes", [(3800.0, 1.0, False), (0, math.inf, True)]
)
def test_api_2sk_checks_supplied_line_capacity(tmp_path, tension, safety_factor, passes):
    settings = {
        "code": "api-rp-2sk",
        "inputs": {"max_tension_kN": tension, "mbl_kN": 3800.0},
        "output_dir": str(tmp_path),
    }
    summary = router({"code_check": settings})["code_check"]
    assert summary["governing_result"]["safety_factor"] == safety_factor
    assert summary["pass"] is passes
    assert summary["citations"][0]["code_id"] == "api-rp-2sk"
    assert "citation" not in pd.read_csv(summary["results_csv"]).columns
