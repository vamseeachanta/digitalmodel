"""#8571 item 1: raw FPSO vessel dimensions are validated before conversion."""

import math
from datetime import timedelta
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_workflow import (
    FPSOMooringFullWorkflow,
)

EXAMPLE = Path(__file__).resolve().parents[3] / "examples/workflows/fpso-mooring-full/input.yml"
FIELDS = ("loa", "beam", "draft", "freeboard", "displacement")
BAD = [True, np.bool_(False), None, "22.0", math.nan, math.inf, -math.inf,
       0.0, -1.0, 1 + 0j, timedelta(1), np.ma.masked]


def _cfg(tmp_path):
    cfg = yaml.safe_load(EXAMPLE.read_text())
    summary, tensions = tmp_path / "summary.json", tmp_path / "tensions.csv"
    cfg["output"] = {"summary_json": str(summary), "line_tensions_csv": str(tensions)}
    return cfg, summary, tensions


@pytest.mark.parametrize("field", FIELDS)
def test_router_refuses_boolean_dimension(tmp_path, field):
    # Before #8571, draft: true became a 1 m draft.
    cfg, summary, tensions = _cfg(tmp_path)
    cfg["vessel"][field] = True
    with pytest.raises((TypeError, ValueError), match=f"vessel.{field}"):
        FPSOMooringFullWorkflow().router(cfg)
    assert not summary.exists() and not tensions.exists()


@pytest.mark.parametrize("field", FIELDS)
@pytest.mark.parametrize("value", BAD, ids=repr)
def test_geometry_refuses_bad_dimension(field, value):
    vessel = {"loa": 330.0, "beam": 60.0, "draft": 22.0, "freeboard": 25.0,
              "displacement": 320000.0, field: value}
    with pytest.raises((TypeError, ValueError), match=f"vessel.{field}"):
        FPSOMooringFullWorkflow()._vessel_dimensions(vessel)


def test_line_model_refuses_boolean_loa():
    # The default fairlead radius is loa / 2.
    with pytest.raises(TypeError, match="vessel.loa"):
        FPSOMooringFullWorkflow()._line_model(
            {"loa": True},
            {"n_lines": 3, "line_length": 200.0, "water_depth": 100.0, "pretension": 1000.0},
            None,
        )


def test_numeric_types_give_the_example_geometry():
    # NumPy integers and floats are accepted; freeboard keeps its 10 m default.
    vessel = {"loa": np.int32(330), "beam": np.float32(60.0), "draft": 22,
              "displacement": np.int64(320000)}
    geometry = FPSOMooringFullWorkflow()._vessel_geometry(vessel)
    assert (geometry.loa, geometry.beam, geometry.draft) == (330.0, 60.0, 22.0)
    assert geometry.frontal_area_current == 60.0 * 22.0  # 1,320 m2
    assert geometry.lateral_area_current == 330.0 * 22.0  # 7,260 m2
    assert geometry.frontal_area_wind == 60.0 * 10.0
    assert FPSOMooringFullWorkflow()._vessel_dimensions(vessel)["displacement"] == 320000.0


def test_smallest_positive_draft_is_on_the_accepted_side():
    vessel = {"loa": 330.0, "beam": 60.0, "draft": 5e-324, "displacement": 1.0}
    assert FPSOMooringFullWorkflow()._vessel_dimensions(vessel)["draft"] == 5e-324


def test_valid_example_runs(tmp_path):
    cfg, summary, tensions = _cfg(tmp_path)
    result = FPSOMooringFullWorkflow().router(cfg)["fpso_mooring_full"]
    assert summary.exists() and tensions.exists()
    assert result["environmental_forces"]["total_force_N"] > 0
