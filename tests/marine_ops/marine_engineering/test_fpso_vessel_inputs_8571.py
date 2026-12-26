"""#8571 item 1: raw FPSO vessel dimensions are validated before conversion."""

import math
from datetime import timedelta
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf import (
    OCIMFCoefficients,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_workflow import (
    FPSOMooringFullWorkflow,
)

EXAMPLE = Path(__file__).resolve().parents[3] / "examples/workflows/fpso-mooring-full/input.yml"
FIELDS = ("loa", "beam", "draft", "freeboard", "displacement")
BAD = [True, np.bool_(False), None, "22.0", math.nan, math.inf, -math.inf,
       0.0, -1.0, 1 + 0j, timedelta(1), np.ma.masked, "", [], 10**400]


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
    with pytest.raises((TypeError, ValueError), match=rf"vessel\.{field}"):
        FPSOMooringFullWorkflow().router(cfg)
    assert not summary.exists() and not tensions.exists()


@pytest.mark.parametrize("field", FIELDS)
@pytest.mark.parametrize("value", BAD, ids=repr)
def test_forces_refuse_bad_dimension(tmp_path, field, value):
    cfg, _, _ = _cfg(tmp_path)
    cfg["vessel"][field] = value
    with pytest.raises((TypeError, ValueError), match=rf"vessel\.{field}"):
        FPSOMooringFullWorkflow()._environmental_forces(
            cfg, cfg["vessel"], cfg["environment"], {}
        )


def test_line_model_refuses_boolean_loa():
    # The default fairlead radius is loa / 2.
    with pytest.raises(TypeError, match=r"vessel\.loa"):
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
    # #6099 uses LOA for the length in the surge reference area.
    assert geometry.frontal_area_current == 330.0 * 22.0  # 7,260 m2
    assert geometry.lateral_area_current == 330.0 * 22.0  # 7,260 m2
    assert geometry.frontal_area_wind == 60.0 * 10.0
    assert geometry.lateral_area_wind == 330.0 * 10.0


def test_smallest_positive_draft_is_on_the_accepted_side():
    vessel = {"loa": 330.0, "beam": 60.0, "draft": 5e-324, "displacement": 1.0}
    assert FPSOMooringFullWorkflow()._vessel_geometry(vessel).draft == 5e-324


def test_valid_example_runs(tmp_path):
    cfg, summary, tensions = _cfg(tmp_path)
    cfg["vessel"]["displacement"] = np.int64(320000)
    result = FPSOMooringFullWorkflow().router(cfg)["fpso_mooring_full"]
    assert result["environmental_forces"]["coefficients"]["displacement"] == 320000.0
    assert summary.exists() and tensions.exists()
    # Example synthetic coefficients at 45° wind and 30° current, plus
    # 500,000 N/m² times Hs²/16 along 45°. Components independently summed.
    assert result["environmental_forces"]["total_force_N"] == pytest.approx(
        math.hypot(8_119_802.77, 5_742_495.13), abs=0.01
    )


@pytest.mark.parametrize("field", ["loa", "beam", "draft", "displacement"])
def test_missing_required_vessel_field_names_input(tmp_path, field):
    cfg, summary, tensions = _cfg(tmp_path)
    del cfg["vessel"][field]
    with pytest.raises((TypeError, ValueError), match=rf"vessel\.{field}"):
        FPSOMooringFullWorkflow().router(cfg)
    assert not summary.exists() and not tensions.exists()


def test_invalid_vessel_creates_no_coefficient_file(tmp_path):
    cfg, _, _ = _cfg(tmp_path)
    cfg["Analysis"] = {"result_folder": str(tmp_path)}
    cfg["vessel"]["draft"] = True
    with pytest.raises((TypeError, ValueError), match=r"vessel\.draft"):
        FPSOMooringFullWorkflow().router(cfg)
    assert not (tmp_path / "ocimf_coefficients_sample.csv").exists()


def test_finite_draft_cannot_return_infinite_load(tmp_path):
    cfg, _, _ = _cfg(tmp_path)
    cfg["vessel"]["draft"] = 1e304
    workflow = FPSOMooringFullWorkflow()
    env = cfg["environment"]
    with pytest.raises(ValueError, match="force"):
        workflow._environmental_forces(cfg, cfg["vessel"], env, workflow._wave_spectrum(env))


@pytest.mark.parametrize("value", [True, "12", None, math.nan, math.inf, -1.0])
def test_line_model_refuses_bad_radius(tmp_path, value):
    cfg, _, _ = _cfg(tmp_path)
    workflow = FPSOMooringFullWorkflow()
    mooring = cfg["mooring"]
    mooring["fairlead_radius"] = value
    with pytest.raises((TypeError, ValueError), match=r"mooring\.fairlead_radius"):
        workflow._line_model(cfg["vessel"], mooring, workflow._chain_properties(mooring))


def test_default_fairlead_radius_cannot_underflow(tmp_path):
    cfg, _, _ = _cfg(tmp_path)
    workflow = FPSOMooringFullWorkflow()
    cfg["vessel"]["loa"] = math.nextafter(0.0, 1.0)
    mooring = cfg["mooring"]
    with pytest.raises(ValueError, match=r"vessel\.loa"):
        workflow._line_model(cfg["vessel"], mooring, workflow._chain_properties(mooring))


@pytest.mark.parametrize("fx, fy", [(True, 0.0), (0.0, False)])
def test_force_output_refuses_boolean_components(fx, fy):
    steady = SimpleNamespace(
        wind_fx=0.0, wind_fy=0.0, current_fx=0.0, current_fy=0.0,
        coefficients=OCIMFCoefficients(0, 0, 0, 0, 0, 0),
    )
    wave = {"force_N": 0.0, "heading_deg": 0.0}
    with pytest.raises(TypeError, match="force"):
        FPSOMooringFullWorkflow()._force_output(steady, wave, fx, fy)


@pytest.mark.parametrize("override, expected", [(None, 165.0), (0.0, 0.0), (12.0, 12.0)])
def test_fairlead_radius_in_metres(tmp_path, override, expected):
    cfg, _, _ = _cfg(tmp_path)
    workflow = FPSOMooringFullWorkflow()
    mooring = cfg["mooring"]
    if override is not None:
        mooring["fairlead_radius"] = override
    model = workflow._line_model(cfg["vessel"], mooring, workflow._chain_properties(mooring))
    assert model["fairlead_radius"] == expected  # Example LOA / 2 unless specified.
