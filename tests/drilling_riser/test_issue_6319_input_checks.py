"""Input checks from issue 6319: NaN TSJ geometry, NumPy scalars and a zero allowable."""

import math

import numpy as np
import pytest
import yaml

from digitalmodel.drilling_riser.global_model.qualification import evaluate_gate
from digitalmodel.drilling_riser.postprocess import checks
from digitalmodel.drilling_riser.postprocess.stress_range import coupling_positions
from digitalmodel.engine import engine


def _tsj_cfg(taper, **overrides):
    settings = {
        "effective_tension_N": 2_500_000.0,
        "internal_pressure_Pa": 12_000_000.0,
        "external_pressure_Pa": 1_000_000.0,
        "SMYS_Pa": 552_000_000.0,
        "design_factor": 0.67,
        "taper": taper,
        "output_dir": "results",
    }
    settings.update(overrides)
    return {
        "basename": "tsj_sizing",
        "tsj_sizing": settings,
        "default": {"log_level": "INFO", "config": {"overwrite": {"output": True}}},
    }


def _run(tmp_path, cfg):
    path = tmp_path / "case.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False))
    return engine(inputfile=str(path))


GOOD = {"position_m": 0.0, "outer_diameter_mm": 508.0, "wall_thickness_mm": 38.0}
NAN_WT = {"position_m": 10.0, "outer_diameter_mm": 457.0, "wall_thickness_mm": float("nan")}


@pytest.mark.parametrize("taper", [[GOOD, NAN_WT], [dict(NAN_WT, position_m=0.0), dict(GOOD, position_m=10.0)]])
def test_tsj_nan_wall_thickness_is_refused_in_either_order(tmp_path, taper):
    with pytest.raises(ValueError, match="wall_thickness_mm"):
        _run(tmp_path, _tsj_cfg(taper))


@pytest.mark.parametrize(
    "key", ["effective_tension_N", "internal_pressure_Pa", "external_pressure_Pa", "SMYS_Pa", "design_factor"]
)
def test_tsj_nan_scalar_input_is_refused(tmp_path, key):
    with pytest.raises(ValueError, match=key):
        _run(tmp_path, _tsj_cfg([GOOD], **{key: float("nan")}))


def test_tsj_nan_position_is_refused(tmp_path):
    with pytest.raises(ValueError, match="position_m"):
        _run(tmp_path, _tsj_cfg([dict(GOOD, position_m=float("nan"))]))


@pytest.mark.parametrize("cast", [np.int64, np.int32, np.float32, np.float64])
def test_gate_accepts_numpy_scalars(cast):
    row = evaluate_gate("g", demand=cast(100), reference=cast(100), tolerance=0.01)
    assert row["status"] == "PASS"
    assert row["deviation"] == pytest.approx(0.0)


@pytest.mark.parametrize("value", [np.float64("nan"), np.float32("inf"), np.bool_(True), True, "100"])
def test_gate_still_refuses_non_finite_bool_and_text(value):
    row = evaluate_gate("g", demand=value, reference=100.0, tolerance=0.01)
    assert row["status"] == "NOT_EVALUATED"


@pytest.mark.parametrize("allowable", [0.0, -1.0, float("nan")])
def test_ratio_refuses_non_positive_or_nan_allowable(allowable):
    with pytest.raises(checks.NotEvaluated, match="allowable"):
        checks._ratio(1.0, allowable, "deg")


def test_ratio_keeps_utilisation():
    assert math.isclose(checks._ratio(-2.0, 4.0, "deg").u, 0.5)


@pytest.mark.parametrize("cast", [np.int64, np.int32])
def test_max_couplings_accepts_numpy_integers(cast):
    sections = [cast(30), cast(45)]
    assert coupling_positions(sections, 15.0, max_couplings=cast(10)) == coupling_positions(
        [30, 45], 15.0, max_couplings=10
    )


@pytest.mark.parametrize("value", [np.bool_(True), True, np.float64(10.0), np.int64(0)])
def test_max_couplings_still_refuses_bool_float_and_zero(value):
    with pytest.raises(ValueError, match="max_couplings"):
        coupling_positions([30, 45], 15.0, max_couplings=value)


# Follow-up to #6518: NumPy makes timedelta64 a subclass of signedinteger, so it passed the numbers checks.
TIMEDELTAS = [np.timedelta64(100, "s"), np.timedelta64("NaT"), np.timedelta64(100), np.datetime64("NaT")]


@pytest.mark.parametrize("value", TIMEDELTAS)
@pytest.mark.parametrize("role", ["demand", "reference"])
def test_gate_refuses_numpy_timedelta_and_datetime(value, role):
    kwargs = {"demand": 100.0, "reference": 100.0, role: value}
    row = evaluate_gate("g", tolerance=0.01, **kwargs)
    assert row["status"] == "NOT_EVALUATED"
    assert row["deviation"] is None


@pytest.mark.parametrize("value", [np.timedelta64(10), np.timedelta64(10, "s"), np.timedelta64("NaT")])
def test_max_couplings_refuses_numpy_timedelta(value):
    with pytest.raises(ValueError, match="max_couplings must be a positive integer"):
        coupling_positions([30, 45], 15.0, max_couplings=value)
