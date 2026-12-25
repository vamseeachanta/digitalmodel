"""Engine runs of mooring tension iteration on the elastic stand-in (#1318).

The inputs select ``mock_lines``: taut elastic lines between fixed ends with
T = EA (Ls - L0) / L0 (kN, m). The unstretched length that gives a target
tension T is L0 = EA Ls / (EA + T), worked by hand below. These are software
tests of the iteration and the engine route, not OrcaFlex results.
"""

import copy
import datetime
import math
import os
import shutil

import numpy as np
import pytest

from digitalmodel.engine import engine
from digitalmodel.solvers.orcaflex.mooring_tension_iteration.workflow import router

_TEST_DIR = os.path.dirname(__file__)

# L0 = EA Ls / (EA + T)
# Line1: 100000 * 250 / 101000 = 247.52475 m
# Line2: 200000 * 300 / 201500 = 297.76675 m
# Line3:  50000 * 200 /  50800 = 196.85039 m
HAND_L0 = {"Line1": 247.52475, "Line2": 297.76675, "Line3": 196.85039}
TARGET = {"Line1": 1000.0, "Line2": 1500.0, "Line3": 800.0}
SPEC = {"Line1": (100000.0, 250.0), "Line2": (200000.0, 300.0), "Line3": (50000.0, 200.0)}


def run_process(input_file: str, tmp_path) -> dict:
    # Run the checked-in input from tmp_path so engine output stays out of the tree.
    copy_path = shutil.copy(os.path.join(_TEST_DIR, input_file), tmp_path)
    return engine(copy_path)["mooring_tension_iteration"]["result"]


def _check_lines(result: dict, names: list) -> None:
    assert [line["name"] for line in result["lines"]] == names
    for line in result["lines"]:
        name = line["name"]
        assert line["converged"] is True
        assert line["target_tension_kN"] == TARGET[name]
        assert line["final_tension_kN"] == pytest.approx(TARGET[name], rel=0.01)
        # A tension within 1 % of T puts L0 between EA Ls / (EA + 1.01 T) and
        # EA Ls / (EA + 0.99 T); HAND_L0 lies inside that interval.
        ea, stretched = SPEC[name]
        length = line["final_length_m"]
        low = ea * stretched / (ea + 1.01 * TARGET[name])
        high = ea * stretched / (ea + 0.99 * TARGET[name])
        assert low <= HAND_L0[name] <= high
        assert low <= length <= high
        assert line["final_tension_kN"] == pytest.approx(ea * (stretched - length) / length, rel=1e-9)


def test_mooring_tension_iteration(tmp_path) -> None:
    result = run_process("scripts/mooring_tension_iteration.yml", tmp_path)
    assert result["converged"] is True
    assert result["method"] == "ea_based"
    _check_lines(result, ["Line1", "Line2"])


def test_single_line_iteration(tmp_path) -> None:
    result = run_process("single_line_iteration.yml", tmp_path)
    assert result["converged"] is True
    assert 1 <= result["iterations"] < 10
    assert result["max_error_percent"] <= 1.0
    _check_lines(result, ["Line1"])


def test_multi_line_coupling(tmp_path) -> None:
    result = run_process("multi_line_iteration.yml", tmp_path)
    assert result["converged"] is True
    assert result["iterations"] < 10
    _check_lines(result, ["Line1", "Line2", "Line3"])


def _cfg(**line_overrides) -> dict:
    line = {"sections": [100.0, 148.0], "EA": 100000.0, "stretched_length": 250.0}
    line.update(line_overrides)
    return {
        "basename": "mooring_tension_iteration",
        "mooring_tension_iteration": {
            "method": "newton_raphson",
            "mock_lines": {"Line1": line},
            "groups": [{
                "vessel_config": {"fix_vessels": False},
                "target_pretension": {"type": "yaml", "tensions": {"Line1": 1000.0}},
                "line_properties": {"Line1": {"EA": 100000.0}},
            }],
        },
    }


def test_router_accepts_numpy_integers() -> None:
    cfg = _cfg(EA=np.int32(100000), stretched_length=np.int64(250))
    result = router(cfg)["mooring_tension_iteration"]["result"]
    assert result["converged"] is True
    assert result["lines"][0]["final_length_m"] == pytest.approx(HAND_L0["Line1"], abs=0.025)


@pytest.mark.parametrize("field", ["EA", "stretched_length"])
@pytest.mark.parametrize(
    "bad", [math.nan, math.inf, 0.0, -1.0, True, np.bool_(True), None, "abc", 1 + 2j,
            np.ma.masked]
)
def test_router_refuses_bad_line_scalars(field, bad) -> None:
    with pytest.raises((TypeError, ValueError)):
        router(_cfg(**{field: bad}))


_SETTINGS = [
    ("target", None), ("tolerance", "convergence"), ("min_tolerance", "convergence"),
    ("damping_factor", "convergence"), ("max_iterations", "convergence"),
    ("perturbation_factor", "jacobian"), ("min_perturbation", "jacobian"),
]


@pytest.mark.parametrize("key,block", _SETTINGS)
@pytest.mark.parametrize("bad", [
    math.nan, -1.0, True, np.bool_(True), None, "abc", 1 + 2j, np.ma.masked,
    np.timedelta64(1), datetime.timedelta(days=1), datetime.datetime(2026, 1, 1),
])
def test_router_refuses_bad_settings(key, block, bad) -> None:
    cfg = _cfg()
    section = cfg["mooring_tension_iteration"]
    if block is None:
        section["groups"][0]["target_pretension"]["tensions"]["Line1"] = bad
    else:
        section[block] = {key: bad}
    with pytest.raises((TypeError, ValueError)):
        router(cfg)


def test_router_refuses_fractional_max_iterations() -> None:
    cfg = _cfg()
    cfg["mooring_tension_iteration"]["convergence"] = {"max_iterations": 2.5}
    with pytest.raises(ValueError, match="whole number"):
        router(cfg)


@pytest.mark.parametrize("bad", [[math.nan, 148.0], [100.0, None], [True, 148.0], "100", []])
def test_router_refuses_bad_sections(bad) -> None:
    with pytest.raises((TypeError, ValueError)):
        router(_cfg(sections=bad))


def test_router_needs_exactly_one_model_source() -> None:
    cfg = _cfg()
    del cfg["mooring_tension_iteration"]["mock_lines"]
    with pytest.raises(ValueError, match="model_file"):
        router(copy.deepcopy(cfg))
    cfg["mooring_tension_iteration"]["model_file"] = "a.dat"
    cfg["mooring_tension_iteration"]["mock_lines"] = _cfg()["mooring_tension_iteration"]["mock_lines"]
    with pytest.raises(ValueError, match="model_file"):
        router(cfg)


def test_router_refuses_missing_section() -> None:
    with pytest.raises(ValueError, match="mooring_tension_iteration"):
        router({"basename": "mooring_tension_iteration"})


def test_router_refuses_target_line_missing_from_model() -> None:
    cfg = _cfg()
    group = cfg["mooring_tension_iteration"]["groups"][0]
    group["target_pretension"]["tensions"]["Line9"] = 500.0
    with pytest.raises(ValueError, match="Line9"):
        router(cfg)


# A run stopped at max_iterations must report the tension at the lengths it
# reports (damping 1.0). Line1 starts at 100 + 148 = 248 m: T = 1e5 * 2 / 248 = 806.45 kN,
# 19.35 % under the 1000 kN target. One step then moves the length:
#   ea_based: L = 248 * (1 - 193.55 / 1e5) = 247.5200 m,
#     T = 1e5 * (250 - 247.52) / 247.52 = 1001.94 kN, 0.19 % off (converged);
#   newton_raphson: h = 2.48 m reads the slack T(250.48) = 0, so
#     J = -806.45 / 2.48 = -325.18 kN/m, dL = -193.55 / 325.18 = -0.5952 m,
#     L = 247.4048 m, T = 1048.97 kN, 4.90 % off (not converged).
@pytest.mark.parametrize("max_iterations", [1, np.int64(1), np.int32(1)])
@pytest.mark.parametrize("method,length,tension,error,converged", [
    ("ea_based", 247.5200, 1001.94, 0.19, True),
    ("newton_raphson", 247.4048, 1048.97, 4.90, False),
])
def test_router_reports_tension_at_final_length_when_stopped(
        method, length, tension, error, converged, max_iterations) -> None:
    cfg = _cfg()
    section = cfg["mooring_tension_iteration"]
    section["method"] = method
    section["convergence"] = {"max_iterations": max_iterations, "damping_factor": 1.0}
    result = router(cfg)["mooring_tension_iteration"]["result"]
    line = result["lines"][0]
    ea, stretched = SPEC["Line1"]
    final_length = line["final_length_m"]
    assert final_length == pytest.approx(length, abs=5e-4)
    assert line["final_tension_kN"] == pytest.approx(
        ea * (stretched - final_length) / final_length, rel=1e-9)
    assert line["final_tension_kN"] == pytest.approx(tension, abs=0.01)
    assert result["max_error_percent"] == pytest.approx(error, abs=0.005)
    assert line["converged"] is converged
    assert result["converged"] is converged
    assert result["iterations"] == 1
