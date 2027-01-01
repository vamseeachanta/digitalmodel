"""Synthetic catenaries. SI lengths, forces and stiffness."""

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.marine_analysis.catenary import (
    CatenaryInput, CatenarySolver, LazyWaveConfiguration, LazyWaveSolver,
    catenaryEquation, catenaryForces, derive_hangoff_bend_radius,
)
from digitalmodel.marine_ops.marine_analysis.catenary.multi_segment import (
    LineSegment, forward, solve_line, span_for_fairlead_tension,
)
from digitalmodel.marine_ops.marine_analysis.catenary.simplified import (
    calculate_forces_dict, solve_catenary_dict,
)
from digitalmodel.marine_ops.marine_analysis.catenary.utils import (
    safe_sinh, safe_cosh, touchdown_point, validate_catenary_inputs,
)
from digitalmodel.marine_ops.marine_analysis.environmental_loading.workflow import OCIMFWorkflow


def wave(hog=70, weight=500):
    return LazyWaveConfiguration(30, 10, hog, 20, weight, -250, 120)


LINE = [LineSegment("chain", 200, 500, 1e8, 2e6)]


def test_changed_angle():
    config = wave()
    config.hangoff_angle = 60
    # T = w(a + d), a = d sin(q)/(1 - sin(q))
    assert LazyWaveSolver().solve(config).total_tension == pytest.approx(373205.08076)


def test_slack():
    result = solve_line(LINE, 50, 100, allow_slack=True)
    # Hanging length solves l + w l^2/(2 EA) = rise.
    assert result.grounded_length == pytest.approx(100.0249875)
    assert (result.profile_x[-1], result.profile_z[-1]) == pytest.approx((50, 100))
    assert np.abs(np.diff(result.profile_x)).sum() == pytest.approx(result.grounded_length)


def test_crest():
    with pytest.raises(ValueError):
        wave(hog=150)


def test_empty_line(monkeypatch):
    import digitalmodel.marine_ops.marine_analysis.catenary.multi_segment as multi

    def unexpected(*args):
        pytest.fail("empty line entered the bracketing loop")

    monkeypatch.setattr(multi, "forward", unexpected)
    with pytest.raises(ValueError):
        span_for_fairlead_tension([], 100, 80000)


@pytest.mark.parametrize("call", [
    lambda: wave(weight=True),
    lambda: LineSegment("chain", 200, True, 1e8, 2e6),
    lambda: catenaryForces(dict(weightPerUnitLength=True, S=150, q=30)),
    lambda: catenaryEquation(dict(d=100, q=True)),
])
def test_flag(call):
    with pytest.raises(ValueError):
        call()


@pytest.mark.parametrize("h,v", [(0, 50000), (50000, -1000), (math.nan, 50000), (50000, math.inf)])
def test_forward(h, v):
    with pytest.raises(ValueError):
        forward(LINE, h, v)


def test_radius():
    # y = a cosh(x/a), curvature radius = a (1 + slope^2), slope = tan 60.
    assert derive_hangoff_bend_radius(100, 30) == pytest.approx(100)
    assert wave().local_hangoff_radius == pytest.approx(400)


def test_length():
    result = CatenarySolver(tolerance=.001).solve(CatenaryInput(1000, 2, 0, 50, math.inf))
    assert result.converged
    # Symmetry gives half of the full suspended weight at each end.
    assert result.vertical_tension_fairlead == pytest.approx(25000)


@pytest.mark.parametrize("fn,reference", [(safe_sinh, math.sinh), (safe_cosh, math.cosh)])
def test_integer_array(fn, reference):
    assert fn(np.array([1, 2])) == pytest.approx([reference(1), reference(2)])


@pytest.mark.parametrize("alias", ["./coeff.csv", "alias.csv"])
def test_database(tmp_path, alias):
    database = tmp_path / "coeff.csv"
    database.write_text("coefficient")
    (tmp_path / "alias.csv").hardlink_to(database)
    cfg = {"_config_dir_path": tmp_path, "ocimf": {"database": "coeff.csv"}}
    with pytest.raises(ValueError):
        OCIMFWorkflow()._write_outputs(cfg, {"result_json": alias}, {})
    assert database.read_text() == "coefficient"


@pytest.mark.parametrize("dx", [0, 1e-12])
def test_touchdown_boundary(dx):
    # NREL/TP-500-41958 (2007), Eq. 2-35 at V_anchor = 0, a = 40 m.
    case = CatenaryInput(30, 40 * math.log(2) + .006 + dx, 10.00225, 500, 1e8, water_depth=20)
    result = CatenarySolver().solve(case)
    assert result.converged
    assert result.horizontal_tension == pytest.approx(20000)
    assert result.vertical_tension_fairlead == pytest.approx(15000)
    assert result.total_tension_fairlead == pytest.approx(25000)


@pytest.mark.parametrize("y,w", [(math.nan, 50), (60, True)])
def test_inputs(y, w):
    args = (100, 80, y, w, 1e8)
    assert not validate_catenary_inputs(*args)[0]
    with pytest.raises(ValueError):
        CatenarySolver().solve(CatenaryInput(*args))


def test_inextensible():
    assert not validate_catenary_inputs(100, 80, 60, 50, math.inf)[0]
    assert validate_catenary_inputs(101, 80, 60, 50, math.inf)[0]


@pytest.mark.parametrize("call,axis", [(solve_catenary_dict, "horizontal"),
                                       (calculate_forces_dict, "vertical")])
def test_complement(call, axis):
    with pytest.raises(ValueError):
        call(dict(q=True, q_reference_axis=axis, d=100, weightPerUnitLength=50, S=100))


@pytest.mark.parametrize("a", [0, math.nan, True])
def test_touchdown_input(a):
    with pytest.raises(ValueError):
        touchdown_point(a, 100)


def test_force_record_finite_inputs():
    record = dict(q=np.int32(60), q_reference_axis="vertical", S=100, weightPerUnitLength=50)
    assert calculate_forces_dict(record.copy())["F"] == pytest.approx(10000)
    for field in ("q", "S", "weightPerUnitLength"):
        for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(5, "ns"),
                    np.datetime64("2020-01-01"), 1j, "invalid"):
            with pytest.raises(ValueError):
                calculate_forces_dict({**record, field: bad})
