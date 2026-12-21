import importlib.util
import math
import runpy
import shutil
from pathlib import Path
from unittest.mock import patch

import pytest


SCRIPTS = Path(__file__).resolve().parents[2] / "scripts/python/digitalmodel/analysis"


def load_example(path):
    spec = importlib.util.spec_from_file_location(path.stem, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_moorpy_receives_axial_rigidity(tmp_path, monkeypatch):
    monkeypatch.setenv("MPLCONFIGDIR", str(tmp_path))
    solver = importlib.import_module("moorpy.Catenary")
    example = load_example(SCRIPTS / "catenary_moorpy.py")
    modulus = 200e9
    area = 0.001
    second_moment = 5e-6
    line = example.CatenaryCalculator(
        (0, 0), (100, 0), 100, 10,
        bending_stiffness=modulus * second_moment,
        axial_rigidity=modulus * area,
    )
    with patch.object(solver, "catenary", autospec=True) as calculate:
        assert line.calculate() is calculate.return_value
    assert calculate.call_count == 1
    assert calculate.call_args.kwargs["EA"] == pytest.approx(2e8)


def test_moorpy_example_with_installed_solver(capsys, tmp_path, monkeypatch):
    monkeypatch.setenv("MPLCONFIGDIR", str(tmp_path))
    namespace = runpy.run_path(str(SCRIPTS / "catenary_moorpy.py"), run_name="__main__")
    result = namespace["result"]
    assert result is not None
    assert len(result) == 5
    assert all(math.isfinite(force) for force in result[:4])
    assert not result[4]["error"]
    assert "Catenary calculation successful:" in capsys.readouterr().out


@pytest.fixture
def simple_example(tmp_path, monkeypatch):
    # Keep even a regression to import-time plotting inside the test directory.
    monkeypatch.setenv("MPLCONFIGDIR", str(tmp_path))
    monkeypatch.setenv("MPLBACKEND", "Agg")
    path = tmp_path / "simple_catenary_x1y1_x2y2.py"
    shutil.copyfile(SCRIPTS / path.name, path)
    return load_example(path)


@pytest.mark.parametrize("right_y", [10, 12], ids=["level", "inclined"])
def test_supports_and_sag(simple_example, right_y):
    # Constructed geometry exercises level and inclined supports.
    sag = 2.0
    a, x0, vertex_y = simple_example.solve_catenary(-5, 10, 5, right_y, sag=sag)
    assert a > 0
    assert -5 < x0 < 5
    c = vertex_y - a

    def height(x):
        return a * math.cosh((x - x0) / a) + c

    assert height(-5) == pytest.approx(10)
    assert height(5) == pytest.approx(right_y)
    assert height(x0) == pytest.approx(10 - sag)
    if right_y == 10:
        assert x0 == pytest.approx(0)


def test_two_endpoints_alone_raise(simple_example):
    with pytest.raises(ValueError, match="sag"):
        simple_example.solve_catenary(-5, 10, 5, 10)


def test_unrepresentable_sag_is_rejected(simple_example):
    with pytest.raises(ValueError, match="represent|sag|support"):
        simple_example.solve_catenary(-5, 1e16, 5, 1e16, sag=1)


def test_tiny_sag_integer_and_float_spans_agree(simple_example):
    integer = simple_example.solve_catenary(0, 0, 10, 0, sag=1e-20)
    floating = simple_example.solve_catenary(0.0, 0.0, 10.0, 0.0, sag=1e-20)
    assert all(math.isfinite(value) for value in integer + floating)
    assert integer == pytest.approx(floating, rel=1e-12, abs=0)
    a, x0, vertex_y = integer
    assert a > 0
    assert x0 == pytest.approx(5)
    assert -vertex_y == pytest.approx(1e-20, rel=1e-8, abs=0)
    for x in (0, 10):
        assert simple_example.catenary(x, a, x0, vertex_y) == pytest.approx(
            0, abs=1e-28
        )


def test_closed_form_reference(simple_example):
    # Constructed reference: cosh(ln(2)) = (2 + 1/2)/2 = 1.25.
    half_span = math.log(2)
    a, x0, vertex_y = simple_example.solve_catenary(
        -half_span, 0.25, half_span, 0.25, sag=0.25
    )
    assert a == pytest.approx(1)
    assert x0 == pytest.approx(0, abs=1e-12)
    assert vertex_y == pytest.approx(0, abs=1e-12)
    for x in (-half_span, half_span):
        assert simple_example.catenary(x, a, x0, vertex_y) == pytest.approx(0.25)
