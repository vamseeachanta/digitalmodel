import importlib.util
import math
import shutil
import sys
from pathlib import Path
from unittest.mock import Mock

import pytest


SCRIPTS = Path(__file__).resolve().parents[2] / "scripts/python/digitalmodel/analysis"


def load_example(path):
    spec = importlib.util.spec_from_file_location(path.stem, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_moorpy_receives_axial_rigidity(monkeypatch):
    helpers = Mock()
    monkeypatch.setitem(sys.modules, "moorpy.helpers", helpers)
    example = load_example(SCRIPTS / "catenary_moorpy.py")
    modulus = 200e9
    area = 0.001
    second_moment = 5e-6
    line = example.CatenaryCalculator(
        (0, 0), (100, 0), 100, 10,
        bending_stiffness=modulus * second_moment,
        axial_rigidity=modulus * area,
    )
    line.calculate()
    assert helpers.dsolve2.catenary.call_args.kwargs["EA"] == pytest.approx(2e8)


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
