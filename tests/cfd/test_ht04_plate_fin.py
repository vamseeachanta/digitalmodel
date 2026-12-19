"""HT-04 generator: geometry and operating points against the paper (no solver needed)."""

import importlib.util
from pathlib import Path

import pytest

CASE = Path(__file__).resolve().parents[2] / "docs/domains/cfd/runs/ht-04-plate-fin"


def load():
    spec = importlib.util.spec_from_file_location("ht04_make_case", CASE / "make_case.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_geometry():
    m = load()
    assert m.GAP == pytest.approx(2.1e-3, rel=0.01)
    assert m.SRC_X * m.SRC_Y == pytest.approx(1.555e-4)
    assert m.DUCT_B * m.DUCT_H == pytest.approx(97.63e-4, rel=1e-3)
    lat = m.lattice(1.0)
    ys = lat.planes[1]
    assert len(ys) == 2 * 7 + 2 and ys[-2] == pytest.approx(m.W / 2)


@pytest.mark.parametrize("speed", ["5.6", "8.8", "11.5"])
def test_operating_points(tmp_path, speed):
    m = load()
    s = m.write(tmp_path, speed, "coarse")
    assert s["u_in"] == pytest.approx(float(speed), rel=0.015)
    assert f"Q {s['power_W'] / 2}" in (tmp_path / "0.orig/sink/T").read_text(encoding="utf-8")     # half model
    assert "kOmegaSST" in (tmp_path / "constant/air/turbulenceProperties").read_text(encoding="utf-8")
