"""HT-03 generator: geometry, operating point and property fits against the paper (no solver needed)."""

import importlib.util
from pathlib import Path

import pytest

CASE = Path(__file__).resolve().parents[2] / "docs/domains/cfd/runs/ht-03-micro-channel"


def load():
    spec = importlib.util.spec_from_file_location("ht03_make_case", CASE / "make_case.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_operating_point(tmp_path):
    m = load()
    s = m.write(tmp_path, 226, "coarse")
    assert s["power_W"] == pytest.approx(448)
    assert s["heat_half_cell_W"] == pytest.approx(448 / 21 / 2)
    # the paper pairs 93.5 ml/min with Re 139 and 1136.4 ml/min with Re 1672
    assert s["flow_ml_min"] == pytest.approx(226 * 93.5 / 139, rel=0.05)
    for f in ("system/blockMeshDict", "0/water/U", "0/copper/T", "0/cover/T", "constant/regionProperties"):
        assert (tmp_path / f).is_file(), f


def test_water_properties():
    m = load()
    assert m.mu(293.15) == pytest.approx(1.0016e-3, rel=0.01)      # IAPWS
    assert m.k_w(298.15) == pytest.approx(0.6065, rel=0.001)
    assert m.poly(m.mu, 6)[1] < 0.002


def test_grids_refine_every_direction():
    m = load()
    n = [sum(m.lattice(s).counts().values()) for s in m.GRIDS.values()]
    assert n[2] / n[0] == pytest.approx(8, rel=0.01)
    assert n[1] / n[0] == pytest.approx(2**1.5, rel=0.05)
