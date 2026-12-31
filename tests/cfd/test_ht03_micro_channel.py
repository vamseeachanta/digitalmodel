"""HT-03 generator: geometry, operating point and property fits against the paper (no solver needed)."""

import importlib.util
import re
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


def test_one_change_switches(tmp_path):
    """Sensitivity switches change one input each; the paper's Re definition fixes the flow."""
    m = load()
    base = m.write(tmp_path / "base", 890, "coarse")
    cool = m.write(tmp_path / "t15", 890, "coarse", t_in_c=15.0)
    # Re uses viscosity at the inlet temperature (paper, Eq. 2), so a cooler inlet means more flow
    assert cool["flow_ml_min"] / base["flow_ml_min"] == pytest.approx(m.mu(288.15) / m.mu(289.55), rel=1e-9)
    const = m.write(tmp_path / "const", 890, "coarse", const_props=True)
    assert const["u_in"] == pytest.approx(base["u_in"])
    text = (tmp_path / "const/constant/water/thermophysicalProperties").read_text()
    coeffs = [float(x) for x in re.search(r"muCoeffs<8> \(([^)]*)\)", text).group(1).split()]
    assert coeffs[0] == pytest.approx(m.mu(16.4 + 273.15), rel=1e-12) and not any(coeffs[1:])
    pitch = m.PITCH
    m.set_channel_width(243e-6)
    try:
        wide = m.write(tmp_path / "w243", 890, "coarse")
        assert wide["channel_width_um"] == pytest.approx(243.0)
        assert 2 * (m.W_RIB + m.W_CH) == pytest.approx(pitch)
        assert wide["d_h"] == pytest.approx(2 * 243e-6 * 713e-6 / (243e-6 + 713e-6))
    finally:
        m.set_channel_width(231e-6)
    assert m.W_RIB == pytest.approx(118e-6)
