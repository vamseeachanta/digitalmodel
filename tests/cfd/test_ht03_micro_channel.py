"""HT-03 generator: geometry, operating point and property fits against the paper (no solver needed)."""

import importlib.util
import json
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


def load_sensitivity():
    spec = importlib.util.spec_from_file_location("ht03_sensitivity", CASE / "sensitivity.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_sensitivity_reducer(tmp_path, monkeypatch):
    """One-change rows against the baseline at the same Re; loss models; unfinished runs left out."""
    s = load_sensitivity()

    def case(name, finished=True, **setup):
        d = tmp_path / name
        d.mkdir()
        (d / "case_setup.json").write_text(json.dumps({"Re": 890, "T_in_C": 16.4, "u_in": 0.5, "flow_ml_min": 600.0,
                                                       **setup}))
        (d / "manifest.json").write_text(json.dumps({"finished": finished}))

    case("re890_coarse")
    case("sens_w243_re890", channel_width_um=243.0)
    case("sens_tin15_re890", finished=False, T_in_C=15.0)
    widths = []

    def fake_reduce(c):
        widths.append(s.mc.W_CH)
        wide = "w243" in c.name
        return {"rise_K": [22.0, 27.5, 33.0, 38.5] if wide else [20.0, 25.0, 30.0, 35.0],
                "rise_error_pct": [0.0] * 4, "dp_channel_Pa": 18000.0 if wide else 20000.0, "heat_balance_pct": 0.1,
                "iterations": 3000, "drift_last_100_iterations": 0.0}

    monkeypatch.setattr(s.rd, "reduce_case", fake_reduce)
    res = s.main(tmp_path, tmp_path / "out")
    rows = {r["variant"]: r for r in res["runs"]}
    assert set(rows) == {"baseline", "w243"}  # the unfinished inlet-temperature run is not reported
    w = rows["w243"]
    assert w["change_dp_channel_pct"] == pytest.approx(-10.0)
    assert w["change_rise_pct"] == pytest.approx([10.0] * 4)
    # each case is reduced at its own channel width, and the default width is restored afterwards
    assert [round(x * 2e6, 6) for x in widths] == [231.0, 243.0]
    assert s.mc.W_CH == pytest.approx(231e-6 / 2)  # half model: half the channel
    meas = s.rd.MEASURED[890]["dp"] * 1e5
    b = rows["baseline"]
    assert b["dp_error_pct_none"] == pytest.approx(100 * (20000.0 / meas - 1))
    assert b["dp_error_pct_paper_k1"] == pytest.approx(100 * ((20000.0 + s.mc.RHO * 0.25) / meas - 1))
    assert b["dp_error_pct_sharp_kc05"] == pytest.approx(100 * ((20000.0 + 0.75 * s.mc.RHO * 0.25) / meas - 1))
    lines = (tmp_path / "out/sensitivity.csv").read_text().splitlines()
    assert len(lines) == 3 and lines[1].startswith("890,baseline,600.0")
    assert json.loads((tmp_path / "out/sensitivity.json").read_text())["runs"] == res["runs"]
