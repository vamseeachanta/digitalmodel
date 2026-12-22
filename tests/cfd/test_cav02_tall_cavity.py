"""cav-02 tall cavity: the post-processing, checked on a small stored OpenFOAM result.

No solver runs here. The fixture is the coarse-mesh mid-height profile, wall heat
flow and y+ from docs/domains/cfd/runs/cav-02-tall-cavity. The measured profiles of
Betts and Bokhari (2000) are not in git; the check against them runs only where the
OpenFOAM tutorial is installed.
"""
from __future__ import annotations

import csv
import importlib.util
import math
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
DOC = ROOT / "docs/domains/cfd/runs/cav-02-tall-cavity"
FIX = Path(__file__).resolve().parent / "fixtures/cav02"

_spec = importlib.util.spec_from_file_location("cav02_postprocess", DOC / "postprocess.py")
pp = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(pp)


def _stored(name: str, mesh: str = "coarse") -> list[dict]:
    with (DOC / "results" / name).open(encoding="utf-8") as fh:
        return [r for r in csv.DictReader(fh) if r["mesh"] == mesh]


@pytest.fixture(scope="module")
def sample():
    return pp.read_sample(FIX / "coarse_3000_y0.5_T_U.xy")


def _reference(tmp_path: Path) -> tuple[np.ndarray, np.ndarray]:
    """A hand-made reference profile in the format of the ERCOFTAC files."""
    (tmp_path / "mt_z0_50_lo.dat").write_text("# x (mm) T (deg C)\n  2.0 18.0\n 38.0 25.0\n 74.0 32.0\n")
    (tmp_path / "mv_z0_50_lo.dat").write_text("# x (mm) V (m/s)\n  5.0 -0.150\n 38.0 0.000\n 71.0 0.150\n")
    return (pp.read_expt(p) for p in pp.expt_files(tmp_path, 5))


def test_air_conductivity_and_plate_difference():
    # k = mu cp / Pr with the tutorial air: 1.831e-5 * 1004.4 / 0.705
    assert pp.K_AIR == pytest.approx(0.026086, rel=1e-4)
    assert pp.DT_K == pytest.approx(19.6)


def test_sample_reader(sample):
    # 35 cells across give 36 face points; the end points are the plate temperatures, no slip
    assert sample.shape == (36, 5)
    assert sample[0, 0] == 0 and sample[0, 1] == pytest.approx(288.15) and sample[0, 3] == 0
    assert sample[-1, 0] == pytest.approx(0.076) and sample[-1, 1] == pytest.approx(307.75)


def test_reference_reader_converts_units(tmp_path):
    t_ref, v_ref = _reference(tmp_path)
    assert t_ref[0] == pytest.approx([0.002, 291.15])
    assert v_ref[0] == pytest.approx([0.005, -0.150])


def test_comparison_by_hand(sample, tmp_path):
    t_ref, v_ref = _reference(tmp_path)
    r = pp.compare_height(sample, t_ref, v_ref)
    x, t, v = sample[:, 0], sample[:, 1], sample[:, 3]
    # peaks: magnitudes, + means the CFD jet is faster than the reference
    assert r["v_down_cfd"] == pytest.approx(v.min())
    assert r["v_down_diff_pct"] == pytest.approx(100 * (abs(v.min()) - 0.15) / 0.15)
    assert r["v_up_diff_pct"] == pytest.approx(100 * (v.max() - 0.15) / 0.15)
    # temperature errors in % of the 19.6 K plate difference; core = middle half of the gap
    dt = np.interp(t_ref[:, 0], x, t) - t_ref[:, 1]
    assert r["t_rms_pct_dT"] == pytest.approx(100 * math.sqrt(np.mean(dt**2)) / 19.6)
    assert r["t_core_exp_K"] == pytest.approx(298.15)
    assert r["t_core_diff_pct_dT"] == pytest.approx(100 * (np.interp(0.038, x, t) - 298.15) / 19.6)
    dv = np.interp(v_ref[:, 0], x, v) - v_ref[:, 1]
    assert r["v_rms_pct_peak"] == pytest.approx(100 * math.sqrt(np.mean(dv**2)) / 0.15)


def test_stored_cfd_peaks_match_fixture(sample):
    stored = next(row for row in _stored("comparison.csv") if float(row["height"]) == 0.5)
    assert float(stored["v_down_cfd"]) == pytest.approx(sample[:, 3].min(), rel=1e-5)
    assert float(stored["v_up_cfd"]) == pytest.approx(sample[:, 3].max(), rel=1e-5)


@pytest.mark.skipif(not pp.EXPT_DIR.is_dir(), reason="OpenFOAM buoyantCavity tutorial data not installed")
def test_comparison_matches_stored_table(sample):
    t_exp, v_exp = (pp.read_expt(p) for p in pp.expt_files(pp.EXPT_DIR, 5))
    # Betts and Bokhari (2000), y/H = 0.5: -0.135 m/s near the cold wall, +0.140 m/s near the hot wall
    assert v_exp[:, 1].min() == pytest.approx(-0.135) and v_exp[:, 1].max() == pytest.approx(0.140)
    stored = next(row for row in _stored("comparison.csv") if float(row["height"]) == 0.5)
    for key, value in pp.compare_height(sample, t_exp, v_exp).items():
        assert float(stored[key]) == pytest.approx(value, rel=1e-5, abs=1e-9), key


def test_nusselt_and_y_plus_from_stored_logs():
    q = pp.read_wall_heat_flux(FIX / "wallHeatFlux.dat")
    yp = pp.read_yplus(FIX / "yPlus.dat")
    assert set(q) == {"hot", "cold"}
    # Nu = q W / (A k dT) for the 3000th iteration, by hand
    assert pp.nusselt(q["hot"]) == pytest.approx(35.9424 / (2.18 * 0.52) * 0.076 / (0.026086 * 19.6), rel=1e-4)
    stored = _stored("mesh_summary.csv")[0]
    assert pp.nusselt(q["hot"]) == pytest.approx(float(stored["nu_hot"]), rel=1e-5)
    assert pp.nusselt(q["cold"]) == pytest.approx(float(stored["nu_cold"]), rel=1e-5)
    assert yp["hot"][2] == pytest.approx(float(stored["yplus_hot_avg"]), rel=1e-5)
    # heat in at the hot wall leaves at the cold wall within 1.1 %
    assert abs(q["hot"] + q["cold"]) / abs(q["hot"]) < 0.011
    # drift over the stored window (2999 to 3000)
    assert abs(pp.heat_flow_drift_pct(FIX / "wallHeatFlux.dat", window=1)) < 0.01


def test_grid_uncertainty():
    # monotone: errors 0.2 then 0.1 with r = 2 gives p = 1, GCI = 1.25 * 0.1 / 1 / f1
    g = pp.grid_uncertainty(1.0, 1.1, 1.3, r=2.0)
    assert g["kind"].startswith("GCI, p = 1.00")
    assert g["u_pct"] == pytest.approx(12.5)
    # differences that do not shrink: three times the spread
    g = pp.grid_uncertainty(1.0, 1.1, 0.95, r=2.0)
    assert g["u_pct"] == pytest.approx(45.0)
