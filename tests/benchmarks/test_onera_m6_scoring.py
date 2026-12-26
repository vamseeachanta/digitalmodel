"""Scoring helpers of the ONERA M6 OpenFOAM benchmark (#6302).

The CFD run itself is not repeated here; these tests pin the reference data
reading and the scoring definitions used in benchmarks/cfd/onera_m6/README.md.
"""
from __future__ import annotations

import importlib.util
import math
from pathlib import Path

import numpy as np
import pytest

SCRIPT = Path(__file__).resolve().parents[2] / "benchmarks" / "cfd" / "onera_m6" / "scripts" / "postprocess.py"


@pytest.fixture(scope="module")
def pp():
    spec = importlib.util.spec_from_file_location("onera_m6_postprocess", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_critical_pressure_coefficient_at_m084(pp):
    # Isentropic Cp* = 2/(gamma M^2) [((2 + (gamma-1) M^2)/(gamma+1))^(gamma/(gamma-1)) - 1]
    assert pp.CP_STAR == pytest.approx(-0.326889, abs=1e-6)


def test_experiment_has_seven_stations_with_tmr_tap_counts(pp):
    exp = pp.read_experiment()
    assert sorted(exp) == pp.ETAS
    assert [len(exp[e]) for e in pp.ETAS] == [34, 34, 34, 34, 45, 45, 45]
    # Station 1, tap 12 (lower surface, x/c 0.9503): Cp 0.10141 in case_2308.dat
    row = exp[0.20][0]
    assert row[0] == pytest.approx(0.95030) and row[2] == pytest.approx(0.10141)


def test_nasa_reference_is_cfl3d_finest_grid(pp):
    ref = pp.nasa_reference()
    assert ref["CL"] == pytest.approx(0.26931537285)
    assert ref["CD"] == pytest.approx(0.016956187479)
    assert ref["finest_by_code"]["CFL3D"]["N"] == 69206016
    assert ref["band_CD"] == pytest.approx([0.0169473249, 0.0170497])


def test_shock_position_is_aft_most_rise_through_cp_star(pp):
    x = np.array([0.1, 0.2, 0.3, 0.4, 0.5, 0.6])
    cp = np.array([-1.0, -0.5, -0.2, -0.9, -0.9, -0.1])  # two compressions, the aft one at 0.5-0.6
    expected = 0.5 + (pp.CP_STAR + 0.9) / 0.8 * 0.1
    assert pp.shock_position(x, cp) == pytest.approx(expected)
    assert pp.shock_position(x, np.full(6, -0.1)) is None  # subcritical: no shock


def test_station_cut_recovers_a_flat_section(pp):
    # A swept, closed thin section of unit chord (z = +/-0.05 sin(pi x/c)), cut at y = 0.5.
    pts, polys = [], []
    for sign in (1.0, -1.0):
        base = len(pts)
        for y in (0.0, 1.0):
            for xc in np.linspace(0, 1, 11):
                pts.append((0.3 * y + xc, y, sign * 0.05 * math.sin(math.pi * xc)))
        for i in range(10):
            polys.append([base + i, base + i + 1, base + 11 + i + 1, base + 11 + i])
    pts = np.array(pts)
    cp = -pts[:, 0]
    cut, chord = pp.cut_station(pts, polys, cp, 0.5)
    assert chord == pytest.approx(1.0)
    for surface in ("upper", "lower"):
        xs, cs = cut[surface]
        assert np.allclose(cs, -(xs + 0.15))
    assert cut["upper"][0].max() == pytest.approx(1.0)
    assert len(cut["lower"][0]) >= 9


CASE_DIR = SCRIPT.parents[1]


def _pr_modified_eucken(cp: float, mol_weight: float) -> float:
    # OpenFOAM sutherlandTransport::kappa = mu Cv (1.32 + 1.77 R/Cv), so Pr = mu Cp/kappa
    r = 8314.47 / mol_weight
    cv = cp - r
    return cp / (cv * (1.32 + 1.77 * r / cv))


def test_stated_prandtl_number_matches_openfoam_modified_eucken():
    import re

    text = (CASE_DIR / "case_template" / "constant" / "thermophysicalProperties").read_text(encoding="utf-8")
    cp = float(re.search(r"Cp\s+([0-9.eE+-]+);", text).group(1))
    mw = float(re.search(r"molWeight\s+([0-9.eE+-]+);", text).group(1))
    pr = _pr_modified_eucken(cp, mw)
    assert pr == pytest.approx(1.4 / 2.028, abs=1e-4)  # 0.6903, independent of T
    stated = [float(v) for v in re.findall(r"Pr about ([0-9.]+)", text)]
    readme = (CASE_DIR / "README.md").read_text(encoding="utf-8")
    stated += [float(v) for v in re.findall(r"Pr about ([0-9.]+)", readme)]
    assert len(stated) == 2 and all(v == round(pr, 2) for v in stated)


def test_stated_solver_wall_time_matches_its_components():
    import re

    readme = (CASE_DIR / "README.md").read_text(encoding="utf-8").replace("\n", " ")
    summed, overlap, total = (int(v.replace(",", "")) for v in re.search(
        r"([0-9,]+) s summed over all runs, less ([0-9,]+) s .*? gives ([0-9,]+) s", readme).groups())
    assert summed - overlap == total == 6648
    minutes = float(re.search(r"= ([0-9.]+) min", readme).group(1))
    assert minutes == round(total / 60, 1)
    h, m = (int(v) for v in re.search(r"Solver wall time was about (\d) h (\d+) min", readme).groups())
    assert 60 * h + m == round(total / 60)


def test_nasa_cd_range_near_the_medium_size(pp):
    # README: "At about the same size (0.96 M to 1.08 M nodes or cells) NASA's codes give CD 0.0171 to 0.0177."
    ref = pp.nasa_reference()
    cds = [r["CD"] for rows in ref["all_levels"].values() for r in rows if 0.9e6 <= r["N"] <= 1.1e6]
    assert len(cds) == 4
    assert (round(min(cds), 4), round(max(cds), 4)) == (0.0171, 0.0177)
    assert "CD 0.0171 to 0.0177" in (CASE_DIR / "README.md").read_text(encoding="utf-8").replace("\n", " ")


@pytest.mark.parametrize("cells_type", [int, np.int32, np.int64])
def test_scorecard_three_levels_uses_grid_convergence(pp, tmp_path, cells_type):
    import json

    levels = []
    for name, cells in (("coarse", 456192), ("medium", 1081344), ("fine", 2444904)):
        h = cells ** (-1 / 3)
        cl, cd = 0.27 - 50.0 * h**2, 0.017 + 40.0 * h**2
        score = {"coefficients": {"CL": cl, "CD": cd, "CL_half_amplitude": 0.0, "CD_half_amplitude": 0.0,
                                  "CL_drift_pct": 0.0, "CD_drift_pct": 0.0, "last_step": 100},
                 "cp_rms_all_stations_mean": 0.1, "stations": {}}
        path = tmp_path / f"{name}.json"
        path.write_text(json.dumps(score), encoding="utf-8")
        levels.append((name, cells_type(cells), path))
    sc = pp.scorecard(levels)
    for q, f_ext in (("CL", 0.27), ("CD", 0.017)):
        g = sc["mesh_convergence"][q]
        assert g["p"] == pytest.approx(2.0, rel=1e-6)
        assert g["f_ext"] == pytest.approx(f_ext, rel=1e-9)
        assert g["monotone"] is True
    assert sc["levels"][0]["h"] == pytest.approx(456192 ** (-1 / 3))


def test_scorecard_rejects_a_level_with_nan_coefficient(pp, tmp_path):
    import json

    levels = []
    for name, cells, cd in (("coarse", 456192, 0.02), ("medium", 1081344, float("nan"))):
        score = {"coefficients": {"CL": 0.26, "CD": cd, "CL_half_amplitude": 0.0, "CD_half_amplitude": 0.0,
                                  "CL_drift_pct": 0.0, "CD_drift_pct": 0.0, "last_step": 100},
                 "cp_rms_all_stations_mean": 0.1, "stations": {}}
        path = tmp_path / f"{name}.json"
        path.write_text(json.dumps(score), encoding="utf-8")
        levels.append((name, cells, path))
    with pytest.raises(ValueError, match="not finite"):
        pp.scorecard(levels)
