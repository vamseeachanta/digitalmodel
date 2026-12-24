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
