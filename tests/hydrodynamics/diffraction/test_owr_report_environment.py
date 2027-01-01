"""The .owr report path computes GM in the input environment (#2550).

Basis: OrcaWave WebHelp, Results: Hydrostatics, Hydrostatic stiffness matrix
(online edition accessed 2026-10-19): for a free-floating displacement body,
C44 = rho*g*V*GM_T and C55 = rho*g*V*GM_L. OrcaWave WebHelp, Data: Model,
Units (online edition accessed 2026-10-25): native SI results use tonnes
and kN, so the native restoring terms are scaled kN -> N (x1000) for GM.

All dimensional inputs are synthetic test inputs, not environmental defaults
or acceptance criteria. V = 10 m3, native C44 = 600 kN m/rad and
C55 = 900 kN m/rad (600000 and 900000 N m/rad). Hand calculations:
rho=1000 kg/m3, g=10 m/s2: rho*g*V = 100000 N, GM_T = 6 m, GM_L = 9 m;
rho=1200 kg/m3, g=10 m/s2: rho*g*V = 120000 N, GM_T = 5 m, GM_L = 7.5 m.
Lxx = 40 m4 and Lyy = 90 m4 give BM_T = 4 m and BM_L = 9 m with or without
an environment. These values are exactly representable or within 1e-12 m.
"""
from __future__ import annotations

from unittest.mock import MagicMock, patch

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.solver import report_extractors as _mod
from digitalmodel.hydrodynamics.diffraction.solver.report_extractors import (
    GM_NOT_EVALUATED_WARNING,
    build_report_data_from_solver_results,
    extract_report_data_from_owr,
)

N_FREQ, N_HEAD = 3, 2


def _native_diffraction() -> MagicMock:
    d = MagicMock()
    d.UnitsSystem = "SI"
    d.frequencies = np.array([0.20, 0.10, 0.05])
    d.headings = np.array([0.0, 90.0])
    restoring = np.zeros((6, 6))
    restoring[2, 2] = 100.0
    restoring[3, 3], restoring[4, 4] = 600.0, 900.0
    d.hydrostaticResults = [{
        "volume": 10.0,
        "mass": 10.25,
        "centreOfBuoyancy": np.array([0.0, 0.0, -1.0]),
        "centreOfMass": np.array([0.0, 0.0, 0.5]),
        "Awp": 10.0,
        "Lxx": 40.0,
        "Lyy": 90.0,
        "Lxy": 0.0,
        "centreOfFloatation": np.array([0.0, 0.0]),
        "restoringMatrix": restoring,
        "inertiaMatrix": np.eye(6) * 100.0,
    }]
    d.rollDampingPercentCritical = np.ones((N_FREQ, 1))
    d.addedMass = np.ones((N_FREQ, 6, 6))
    d.damping = np.ones((N_FREQ, 6, 6))
    d.displacementRAOs = np.ones((N_HEAD, N_FREQ, 6), dtype=complex)
    d.loadRAOsDiffraction = np.ones((N_HEAD, N_FREQ, 6), dtype=complex)
    d.panelGeometry = [{"area": 1.0}, {"area": 2.0}]
    d.infiniteFrequencyAddedMass = np.ones((6, 6))
    return d


def _extract(tmp_path, native=None, **env):
    owr = tmp_path / "synthetic.owr"
    owr.touch()
    with patch.object(_mod, "OrcFxAPI") as api:
        api.Diffraction.return_value = native or _native_diffraction()
        return extract_report_data_from_owr(owr, **env)


@pytest.mark.parametrize(
    ("rho", "g", "gm_t", "gm_l"),
    [(1000.0, 10.0, 6.0, 9.0), (1200.0, 10.0, 5.0, 7.5)],
)
def test_gm_uses_input_environment_and_native_kn(tmp_path, rho, g, gm_t, gm_l):
    data = _extract(tmp_path, water_density=rho, gravity=g)
    assert data.gm_transverse == pytest.approx(gm_t, abs=1e-12)
    assert data.gm_longitudinal == pytest.approx(gm_l, abs=1e-12)
    assert GM_NOT_EVALUATED_WARNING not in data.executive_warnings


@pytest.mark.parametrize("units", ["US", "User defined", None])
def test_native_report_requires_verified_si_units(tmp_path, units):
    # OrcaWave Data, Model, Units. In US units 100 ft³ is 2.8316846592 m³.
    native = _native_diffraction()
    native.hydrostaticResults[0]["volume"] = 100.0
    if units is None:
        del native.UnitsSystem
    else:
        native.UnitsSystem = units
    with pytest.raises(ValueError, match="UnitsSystem"):
        _extract(tmp_path, native=native)


def test_non_default_density_changes_reported_gm(tmp_path):
    """The issue's acceptance test: a different density changes GM."""
    a = _extract(tmp_path, water_density=1000.0, gravity=10.0)
    b = _extract(tmp_path, water_density=1200.0, gravity=10.0)
    assert a.gm_transverse != b.gm_transverse


def test_stored_hydrostatics_stay_native(tmp_path):
    data = _extract(tmp_path, water_density=1000.0, gravity=10.0)
    assert data.hydrostatics.restoring_matrix[3][3] == 600.0
    assert data.hydrostatics.mass == 10.25


def test_missing_environment_reports_gm_not_evaluated(tmp_path):
    data = _extract(tmp_path)
    assert data.gm_transverse is None
    assert data.gm_longitudinal is None
    assert GM_NOT_EVALUATED_WARNING in data.executive_warnings
    # BM and KB have no environment term and are still reported.
    assert data.bm_transverse == pytest.approx(4.0, abs=1e-12)
    assert data.bm_longitudinal == pytest.approx(9.0, abs=1e-12)
    assert data.kb == -1.0


@pytest.mark.parametrize(
    "env",
    [
        {"water_density": 1000.0},
        {"gravity": 10.0},
        {"water_density": 0.0, "gravity": 10.0},
        {"water_density": 1000.0, "gravity": -10.0},
        {"water_density": float("nan"), "gravity": 10.0},
        {"water_density": 1000.0, "gravity": float("inf")},
    ],
)
def test_incomplete_or_invalid_environment_is_not_evaluated(tmp_path, env):
    data = _extract(tmp_path, **env)
    assert data.gm_transverse is None
    assert GM_NOT_EVALUATED_WARNING in data.executive_warnings


def test_zero_volume_is_not_evaluated(tmp_path):
    native = _native_diffraction()
    native.hydrostaticResults[0]["volume"] = 0.0
    data = _extract(tmp_path, native=native, water_density=1000.0, gravity=10.0)
    assert data.gm_transverse is None
    assert GM_NOT_EVALUATED_WARNING in data.executive_warnings


def test_solver_results_adapter_passes_environment(tmp_path):
    owr = tmp_path / "synthetic.owr"
    owr.touch()
    with patch.object(_mod, "OrcFxAPI") as api:
        api.Diffraction.return_value = _native_diffraction()
        data = build_report_data_from_solver_results(
            {"OrcaWave": object()}, owr_path=owr,
            water_density=1200.0, gravity=10.0,
        )
    assert data.gm_transverse == pytest.approx(5.0, abs=1e-12)
