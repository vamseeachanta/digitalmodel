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
Lxx = 40 m4 and Lyy = 90 m4 give BM_T = 9 m and BM_L = 4 m with or without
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
    d.UnitsConversionFactor.side_effect = {"FF": 0.001, "LL": 1.0}.__getitem__
    d.angularEncounterFrequencies = None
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
    assert data.bm_transverse == pytest.approx(9.0, abs=1e-12)
    assert data.bm_longitudinal == pytest.approx(4.0, abs=1e-12)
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


def _box(offset=0.0):
    # OrcaWave WebHelp, Hydrostatics. 12 x 6 m waterplane, draft 2 m.
    d = _native_diffraction()
    hs = d.hydrostaticResults[0]
    hs.update(volume=144, Awp=72, Lxx=864, Lyy=216 + 72 * offset**2,
              centreOfFloatation=np.array([0, offset]))
    c = hs["restoringMatrix"]
    c[2, 2] = 720
    c[2, 3] = c[3, 2] = 720 * offset
    c[3, 3] = 720 * (1 + offset**2)
    return d


def test_gm_is_invariant_to_reference_offset(tmp_path):
    data = _extract(tmp_path, _box(2), water_density=1000, gravity=10)
    assert data.gm_transverse == pytest.approx(0.5)
    assert any("Low GM_T" in w for w in data.executive_warnings)


@pytest.mark.parametrize("offset", [0, 2])
def test_bm_uses_centroidal_coordinate_moments(tmp_path, offset):
    data = _extract(tmp_path, _box(offset))
    assert data.bm_transverse == pytest.approx(1.5)
    assert data.bm_longitudinal == pytest.approx(6)


def _forward_speed_box(heading):
    # Synthetic forward-speed results. The encounter array [0.45, 0.825,
    # 1.2] rad/s is a uniformly spaced calculation grid (step 0.375) that
    # spans following and head seas for intrinsic [1, 0.75, 0.5] rad/s at
    # 2 m/s with g = 10 m/s2 (OrcaWave theory, forward speed, deep water):
    # following omega - 0.2 omega**2 = [0.8, 0.6375, 0.45], head
    # omega + 0.2 omega**2 = [1.2, 0.8625, 0.55]. It is not the head-sea
    # encounter grid.
    d = _box()
    d.frequencies = np.array([1, 0.75, 0.5]) / (2 * np.pi)
    d.headings = np.array([0, heading])
    d.displacementRAOs[1, 0, 3] = 4
    d.angularEncounterFrequencies = np.array([0.45, 0.825, 1.2])
    d.rollDampingPercentCritical = np.array([[5], [4], [1]])
    d.addedMass = np.ones((3, 6, 6))
    d.damping = np.ones((3, 6, 6))
    return d


@pytest.mark.parametrize("heading", [180, 270, 90])
@pytest.mark.parametrize("speed", [None, 2.0])
def test_forward_speed_roll_damping_not_evaluated(tmp_path, heading, speed):
    # The velocity direction is not read, so the encounter frequency of the
    # peak is not established for any heading: report NOT_EVALUATED rather
    # than a damping value that may hide a low-damping warning.
    d = _forward_speed_box(heading)
    data = _extract(tmp_path, d, water_density=1000, gravity=10, forward_speed=speed)
    assert np.isnan(data.roll_damping.zeta_at_peak)
    assert data.roll_damping.frequencies_rad_s == pytest.approx(d.angularEncounterFrequencies)
    assert len(data.load_raos.periods_s) == 3
    assert any(w.startswith("NOT_EVALUATED: radiation roll damping")
               for w in data.executive_warnings)


@pytest.mark.parametrize("speed", [None, 5.0, np.int32(5)])
def test_equal_grids_at_speed_not_evaluated(tmp_path, speed):
    # Second reader r7. 5 m/s along 0 deg, g = 10 m/s2, peak at heading
    # 0 deg (following sea), intrinsic 1 rad/s: omega_e = 1 - 5 * 1**2 / 10
    # = 0.5 rad/s, where damping is 1 %. Equal sorted grids made r6 read
    # 5 % at the intrinsic index with no warning.
    d = _forward_speed_box(180)
    d.displacementRAOs[1, 0, 3] = 1
    d.displacementRAOs[0, 0, 3] = 4
    d.angularEncounterFrequencies = np.array([0.5, 0.75, 1.0])
    d.rollDampingPercentCritical = np.array([[1], [4], [5]])
    data = _extract(tmp_path, d, water_density=1000, gravity=10, forward_speed=speed)
    assert data.roll_damping.peak_roll_rao_period == pytest.approx(2 * np.pi)
    assert np.isnan(data.roll_damping.zeta_at_peak)
    assert any(w.startswith("NOT_EVALUATED: radiation roll damping")
               for w in data.executive_warnings)


@pytest.mark.parametrize("speed", [0, 0.0, np.int32(0), np.float32(0)])
def test_zero_speed_encounter_grid_reads_peak(tmp_path, speed):
    d = _forward_speed_box(180)
    d.angularEncounterFrequencies = np.array([0.5, 0.75, 1.0])
    data = _extract(tmp_path, d, water_density=1000, gravity=10, forward_speed=speed)
    assert data.roll_damping.zeta_at_peak == pytest.approx(1)
    assert any("Low radiation roll damping" in w for w in data.executive_warnings)


def test_zero_speed_with_differing_grids_not_evaluated(tmp_path):
    d = _forward_speed_box(180)
    data = _extract(tmp_path, d, forward_speed=0.0)
    assert np.isnan(data.roll_damping.zeta_at_peak)


@pytest.mark.parametrize("bad", [True, np.bool_(False), float("nan"), float("inf"), -1.0,
                                 "0", 0j, np.timedelta64(0, "s"), np.datetime64("2026-01-01")])
def test_forward_speed_domain(tmp_path, bad):
    with pytest.raises((TypeError, ValueError)):
        _extract(tmp_path, _forward_speed_box(180), forward_speed=bad)


def test_solver_results_adapter_passes_forward_speed(tmp_path):
    owr = tmp_path / "synthetic.owr"
    owr.touch()
    d = _forward_speed_box(180)
    d.angularEncounterFrequencies = np.array([0.5, 0.75, 1.0])
    with patch.object(_mod, "OrcFxAPI") as api:
        api.Diffraction.return_value = d
        data = build_report_data_from_solver_results(
            {"OrcaWave": object()}, owr_path=owr, forward_speed=0.0)
    assert data.roll_damping.zeta_at_peak == pytest.approx(1)


def test_gm_newton_model(tmp_path):
    d = _box()
    d.UnitsConversionFactor.side_effect = None
    d.UnitsConversionFactor.return_value = 1.0
    d.hydrostaticResults[0]["restoringMatrix"] *= 1000
    assert _extract(tmp_path, d, water_density=1000, gravity=10).gm_transverse == pytest.approx(0.5)


def test_load_amplitude_in_newtons(tmp_path):
    d = _box()
    d.loadRAOsDiffraction[:] = 3 + 4j
    assert _extract(tmp_path, d).load_raos.amplitude["surge"][0][0] == 5000


@pytest.mark.parametrize("rho,g", [(True, 10), (1000, True)])
def test_bool_environment_is_unevaluated(tmp_path, rho, g):
    data = _extract(tmp_path, _box(), water_density=rho, gravity=g)
    assert data.gm_transverse is None
    assert GM_NOT_EVALUATED_WARNING in data.executive_warnings
