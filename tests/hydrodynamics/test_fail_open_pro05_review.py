"""Regressions for the independent review of PR #5002 (PRO-05 follow-up, #4979).

Each test is named after the review finding (R1 ... R9) or the additional
check it covers, and failed on the reviewed commit 88abfd639.
"""

from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.report_computations import (
    compute_natural_periods,
)
from digitalmodel.hydrodynamics.diffraction.report_data_models import HydrostaticData
from digitalmodel.hydrodynamics.interpolator import CoefficientsInterpolator
from digitalmodel.hydrodynamics.models import MatrixDOF, RAOData
from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
    correct_rao_for_speed,
)


def _interp(freqs, dirs, amps, phases):
    interp = CoefficientsInterpolator()
    interp.load_raos(
        RAOData(
            np.asarray(freqs, dtype=float),
            np.asarray(dirs, dtype=float),
            np.asarray(amps, dtype=float),
            np.asarray(phases, dtype=float),
        )
    )
    return interp


# ------------------------------------------------------------------ R1


def _freq_equal_amp(freqs, dirs=(0.0, 90.0)):
    freqs = np.asarray(freqs, dtype=float)
    amps = np.repeat(freqs[:, None, None], len(dirs), axis=1).repeat(6, axis=2)
    phases = np.zeros_like(amps)
    return _interp(freqs, dirs, amps, phases)


def test_r1_descending_frequency_grid_gives_ascending_result_2d():
    targets = np.array([0.3, 0.5, 0.7])
    desc = _freq_equal_amp([0.8, 0.6, 0.4, 0.2])
    asc = _freq_equal_amp([0.2, 0.4, 0.6, 0.8])
    amp_d, ph_d = desc.interpolate_rao_2d(targets, np.array([0.0]), MatrixDOF.HEAVE)
    amp_a, ph_a = asc.interpolate_rao_2d(targets, np.array([0.0]), MatrixDOF.HEAVE)
    np.testing.assert_allclose(amp_d[:, 0], targets)
    np.testing.assert_allclose(amp_d, amp_a)
    np.testing.assert_allclose(ph_d, ph_a)
    out = desc.interpolate_all_dofs(targets, np.array([0.0, 45.0]))
    np.testing.assert_allclose(out.amplitudes[:, 0, 2], targets)
    # Grid-edge targets of a descending grid are inside the range.
    amp_edge, _ = desc.interpolate_rao_2d(
        np.array([0.2, 0.8]), np.array([90.0]), MatrixDOF.ROLL
    )
    np.testing.assert_allclose(amp_edge[:, 0], [0.2, 0.8])


def test_r1_descending_frequency_grid_gives_ascending_result_1d():
    targets = np.array([0.3, 0.5, 0.7])
    for method in ("linear", "cubic"):
        amp_d, _ = _freq_equal_amp([0.8, 0.6, 0.4, 0.2]).interpolate_rao_1d(
            targets, 0.0, MatrixDOF.HEAVE, method
        )
        np.testing.assert_allclose(amp_d, targets, atol=1e-12)


def _hydrostatics():
    restoring = np.zeros((6, 6))
    restoring[2, 2] = restoring[3, 3] = restoring[4, 4] = 1.0
    return HydrostaticData(
        volume=1.0,
        mass=1.0,
        centre_of_buoyancy=[0.0, 0.0, 0.0],
        centre_of_mass=[0.0, 0.0, 0.0],
        waterplane_area=1.0,
        restoring_matrix=restoring.tolist(),
        inertia_matrix=np.eye(6).tolist(),
    )


@pytest.mark.parametrize(
    "freqs",
    [[0.0, 0.5, 1.0, 1.5], [1.5, 1.0, 0.5, 0.0], [0.5, 1.0, 1.5]],
)
def test_r1_natural_period_with_zero_frequency_in_grid(freqs):
    # C = M = 1, A = 0: omega_n = 1 rad/s, T_n = 2 pi s for heave, roll, pitch.
    zeros = [0.0] * len(freqs)
    added = {"heave": zeros, "roll": zeros, "pitch": zeros}
    periods = compute_natural_periods(_hydrostatics(), added, freqs)
    for dof in ("heave", "roll", "pitch"):
        assert periods[dof] == pytest.approx(2.0 * np.pi, rel=1e-9)


def test_r1_natural_period_refuses_negative_frequency():
    zeros = [0.0] * 4
    added = {"heave": zeros, "roll": zeros, "pitch": zeros}
    periods = compute_natural_periods(_hydrostatics(), added, [-0.5, 0.5, 1.0, 1.5])
    assert all(value is None for value in periods.values())


def _speed_rao(omegas):
    omegas = np.asarray(omegas, dtype=float)
    amp = np.repeat(omegas[:, None, None], 2, axis=1).repeat(6, axis=2)
    return SimpleNamespace(
        omegas=omegas,
        headings=np.array([np.pi, np.pi / 2]),
        rao_amplitude=amp,
        rao_phase=np.zeros_like(amp),
        dof_names=["surge", "sway", "heave", "roll", "pitch", "yaw"],
    )


def test_r1_forward_speed_descending_omegas_match_ascending():
    asc = correct_rao_for_speed(_speed_rao(np.linspace(0.3, 1.2, 10)), 4.0)
    desc = correct_rao_for_speed(_speed_rao(np.linspace(1.2, 0.3, 10)), 4.0)
    np.testing.assert_allclose(desc.omegas, asc.omegas)
    np.testing.assert_array_equal(desc.encounter_valid_mask, asc.encounter_valid_mask)
    assert asc.encounter_valid_mask.any()
    np.testing.assert_allclose(desc.rao_amplitude, asc.rao_amplitude)


# ------------------------------------------------------------------ R4


def _two_sample(amps, phases):
    amps = np.asarray(amps, dtype=float)
    phases = np.asarray(phases, dtype=float)
    a = np.broadcast_to(amps[:, None, None], (2, 2, 6)).copy()
    p = np.broadcast_to(phases[:, None, None], (2, 2, 6)).copy()
    return _interp([0.5, 1.0], [0.0, 90.0], a, p)


def test_r4_zero_amplitude_motion_with_opposite_phases_does_not_raise():
    interp = _two_sample([0.0, 0.0], [0.0, 180.0])
    out = interp.interpolate_all_dofs(np.array([0.75]), np.array([0.0, 45.0]))
    np.testing.assert_allclose(out.amplitudes, 0.0)
    assert np.all(np.isfinite(out.phases))
    amp, phase = interp.interpolate_rao_1d(
        np.array([0.75]), 0.0, MatrixDOF.SWAY, "linear"
    )
    assert amp[0] == 0.0 and np.isfinite(phase[0])


def test_r4_zero_amplitude_sample_carries_no_phase():
    # The zero-amplitude sample has no phase; the other sample sets it.
    interp = _two_sample([0.0, 2.0], [180.0, 10.0])
    out = interp.interpolate_all_dofs(np.array([0.75]), np.array([0.0]))
    np.testing.assert_allclose(out.amplitudes, 1.0)
    np.testing.assert_allclose(out.phases, 10.0)
    _, phase = interp.interpolate_rao_1d(
        np.array([0.6, 0.9]), 0.0, MatrixDOF.HEAVE, "linear"
    )
    np.testing.assert_allclose(phase, 10.0)


def test_r4_one_zero_dof_does_not_discard_the_other_motions():
    amps = np.ones((2, 2, 6))
    phases = np.zeros((2, 2, 6))
    amps[:, :, MatrixDOF.SWAY.value] = 0.0
    phases[1, :, MatrixDOF.SWAY.value] = 180.0
    phases[:, :, MatrixDOF.HEAVE.value] = [[20.0, 20.0], [40.0, 40.0]]
    out = _interp([0.5, 1.0], [0.0, 90.0], amps, phases).interpolate_all_dofs(
        np.array([0.75]), np.array([0.0])
    )
    assert out.amplitudes[0, 0, MatrixDOF.SWAY.value] == 0.0
    assert out.phases[0, 0, MatrixDOF.HEAVE.value] == pytest.approx(30.0)


def test_r4_nonzero_opposite_phases_still_raise():
    interp = _two_sample([1.0, 1.0], [0.0, 180.0])
    with pytest.raises(ValueError, match="opposite phases"):
        interp.interpolate_all_dofs(np.array([0.75]), np.array([0.0]))
    with pytest.raises(ValueError, match="opposite phases"):
        interp.interpolate_rao_1d(np.array([0.75]), 0.0, MatrixDOF.HEAVE, "linear")


# ------------------------------------------------------------------ R3

from digitalmodel.hydrodynamics.bemrosetta.validators import CausalityChecker
from digitalmodel.hydrodynamics.bemrosetta.validators.causality_checker import (
    kramers_kronig_error,
)


def _causal_pair(w, c, alpha=0.3, beta=0.6, a_inf=5.0):
    """Exact A(w), B(w) of K(t) = exp(-alpha t) (cos beta t + c sin beta t).

    H(w) = integral_0^inf K(t) exp(-i w t) dt = B(w) + i w (A(w) - A(inf)).
    """
    w = np.asarray(w, dtype=float)
    h = 0.5 * (
        (1 - 1j * c) / (alpha - 1j * beta + 1j * w)
        + (1 + 1j * c) / (alpha + 1j * beta + 1j * w)
    )
    return a_inf + h.imag / w, h.real


def _results(w, a_fn, b_fn):
    def mset(fn):
        return SimpleNamespace(
            matrices=[SimpleNamespace(frequency=float(x), matrix=fn(x)) for x in w]
        )

    return SimpleNamespace(added_mass=mset(a_fn), damping=mset(b_fn))


@pytest.mark.parametrize("c", [0.5, -0.5])
def test_r3_exact_causal_pair_satisfies_kramers_kronig(c):
    # c = 0.5 is the pair named in the review (errors 1.39-1.62 before).
    w = np.linspace(0.05, 5.0, 100)
    a, b = _causal_pair(w, c)
    assert kramers_kronig_error(w, a, b) < 0.01
    assert kramers_kronig_error(w[::-1], a[::-1], b[::-1]) < 0.01
    a33 = dict(zip(w, a))
    b33 = dict(zip(w, b))
    eye = np.eye(6)
    report = CausalityChecker().validate(
        _results(w, lambda x: a33[x] * eye, lambda x: b33[x] * eye)
    )
    assert report.is_valid and not report.warnings
    assert report.metrics["kk_error_heave-heave"] < 0.01


@pytest.mark.parametrize(
    "grid", [(0.1, 3.0, 30), (0.2, 2.0, 20), (0.1, 2.0, 40)]
)
def test_r3_exact_causal_pair_on_typical_grids(grid):
    w = np.linspace(*grid)
    for c in (0.5, -0.5):
        a, b = _causal_pair(w, c)
        assert kramers_kronig_error(w, a, b) < 0.1


def test_r3_broken_pairs_exceed_tolerance_and_warn():
    w = np.linspace(0.1, 3.0, 30)
    a, b = _causal_pair(w, -0.5)
    assert kramers_kronig_error(w, a, -b) > 1.0  # damping sign reversed
    assert kramers_kronig_error(w, 10.0 - a, b) > 1.0  # A(w) - A(inf) reversed
    assert kramers_kronig_error(w, a, np.roll(b, 3)) > 0.3  # damping shifted
    a33, b33 = dict(zip(w, a)), dict(zip(w, -b))
    eye = np.eye(6)
    report = CausalityChecker().validate(
        _results(w, lambda x: a33[x] * eye, lambda x: b33[x] * eye)
    )
    assert report.is_valid  # rough indicator: warning, not error
    assert any("heave-heave" in m and "rough indicator" in m for m in report.warnings)


def test_r3_short_grid_is_rough_indicator_warning_not_error():
    # The review pair on a coarse 0.3-1.5 rad/s grid reads above the 10 %
    # tolerance although it is exactly causal; that is why it is a warning.
    w = np.linspace(0.3, 1.5, 13)
    a, b = _causal_pair(w, 0.5)
    err = kramers_kronig_error(w, a, b)
    assert 0.1 < err < 0.2


# ------------------------------------------------------------------ R2

import contextlib
import io
from pathlib import Path

from digitalmodel.hydrodynamics.diffraction.geometry_quality import (
    GeometryQualityChecker,
)

_REPO = Path(__file__).resolve().parents[2]
_ORCAWAVE = _REPO / "docs" / "domains" / "orcawave"

# The reference meshes that went from WARNING on main to FAIL at 88abfd639.
_REFERENCE_MESHES = [
    "L00_validation_wamit/2.7/OrcaWave v11.0 files/PyramidZC08.gdf",
    "L00_validation_wamit/2.7/Wamit v7.3 files/PyramidZC08.gdf",
    "L00_validation_wamit/2.7/benchmark/spec_orcawave/pyramid_zc08.gdf",
    "L00_validation_wamit/2.9/OrcaWave v11.0 files/OWBody.gdf",
    "L00_validation_wamit/2.9/Wamit v7.3 files/no damping lid/test02.gdf",
    "L00_validation_wamit/2.9/Wamit v7.3 files/with damping lid/test02a.gdf",
    "L00_validation_wamit/2.9/benchmark/spec_orcawave/val_moonpool_body.gdf",
    "L00_validation_wamit/3.1/OrcaWave v11.0 files/BMC.gdf",
    "L00_validation_wamit/3.1/Wamit v6.4S files/bmc.gdf",
    "L00_validation_wamit/3.1/benchmark/BMC.gdf",
    "L00_validation_wamit/3.1/benchmark/spec_orcawave/val_bmc.gdf",
    "examples/L01_default_vessel/L01 Vessel mesh.gdf",
    "examples/L04 Sectional bodies/L04 Pontoon.gdf",
    "examples/L05 Panel pressures/L05 Pontoon.gdf",
]


@pytest.mark.parametrize("rel", _REFERENCE_MESHES)
def test_r2_reference_meshes_open_off_plane_do_not_block(rel):
    from digitalmodel.hydrodynamics.diffraction.mesh_pipeline import MeshPipeline

    path = _ORCAWAVE / rel
    mesh = MeshPipeline().load(path)
    with contextlib.redirect_stdout(io.StringIO()):
        report = GeometryQualityChecker().generate_report(
            str(path), mesh.vertices, mesh.panels
        )
    assert report.overall_status == "WARNING"
    # The opening is still reported, not hidden.
    assert any("possible hole" in i for i in report.watertight_issues)


# ------------------------------------------------------------------ R5

from digitalmodel.hydrodynamics.seakeeping import operability_analysis


def test_r5_unsupported_sea_state_is_not_evaluated_not_fatal():
    f = np.linspace(0.3, 2.0, 60)
    rao = np.ones_like(f)
    scatter = [
        {"hs": 2.0, "tp": 8.0, "probability": 0.5},  # omega_p 0.785: in band
        {"hs": 3.0, "tp": 30.0, "probability": 0.2},  # omega_p 0.209: below band
        {"hs": 6.0, "tp": 10.0, "probability": 0.3},  # in band, exceeds limit
    ]
    out = operability_analysis(f, rao, scatter, {"heave": 2.0})
    states = out["sea_state_results"]
    assert [s["operable"] for s in states] == [True, None, False]
    assert states[1]["significant_amplitude"] is None
    assert "excludes the spectral peak" in states[1]["not_evaluated_reason"]
    assert out["not_evaluated_probability"] == pytest.approx(0.2)
    assert out["not_evaluated_pct"] == pytest.approx(20.0)
    # Not-evaluated probability counts as not operable: never overstated.
    assert out["operability_pct"] == pytest.approx(50.0)
    assert out["operability_upper_pct"] == pytest.approx(70.0)


def test_r5_fully_supported_scatter_is_unchanged():
    f = np.linspace(0.2, 2.0, 50)
    sd = [{"hs": 3.0, "tp": 10.0, "probability": 1.0}]
    out = operability_analysis(f, np.ones(50), sd, {"heave": 10.0})
    assert out["operability_pct"] == 100.0
    assert out["not_evaluated_probability"] == 0.0
    assert out["operability_upper_pct"] == 100.0


def test_r5_invalid_sea_state_still_raises():
    f = np.linspace(0.2, 2.0, 50)
    with pytest.raises(ValueError):
        operability_analysis(
            f, np.ones(50), [{"hs": 3.0, "tp": -1.0, "probability": 1.0}],
            {"heave": 1.0},
        )
