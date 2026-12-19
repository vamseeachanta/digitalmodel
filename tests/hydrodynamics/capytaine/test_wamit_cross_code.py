"""Capytaine 3.1 against WAMIT: floating hemisphere, and mean drift (#4927).

Reference. WAMIT v7 output of the WEC-Sim BEMIO floating hemisphere
(R = 5 m, water depth 50 m, body origin 2 m below the waterline, Apache-2.0),
read with the native reader ``diffraction.wamit_files`` - no OrcFxAPI.
Fixture provenance: ``tests/hydrodynamics/diffraction/fixtures/
wamit_wecsim_sphere/README.md``.

Capytaine leg. The same hemisphere as a rotation-symmetric constant-panel
mesh, rotation centre and centre of mass at the WAMIT body origin
(0, 0, -2), the same depth, rho, g and the WAMIT frequencies in
1.1 <= omega <= 2.0 rad/s (kR = 0.6 to 2.0, 10 points; the comparator's
default abscissa rule, relative gap below 0.10, rules out the WAMIT
0.1 rad/s steps below 1.1 rad/s).

Criterion. ``MultiSolverComparator`` with the ComparisonPolicy below:
relative RMS < 2u and correlation > sqrt(0.98) per quantity. RAOs come from
both codes' A, B and X through the same equation of motion, the same mass
matrix and the same restoring matrix (WAMIT .hst), so they test the
hydrodynamic coefficients. Restoring is geometry: it is compared on its own
(C33, C55). With each code's own restoring the pitch resonance near
1.6 rad/s turns the 1.4 % C55 difference of the 512-panel mesh into a 6 %
pitch RAO difference.

Mesh study (Capytaine against WAMIT, worst relative RMS over A11, A33,
A55, A15, B11, B33, B55, B15 and X1, X3, X5 in this band):
288 panels 4.3 %, 512 panels 3.3 %, 1152 panels 2.3 %; C55 low by 2.5 %,
1.3 %, 0.5 %. The differences shrink with refinement, as expected for a
constant-panel mesh converging on the higher-order WAMIT result.

Mean drift. No public WAMIT .8/.9 exists for this body, so the mean-drift
case compares Capytaine's two independent formulations on the same solve:
far field (momentum, .8) against near field (pressure, .9), for surge,
after both pass through the WAMIT .8/.9 writer and reader.
"""

from __future__ import annotations

import math
from pathlib import Path

import numpy as np
import pytest

cpt = pytest.importorskip("capytaine")
if tuple(int(x) for x in cpt.__version__.split(".")[:2]) < (3, 1):
    pytest.skip("Capytaine 3.1 or later required", allow_module_level=True)

from digitalmodel.hydrodynamics.capytaine import (  # noqa: E402
    BodyConfig,
    CapytaineSolver,
    MeshConfig,
    SolverConfig,
    WaveConditions,
)
from digitalmodel.hydrodynamics.capytaine.mean_drift import (  # noqa: E402
    compute_mean_drift,
    default_kochin_theta,
)
from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import (  # noqa: E402
    ComparisonPolicy,
    MultiSolverComparator,
)
from digitalmodel.hydrodynamics.diffraction.wamit_files import (  # noqa: E402
    from_capytaine,
    motion_rao,
    read_wamit,
    select_frequencies,
    to_diffraction_results,
    write_wamit,
)

WAMIT_STEM = (
    Path(__file__).parents[1] / "diffraction" / "fixtures" / "wamit_wecsim_sphere" / "sphere"
)
RHO, G, DEPTH, RADIUS = 1000.0, 9.81, 50.0, 5.0
ORIGIN = (0.0, 0.0, -2.0)
OMEGA_BAND = (1.099, 2.001)
MESH_RESOLUTION = (32, 32)  # 512 panels on the rotation-symmetric hemisphere
MASS = RHO * 2.0 / 3.0 * math.pi * RADIUS**3
GYRADIUS = 2.5  # m, same for both legs; an input, not a solver output

# Uncertainty budget per solver. WAMIT (higher-order panels) satisfies the
# Haskind relation to 0.3 % in this band (test_wamit_files.py). The 512-panel
# Capytaine mesh carries the larger share: refining it to 1152 panels moves
# the worst coefficient difference by 1.0 percentage point and C55 by 0.8
# (mesh study above). u = 2.5 % per solver gives a 5 % pairwise limit.
POLICY = ComparisonPolicy.from_uncertainties(
    solver_relative_uncertainty=0.025,
    response_absolute_resolution=1e-3,  # m/m and rad/m: below this, phase is undefined
    minimum_explained_variance=0.98,
    justification=(
        "512-panel constant-panel Capytaine mesh (worst coefficient difference "
        "3.3 %, 2.3 % at 1152 panels) against a higher-order WAMIT run that "
        "meets the Haskind relation to 0.3 %; 2.5 % per solver."
    ),
)


def _mass_matrix() -> np.ndarray:
    inertia = MASS * GYRADIUS**2
    return np.diag([MASS, MASS, MASS, inertia, inertia, inertia])


@pytest.fixture(scope="module")
def wamit():
    data = read_wamit(WAMIT_STEM, rho=RHO, g=G, length=1.0)
    data = select_frequencies(data, *OMEGA_BAND)
    data.rao = motion_rao(data, _mass_matrix())
    return data


@pytest.fixture(scope="module")
def capytaine_solve(wamit):
    body = BodyConfig(
        mesh=MeshConfig(
            predefined_shape="sphere",
            shape_params={
                "radius": RADIUS, "center": (0.0, 0.0, 0.0),
                "resolution": MESH_RESOLUTION, "axial_symmetry": True,
            },
            name="hemisphere",
        ),
        center_of_mass=ORIGIN,
        rotation_center=ORIGIN,
        mass=MASS,
        inertia_matrix=_mass_matrix(),
    )
    waves = WaveConditions(
        omegas=wamit.omegas.copy(), headings=np.array([0.0]),
        water_depth=DEPTH, rho=RHO, g=G,
    )
    solver = CapytaineSolver(
        body, waves, SolverConfig(keep_details=True, kochin_theta=default_kochin_theta()),
    )
    bem = solver.solve(compute_hydrostatics=True)
    return solver, bem


@pytest.fixture(scope="module")
def capytaine(capytaine_solve, wamit):
    solver, bem = capytaine_solve
    data = from_capytaine(bem, length=1.0, mean_drift=compute_mean_drift(solver))
    common = select_frequencies(data)
    common.hydrostatic_stiffness = wamit.hydrostatic_stiffness
    data.rao = motion_rao(common, _mass_matrix())
    return data


# Coupling cells that vanish by symmetry come out of either solver as noise
# (WAMIT ~1e-11 of the diagonal, Capytaine exact zero or ~1e-12 depending on
# the thread schedule). Noise against an exact zero would be refused by the
# comparator as INSUFFICIENT_DATA, nondeterministically. Cells below this
# fraction of the largest diagonal term of the same matrix set are zeroed in
# each leg separately; a real coupling against noise is still refused.
NUMERICAL_ZERO = 1e-6


def _without_noise(data):
    clean = select_frequencies(data)
    for name in ("added_mass", "damping"):
        values = getattr(clean, name).copy()
        floor = NUMERICAL_ZERO * np.max(np.abs(np.diagonal(values, axis1=1, axis2=2)))
        noise = np.max(np.abs(values), axis=0) < floor
        values[:, noise] = 0.0
        setattr(clean, name, values)
    return clean


def _relative_rms(a: np.ndarray, b: np.ndarray) -> float:
    return MultiSolverComparator._symmetric_relative_rms(
        np.asarray(a), np.asarray(b), absolute_floor=0.0,
    )


# ---------------------------------------------------------------------------
# First-order coefficients
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    "quantity, i, j",
    [
        ("added_mass", 0, 0), ("added_mass", 2, 2), ("added_mass", 4, 4), ("added_mass", 0, 4),
        ("damping", 0, 0), ("damping", 2, 2), ("damping", 4, 4), ("damping", 0, 4),
    ],
)
def test_radiation_coefficients_agree(wamit, capytaine, quantity, i, j):
    a = getattr(wamit, quantity)[:, i, j]
    b = getattr(capytaine, quantity)[:, i, j]
    assert _relative_rms(a, b) < POLICY.relative_rms_tolerance
    assert np.corrcoef(a, b)[0, 1] > POLICY.correlation_minimum


@pytest.mark.parametrize("mode", [0, 2, 4])
def test_excitation_agrees_in_wamit_phase_convention(wamit, capytaine, mode):
    """Complex comparison: the Capytaine conjugation must be right, not just |X|."""
    a, b = wamit.excitation[:, 0, mode], capytaine.excitation[:, 0, mode]
    rel = np.sqrt(np.mean(np.abs(a - b) ** 2) / np.mean((np.abs(a) ** 2 + np.abs(b) ** 2) / 2))
    assert rel < POLICY.relative_rms_tolerance


def test_hydrostatics_agree(wamit, capytaine):
    """C33 = rho g pi R^2; C55 = rho g (pi R^4 / 4 + V z_B) about the origin."""
    volume = 2.0 / 3.0 * math.pi * RADIUS**3
    z_b = -3.0 / 8.0 * RADIUS - ORIGIN[2]  # centroid above the body origin
    exact = {
        2: RHO * G * math.pi * RADIUS**2,
        4: RHO * G * (math.pi * RADIUS**4 / 4.0 + volume * z_b),
    }
    for data in (wamit, capytaine):
        for mode, value in exact.items():
            assert data.hydrostatic_stiffness[mode, mode] == pytest.approx(
                value, rel=POLICY.solver_relative_uncertainty,
            )


def test_comparator_verdict_on_raos(wamit, capytaine):
    results = {
        "WAMIT": to_diffraction_results(_without_noise(wamit), "hemisphere", water_depth=DEPTH),
        "Capytaine": to_diffraction_results(
            _without_noise(capytaine), "hemisphere", water_depth=DEPTH,
            analysis_tool="Capytaine",
        ),
    }
    comparator = MultiSolverComparator(results, policy=POLICY)
    rao = comparator.compare_raos()["Capytaine-vs-WAMIT"]
    for dof in ("surge", "heave", "pitch"):
        comparison = rao[dof]
        assert comparison.refusal_reason is None, comparison.refusal_reason
        assert comparison.relative_rms_error < POLICY.relative_rms_tolerance, dof
        assert comparison.magnitude_stats.correlation > POLICY.correlation_minimum, dof
    for dof in ("sway", "roll", "yaw"):  # no response in head seas
        assert rao[dof].magnitude_stats.rms_error <= POLICY.absolute_rms_floor, dof
    # Yaw added mass and damping of a body of revolution are physical zeros.
    # The comparator refuses an all-zero diagonal by design (it cannot tell a
    # physical zero from a missing extraction), so the report withholds the
    # overall verdict for this body. That cell is the only refusal; the
    # policy verdict on the RAOs is applied directly.
    report = comparator.generate_report()
    pair = report.pairwise_results["Capytaine-vs-WAMIT"]
    for qualities in (pair.added_mass_quality, pair.damping_quality):
        refused = {
            key: quality for key, quality in qualities.items()
            if quality not in ("COMPARED", "IDENTICAL", "NOT_APPLICABLE")
        }
        assert refused == {(6, 6): "ABSENT_DIAGONAL"}
    assert pair.overall_agreement is None
    assert comparator._assess_pair_agreement(rao) == "EXCELLENT"


# ---------------------------------------------------------------------------
# Mean drift, and Capytaine's own WAMIT export read by the native reader
# ---------------------------------------------------------------------------


def test_mean_drift_far_and_near_field_agree(capytaine, tmp_path):
    write_wamit(capytaine, tmp_path / "hemi", file_types=["8", "9"])
    back = read_wamit(tmp_path / "hemi", rho=RHO, g=G, length=1.0, file_types=["8", "9"])
    np.testing.assert_allclose(back.mean_drift_momentum, capytaine.mean_drift_momentum, rtol=1e-14)
    np.testing.assert_allclose(back.mean_drift_pressure, capytaine.mean_drift_pressure, rtol=1e-14)
    far = back.mean_drift_momentum[:, 0, 0].real
    near = back.mean_drift_pressure[:, 0, 0].real
    assert np.all(np.isnan(back.mean_drift_momentum[:, 0, 2]))  # .8 has no heave
    assert np.all(far > 0)  # drift is down-wave in head seas
    assert _relative_rms(far, near) < MEAN_DRIFT_TOLERANCE
    # Sway and yaw vanish for the symmetric body; what remains is Kochin
    # quadrature noise (3e-5 of surge on this mesh).
    for sideways in (1, 5):
        assert np.max(np.abs(back.mean_drift_momentum[:, 0, sideways])) < 1e-3 * np.max(far)


# Far and near field agree only as the mesh converges; the near-field
# waterline integral is the slower term on a constant-panel mesh. Measured on
# the 512-panel mesh: 4.9 % relative RMS (near field lower above 1.4 rad/s).
# Both approach Maruo's short-wave limit 2/3 rho g A^2 R for a circular
# wall-sided waterline (0.67 far field, 0.65 near field at 2 rad/s).
MEAN_DRIFT_TOLERANCE = 0.075


def test_capytaine_wamit_export_reads_back(capytaine_solve, capytaine, tmp_path):
    """Capytaine's own WAMIT writer (7 digits) against from_capytaine().

    Capytaine 3.1.0 writes .1 lines with I = radiating (motion) mode and
    J = influenced (force) mode; the native reader follows the WAMIT
    definition F_i = -A_ij xi_j'' (I = force mode). At zero speed A and B
    are symmetric, so the two differ only by the solver's numerical
    asymmetry; the comparison transposes Capytaine's matrices.
    """
    from capytaine.io.wamit import export_to_wamit

    solver, _ = capytaine_solve
    export_to_wamit(solver.dataset, str(tmp_path / "cpt"), exports=("1", "3", "hst"))
    theirs = read_wamit(tmp_path / "cpt", rho=RHO, g=G, length=1.0)
    order = np.argsort(theirs.periods)
    mine_order = np.argsort(capytaine.periods)
    np.testing.assert_allclose(theirs.periods[order], capytaine.periods[mine_order], rtol=1e-6)
    for name in ("added_mass", "damping", "excitation"):
        a = getattr(theirs, name)[order]
        if name != "excitation":
            a = np.swapaxes(a, 1, 2)
        b = getattr(capytaine, name)[mine_order]
        floor = 1e-6 * np.nanmax(np.abs(b))
        np.testing.assert_allclose(a, b, rtol=5e-6, atol=floor, err_msg=name)
    np.testing.assert_allclose(
        theirs.hydrostatic_stiffness, capytaine.hydrostatic_stiffness,
        rtol=5e-6, atol=1e-6 * np.abs(capytaine.hydrostatic_stiffness).max(),
    )
