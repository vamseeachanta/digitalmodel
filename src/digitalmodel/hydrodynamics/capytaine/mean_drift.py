"""Mean drift force from a Capytaine solve, far field and near field (#4927).

Capytaine 3.1 adds two independent mean-drift formulations:

* far field (momentum, WAMIT .8): from the Kochin functions of the
  diffracted and radiated waves, surge, sway and yaw only;
* near field (pressure integration, WAMIT .9): from the hull pressures and
  the waterline term, all six modes.

Both use the body motion RAO, so the body needs mass properties and
hydrostatic stiffness (``CapytaineSolver.solve(compute_hydrostatics=True)``).
The solve must keep the hull details and the Kochin functions:
``SolverConfig(keep_details=True, kochin_theta=default_kochin_theta())``.

The result is the mean force in a regular wave of unit amplitude (N/m^2 and
N.m/m^2), unidirectional (wave_direction == other_wave_direction). It is real;
it is kept complex for the WAMIT writer, which prints Re and Im.

Reference: Capytaine 3.1.0 changelog and
``capytaine.post_pro.mean_drift_force`` (Apache-2.0),
https://capytaine.org/stable/changelog.html
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Optional

import numpy as np

from .models import DOF

_DOF_ORDER = [d.value for d in DOF.all_dofs()]


def default_kochin_theta(n: int = 181) -> np.ndarray:
    """Kochin angles over [-0.1, 2 pi + 0.1] rad.

    The far-field formulation needs the range to cover [0, 2 pi] with the
    wave headings strictly inside, hence the 0.1 rad margin either side.
    """
    return np.linspace(-0.1, 2.0 * np.pi + 0.1, n)


@dataclass
class MeanDriftResult:
    """Unidirectional mean drift per unit wave amplitude squared.

    Arrays are (n_omega, n_heading, 6) complex in surge ... yaw order, NaN
    for modes a formulation does not give (far field: heave, roll, pitch).
    """

    omegas: np.ndarray
    headings: np.ndarray  # rad
    far_field: Optional[np.ndarray] = None
    near_field: Optional[np.ndarray] = None


def _require_capytaine31(cpt) -> None:
    version = str(getattr(cpt, "__version__", "0"))
    major, minor = (int(x) for x in version.split(".")[:2])
    if (major, minor) < (3, 1):
        raise ImportError(
            f"Capytaine {version} installed; mean drift needs Capytaine 3.1 or later."
        )


def _diagonal(force, omegas, headings) -> np.ndarray:
    """(omega, beta, beta', dof) DataArray -> (omega, beta, 6) at beta' == beta."""
    out = np.full((len(omegas), len(headings), 6), np.nan + 0j)
    force = force.transpose(
        force.dims[0], "wave_direction", "other_wave_direction", "influenced_dof",
    )
    values = np.asarray(force.values)
    dofs = [str(d) for d in force.coords["influenced_dof"].values]
    freq = np.asarray(force.coords[force.dims[0]].values, dtype=float)
    beta = np.asarray(force.coords["wave_direction"].values, dtype=float)
    other = np.asarray(force.coords["other_wave_direction"].values, dtype=float)

    def direction_index(axis, heading):
        matches = np.flatnonzero(np.isclose(axis, heading, rtol=0, atol=1e-12))
        if not np.isfinite(heading) or len(matches) != 1:
            raise ValueError(f"mean drift requires one match for heading {heading}")
        return matches[0]

    for k, omega in enumerate(omegas):
        i = int(np.argmin(np.abs(freq - omega)))
        if not np.isclose(freq[i], omega, rtol=1e-12, atol=0.0):
            raise ValueError(f"mean drift lacks omega = {omega}")
        for h, heading in enumerate(headings):
            j = direction_index(beta, heading)
            m = direction_index(other, heading)
            for name in dofs:
                if name in _DOF_ORDER:
                    out[k, h, _DOF_ORDER.index(name)] = values[i, j, m, dofs.index(name)]
    return out


def compute_mean_drift(
    solver,
    *,
    far_field: bool = True,
    near_field: bool = True,
) -> MeanDriftResult:
    """Far- and near-field mean drift for a solved :class:`CapytaineSolver`.

    Args:
        solver: A CapytaineSolver after ``solve(compute_hydrostatics=True)``
            with ``keep_details=True`` (near field) and ``kochin_theta`` set
            (far field) in its SolverConfig.
        far_field: Compute the momentum (Kochin) formulation.
        near_field: Compute the pressure-integration formulation.

    Returns:
        MeanDriftResult on the solver's frequencies and headings.
    """
    import capytaine as cpt
    from capytaine.post_pro.mean_drift_force import (
        compute_far_field_mean_drift_force,
        compute_near_field_mean_drift_force,
    )

    _require_capytaine31(cpt)
    dataset = solver.dataset
    if dataset is None:
        raise ValueError("solve() the CapytaineSolver before computing mean drift")
    if "hydrostatic_stiffness" not in dataset or "inertia_matrix" not in dataset:
        raise ValueError("mean drift needs solve(compute_hydrostatics=True) for the RAO")
    if far_field and "kochin_diffraction" not in dataset:
        raise ValueError("far-field mean drift needs SolverConfig.kochin_theta")
    if near_field and "sources_hull_diffraction" not in dataset:
        raise ValueError("near-field mean drift needs SolverConfig(keep_details=True)")

    wc = solver.wave_conditions
    omegas = np.asarray(wc.omega_array, dtype=float)
    headings = np.asarray(wc.headings, dtype=float)
    rao = cpt.post_pro.rao(dataset)
    result = MeanDriftResult(omegas=omegas, headings=headings)
    if far_field:
        far = compute_far_field_mean_drift_force(dataset, rao=rao)
        result.far_field = _diagonal(far["mean_drift_force_far_field"], omegas, headings)
    if near_field:
        near = compute_near_field_mean_drift_force(
            dataset, solver.body, rao=rao, solver=solver.bem_solver,
        )
        result.near_field = _diagonal(near["mean_drift_force_near_field"], omegas, headings)
    return result
