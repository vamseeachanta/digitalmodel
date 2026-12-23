# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Optional scikit-fem (BSD-3) check of stress_linearization: axisymmetric
# ABOUTME: thick cylinder under internal pressure against the Lame closed form.
"""scikit-fem check of ``solvers/calculix/stress_linearization.linearize`` (#5775).

scikit-fem (https://github.com/kinnala/scikit-fem, BSD-3-Clause, PyPI
``scikit-fem``) is an optional cross-check, not a dependency of digitalmodel.
Tested with scikit-fem 12.0.2. Install it into the test environment only:

    pip install scikit-fem==12.0.2

Model: a thick cylinder, inner radius ``a``, outer radius ``b``, internal
pressure ``p``, axisymmetric in (r, z) with quadratic triangles (P2). Both ends
are held axially (u_z = 0, plane strain), so the Lame stresses apply with
sigma_z = 2 nu p a^2 / (b^2 - a^2) constant. The weak form is written in this
file; its verification is the comparison with Lame below, not the package.

Stresses are recovered at the mid-height line by L2 projection of each
component onto discontinuous P1 and then linearized with ``linearize``. The
component order follows the module: x = hoop, y = axial, z = radial (through
the wall). Units: mm, MPa, N.

Not covered: the existing CalculiX chain has no committed thick-cylinder
result, so the comparison with CalculiX that #5775 proposes is not made here.
"""

from __future__ import annotations

import json
import sys
from dataclasses import asdict, dataclass

import numpy as np

from digitalmodel.solvers.calculix.stress_linearization import equivalent, linearize

SKFEM_VERSION_TESTED = "12.0.2"


@dataclass(frozen=True)
class Cylinder:
    inner_radius_mm: float = 100.0
    outer_radius_mm: float = 150.0
    pressure_mpa: float = 10.0
    youngs_modulus_mpa: float = 200_000.0
    poisson: float = 0.3
    length_mm: float = 20.0


def lame_stress(cyl: Cylinder, r) -> np.ndarray:
    """Lame stresses, plane strain, as (n, 6) tensors in the module order."""
    r = np.asarray(r, dtype=float)
    a, b, p, nu = cyl.inner_radius_mm, cyl.outer_radius_mm, cyl.pressure_mpa, cyl.poisson
    A = p * a**2 / (b**2 - a**2)
    s = np.zeros((r.size, 6))
    s[:, 0] = A * (1 + b**2 / r**2)  # hoop
    s[:, 1] = 2 * nu * A  # axial, plane strain
    s[:, 2] = A * (1 - b**2 / r**2)  # radial
    return s


def skfem_line_stress(cyl: Cylinder, n_radial: int, n_stations: int = 41, diagnostics=None):
    """Solve the cylinder in scikit-fem; return (r, (n, 6) stresses) at mid-height.

    ``diagnostics``, if a dict, receives the end restraint counts and the
    largest axial displacement left on the ends (mm).
    """
    from skfem import (
        Basis,
        BilinearForm,
        ElementTriDG,
        ElementTriP1,
        ElementTriP2,
        ElementVector,
        FacetBasis,
        LinearForm,
        MeshTri,
        asm,
        condense,
        solve,
    )

    a, b, L = cyl.inner_radius_mm, cyl.outer_radius_mm, cyl.length_mm
    E, nu = cyl.youngs_modulus_mpa, cyl.poisson
    lam = E * nu / ((1 + nu) * (1 - 2 * nu))
    mu = E / (2 * (1 + nu))
    n_axial = max(2, int(round(n_radial * L / (b - a))))
    mesh = MeshTri.init_tensor(np.linspace(a, b, n_radial + 1), np.linspace(0.0, L, n_axial + 1))
    mesh = mesh.with_boundaries(
        {
            "inner": lambda x: np.isclose(x[0], a),
            "ends": lambda x: np.isclose(x[1], 0.0) | np.isclose(x[1], L),
        }
    )
    element = ElementVector(ElementTriP2())
    basis = Basis(mesh, element)

    def strains(u, r):
        return u.grad[0][0], u.grad[1][1], u.value[0] / r, u.grad[0][1] + u.grad[1][0]

    @BilinearForm
    def stiffness(u, v, w):
        r = w.x[0]
        err, ezz, ett, grz = strains(u, r)
        vrr, vzz, vtt, vrz = strains(v, r)
        tr = err + ezz + ett
        return (
            (lam * tr + 2 * mu * err) * vrr
            + (lam * tr + 2 * mu * ezz) * vzz
            + (lam * tr + 2 * mu * ett) * vtt
            + mu * grz * vrz
        ) * r

    @LinearForm
    def pressure(v, w):
        return cyl.pressure_mpa * v.value[0] * w.x[0]

    K = asm(stiffness, basis)
    f = asm(pressure, FacetBasis(mesh, element, facets=mesh.boundaries["inner"]))
    # P2 carries u_z at vertices and at edge midpoints; hold all of them.
    fixed = basis.get_dofs("ends").all(["u^2"])
    u = solve(*condense(K, f, D=fixed))
    if diagnostics is not None:
        end_z = basis.get_dofs("ends").all(["u^2"])
        diagnostics["fixed_dofs"] = int(len(fixed))
        diagnostics["end_axial_dofs"] = int(len(end_z))
        diagnostics["max_end_axial_motion_mm"] = float(np.max(np.abs(u[end_z])))

    # Component stresses at quadrature points, projected onto discontinuous P1.
    uh = basis.interpolate(u)
    r_q = basis.global_coordinates().value[0]
    err, ezz, ett, grz = uh.grad[0][0], uh.grad[1][1], uh.value[0] / r_q, uh.grad[0][1] + uh.grad[1][0]
    tr = err + ezz + ett
    components = {
        0: lam * tr + 2 * mu * ett,  # hoop
        1: lam * tr + 2 * mu * ezz,  # axial
        2: lam * tr + 2 * mu * err,  # radial
        4: mu * grz,  # axial-radial shear
    }
    dg = basis.with_element(ElementTriDG(ElementTriP1()))
    r_line = np.linspace(a, b, n_stations)
    # Stations a hair inside the wall so each probe finds its element.
    probe_r = np.clip(r_line, a + 1e-9 * (b - a), b - 1e-9 * (b - a))
    points = np.vstack((probe_r, np.full_like(probe_r, L / 2)))
    probes = dg.probes(points)
    stress = np.zeros((n_stations, 6))
    for k, field in components.items():
        stress[:, k] = probes @ dg.project(field)
    return r_line, stress


def linearized_intensities(r, stress, a):
    """Tresca intensity of membrane and of membrane+bending at the inner face."""
    line = linearize(np.asarray(r) - a, stress)
    m = float(equivalent(line.membrane)[1])
    mb = float(np.max(equivalent(line.membrane_bending[[0, -1]])[1]))
    return m, mb


@dataclass
class Rung:
    n_radial: int
    membrane_mpa: float
    membrane_bending_mpa: float
    membrane_rel_err: float
    membrane_bending_rel_err: float
    axial_membrane_mpa: float


def mesh_ladder(cyl: Cylinder = Cylinder(), rungs=(2, 4, 8, 16), n_stations: int = 41):
    """Linearized intensities on a mesh ladder against Lame on a fine line."""
    a = cyl.inner_radius_mm
    r_ref = np.linspace(a, cyl.outer_radius_mm, 4097)
    ref_m, ref_mb = linearized_intensities(r_ref, lame_stress(cyl, r_ref), a)
    out = []
    for n in rungs:
        r, s = skfem_line_stress(cyl, n, n_stations)
        m, mb = linearized_intensities(r, s, a)
        axial = float(linearize(r - a, s).membrane[1])
        out.append(Rung(n, m, mb, m / ref_m - 1, mb / ref_mb - 1, axial))
    return {"lame_membrane_mpa": ref_m, "lame_membrane_bending_mpa": ref_mb}, out


def main() -> int:
    try:
        import skfem
    except ImportError:
        print("scikit-fem is not installed; this pilot is optional.", file=sys.stderr)
        return 2
    ref, rungs = mesh_ladder()
    print(json.dumps({"skfem": skfem.__version__, **ref, "ladder": [asdict(x) for x in rungs]}, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
