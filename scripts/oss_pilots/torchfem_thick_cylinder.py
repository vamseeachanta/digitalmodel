# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Optional torch-fem (MIT) check of stress_linearization and of autograd
# ABOUTME: sensitivities: axisymmetric thick cylinder against the Lame closed form.
"""torch-fem cross-check of the thick-cylinder linearization case (#5775).

torch-fem (https://github.com/meyer-nils/torch-fem, MIT, PyPI ``torch-fem``)
is an optional cross-check, not a dependency of digitalmodel. It needs PyTorch.
Tested with torch-fem 0.16.0 and torch 2.16.0 (CPU wheel). Install both into
a test environment only:

    pip install --index-url https://download.pytorch.org/whl/cpu torch
    pip install torch-fem==0.16.0

From the repository root, run the pilot against the local source tree:

    PYTHONPATH=src python scripts/oss_pilots/torchfem_thick_cylinder.py

Model: the cylinder of ``skfem_thick_cylinder.py`` (inner radius a = 100 mm,
outer radius b = 150 mm, p = 10 MPa, E = 200000 MPa, nu = 0.3), axisymmetric
in (r, z) with 8-node quadrilaterals (torch-fem ``Quad2``, 2 x 2 Gauss points).
Both ends are held axially (plane strain). Unlike the scikit-fem pilot, the
weak form is the package's own ``Axisymmetric`` model, not written here.

Stresses at the Gauss points of the element row below mid-height are fitted
per element as a linear function of r, sampled at 161 stations through the wall
(at 41 stations the sampling alone leaves about 5e-5 on the Lame intensities)
and linearized with ``solvers/calculix/stress_linearization.linearize``. The
component order follows that module: x = hoop, y = axial, z = radial.

The second part uses what the other solvers do not offer: the derivative of
the bore displacement with respect to Poisson's ratio and to the outer radius,
by automatic differentiation through the linear solve. Both are compared with
the derivative of the Lame bore displacement, plane strain:

    u(a) = (1 + nu) A / E * ((1 - 2 nu) a + b^2 / a),  A = p a^2 / (b^2 - a^2)

Units: mm, MPa, N.
"""

from __future__ import annotations

import importlib.util
import json
import sys
from dataclasses import asdict, dataclass
from pathlib import Path

import numpy as np

TORCHFEM_VERSION_TESTED = "0.16.0"

_SKFEM_PILOT = Path(__file__).resolve().with_name("skfem_thick_cylinder.py")
_spec = importlib.util.spec_from_file_location("skfem_thick_cylinder", _SKFEM_PILOT)
_base = importlib.util.module_from_spec(_spec)
sys.modules.setdefault(_spec.name, _base)
_spec.loader.exec_module(_base)

Cylinder = _base.Cylinder
lame_stress = _base.lame_stress
linearized_intensities = _base.linearized_intensities
linearize = _base.linearize


def lame_bore_displacement(
    cyl: Cylinder, poisson: float | None = None, outer: float | None = None
) -> float:
    """Radial displacement of the bore, plane strain (mm)."""
    a = cyl.inner_radius_mm
    b = cyl.outer_radius_mm if outer is None else outer
    nu = cyl.poisson if poisson is None else poisson
    A = cyl.pressure_mpa * a**2 / (b**2 - a**2)
    return (1 + nu) * A / cyl.youngs_modulus_mpa * ((1 - 2 * nu) * a + b**2 / a)


def lame_bore_sensitivities(cyl: Cylinder) -> dict[str, float]:
    """Analytic du(a)/dnu and du(a)/db (mm per unit, mm per mm)."""
    a, b, p, E, nu = (
        cyl.inner_radius_mm,
        cyl.outer_radius_mm,
        cyl.pressure_mpa,
        cyl.youngs_modulus_mpa,
        cyl.poisson,
    )
    A = p * a**2 / (b**2 - a**2)
    dA_db = -2 * b * p * a**2 / (b**2 - a**2) ** 2
    du_dnu = A / E * (b**2 / a - a * (1 + 4 * nu))
    du_db = (1 + nu) / E * (dA_db * ((1 - 2 * nu) * a + b**2 / a) + A * 2 * b / a)
    return {"du_dnu_mm": du_dnu, "du_db_mm_per_mm": du_db}


def _build(cyl: Cylinder, n_radial: int, poisson=None, outer=None):
    """Build the torch-fem model; nodes are a + xi (b - a) so b can carry a gradient."""
    import torch
    from torchfem import Axisymmetric
    from torchfem.elements import linear_to_quadratic
    from torchfem.materials import IsotropicElasticity3D
    from torchfem.mesh import rect_quad

    a, L = cyl.inner_radius_mm, cyl.length_mm
    b = torch.as_tensor(cyl.outer_radius_mm if outer is None else outer)
    nu = torch.as_tensor(cyl.poisson if poisson is None else poisson)
    n_axial = max(2, 2 * int(round(n_radial * L / (2 * (cyl.outer_radius_mm - a)))))
    unit, elements = rect_quad(n_radial + 1, n_axial + 1, 1.0, L)
    unit, elements = linear_to_quadratic(unit, elements)
    nodes = torch.stack([a + unit[:, 0] * (b - a), unit[:, 1]], dim=1)
    model = Axisymmetric(
        nodes, elements, IsotropicElasticity3D(E=cyl.youngs_modulus_mpa, nu=nu)
    )
    inner = torch.isclose(unit[:, 0], torch.tensor(0.0))
    # Traction +r on the bore; the revolved edge measure gives full-circumference forces.
    model.forces = model.forces + model.integrate_line_load(
        inner, torch.tensor([cyl.pressure_mpa, 0.0])
    )
    ends = torch.isclose(unit[:, 1], torch.tensor(0.0)) | torch.isclose(
        unit[:, 1], torch.tensor(L)
    )
    model.constraints[ends, 1] = True
    return model, nodes, inner, n_axial


def torchfem_line_stress(
    cyl: Cylinder, n_radial: int, n_stations: int = 161, diagnostics=None
):
    """Solve in torch-fem; return (r, (n, 6) stresses) on a line below mid-height."""
    import torch

    torch.set_default_dtype(torch.float64)
    model, nodes, inner, n_axial = _build(cyl, n_radial)
    u, _, sigma, _, _ = model.solve(aggregate_integration_points=False)
    if diagnostics is not None:
        diagnostics["n_axial"] = n_axial
        diagnostics["total_bore_force_n"] = float(model.forces[inner, 0].sum())
        diagnostics["bore_displacement_mm"] = float(u[inner, 0].mean())
    N = model.etype.N(model.etype.ipoints)  # [n_ip, n_node_per_elem]
    xq = torch.einsum("in,enj->iej", N, nodes[model.elements])  # [n_ip, n_elem, 2]
    zc = xq[..., 1].mean(dim=0)
    row = torch.isclose(
        zc, zc[zc < cyl.length_mm / 2].max()
    )  # row just below mid-height
    order = torch.argsort(xq[:, row, 0].mean(dim=0))
    r_ip = xq[:, row, 0][:, order].numpy()  # [n_ip, n_row]
    s_ip = sigma[:, row][:, order].numpy()  # [n_ip, n_row, 3, 3], order (r, z, hoop)
    a, b = cyl.inner_radius_mm, cyl.outer_radius_mm
    r_line = np.linspace(a, b, n_stations)
    edges = np.linspace(a, b, r_ip.shape[1] + 1)
    owner = np.clip(
        np.searchsorted(edges, r_line, side="right") - 1, 0, r_ip.shape[1] - 1
    )
    picks = {
        0: (2, 2),
        1: (1, 1),
        2: (0, 0),
        4: (0, 1),
    }  # hoop, axial, radial, r-z shear
    stress = np.zeros((n_stations, 6))
    for e in range(r_ip.shape[1]):
        at = owner == e
        for k, (i, j) in picks.items():
            coef = np.polyfit(r_ip[:, e], s_ip[:, e, i, j], 1)
            stress[at, k] = np.polyval(coef, r_line[at])
    return r_line, stress


@dataclass
class Rung:
    n_radial: int
    membrane_mpa: float
    membrane_bending_mpa: float
    membrane_rel_err: float
    membrane_bending_rel_err: float
    axial_membrane_mpa: float
    bore_displacement_rel_err: float


def mesh_ladder(cyl: Cylinder = Cylinder(), rungs=(2, 4, 8, 16), n_stations: int = 161):
    """Linearized intensities on a mesh ladder against Lame on a fine line."""
    a = cyl.inner_radius_mm
    r_ref = np.linspace(a, cyl.outer_radius_mm, 4097)
    ref_m, ref_mb = linearized_intensities(r_ref, lame_stress(cyl, r_ref), a)
    u_ref = lame_bore_displacement(cyl)
    out = []
    for n in rungs:
        diag: dict = {}
        r, s = torchfem_line_stress(cyl, n, n_stations, diagnostics=diag)
        m, mb = linearized_intensities(r, s, a)
        axial = float(linearize(r - a, s).membrane[1])
        out.append(
            Rung(
                n,
                m,
                mb,
                m / ref_m - 1,
                mb / ref_mb - 1,
                axial,
                diag["bore_displacement_mm"] / u_ref - 1,
            )
        )
    return {
        "lame_membrane_mpa": ref_m,
        "lame_membrane_bending_mpa": ref_mb,
        "lame_bore_mm": u_ref,
    }, out


def autograd_sensitivities(
    cyl: Cylinder = Cylinder(), n_radial: int = 8
) -> dict[str, float]:
    """du(a)/dnu and du(a)/db by automatic differentiation through the solve."""
    import torch

    torch.set_default_dtype(torch.float64)
    nu = torch.tensor(cyl.poisson, requires_grad=True)
    b = torch.tensor(cyl.outer_radius_mm, requires_grad=True)
    model, nodes, inner, _ = _build(cyl, n_radial, poisson=nu, outer=b)
    u, *_ = model.solve(differentiable_parameters=[nu, nodes])
    bore = u[inner, 0].mean()
    d_nu, d_b = torch.autograd.grad(bore, [nu, b])
    return {"du_dnu_mm": float(d_nu), "du_db_mm_per_mm": float(d_b)}


def main() -> int:
    """Run the fixed pilot without arguments. Return 2 on a solver import error."""
    try:
        import torchfem  # noqa: F401
        from importlib.metadata import version
    except ImportError as exc:
        if isinstance(exc, ModuleNotFoundError) and exc.name == "torchfem":
            print(
                "torch-fem is not installed. "
                f"Install PyTorch and torch-fem=={TORCHFEM_VERSION_TESTED} "
                "in a separate environment as described in the script.",
                file=sys.stderr,
            )
        else:
            print(f"Could not import torch-fem ({exc}).", file=sys.stderr)
        return 2
    cyl = Cylinder()
    ref, rungs = mesh_ladder(cyl)
    fem = autograd_sensitivities(cyl)
    exact = lame_bore_sensitivities(cyl)
    print(
        json.dumps(
            {
                "torch-fem": version("torch-fem"),
                "torch": version("torch"),
                **ref,
                "ladder": [asdict(x) for x in rungs],
                "sensitivity_autograd": fem,
                "sensitivity_lame": exact,
            },
            indent=2,
        )
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
