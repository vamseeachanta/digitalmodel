#!/usr/bin/env python3
"""
ABOUTME: Foundational CFD validation case #1167 — 2D laminar flow over a
zero-pressure-gradient flat plate, validated against the Blasius (1908)
similarity solution. Pure analytical reference functions live here with no
OpenFOAM dependency; the case builder reuses the existing simpleFoam
(single-phase, external) path.

Source / citation
-----------------
- Blasius, H. (1908). "Grenzschichten in Flüssigkeiten mit kleiner Reibung."
  Similarity solution for the laminar boundary layer on a flat plate.
- OpenFOAM community canonical laminar-flat-plate case (simpleFoam/pimpleFoam):
  https://tariqkhamlaj.com/2018/11/27/flow-over-a-flat-plate/
  https://cfdmonkey.com/verification-of-flow-over-a-flat-plate-in-openfoam/
- Cross-reference: SU2 laminar flat plate tutorial
  https://su2code.github.io/tutorials/Laminar_Flat_Plate/

Validation gate (#1167): local skin-friction Cf(x) within 5% of 0.664/sqrt(Re_x)
and boundary-layer thickness delta99(x) within 5% of 5.0*x/sqrt(Re_x).
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Dict

# Validation tolerance for the Blasius known-answer gate (5%).
BLASIUS_TOLERANCE = 0.05

# Tolerance for the solved checks on a real solve: the #1167 gate itself (5%),
# applied to the largest local error over the 187 developed stations, with
# Blasius evaluated on the prescribed stream U (zero pressure gradient, as in
# #1167 and the archived analyze_flat_plate.py). The edge-velocity comparison
# (plate_blasius_errors edge_* fields) diagnoses the finite domain only; it
# cannot establish agreement with the fixed-U reference.
BLASIUS_SOLVE_TOLERANCE = BLASIUS_TOLERANCE

# Plate faces in the builder mesh (second block, 220 cells over the plate).
PLATE_FACES = 220

# Constants of the Blasius similarity solution.
_CF_COEFF = 0.664  # local skin-friction coefficient numerator
_DELTA99_COEFF = 5.0  # 99% boundary-layer thickness numerator
_PLATE_CD_COEFF = 1.328  # one-side integrated plate drag coefficient numerator


# ---------------------------------------------------------------------------
# Pure analytical reference functions (no OpenFOAM dependency)
# ---------------------------------------------------------------------------


def blasius_cf(re_x: float) -> float:
    """Local laminar skin-friction coefficient (Blasius).

    ``Cf(Re_x) = 0.664 / sqrt(Re_x)``

    Args:
        re_x: Local Reynolds number ``U*x/nu`` (> 0).

    Returns:
        Local skin-friction coefficient.

    Raises:
        ValueError: If ``re_x`` is not positive.
    """
    if re_x <= 0.0:
        raise ValueError(f"re_x must be positive, got {re_x}")
    return _CF_COEFF / math.sqrt(re_x)


def blasius_delta99(x: float, re_x: float) -> float:
    """Boundary-layer (99%) thickness (Blasius).

    ``delta99(x) = 5.0 * x / sqrt(Re_x)``

    Args:
        x: Streamwise distance from the leading edge (m, > 0).
        re_x: Local Reynolds number ``U*x/nu`` (> 0).

    Returns:
        Boundary-layer thickness at ``x`` (m).

    Raises:
        ValueError: If ``x`` or ``re_x`` is not positive.
    """
    if x <= 0.0:
        raise ValueError(f"x must be positive, got {x}")
    if re_x <= 0.0:
        raise ValueError(f"re_x must be positive, got {re_x}")
    return _DELTA99_COEFF * x / math.sqrt(re_x)


def blasius_plate_cd(re_l: float) -> float:
    """Integrated (one-side) flat-plate drag coefficient (Blasius).

    ``Cd(Re_L) = 1.328 / sqrt(Re_L)``

    Args:
        re_l: Plate-length Reynolds number ``U*L/nu`` (> 0).

    Returns:
        Plate drag coefficient.

    Raises:
        ValueError: If ``re_l`` is not positive.
    """
    if re_l <= 0.0:
        raise ValueError(f"re_l must be positive, got {re_l}")
    return _PLATE_CD_COEFF / math.sqrt(re_l)


# ---------------------------------------------------------------------------
# Case configuration + builder
# ---------------------------------------------------------------------------


@dataclass
class FlatPlateConfig:
    """Small config for the laminar flat-plate validation case.

    The kinematic viscosity defaults to ``1e-6`` to match the single-phase
    ``transportProperties`` template (``TRANSPORT_SINGLE``) the case builder
    writes; the free-stream velocity is derived from the target ``re_l`` and
    the plate length so the generated case is self-consistent.

    Attributes:
        re_l: Target plate-length Reynolds number ``U*L/nu``.
        plate_length: Plate length L (m).
        nu: Kinematic viscosity (m^2/s); keep aligned with the template.
        name: Case directory name.
    """

    re_l: float = 1.0e4
    plate_length: float = 0.1
    nu: float = 1.0e-5
    name: str = "validation_flat_plate_blasius"

    @property
    def free_stream_velocity(self) -> float:
        """Free-stream velocity U = Re_L * nu / L (m/s)."""
        return self.re_l * self.nu / self.plate_length

    def reynolds_at(self, x: float) -> float:
        """Local Reynolds number Re_x = U*x/nu at streamwise position ``x``."""
        return self.free_stream_velocity * x / self.nu


# ---------------------------------------------------------------------------
# Verified case templates (docs/api/cfd/cases/flat_plate_blasius/).
# @U@ / @NU@ are substituted from the config (str.replace, not .format(), because
# OpenFOAM dictionaries are full of literal braces).
# ---------------------------------------------------------------------------

_BLOCKMESHDICT = """FoamFile { version 2.0; format ascii; class dictionary; object blockMeshDict; }
scale 1;
vertices
(
    (-0.02  0     0      )
    ( 0     0     0      )
    ( 0.1   0     0      )
    ( 0.1   0.10  0      )
    ( 0     0.10  0      )
    (-0.02  0.10  0      )
    (-0.02  0     0.001  )
    ( 0     0     0.001  )
    ( 0.1   0     0.001  )
    ( 0.1   0.10  0.001  )
    ( 0     0.10  0.001  )
    (-0.02  0.10  0.001  )
);
blocks
(
    hex (0 1 4 5 6 7 10 11) (40 110 1)  simpleGrading (1 800 1)
    hex (1 2 3 4 7 8 9 10) (220 110 1)  simpleGrading (1 800 1)
);
edges ();
boundary
(
    inlet    { type patch; faces ( (0 6 11 5) ); }
    outlet   { type patch; faces ( (2 3 9 8) ); }
    symmetry { type symmetryPlane; faces ( (0 1 7 6) ); }
    plate    { type wall; faces ( (1 2 8 7) ); }
    top      { type patch; faces ( (5 11 10 4) (4 10 9 3) ); }
    frontAndBack
    {
        type empty;
        faces ( (0 1 4 5) (1 2 3 4) (6 7 10 11) (7 8 9 10) );
    }
);
mergePatchPairs ();
"""

_CONTROLDICT = """FoamFile { version 2.0; format ascii; class dictionary; object controlDict; }
application     simpleFoam;
startFrom       startTime;
startTime       0;
stopAt          endTime;
// 800 iterations: the velocity field is steady (Ux residual ~4e-6) well before
// this; the p residual plateaus at ~3e-4 so residualControl alone never trips.
endTime         800;
deltaT          1;
writeControl    timeStep;
writeInterval   400;
purgeWrite      2;
writeFormat     ascii;
writePrecision  8;
runTimeModifiable true;
functions
{
    wallShearStress
    {
        type            wallShearStress;
        libs            ("libfieldFunctionObjects.so");
        patches         (plate);
        writeControl    writeTime;
    }
}
"""

_FVSCHEMES = """FoamFile { version 2.0; format ascii; class dictionary; object fvSchemes; }
ddtSchemes      { default steadyState; }
gradSchemes     { default Gauss linear; }
divSchemes
{
    default         none;
    div(phi,U)      bounded Gauss linearUpwind grad(U);
    div((nuEff*dev2(T(grad(U))))) Gauss linear;
}
laplacianSchemes { default Gauss linear corrected; }
interpolationSchemes { default linear; }
snGradSchemes   { default corrected; }
"""

_FVSOLUTION = """FoamFile { version 2.0; format ascii; class dictionary; object fvSolution; }
solvers
{
    p { solver GAMG; smoother GaussSeidel; tolerance 1e-08; relTol 0.01; }
    U { solver smoothSolver; smoother symGaussSeidel; tolerance 1e-08; relTol 0.1; }
}
SIMPLE
{
    nNonOrthogonalCorrectors 0;
    consistent      yes;
    residualControl { p 1e-5; U 1e-5; }
}
relaxationFactors { equations { U 0.9; } }
"""

_TRANSPORT = """FoamFile { version 2.0; format ascii; class dictionary; object transportProperties; }
transportModel  Newtonian;
nu              @NU@;
"""

_TURBULENCE = """FoamFile { version 2.0; format ascii; class dictionary; object turbulenceProperties; }
simulationType  laminar;
"""

_FIELD_U = """FoamFile { version 2.0; format ascii; class volVectorField; object U; }
dimensions      [0 1 -1 0 0 0 0];
internalField   uniform (@U@ 0 0);
boundaryField
{
    inlet    { type fixedValue; value uniform (@U@ 0 0); }
    outlet   { type inletOutlet; inletValue uniform (0 0 0); value uniform (@U@ 0 0); }
    symmetry { type symmetryPlane; }
    plate    { type noSlip; }
    top      { type pressureInletOutletVelocity; value uniform (@U@ 0 0); }
    frontAndBack { type empty; }
}
"""

_FIELD_P = """FoamFile { version 2.0; format ascii; class volScalarField; object p; }
dimensions      [0 2 -2 0 0 0 0];
internalField   uniform 0;
boundaryField
{
    inlet    { type zeroGradient; }
    outlet   { type fixedValue; value uniform 0; }
    symmetry { type symmetryPlane; }
    plate    { type zeroGradient; }
    top      { type fixedValue; value uniform 0; }
    frontAndBack { type empty; }
}
"""


def build_flat_plate_case(
    config: FlatPlateConfig | None = None,
    parent_dir: Path | str = ".",
) -> Path:
    """Generate the *verified* laminar flat-plate case directory.

    Writes the validated case (docs/api/cfd/cases/flat_plate_blasius/): a
    two-block mesh with a 20 mm shear-free ``symmetryPlane`` run-in ahead of a
    100 mm no-slip plate, an entraining ``pressureInletOutletVelocity`` top, 2D
    ``empty`` front/back, ``simpleFoam`` laminar. Against Blasius on the inlet
    U this setup gives local skin friction 4.65% high on average and 5.19% at
    worst (v2606, 800 iterations), so the 5% local gate of #1167 is not yet
    met (see the report
    docs/api/cfd/flat-plate-blasius-verification.html); the earlier generic-box
    builder placed the no-slip plate at the inlet, producing a singular leading
    edge and a divergent/over-predicted solve.

    The mesh geometry is tuned for the laminar default regime
    (``Re_L=1e4``, ``L=0.1 m``); ``U`` and ``nu`` are taken from ``config``.

    For test turnaround this builder runs ``endTime=800`` with
    ``writeInterval=400``; the archived reference case at
    ``docs/api/cfd/cases/flat_plate_blasius/`` runs ``endTime=2000`` with
    ``writeInterval=500`` and is the basis of the report's headline 4.6%
    figure. Mesh, schemes, solver settings and boundary conditions match. The
    v2606 figures above come from
    ``docs/api/cfd/cases/flat_plate_blasius/v2606_builder_stations.csv``.

    Args:
        config: Flat-plate configuration; defaults to ``FlatPlateConfig()``.
        parent_dir: Directory under which the case directory is created.

    Returns:
        Path to the generated case directory (``system/``, ``constant/``, ``0/``).
    """
    config = config or FlatPlateConfig()
    u = config.free_stream_velocity
    case_dir = Path(parent_dir) / config.name
    for sub in ("system", "constant", "0"):
        (case_dir / sub).mkdir(parents=True, exist_ok=True)

    (case_dir / "system" / "blockMeshDict").write_text(_BLOCKMESHDICT)
    (case_dir / "system" / "controlDict").write_text(_CONTROLDICT)
    (case_dir / "system" / "fvSchemes").write_text(_FVSCHEMES)
    (case_dir / "system" / "fvSolution").write_text(_FVSOLUTION)
    (case_dir / "constant" / "transportProperties").write_text(
        _TRANSPORT.replace("@NU@", f"{config.nu:g}")
    )
    (case_dir / "constant" / "turbulenceProperties").write_text(_TURBULENCE)
    (case_dir / "0" / "U").write_text(_FIELD_U.replace("@U@", f"{u:g}"))
    (case_dir / "0" / "p").write_text(_FIELD_P)
    return case_dir


def _foam_marker(case_dir: Path) -> Path:
    """Return the ``fp.foam`` reader marker, creating it only when absent.

    An existing file of that name is left untouched, whatever it holds.
    """
    marker = case_dir / "fp.foam"
    if not marker.exists():
        marker.touch()
    return marker


def _read_plate_solution(case_dir: Path | str):
    """Read the last time of a solved case.

    Returns ``(plate_x, tau_x, cell_x, cell_y, cell_u)``: the plate patch
    face-centre x and streamwise wall shear stress (kinematic, m^2/s^2), and
    the internal cell-centre coordinates and streamwise velocity. Requires
    ``pyvista`` (imported lazily).
    """
    import numpy as np
    import pyvista as pv

    reader = pv.OpenFOAMReader(str(_foam_marker(Path(case_dir))))
    reader.set_active_time_value(reader.time_values[-1])
    reader.enable_all_patch_arrays()
    mesh = reader.read()
    plate = mesh["boundary"]["plate"]
    plate_c = plate.cell_centers()
    wss = plate_c.cell_data.get("wallShearStress")
    if wss is None:
        wss = plate.point_data["wallShearStress"]
        plate_c = plate
    centres = mesh["internalMesh"].cell_centers()
    return (
        np.asarray(plate_c.points)[:, 0],
        np.asarray(wss)[:, 0],
        np.asarray(centres.points)[:, 0],
        np.asarray(centres.points)[:, 1],
        np.asarray(centres.cell_data["U"])[:, 0],
    )


def extract_plate_mean_cf_error(
    case_dir: Path | str, config: FlatPlateConfig | None = None
) -> tuple[float, int]:
    """Mean absolute relative error of the solved skin friction vs Blasius.

    Reads the converged solution, computes ``Cf = 2|tau_w,x|/U^2`` from the
    ``wallShearStress`` field on the ``plate`` patch, and compares it to
    ``0.664/sqrt(Re_x)`` over the developed region (``1500 <= Re_x <= Re_L``),
    excluding the leading-edge run-in transient. Both use the inlet velocity
    ``U``. The mean is a summary only; :func:`plate_blasius_errors` gives
    the local errors at every station that the #1167 gate uses.

    Requires ``pyvista`` (imported lazily) and a solved case on a solver-capable
    host. Returns ``(mean_abs_rel_error, n_points)``.
    """
    config = config or FlatPlateConfig()
    u_inf, nu = config.free_stream_velocity, config.nu
    xs, tau, *_ = _read_plate_solution(case_dir)
    errs = []
    for xi, ti in zip(xs, tau):
        re_x = u_inf * xi / nu
        if 1500.0 <= re_x <= config.re_l:
            cfi = 2.0 * abs(ti) / u_inf**2
            errs.append(abs(cfi - blasius_cf(re_x)) / blasius_cf(re_x))
    if not errs:
        raise RuntimeError("no plate Cf samples in the developed region")
    return float(sum(errs) / len(errs)), len(errs)


@dataclass(frozen=True)
class PlateBlasiusErrors:
    """Signed relative errors at every developed plate station (#1167).

    ``re_x`` uses the inlet velocity ``U`` and selects the stations;
    ``edge_velocity_ratio`` is ``U_e/U`` at each station. ``cf_error`` and
    ``delta99_error`` compare with Blasius on the prescribed stream ``U``
    (the #1167 gate). ``edge_cf_error`` and ``edge_delta99_error`` compare
    with Blasius on the local edge velocity ``U_e``; they are a diagnostic of
    the finite domain, not the gate.
    """

    re_x: Any
    edge_velocity_ratio: Any
    cf_error: Any
    delta99_error: Any
    edge_cf_error: Any
    edge_delta99_error: Any

    @property
    def n_stations(self) -> int:
        return int(len(self.re_x))

    @property
    def cf_max(self) -> float:
        return float(abs(self.cf_error).max())

    @property
    def cf_mean(self) -> float:
        return float(abs(self.cf_error).mean())

    @property
    def delta99_max(self) -> float:
        return float(abs(self.delta99_error).max())

    @property
    def delta99_mean(self) -> float:
        return float(abs(self.delta99_error).mean())

    @property
    def edge_cf_max(self) -> float:
        return float(abs(self.edge_cf_error).max())

    @property
    def edge_delta99_max(self) -> float:
        return float(abs(self.edge_delta99_error).max())


def plate_blasius_errors(
    plate_x,
    tau_x,
    cell_x,
    cell_y,
    cell_u,
    config: FlatPlateConfig | None = None,
    n_plate_faces: int = PLATE_FACES,
) -> PlateBlasiusErrors:
    """Local Cf(x) and delta99(x) errors vs Blasius at every developed station.

    The developed region is ``1500 <= Re_x <= Re_L`` with ``Re_x = U*x/nu``.
    The supplied plate faces in that region shall be exactly the expected
    face centres ``(i + 0.5) L / n_plate_faces``, each once; a missing,
    repeated or extra face raises ``ValueError``. Every station shall have a
    column of cell centres at the same x; a missing or invalid column raises.

    Gate (``cf_error``, ``delta99_error``): Blasius on the prescribed stream
    ``U``, as #1167 specifies for a zero-pressure-gradient plate.
    ``Cf = 2|tau_w|/U^2`` is compared with ``0.664/sqrt(Re_x)`` and delta99
    with ``5.0*x/sqrt(Re_x)``. delta99 is the first wall distance at which
    ``u = 0.99 U_e``, where ``U_e`` is the largest ``u`` in the column,
    interpolated linearly between the no-slip wall (``y = 0, u = 0``) and
    the cell centres, so the crossing is always bracketed.

    Diagnostic (``edge_cf_error``, ``edge_delta99_error``): the same
    measurements against Blasius on ``U_e`` (``Re_e = U_e*x/nu``,
    ``Cf = 2|tau_w|/U_e^2``). The entraining top boundary of the finite
    domain accelerates the outer flow above ``U``; this comparison separates
    that effect but does not establish agreement with the fixed-U reference.
    """
    import numpy as np

    config = config or FlatPlateConfig()
    u_inf, nu = config.free_stream_velocity, config.nu
    arrays = [np.asarray(a, dtype=float) for a in (plate_x, tau_x, cell_x, cell_y, cell_u)]
    if not all(np.all(np.isfinite(a)) for a in arrays):
        raise ValueError("solution arrays must be finite")
    plate_x, tau_x, cell_x, cell_y, cell_u = arrays
    plate_key = np.round(plate_x, 9)
    cell_key = np.round(cell_x, 9)
    re_all = u_inf * plate_x / nu
    developed = (re_all >= 1500.0) & (re_all <= config.re_l)
    if not developed.any():
        raise RuntimeError("no plate stations in the developed region")
    face_x = (np.arange(n_plate_faces) + 0.5) * config.plate_length / n_plate_faces
    face_re = u_inf * face_x / nu
    expected = np.round(face_x[(face_re >= 1500.0) & (face_re <= config.re_l)], 9)
    supplied = np.sort(plate_key[developed])
    if len(np.unique(supplied)) != len(supplied):
        raise ValueError("repeated plate station: each developed face shall appear once")
    if len(supplied) != len(expected) or not np.allclose(supplied, expected, rtol=0, atol=1e-8):
        missing = sorted(set(expected) - set(supplied))
        raise ValueError(
            f"developed plate stations {len(supplied)} do not match the "
            f"{len(expected)} expected face centres; missing x = {missing[:3]}"
        )
    re_x, ratio, cf_err, d_err, edge_cf, edge_d = [], [], [], [], [], []
    for key, x, tau in zip(plate_key[developed], plate_x[developed], tau_x[developed]):
        column = cell_key == key
        if not column.any():
            raise ValueError(f"no cell column at plate station x = {x:.6g} m")
        order = np.argsort(cell_y[column])
        y = np.concatenate([[0.0], cell_y[column][order]])
        u = np.concatenate([[0.0], cell_u[column][order]])
        if np.any(y[1:] <= 0.0):
            raise ValueError(f"cell centres at x = {x:.6g} m must lie above the wall")
        u_e = float(u.max())
        if u_e <= 0.0:
            raise ValueError(f"no positive velocity in the column at x = {x:.6g} m")
        target = 0.99 * u_e
        i = int(np.argmax(u >= target))  # i >= 1 because u[0] = 0 < target
        delta = y[i - 1] + (target - u[i - 1]) * (y[i] - y[i - 1]) / (u[i] - u[i - 1])
        re_u = u_inf * x / nu
        re_e = u_e * x / nu
        re_x.append(re_u)
        ratio.append(u_e / u_inf)
        cf_err.append((2.0 * abs(tau) / u_inf**2) / blasius_cf(re_u) - 1.0)
        d_err.append(delta / blasius_delta99(float(x), re_u) - 1.0)
        edge_cf.append((2.0 * abs(tau) / u_e**2) / blasius_cf(re_e) - 1.0)
        edge_d.append(delta / blasius_delta99(float(x), re_e) - 1.0)
    return PlateBlasiusErrors(
        re_x=np.array(re_x),
        edge_velocity_ratio=np.array(ratio),
        cf_error=np.array(cf_err),
        delta99_error=np.array(d_err),
        edge_cf_error=np.array(edge_cf),
        edge_delta99_error=np.array(edge_d),
    )


def extract_plate_blasius_errors(
    case_dir: Path | str, config: FlatPlateConfig | None = None
) -> PlateBlasiusErrors:
    """Read a solved case and return :func:`plate_blasius_errors` for it.

    Requires ``pyvista`` (imported lazily) and a solved case on a
    solver-capable host.
    """
    return plate_blasius_errors(*_read_plate_solution(case_dir), config=config)


def _provenance(config: FlatPlateConfig) -> Dict[str, Any]:
    """Provenance metadata stamped into the case for traceability."""
    return {
        "validation_case": "flat_plate_blasius",
        "issue": "#1167",
        "reference": "Blasius (1908) similarity solution",
        "citations": [
            "Blasius, H. (1908), Grenzschichten in Fluessigkeiten mit "
            "kleiner Reibung",
            "https://tariqkhamlaj.com/2018/11/27/flow-over-a-flat-plate/",
            "https://cfdmonkey.com/verification-of-flow-over-a-flat-plate-in-openfoam/",
            "https://su2code.github.io/tutorials/Laminar_Flat_Plate/",
        ],
        "re_l": config.re_l,
        "plate_length_m": config.plate_length,
        "nu_m2_s": config.nu,
        "free_stream_velocity_m_s": config.free_stream_velocity,
        "tolerance": BLASIUS_TOLERANCE,
        "known_answers": {
            "cf_at_re_l": blasius_cf(config.re_l),
            "delta99_at_plate_length_m": blasius_delta99(
                config.plate_length, config.re_l
            ),
            "plate_cd": blasius_plate_cd(config.re_l),
        },
    }
