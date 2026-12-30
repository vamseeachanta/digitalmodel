"""Concentric-cylinder conduction check: Gmsh mesh, ElmerGrid, ElmerSolver.

The annulus r_inner <= r <= r_outer holds a uniform conductor of conductivity
sigma (S/m) with fixed potentials on both circles. Laplace's equation then has
the closed form V(r) = V_i + (V_o - V_i) ln(r / r_i) / ln(r_o / r_i), and the
radial current density is J_r = sigma (V_i - V_o) / (r ln(r_o / r_i)); the
current per unit length leaving the inner electrode is 2 pi r J_r, constant.
SI units throughout: m, V, S/m, A/m^2, A/m.
See OpenStax, University Physics Volume 2, §§8.1 (cylindrical capacitor),
9.2 (current density) and 9.3 (conductivity).
"""

from __future__ import annotations

import shutil
import subprocess
from pathlib import Path

import numpy as np

from digitalmodel.common import validate

_SIF = """Header
  Mesh DB "." "mesh"
End
Simulation
  Coordinate System = Cartesian 2D
  Simulation Type = Steady State
  Steady State Max Iterations = 1
End
Body 1
  Target Bodies(1) = 3
  Equation = 1
  Material = 1
End
Material 1
  Electric Conductivity = {sigma!r}
End
Equation 1
  Active Solvers(1) = 1
End
Solver 1
  Equation = Stat Current Solver
  Procedure = "StatCurrentSolve" "StatCurrentSolver"
  Variable = Potential
  Calculate Volume Current = True
  Calculate Loads = True
  Linear System Solver = Iterative
  Linear System Iterative Method = BiCGStab
  Linear System Preconditioning = ILU0
  Linear System Convergence Tolerance = 1.0e-12
  Linear System Max Iterations = 5000
End
Solver 2
  Exec Solver = After All
  Equation = SaveLine
  Procedure = "SaveData" "SaveLine"
  Filename = "line.dat"
  Polyline Coordinates(2,2) = {r_inner!r} 0.0 {r_outer!r} 0.0
  Polyline Divisions(1) = {divisions}
End
Solver 3
  Exec Solver = After All
  Equation = SaveScalars
  Procedure = "SaveData" "SaveScalars"
  Filename = "scalars.dat"
  Variable 1 = Potential Loads
  Operator 1 = boundary sum
  Mask Name 1 = Inner
End
Boundary Condition 1
  Target Boundaries(1) = 1
  Potential = {v_inner!r}
  Inner = Logical True
End
Boundary Condition 2
  Target Boundaries(1) = 2
  Potential = {v_outer!r}
End
"""


def _fits(name, value, *, nonzero=False):
    """Refuse nonfinite results and nonzero currents rounded to zero."""
    if not np.all(np.isfinite(value)) or (nonzero and np.any(value == 0)):
        raise ValueError(f"{name} must fit in a float")
    return value


def _log_ratio(x, r_i):
    """ln(x / r_i) as log1p((x - r_i) / r_i).

    x - r_i is exact for r_i <= x <= 2 r_i (Sterbenz), so thin gaps keep their
    true ratio; rounding x / r_i first would round every r_o = nextafter(r_i)
    to 1 + 2**-52 whatever r_i is.
    """
    return np.log1p((x - r_i) / r_i)


def _inputs(r_inner, r_outer, v_inner, v_outer):
    """Validate radii (m, 0 < r_inner < r_outer) and potentials (V, finite).

    Also refuses inputs whose ratio r_outer / r_inner or span v_outer - v_inner
    overflows a float (for example r_inner = 5e-324 m with r_outer = 1 m).
    """
    r_i = validate.positive("r_inner", r_inner)
    r_o = validate.positive("r_outer", r_outer)
    if not r_o > r_i:
        raise ValueError(f"r_outer must exceed r_inner, got {r_o!r} <= {r_i!r}")
    v_i = validate.finite("v_inner", v_inner)
    v_o = validate.finite("v_outer", v_outer)
    _fits("r_outer / r_inner", (r_o - r_i) / r_i)
    _fits("v_outer - v_inner", v_o - v_i)
    return r_i, r_o, v_i, v_o


def _radii(r, r_i, r_o):
    radii = validate.finite_values("r", r)
    if radii.size and (radii.min() < r_i or radii.max() > r_o):
        raise ValueError(f"r must lie in [{r_i!r}, {r_o!r}]")
    return radii


def coaxial_potential(r, r_inner, r_outer, v_inner, v_outer):
    """Analytic potential (V) at radii r (m), r_inner <= r <= r_outer."""
    r_i, r_o, v_i, v_o = _inputs(r_inner, r_outer, v_inner, v_outer)
    radii = _radii(r, r_i, r_o)
    # Measure from the nearer boundary in log space. Subtracting a nearly
    # full voltage drop from v_i can erase v_o and the last interior values.
    inner = _log_ratio(radii, r_i)
    outer = _log_ratio(r_o, radii)
    fraction = np.minimum(inner, outer) / _log_ratio(r_o, r_i)
    return np.where(inner <= outer, v_i + (v_o - v_i) * fraction,
                    v_o + (v_i - v_o) * fraction)[()]


def coaxial_current_density(r, r_inner, r_outer, v_inner, v_outer, conductivity):
    """Analytic radial current density (A/m^2, positive outward); conductivity > 0 S/m."""
    r_i, r_o, v_i, v_o = _inputs(r_inner, r_outer, v_inner, v_outer)
    sigma = validate.positive("conductivity", conductivity)
    radii = _radii(r, r_i, r_o)
    _fits("conductivity * (v_inner - v_outer)", sigma * (v_i - v_o))
    # J = sigma (V_i - V_o) / (r ln): split sigma, V_i - V_o and r into
    # mantissa and exponent, so no product can overflow or go subnormal.
    # For nonzero drive, |m_s m_v| lies in [0.25, 1), m_r in [0.5, 1) and ln in [1.1e-16, 709.8],
    # so the quotient lies in [3.5e-4, 1.8e16]; ldexp then rounds once and
    # gives inf only when J itself does not fit.
    m_s, e_s = np.frexp(sigma)
    m_v, e_v = np.frexp(v_i - v_o)
    m_r, e_r = np.frexp(radii)
    with np.errstate(over="ignore", under="ignore"):
        density = np.ldexp((m_s * m_v) / (m_r * _log_ratio(r_o, r_i)), e_s + e_v - e_r)
    return _fits("current density", density, nonzero=v_i != v_o)


def coaxial_current_per_length(r_inner, r_outer, v_inner, v_outer, conductivity):
    """Analytic current per unit length (A/m) leaving the inner electrode."""
    r_i, r_o, v_i, v_o = _inputs(r_inner, r_outer, v_inner, v_outer)
    sigma = validate.positive("conductivity", conductivity)
    _fits("conductivity * (v_inner - v_outer)", sigma * (v_i - v_o))
    # As for density, nonzero |m_s m_v| lies in [0.25, 1)
    # and 2 pi / ln in [8.8e-3, 5.7e16], so the product lies in
    # [2.2e-3, 5.7e16] and ldexp overflows only when I' itself does not fit.
    m_s, e_s = np.frexp(sigma)
    m_v, e_v = np.frexp(v_i - v_o)
    with np.errstate(over="ignore", under="ignore"):
        current = np.ldexp(m_s * m_v * (2.0 * np.pi / _log_ratio(r_o, r_i)), e_s + e_v)
    return _fits("current per length", current, nonzero=v_i != v_o)


def elmer_available() -> bool:
    """True when ElmerGrid, ElmerSolver and the gmsh Python module are present."""
    try:
        import gmsh  # noqa: F401
    except (ImportError, OSError):
        return False
    return all(shutil.which(tool) for tool in ("ElmerGrid", "ElmerSolver"))


def _mesh_annulus(path: Path, r_i: float, r_o: float, size: float) -> None:
    import gmsh

    if gmsh.isInitialized():
        raise RuntimeError("Close the active Gmsh session before meshing the annulus")
    gmsh.initialize(["-noenv"], readConfigFiles=False)
    try:
        gmsh.option.setNumber("General.Terminal", 0)
        outer = gmsh.model.occ.addDisk(0, 0, 0, r_o, r_o)
        inner = gmsh.model.occ.addDisk(0, 0, 0, r_i, r_i)
        (surface,), _ = gmsh.model.occ.cut([(2, outer)], [(2, inner)])
        gmsh.model.occ.synchronize()
        curves = {1: [], 2: []}
        for _, tag in gmsh.model.getBoundary([surface], oriented=False):
            x_max = gmsh.model.getBoundingBox(1, tag)[3]
            curves[1 if abs(x_max - r_i) < abs(x_max - r_o) else 2].append(tag)
        gmsh.model.addPhysicalGroup(1, curves[1], 1, "inner")
        gmsh.model.addPhysicalGroup(1, curves[2], 2, "outer")
        gmsh.model.addPhysicalGroup(2, [surface[1]], 3, "conductor")
        gmsh.option.setNumber("Mesh.MeshSizeMax", size)
        gmsh.option.setNumber("Mesh.MeshSizeMin", size)
        gmsh.option.setNumber("Mesh.MshFileVersion", 2.2)
        gmsh.option.setNumber("Mesh.ElementOrder", 2)
        gmsh.model.mesh.generate(2)
        gmsh.write(str(path))
    finally:
        gmsh.finalize()


def solve_coaxial(r_inner, r_outer, v_inner, v_outer, conductivity, workdir,
                  mesh_size, divisions=20):
    """Solve the annulus with Elmer (quadratic triangles, mesh_size in m).

    Returns ``r`` (m), ``potential`` (V) and ``current_density`` (A/m^2, radial)
    along y = 0 from SaveLine, plus ``current_per_length`` (A/m): the sum of
    Elmer's nodal potential loads on the inner circle. The SaveLine current is
    averaged from element gradients, so it is least accurate on the electrodes.
    """
    r_i, r_o, v_i, v_o = _inputs(r_inner, r_outer, v_inner, v_outer)
    sigma = validate.positive("conductivity", conductivity)
    _fits("conductivity * (v_inner - v_outer)", sigma * (v_i - v_o))
    size = validate.in_range("mesh_size", mesh_size, 0.0, r_i, low_inclusive=False)
    if isinstance(divisions, (bool, np.bool_)) or not isinstance(divisions, (int, np.integer)):
        raise TypeError(f"divisions must be an integer, got {divisions!r}")
    count = int(validate.in_range("divisions", divisions, 1, 10_000))
    if isinstance(workdir, str) and not workdir:
        raise ValueError("workdir must not be empty")
    try:
        work = Path(workdir)
    except TypeError as exc:
        raise TypeError("workdir must be a path") from exc
    if not elmer_available():
        raise RuntimeError("Elmer FEM (ElmerGrid, ElmerSolver) and gmsh are required")
    work.mkdir(parents=True, exist_ok=True)
    _mesh_annulus(work / "annulus.msh", r_i, r_o, size)
    run = dict(cwd=work, check=True, capture_output=True, text=True, timeout=600)
    subprocess.run(["ElmerGrid", "14", "2", "annulus.msh", "-out", "mesh"], **run)
    (work / "case.sif").write_text(_SIF.format(
        sigma=sigma, r_inner=r_i, r_outer=r_o, divisions=count,
        v_inner=v_i, v_outer=v_o))
    (work / "ELMERSOLVER_STARTINFO").write_text("case.sif\n")
    tables = (work / "line.dat", work / "scalars.dat")
    previous = {path: _file_stamp(path) for path in tables if path.exists()}
    subprocess.run(["ElmerSolver", "case.sif"], **run)
    for path, stamp in previous.items():
        if _file_stamp(path) == stamp:
            raise ValueError(f"{path.name} was not updated by ElmerSolver")
    load = "boundary sum: potential loads over bc inner"
    data, columns = _read_saved(tables[0], "coordinate 1", "potential", "volume current 1")
    scalars, names = _read_saved(tables[1], load)
    if len(scalars) != 1:
        raise ValueError("scalars.dat must contain one steady-state result")
    x = data[:, columns["coordinate 1"]]
    if x.size != count + 1:
        raise ValueError(f"line.dat has {x.size} samples, expected {count + 1}")
    order = np.argsort(x)
    radii = x[order]
    # SaveLine divides the requested segment uniformly. Allow interpolation
    # and output rounding at the same relative tolerance as the endpoint check.
    expected = np.linspace(r_i, r_o, count + 1)
    if np.any(np.diff(radii) <= 0) or not np.allclose(radii, expected, rtol=1e-6, atol=0):
        raise ValueError("line.dat radii do not match the requested polyline")
    return {
        "r": radii,
        "potential": data[order, columns["potential"]],
        "current_density": data[order, columns["volume current 1"]],
        "current_per_length": float(scalars[0, names[load]]),
    }


def _file_stamp(path: Path) -> tuple[int, int, int]:
    stat = path.stat()
    return stat.st_ino, stat.st_size, stat.st_mtime_ns


def _read_saved(path: Path, *required: str) -> tuple[np.ndarray, dict]:
    """Read an Elmer SaveData table and its column names (from ``.names``)."""
    columns = {}
    names = path.with_name(path.name + ".names")
    for line in names.read_text().splitlines():
        head, _, label = line.partition(":")
        if head.strip().isdigit() and label.strip():
            key, index = label.strip(), int(head) - 1
            if key in columns or index in columns.values():
                raise ValueError(f"{names.name} contains a duplicate column")
            columns[key] = index
    for key in required:
        if key not in columns:
            raise ValueError(f"{names.name} is missing {key}")
    data = np.loadtxt(path, ndmin=2)
    if not data.size:
        raise ValueError(f"{path.name} contains no results")
    if any(index < 0 or index >= data.shape[1] for index in columns.values()):
        raise ValueError(f"{names.name} contains an invalid column number")
    return _fits(path.name, data), columns
