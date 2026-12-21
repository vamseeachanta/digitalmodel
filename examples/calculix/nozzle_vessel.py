"""Quarter cylinder and radial nozzle, N, mm, MPa, K. See the worked example."""

import argparse
import os
import subprocess
from dataclasses import dataclass
from pathlib import Path

import numpy as np

from digitalmodel.solvers.calculix import CalculiXResultParser
from digitalmodel.solvers.calculix.stress_linearization import (
    StressLine,
    elastic_checks,
    equivalent,
    linearize,
)
from digitalmodel.verification import mesh_independence


@dataclass(frozen=True)
class Vessel:
    diameter: float = 1000  # inside
    t: float = 10
    nozzle_diameter: float = 80  # inside
    tn: float = 10
    projection: float = 100
    half_length: float = 1200

    @property
    def a(self):
        return self.diameter / 2

    @property
    def b(self):
        return self.nozzle_diameter / 2


def _grade_corner(x, u, w, cells, v, n, splits):
    """Bisect the strip next to the sharp edge, keeping the angular mesh."""
    k = n + splits
    # Distances from the corner, in fractions of each adjoining block.
    edges = np.r_[0, 0.5 ** np.arange(splits, 0, -1), 1 : n + 1] / n

    def grade(offset, below, above):
        span = np.where(offset < 0, below, above)
        return (
            np.sign(offset)
            * span
            * np.interp(np.abs(offset) / span, np.linspace(0, 1, k + 1), edges)
        )

    r0 = v.b + v.tn
    radius = np.hypot(x, u)
    # Interior angular midsides can lie on chords. Restore their radii
    # from the endpoints before grading so thin bricks do not invert.
    rings = cells[np.all(radius[cells[:, :4]] <= r0 + v.t + 1e-6, axis=1)]
    for mid, end in [(9, 1), (11, 3), (13, 5), (15, 7)]:
        radius[rings[:, mid]] = radius[rings[:, end]]
    mask = radius <= r0 + v.t + 1e-6
    target = r0 + grade(radius[mask] - r0, v.tn, v.t)
    scale = target / np.hypot(x[mask], u[mask])
    x[mask] *= scale
    u[mask] *= scale
    mask = w <= v.t + 0.1 * v.projection + 1e-6
    w[mask] = v.t + grade(w[mask] - v.t, v.t, 0.1 * v.projection)


def mesh(directory: Path, v: Vessel, n: int, *, splits: int = 0):
    """Mesh in x,u,w then wrap u around the vessel axis, w through the wall."""
    params = dict(
        a=v.a, t=v.t, b=v.b, tn=v.tn, L=v.half_length, projection=v.projection, n=n
    )
    patch = 2 * (v.b + v.tn + v.t)
    if (
        not all(np.isfinite(x) and x > 0 for x in params.values())
        or patch >= min(v.a, v.half_length)
        or type(n) is not int
    ):
        raise ValueError(
            "Need positive dimensions, a fitting nozzle patch and integer n"
        )
    if type(splits) is not int or splits < 0:
        raise ValueError("Corner splits must be a nonnegative integer")
    params["splits"] = splits
    args = [s for key, val in params.items() for s in ("-setnumber", key, str(val))]
    directory.mkdir(parents=True, exist_ok=True)
    subprocess.run(
        [
            "gmsh",
            "-3",
            str(Path(__file__).resolve().with_suffix(".geo")),
            *args,
            "-format",
            "msh2",
            "-o",
            "mesh.msh",
            "-v",
            "2",
        ],
        cwd=directory,
        check=True,
        timeout=60,
    )
    # The .geo exports a single physical group containing only 20-node bricks.
    lines = (directory / "mesh.msh").read_text().splitlines()
    nodes = np.loadtxt(lines[lines.index("$Nodes") + 2 : lines.index("$EndNodes")])
    cells = np.loadtxt(
        lines[lines.index("$Elements") + 2 : lines.index("$EndElements")], dtype=int
    )
    if not np.array_equal(nodes[:, 0], np.arange(1, len(nodes) + 1)) or not np.all(
        cells[:, 1:3] == [17, 2]
    ):
        raise ValueError("Unexpected Gmsh node numbering or element type")
    # Gmsh manual section 10.2 -> CalculiX C3D20R edge order, zero based.
    conn = (
        cells[:, 5:][
            :, [0, 1, 2, 3, 4, 5, 6, 7, 8, 11, 13, 9, 16, 18, 19, 17, 10, 12, 14, 15]
        ]
        - 1
    )
    x, u, w = nodes[:, 1:].T
    if splits:
        _grade_corner(x, u, w, conn, v, n, splits)
    r = v.a + np.minimum(w, v.t)
    # Keep projected y=u within the patch so the bore is cylindrical even
    # through the shell. Outside it, complete the half circumference.
    angle = np.arcsin(patch / r)
    theta = angle + (np.pi - angle) * (u - patch) / (np.pi * v.a - patch)
    y = np.where(u <= patch, u, r * np.sin(theta))
    z = np.where(u <= patch, np.sqrt(r * r - y * y), r * np.cos(theta))
    z += np.maximum(0, w - v.t) * (v.a + v.t + v.projection - z) / v.projection
    return np.column_stack((x, y, z)), conn


def near(x, value):
    return np.isclose(x, value, atol=1e-6, rtol=0)


def pressure_cards(v, xyz, cells, pressure):
    """Internal faces and the two open cuts, with tensile end tractions."""
    x, y, z = xyz.T
    faces = [
        (1, [0, 1, 2, 3], near(np.hypot(y, z), v.a), pressure),
        (6, [3, 0, 4, 7], near(np.hypot(x, y), v.b) & (z > 0), pressure),
        (
            4,
            [1, 2, 6, 5],
            near(x, v.half_length),
            -pressure * v.a**2 / ((v.a + v.t) ** 2 - v.a**2),
        ),
        (
            2,
            [4, 5, 6, 7],
            near(z, v.a + v.t + v.projection),
            -pressure * v.b**2 / ((v.b + v.tn) ** 2 - v.b**2),
        ),
    ]
    yield "*DLOAD"
    for face, corners, mask, load in faces:
        ids = np.flatnonzero(mask[cells[:, corners]].all(axis=1))
        if not len(ids):
            raise ValueError(f"Missing pressure face P{face}")
        for i in ids:
            yield f"{i + 1},P{face},{load:.12g}"


# Planes with antisymmetric displacement for each separate load case.
# Indices 0, 1 refer to x=0 and y=0 respectively.
ODD = {"P": (), "Vc": (1,), "VL": (0,), "Mc": (0,), "ML": (1,), "MT": (0, 1)}


def tip_forces(v, xyz, component, magnitude, *, rim=False):
    """Tip loads about the end centre. L=x, c=y, nozzle axis=z."""
    ids = np.flatnonzero(near(xyz[:, 2], v.a + v.t + v.projection))
    if rim:
        if component != "MT":
            raise ValueError("The rim loading comparison requires torsion")
        ids = ids[near(np.hypot(*xyz[ids, :2].T), v.b + v.tn)]
        if not len(ids):
            raise ValueError("Missing nozzle tip rim")
    x, y = xyz[ids, :2].T
    # Each axis node is shared by two quadrants. Normalize the first
    # moments on the discrete tip so the reflected load has exact resultants.
    w = np.where(near(x, 0) | near(y, 0), 0.5, 1.0)
    w /= w.sum()
    f = np.zeros((len(ids), 3))
    if component == "MT":
        f[:, 0], f[:, 1] = -y, x
        f /= w @ (x * x + y * y)
    elif component == "ML":
        f[:, 2] = y / (w @ (y * y))
    elif component == "Mc":
        f[:, 2] = -x / (w @ (x * x))
    else:
        f[:, {"VL": 0, "Vc": 1, "P": 2}[component]] = 1
    return ids, f * (magnitude * w[:, None] / 4)


def deck(
    v,
    xyz,
    cells,
    *,
    pressure=0,
    delta_t=0,
    gradient=0,
    external=None,
    slide=False,
    rim=False,
):
    """Single static case. Gradient is the specified outer minus inner rise."""
    if not np.isfinite([pressure, delta_t, gradient]).all() or pressure < 0:
        raise ValueError("Expected finite loads with nonnegative internal pressure")
    if (slide or rim) and (external is None or external[0] != "MT"):
        raise ValueError("End restraint and tip variants require torsion")
    odd = ()
    if external is not None:
        component, magnitude = external
        if (
            component not in ODD
            or not np.isfinite(magnitude)
            or pressure
            or delta_t
            or gradient
        ):
            raise ValueError("Supply one separate nozzle load case")
        odd = ODD[component]
    yield "*NODE,NSET=ALL"
    for i, (x, y, z) in enumerate(xyz, 1):
        yield f"{i},{x:.12g},{y:.12g},{z:.12g}"
    yield "*ELEMENT,TYPE=C3D20R,ELSET=WALL"
    for i, row in enumerate(cells + 1, 1):
        yield f"{i}," + ",".join(map(str, row[:15])) + ","
        yield ",".join(map(str, row[15:]))
    yield "*MATERIAL,NAME=ELASTIC\n*ELASTIC\n200000.,0.3\n*EXPANSION\n1.2e-5"
    yield "*SOLID SECTION,ELSET=WALL,MATERIAL=ELASTIC"
    if delta_t or gradient:
        yield "*INITIAL CONDITIONS,TYPE=TEMPERATURE\nALL,0."
    x, y, z = xyz.T
    yield "*BOUNDARY"
    fixed = np.zeros_like(xyz, dtype=bool)
    for axis, plane in enumerate((x, y)):
        fixed[near(plane, 0)] |= (np.arange(3) == axis) ^ (axis in odd)
    if external is None:
        # Only a rigid z translation remains.
        anchor = np.flatnonzero(near(x, v.half_length) & near(y, 0) & near(z, -v.a))
        fixed[anchor.item(), 2] = True
    else:
        # In the sliding-end comparison retain both transverse restraints.
        fixed[near(x, v.half_length), 1 if slide else 0 :] = True
    for i, dof in np.argwhere(fixed):
        yield f"{i + 1},{dof + 1},{dof + 1}"
    yield "*STEP\n*STATIC"
    if pressure:
        yield from pressure_cards(v, xyz, cells, pressure)
    if external is not None:
        yield "*CLOAD"
        ids, forces = tip_forces(v, xyz, component, magnitude, rim=rim)
        for i, dof in np.argwhere(forces != 0):
            yield f"{ids[i] + 1},{dof + 1},{forces[i, dof]:.12g}"
    if delta_t or gradient:
        yield "*TEMPERATURE"
        shell = (np.hypot(y, z) - v.a) / v.t
        neck = (np.hypot(x, y) - v.b) / v.tn
        fraction = np.where(z > 0, np.minimum(shell, neck), shell)
        for i, temp in enumerate(delta_t + gradient * fraction, 1):
            yield f"{i},{temp:.12g}"
    yield "*NODE FILE\nU\n*EL FILE\nS\n*END STEP"


def solve(directory, v, xyz, cells, **loads):
    directory.mkdir(parents=True, exist_ok=True)
    path = directory / "vessel.inp"
    path.write_text("\n".join(deck(v, xyz, cells, **loads)) + "\n")
    result = subprocess.run(
        ["ccx", "-i", "vessel"],
        cwd=directory,
        timeout=180,
        env={**os.environ, "OMP_NUM_THREADS": "1"},
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
    )
    if (
        result.returncode
        or "*ERROR" in result.stdout
        or "Job finished" not in result.stdout
    ):
        raise RuntimeError(result.stdout[-2000:])
    parser = CalculiXResultParser("vessel", directory)
    last = parser.parse_sta_file()["last_converged"]
    if not last or not near(last["step_time"], 1):
        raise RuntimeError("Static step did not reach full load")
    return parser.parse_frd_file()


def stress_tensors(results, ids):
    """Select FRD tensors by zero-based mesh node indices."""
    components = ("sxx", "syy", "szz", "sxy", "syz", "szx")
    return np.array([[results["stresses"][i + 1][k] for k in components] for i in ids])


def scl(v, xyz, results, station):
    """Through-wall line in the axial symmetry plane, from ID to OD."""
    x, y, z = xyz.T
    locations = {"far": 0, "crown": v.b + v.tn + v.t, "junction": v.b + v.tn}
    radius = -z if station == "far" else z
    ids = np.flatnonzero(
        near(x, locations[station])
        & near(y, 0)
        & (radius >= v.a - 1e-6)
        & (radius <= v.a + v.t + 1e-6)
    )
    ids = ids[np.argsort(radius[ids])]
    distance = radius[ids] - v.a
    if len(ids) < 2 or not near(distance[0], 0) or not near(distance[-1], v.t):
        raise ValueError("Incomplete SCL")
    return linearize(distance, stress_tensors(results, ids))


@dataclass(frozen=True)
class PressureCase:
    layers: int
    elements: int
    far: StressLine
    crown: StressLine


def pressure_study(directory, v, pressure):
    """Refine all three directions. Track the same crown hoop membrane."""
    cases = []
    for n in (2, 3, 4):
        folder = directory / f"pressure-{n}"
        xyz, cells = mesh(folder, v, n)
        result = solve(folder, v, xyz, cells, pressure=pressure)
        cases.append(
            PressureCase(
                n, len(cells), scl(v, xyz, result, "far"), scl(v, xyz, result, "crown")
            )
        )
    study = mesh_independence(
        [v.t / c.layers for c in cases],
        [c.crown.membrane[1] for c in cases],
        target_gci_pct=1,
    )
    return cases, study


def plot_line(line, path):
    """Plot the axial component, where the bending contribution is largest."""
    from matplotlib.figure import Figure

    fig = Figure(figsize=(7.2, 3.8), layout="constrained")
    ax = fig.subplots()
    x = line.distance
    mb = line.membrane_bending[:, 0]
    ax.axhline(line.membrane[0], color="#86510c", ls=":", lw=2, label="Membrane")
    ax.plot(x, mb, color="#147969", lw=2, label="Membrane + bending")
    ax.plot(
        x, mb + line.peak[:, 0], "o", color="#263555", ms=5, label="Calculated nodes"
    )
    ax.set(xlabel="Distance from bore (mm)", ylabel="Axial stress (MPa)")
    ax.set_title("Shell crown  /  internal pressure", loc="left", weight="bold")
    ax.spines[["top", "right"]].set_visible(False)
    ax.grid(axis="y", alpha=0.2)
    ax.legend(frameon=False)
    fig.savefig(path, dpi=160)


def nominal_shear(v, torque):
    """WRC 537, 4.3.4, circular attachment. Magnitude in MPa."""
    return abs(torque) / (2 * np.pi * (v.b + v.tn) ** 2 * v.t)


def main(directory):
    v = Vessel()
    pressure = 2
    cases, study = pressure_study(directory, v, pressure)
    print("Layers   Bricks   Remote hoop   Remote axial   Crown hoop (MPa)")
    for case in cases:
        axial, hoop = case.far.membrane[:2]
        print(
            f"{case.layers:6} {case.elements:8} {hoop:13.5f} {axial:14.5f} {case.crown.membrane[1]:12.5f}"
        )
    fine = cases[-1]
    axial, hoop = fine.far.membrane[:2]
    change = fine.crown.membrane[1] - cases[-2].crown.membrane[1]
    print(
        f"Crown change {change:+.5f} MPa, order {study.p:.3f}, fine GCI {study.gci_pct[0]:.4f}%"
    )
    print(
        f"Extrapolated hoop {study.f_ext:.4f} MPa, recommended spacing (mm) {study.recommended_h}"
    )
    for name, actual, reference in [
        ("Lamé hoop", hoop, pressure * v.a / v.t),
        ("Lamé axial", axial, pressure * v.a**2 / ((v.a + v.t) ** 2 - v.a**2)),
        ("Barlow hoop (OD)", hoop, pressure * (v.a + v.t) / v.t),
        ("Thin-wall axial (ID)", axial, pressure * v.a / (2 * v.t)),
    ]:
        print(
            f"{name} {reference:.5f} MPa, FE difference {actual - reference:+.5f} MPa ({100 * (actual / reference - 1):+.4f}%)"
        )
    plot_line(fine.crown, directory / "nozzle-scl.png")
    for name in ("membrane", "membrane_bending", "peak"):
        vm, tresca = equivalent(getattr(fine.crown, name))
        print(f"{name} max von Mises {np.max(vm):.3f}, Tresca {np.max(tresca):.3f} MPa")

    xyz, cells = mesh(directory, v, fine.layers)
    free = solve(directory / "uniform", v, xyz, cells, delta_t=60)
    end = np.flatnonzero(near(xyz[:, 0], v.half_length))[0]
    print("Free axial motion (mm)", free["displacements"][end + 1]["dx"])
    hot = solve(directory / "gradient", v, xyz, cells, delta_t=60, gradient=-20)
    thermal = scl(v, xyz, hot, "crown")
    checks = elastic_checks(fine.far, fine.crown, thermal, allowable=120, s_ps=360)
    for category, check in checks.items():
        status = "PASS" if check["passes"] else "FAIL"
        print(
            f"{category} {check['stress']:.3f} MPa, limit {check['limit']} MPa, {status}"
        )

    torque = 1e6
    torsion = solve(directory / "torsion", v, xyz, cells, external=("MT", torque))
    shear = scl(v, xyz, torsion, "junction").membrane[3]
    nominal = nominal_shear(v, torque)
    print(
        f"Junction |xy| {abs(shear):.4f} MPa, WRC 537 {nominal:.4f} MPa, difference {abs(shear) - nominal:+.4f} MPa"
    )


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "directory", type=Path, help="Output directory for decks, results and plot"
    )
    main(parser.parse_args().directory)
