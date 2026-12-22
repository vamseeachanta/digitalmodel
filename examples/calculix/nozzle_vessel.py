"""Quarter cylinder and radial nozzle, N, mm, MPa, K. See the worked example."""

import argparse
from dataclasses import dataclass
from pathlib import Path

import numpy as np

from digitalmodel.fea.mesh_machine.components.nozzle import (
    Vessel,
    mesh,
    near,
    pressure_cards,
    pressure_restraints,
    wall_nodes,
)
from digitalmodel.solvers.calculix.nozzle import (
    boundary_cards,
    model_cards,
    run_deck,
    stress_tensors,
)
from digitalmodel.solvers.calculix.stress_linearization import (
    StressLine,
    elastic_checks,
    equivalent,
    linearize,
)
from digitalmodel.verification import mesh_independence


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
    yield from model_cards(xyz, cells)
    if delta_t or gradient:
        yield "*INITIAL CONDITIONS,TYPE=TEMPERATURE\nALL,0."
    x, y, z = xyz.T
    if external is None:
        fixed = pressure_restraints(v, xyz)
    else:
        fixed = np.zeros_like(xyz, dtype=bool)
        for axis, plane in enumerate((x, y)):
            fixed[near(plane, 0)] |= (np.arange(3) == axis) ^ (axis in odd)
        # In the sliding-end comparison retain both transverse restraints.
        fixed[near(x, v.half_length), 1 if slide else 0 :] = True
    yield from boundary_cards(fixed)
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
    return run_deck(directory, deck(v, xyz, cells, **loads))


def scl(v, xyz, results, station):
    """Through-wall line in the axial symmetry plane, from ID to OD."""
    ids, distance = wall_nodes(v, xyz, station)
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
