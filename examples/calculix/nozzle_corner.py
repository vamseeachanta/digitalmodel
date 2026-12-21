"""Sharp nozzle edge under pressure and torsion. N, mm, MPa."""

import argparse
from pathlib import Path

import numpy as np

from digitalmodel.solvers.calculix.stress_linearization import equivalent
from digitalmodel.verification import grid_convergence
from examples.calculix.nozzle_vessel import (
    Vessel,
    mesh,
    near,
    nominal_shear,
    scl,
    solve,
    stress_tensors,
)


def convergence(h, values):
    """Signed order on the last three halvings, with GCI only for decay."""
    sizes = np.asarray(h[-3:])
    if (
        len(h) != len(values)
        or len(sizes) != 3
        or not np.all(sizes > 0)
        or not np.allclose(sizes[:-1], 2 * sizes[1:])
    ):
        raise ValueError("Expected three successive mesh sizes with ratio two")
    coarse, fine = np.diff(values[-3:])
    if coarse * fine <= 0:
        return None, None, None
    p = np.log2(coarse / fine)
    if p <= 0:
        return p, None, None
    study = grid_convergence(sizes[::-1], values[-3:][::-1])
    return study.p, study.gci_fine_pct, study.f_ext


def pressure_metrics(v, xyz, result):
    """Von Mises from tensors on the same junction line for every mesh."""
    x, y, z = xyz.T
    edge = np.flatnonzero(
        near(np.hypot(x, y), v.b + v.tn) & near(np.hypot(y, z), v.a + v.t) & (z > 0)
    )
    line = scl(v, xyz, result, "junction")
    mb = line.membrane_bending
    return {
        "edge max": max(equivalent(stress_tensors(result, edge))[0]),
        "point": equivalent(mb[-1] + line.peak[-1])[0],
        "residual": equivalent(line.peak[-1])[0],
        "membrane": equivalent(line.membrane)[0],
        "combined": max(equivalent(mb[[0, -1]])[0]),
    }


def ring_torque(v, xyz, result, radius, sectors):
    """Torque carried outwards through a vertical cylinder in the shell.

    Integrate signed shear along each brick column, then around the cut.
    Reflect the quarter by MT antisymmetry. Positive tip torque gives
    negative shear traction on the outward radial face of the inner body.
    """
    x, y, z = xyz.T
    wall_r = np.hypot(y, z)
    cut = near(np.hypot(x, y), radius) & (z > 0) & (wall_r <= v.a + v.t + 1e-6)
    if sectors < 1 or radius < v.b + v.tn:
        raise ValueError("Expected a shell cut at or beyond the nozzle OD")
    forces = []
    for angle in np.linspace(0, np.pi / 2, sectors + 1):
        c, s = np.cos(angle), np.sin(angle)
        ids = np.flatnonzero(cut & near(x, radius * c) & near(y, radius * s))
        ids = ids[np.argsort(z[ids])]
        if not len(forces):
            stations = wall_r[ids]
        if (
            len(ids) < 2
            or not near(wall_r[ids[0]], v.a)
            or not near(wall_r[ids[-1]], v.a + v.t)
            or len(ids) != len(stations)
            or not near(wall_r[ids], stations).all()
        ):
            raise ValueError("Incomplete shell cut")
        # e_theta . sigma . e_r in Cartesian components.
        xx, yy, _, xy, _, _ = stress_tensors(result, ids).T
        shear = (yy - xx) * s * c + xy * (c * c - s * s)
        forces.append(np.diff(z[ids]) @ (shear[:-1] + shear[1:]) / 2)
    mean = np.mean(np.add(forces[1:], forces[:-1])) / 2
    return -2 * np.pi * radius**2 * mean


def torsion_metrics(v, xyz, result, n):
    """Compare a single through-wall mean and two closed-cut resultants."""
    r0 = v.b + v.tn
    torque = ring_torque(v, xyz, result, r0, 4 * n)
    return {
        "local xy": scl(v, xyz, result, "junction").membrane[3],
        "ring equivalent": nominal_shear(v, torque),
        "torque at OD": torque,
        "torque at OD+t": ring_torque(v, xyz, result, r0 + v.t, 4 * n),
    }


def main(directory, case, n=4):
    """Run one case per invocation. Keep the outer and angular mesh fixed."""
    v = Vessel()
    torque = 1e6
    loads = {"pressure": 2} if case == "pressure" else {"external": ("MT", torque)}
    print("Stresses in MPa, torques in N mm")
    if case == "torsion":
        print("Nominal shear", nominal_shear(v, torque))
    sizes, rows = [], []
    for splits in range(4 if n == 4 else 6):
        folder = directory / f"{case}-{n}-{splits}"
        xyz, cells = mesh(folder, v, n, splits=splits)
        result = solve(folder, v, xyz, cells, **loads)
        h = v.t / (n * 2**splits)
        if case == "pressure":
            row = pressure_metrics(v, xyz, result)
        else:
            row = torsion_metrics(v, xyz, result, n)
        print(f"h={h:g} mm, {len(cells)} bricks", {k: float(x) for k, x in row.items()})
        sizes.append(h)
        rows.append(row)
        if case == "torsion" and splits == 0 and n == 4:
            for variant in ("slide", "rim"):
                other = solve(
                    folder / variant, v, xyz, cells, **loads, **{variant: True}
                )
                values = torsion_metrics(v, xyz, other, n)
                print(variant, {k: float(x) for k, x in values.items()})
    for key in rows[0] if case == "pressure" else ["local xy"]:
        p, gci, limit = convergence(sizes, [row[key] for row in rows])
        if gci is None:
            order = "not established" if p is None else f"{p:.4f}"
            print(f"{key} order {order}, GCI and limit not established")
        else:
            print(f"{key} order {p:.4f}, fine GCI {gci:.4f}%, limit {limit:.4f} MPa")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    parser.add_argument("case", choices=["pressure", "torsion"])
    parser.add_argument("--n", type=int, choices=[2, 4], default=4)
    args = parser.parse_args()
    main(args.directory, args.case, args.n)
