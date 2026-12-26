"""Linear floating frame at still water level, with relative tower bending (SI)."""

from dataclasses import dataclass

import numpy as np
from scipy.linalg import eigh

from digitalmodel.marine_ops.fowt_quasi_static.response import mass_matrix
from .iea15_flexible_spec import rna_about_own_centre, tower_sections


def _numeric(name, values, *, complex_ok=False):
    """Keep masks and non-numeric values from silently entering the solver."""
    a = np.asarray(values)
    if (
        not a.size
        or np.ma.is_masked(values)
        or a.dtype.kind not in ("iufc" if complex_ok else "iuf")
        or not np.isfinite(a).all()
    ):
        raise ValueError(f"{name} requires finite numeric values")
    return a.astype(complex if np.iscomplexobj(a) else float, copy=False)


# Diagnose non-finite assembled entries below, including intermediate overflow.
@np.errstate(over="ignore", invalid="ignore", divide="ignore")
def beam(lengths, density, ei, rotary):
    """Cubic Hermite beam with consistent translational and rotary mass.

    Node coordinates are transverse displacement and its derivative along z.
    Leave the base rows intact for the rigid to elastic inertia projection.
    """
    properties = []
    for name, values in (
        ("lengths", lengths),
        ("density", density),
        ("ei", ei),
        ("rotary", rotary),
    ):
        a = _numeric(name, values)
        if a.ndim != 1 or np.any(a < 0 if name == "rotary" else a <= 0):
            raise ValueError(f"Invalid beam {name}")
        properties.append(a)
    m = np.zeros((2 * len(lengths) + 2,) * 2)
    k = np.zeros_like(m)
    nodes, weights = np.polynomial.legendre.leggauss(4)
    for i, (h, mu, bending, inertia) in enumerate(zip(*properties, strict=True)):
        s = slice(2 * i, 2 * i + 4)
        for x, w in zip((nodes + 1) / 2, weights / 2):
            u = np.array(
                [
                    1 - 3 * x * x + 2 * x**3,
                    h * x * (1 - x) ** 2,
                    3 * x * x - 2 * x**3,
                    h * x * x * (x - 1),
                ]
            )
            du = np.array(
                [
                    6 * x * (x - 1) / h,
                    1 - 4 * x + 3 * x * x,
                    6 * x * (1 - x) / h,
                    3 * x * x - 2 * x,
                ]
            )
            ddu = (
                np.array([(12 * x - 6) / h, 6 * x - 4, (6 - 12 * x) / h, 6 * x - 2]) / h
            )
            m[s, s] += w * h * (mu * np.outer(u, u) + inertia * np.outer(du, du))
            k[s, s] += w * h * bending * np.outer(ddu, ddu)
    if not (np.isfinite(m).all() and np.isfinite(k).all()):
        raise ValueError("Beam properties overflow the element matrices")
    return m, k


def reduce_modes(mass, stiffness):
    """First two fixed-interface modes, unit modal mass, positive tip."""
    mass = _numeric("mass", mass)
    stiffness = _numeric("stiffness", stiffness)
    if (
        mass.shape != stiffness.shape
        or mass.ndim != 2
        or mass.shape[0] != mass.shape[1]
        or len(mass) < 4
        or len(mass) % 2
    ):
        raise ValueError(
            "Expected matching beam matrices with two coordinates per node"
        )
    values, vectors = eigh(stiffness[2:, 2:], mass[2:, 2:], subset_by_index=(0, 1))
    if not np.all(values > 0):
        raise ValueError("Non-positive fixed-base stiffness mode")
    vectors[:, vectors[-2] < 0] *= -1
    return np.pad(vectors, ((2, 0), (0, 0))), np.sqrt(values)


@dataclass
class Frame:
    mass: np.ndarray
    stiffness: np.ndarray
    thrust: np.ndarray
    weight: np.ndarray
    base_inertia: np.ndarray
    base_gravity: np.ndarray
    base_z: float
    fixed_omega: np.ndarray


def _motion(r):
    """Map reference twists to linear velocity at r, v + omega cross r."""
    r = _numeric("position", r)
    if r.shape != (3,):
        raise ValueError("Expected a three-component position")
    return np.column_stack((np.eye(3), np.cross(np.eye(3), r).T))


def assemble(basis, data, hydrostatic):
    """Order x,y,z,roll,pitch,yaw,FA1,FA2,SS1,SS2. Angles in radians.

    Hydrostatics already include rigid weight restoring. Use the same rigid
    aggregation for both cases, then project only the additional elastic blocks.
    """
    hydrostatic = _numeric("hydrostatic", hydrostatic)
    if hydrostatic.shape != (6, 6):
        raise ValueError("Expected a 6 by 6 hydrostatic matrix")
    system = basis["system"]
    g = basis["environment"]["gravity"]["value"]
    top = system["tower_top"]["value"]
    hub = basis["turbine"]["hub_height"]["value"]
    sections = tower_sections(data)
    lengths, mu, ei, diameter = (
        np.array([row[key] for row in sections])
        for key in ("length", "mass_per_length", "bending_stiffness", "outer_diameter")
    )
    z = top - lengths.sum() + np.r_[0.0, lengths.cumsum()]
    mt, kt = beam(lengths, 1000 * mu, 1000 * ei, 1000 * mu * diameter**2 / 8)
    rna = rna_about_own_centre(basis)
    arm = np.array(rna["centre_of_mass_from_tower_top"])
    arm[1] = 0.0  # xz reflection symmetry, as in mass_matrix
    inertia = 1000 * np.array(rna["inertia_about_centre_of_mass"])
    inertia[1, [0, 2]] = inertia[[0, 2], 1] = 0.0
    mr = 1000 * rna["mass"]
    velocity = _motion(arm + [0, 0, top])
    mass = np.zeros((10, 10))
    mass[:6, :6] = mass_matrix(basis, system["adopted_reading"])
    k = np.zeros_like(mass)
    k[:6, :6] = np.diag(np.diag(hydrostatic))
    thrust, weight = np.zeros((2, 10))
    thrust[[0, 4]] = 1.0, hub
    weight[2] = -g * mass[2, 2]
    weight[4] = g * mr * arm[0]
    fixed = []
    for axis, rot, sign, modes in [(0, 4, 1, slice(6, 8)), (1, 3, -1, slice(8, 10))]:
        # Tip translation and slope move the eccentric RNA and rotate its tensor.
        tr = _motion(arm)[:, [axis, rot]] * [1, sign]
        spin = np.zeros((3, 2))
        spin[rot - 3, 1] = sign
        plane = mt.copy()
        plane[-2:, -2:] += mr * tr.T @ tr + spin.T @ inertia @ spin
        shapes, omega = reduce_modes(plane, kt)
        fixed.extend(omega)
        rigid = np.zeros((len(mt), 6))
        rigid[::2, axis] = 1.0
        rigid[::2, rot], rigid[1::2, rot] = sign * z, sign
        cross = rigid.T @ mt @ shapes + mr * velocity.T @ tr @ shapes[-2:]
        cross[3:] += inertia @ spin @ shapes[-2:]
        mass[:6, modes], mass[modes, :6] = cross, cross.T
        mass[modes, modes] = np.eye(2)
        k[modes, modes] = np.diag(omega**2)
        k[rot, modes] = k[modes, rot] = -sign * g * cross[axis]
        weight[modes] = -g * mr * tr[2] @ shapes[-2:]
        if axis == 0:
            thrust[modes] = np.array([1.0, hub - top]) @ shapes[-2:]

    # Cut just above the deck. Remove hull inertia before shifting the moment
    # from SWL to the cut. Keep the same reaction recovery for a locked tower.
    hull = _motion(system["platform_center_of_gravity"]["value"])
    hull_m = system["platform_mass"]["value"] * hull.T @ hull
    hull_m[3:, 3:] += np.array(system["platform_inertia_cg"]["value"])
    upper = mass[:6].copy()
    upper[:, :6] -= hull_m
    base_inertia = upper[4] - z[0] * upper[0]
    base_gravity = np.zeros(10)
    base_gravity[4] = g * base_inertia[0]
    base_gravity[6:8] = g * mass[0, 6:8]
    return Frame(
        mass, k, thrust, weight, base_inertia, base_gravity, z[0], np.array(fixed)
    )
