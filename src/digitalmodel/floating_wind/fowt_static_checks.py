"""Licence-free checks of a generated floating wind (fowt) model.

The checks read the generator's ``fowt`` spec (OrcaFlex units: te, kN, m),
convert to SI and compute, without a licensed solver:

* static equilibrium in still water (heave, pitch and surge) with elastic
  catenary mooring lines on a frictionless flat seabed;
* fairlead tensions at equilibrium;
* the 6x6 mooring stiffness at equilibrium by central differences;
* rigid-body natural periods: coupled surge-heave-pitch and uncoupled yaw,
  with added mass iterated at each mode's own frequency from the WAMIT
  radiation table;
* the mean offset under a steady rotor thrust.

The elastic catenary with seabed contact follows the closed-form equations
used in quasi-static mooring codes (e.g. Jonkman 2007, NREL/TP-500-41958,
section 2.5, pp. 39 and 41, with zero seabed friction). Hydrostatics are linear about the
undisplaced position, using the generator's full OrcaFlex matrix, which holds
both buoyancy and weight moment-arm terms.
"""

from __future__ import annotations

import itertools
import math
import numbers
from dataclasses import dataclass

import numpy as np
from scipy.linalg import eig
from scipy.optimize import fsolve

from digitalmodel.common import validate

KILO = 1000.0
# Span, as a fraction of the line length, below which a line is solved as a
# vertical elastic bar; fsolve stalls on the catenary for a span of 1e-11 m.
_VERTICAL_SPAN = 1.0e-6


# --------------------------------------------------------------- catenary
def catenary_endpoint(h: float, v: float, length: float, w: float, ea: float) -> tuple[float, float]:
    """Horizontal and vertical span of a line with fairlead forces ``h``, ``v``.

    Elastic catenary (axial stiffness ``ea``, N); ``ea`` -> infinity gives the
    inextensible catenary of the other touchdown solvers.

    ``w`` is the submerged weight per unit length (N/m). If ``v < w L`` part
    of the line rests on the seabed (zero friction); that branch places the
    seabed at the anchor elevation.

    A boolean is refused rather than read as 1, and inputs whose spans
    overflow a float raise ``ValueError`` rather than return an infinite span.
    """
    for name, value in (("h", h), ("v", v), ("length", length), ("w", w), ("ea", ea)):
        _check_number(name, value)
    for name, value in (("h", h), ("length", length), ("w", w), ("ea", ea)):
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be finite and > 0, got {value}")
    if not math.isfinite(v) or v < 0:
        raise ValueError(f"v must be finite and >= 0, got {v}")
    try:
        if v < w * length:
            grounded = length - v / w
            x = grounded + (h / w) * math.asinh(v / h) + h * length / ea
            z = (h / w) * (math.sqrt(1.0 + (v / h) ** 2) - 1.0) + v ** 2 / (2.0 * ea * w)
        else:
            va = v - w * length
            x = (h / w) * (math.asinh(v / h) - math.asinh(va / h)) + h * length / ea
            z = ((h / w) * (math.sqrt(1.0 + (v / h) ** 2) - math.sqrt(1.0 + (va / h) ** 2))
                 + (v * length - 0.5 * w * length ** 2) / ea)
    except OverflowError:
        x = z = math.inf
    if not (math.isfinite(x) and math.isfinite(z)):
        raise ValueError(
            f"catenary span is not finite for h={h}, v={v}, length={length}, w={w}, ea={ea}"
        )
    return x, z


def _check_number(name: str, value) -> None:
    """Refuse a boolean or a non-number, which ``math.isfinite`` reads as 1 or fails on."""
    if isinstance(value, bool) or not isinstance(value, numbers.Real):
        raise ValueError(f"{name} must be a number, got {value!r}")


def solve_catenary(span: float, rise: float, length: float, w: float, ea: float,
                   guess: tuple[float, float] | None = None) -> tuple[float, float]:
    """Return fairlead (H, V) in N for a horizontal span and vertical rise (m).

    A span below ``1e-6 L`` (a vertical tendon) is an elastic bar: stretched length
    ``L + (V L - w L^2 / 2) / EA`` equals the rise, so ``H = 0`` and
    ``V = EA (rise - L) / L + w L / 2``, with ``H`` from the near-vertical
    limit ``span = H (ln(V / Va) / w + L / EA)``. A vertical line whose anchor end
    would carry zero or negative tension (slack) is refused. A taut line whose
    chord is longer than ``length`` starts from the bar tension along the
    chord, which lets a near-vertical tendon converge.
    """
    for name, value in (("span", span), ("rise", rise), ("length", length), ("w", w), ("ea", ea)):
        _check_number(name, value)
    chord = math.hypot(span, rise)
    if 0.0 <= span < _VERTICAL_SPAN * length:
        for name, value in (("rise", rise), ("length", length), ("w", w), ("ea", ea)):
            if not math.isfinite(value) or value <= 0:
                raise ValueError(f"{name} must be finite and > 0, got {value}")
        v = ea * (rise - length) / length + 0.5 * w * length
        va = v - w * length
        # Compare lengths before subtraction roundoff is amplified by EA / L.
        hanging = length + 0.5 * w * length ** 2 / ea
        if rise <= hanging + math.ulp(hanging) or va <= 0.0:
            raise ValueError(
                f"vertical line is slack: rise {rise} m does not exceed the "
                f"hanging length {hanging} m within roundoff")
        # Near vertical, asinh(V/H) = ln(2V/H) to (H/V)^2, so the span is
        # H (ln(V/Va) / w + L / EA); V is the bar tension to the same order.
        return span / (math.log(v / va) / w + length / ea), v
    if guess is None:
        if chord > length:
            bar = ea * (chord - length) / length + 0.5 * w * length
            guess = (bar * span / chord, bar * rise / chord + 0.5 * w * length)
        else:
            guess = (max(w * span * 0.5, 1.0e3), w * min(length, rise * 2.0))

    def residual(p):
        h, v = abs(p[0]) + 1e-6, abs(p[1])
        x, z = catenary_endpoint(h, v, length, w, ea)
        return [x - span, z - rise]

    sol, info, ier, msg = fsolve(residual, guess, full_output=True, xtol=1e-12)
    # MINPACK can stall at a root. Check both endpoint errors in metres
    # and return the forces used by residual, including its horizontal offset.
    if ier in (4, 5) and np.max(np.abs(info["fvec"])) <= 1e-9:
        return abs(sol[0]) + 1e-6, abs(sol[1])
    if ier != 1:
        raise RuntimeError(f"catenary did not converge: {msg}")
    return abs(sol[0]), abs(sol[1])


# --------------------------------------------------------------- the model
@dataclass
class Model:
    mass: float                 # kg
    cog: np.ndarray             # m, hull axes
    inertia_cg: np.ndarray      # kg m2
    volume: float               # m3
    rho: float                  # kg/m3
    g: float
    k_hydro: np.ndarray         # 3x3 heave/roll/pitch, SI, full OrcaFlex convention
    fairleads: np.ndarray       # (n, 3) hull axes
    anchors: np.ndarray         # (n, 3) global
    length: float
    w: float                    # submerged weight per length N/m
    ea: float                   # N
    mbl: float | None           # N; None where not published
    # (period s, 6x6 added mass SI) of every spec radiation entry, as validated;
    # period 0 is infinite frequency. Checked against the data by natural_periods.
    radiation_added_mass: tuple = ()
    # Global seabed elevation (m); None where the anchors are taken to rest on it.
    seabed_z: float | None = None
    buoyancy_xy: tuple[float, float] = (0.0, 0.0)  # hull axes, m


def model_from_spec(spec: dict) -> Model:
    """Build the check model from a ProjectInputSpec dict of model type fowt."""
    from digitalmodel.solvers.orcaflex.modular_generator.routers.fowt_router import (
        full_hydrostatic_stiffness,
    )
    from digitalmodel.solvers.orcaflex.modular_generator.schema.fowt import FowtSpec

    fowt = FowtSpec(**spec["fowt"])
    hull = fowt.hull
    rho = spec["environment"]["water"]["density"] * KILO
    depth = spec["environment"]["water"]["depth"]
    k = np.array(full_hydrostatic_stiffness(fowt)) * KILO
    if len(fowt.mooring_line_types) != 1:
        raise NotImplementedError("one mooring line type is supported by the checks")
    lt = fowt.mooring_line_types[0]
    w = (lt.mass_per_length * KILO - rho * math.pi * lt.outer_diameter ** 2 / 4.0) * fowt.gravity
    lengths = {line.length for line in fowt.mooring_lines}
    if len(lengths) != 1:
        raise NotImplementedError("equal line lengths are assumed by the checks")
    mass, cog = hull.mass * KILO, np.array(hull.centre_of_mass)
    inertia = np.array(hull.inertia_about_centre_of_mass) * KILO
    if fowt.representation == "flexible":
        # Rigid-equivalent body: tower and RNA lumped with the hull, and the
        # weight moment-arm term taken for the whole assembly.
        from digitalmodel.floating_wind.fowt_flexible_body import flexible_mass_properties

        mass, cog, inertia = flexible_mass_properties(fowt)
        k = np.array(hull.hydrostatic_stiffness_excluding_gravity) * KILO
        k[1, 1] += mass * fowt.gravity * (-cog[2])
        k[2, 2] += mass * fowt.gravity * (-cog[2])
    return Model(
        mass=mass, cog=cog, inertia_cg=inertia,
        volume=hull.displaced_volume, rho=rho, g=fowt.gravity, k_hydro=k,
        fairleads=np.array([line.fairlead for line in fowt.mooring_lines]),
        anchors=np.array([[*line.anchor_xy, -depth + line.anchor_height_above_seabed]
                          for line in fowt.mooring_lines]),
        length=lengths.pop(), w=w, ea=lt.axial_stiffness * KILO,
        mbl=None if lt.minimum_breaking_load is None else lt.minimum_breaking_load * KILO,
        radiation_added_mass=tuple((entry.period, np.array(entry.added_mass) * KILO)
                                   for entry in hull.radiation),
        seabed_z=-depth, buoyancy_xy=tuple(hull.centre_of_buoyancy[:2]))


def rotation(rx: float, ry: float, rz: float) -> np.ndarray:
    cx, sx, cy, sy, cz, sz = (math.cos(rx), math.sin(rx), math.cos(ry), math.sin(ry),
                              math.cos(rz), math.sin(rz))
    rot_x = np.array([[1, 0, 0], [0, cx, -sx], [0, sx, cx]])
    rot_y = np.array([[cy, 0, sy], [0, 1, 0], [-sy, 0, cy]])
    rot_z = np.array([[cz, -sz, 0], [sz, cz, 0], [0, 0, 1]])
    return rot_z @ rot_y @ rot_x


def mooring_loads(model: Model, q: np.ndarray) -> tuple[np.ndarray, list[dict]]:
    """Mooring force and moment about the hull origin (global axes), per-line results."""
    r = rotation(q[3], q[4], q[5])
    total = np.zeros(6)
    lines = []
    for fair_local, anchor in zip(model.fairleads, model.anchors):
        fair = q[:3] + r @ fair_local
        horizontal = anchor[:2] - fair[:2]
        span = float(np.linalg.norm(horizontal))
        rise = float(fair[2] - anchor[2])
        h, v = solve_catenary(span, rise, model.length, model.w, model.ea)
        # Ignore force roundoff at lift-off; only a resolved grounded segment
        # requires seabed support. The relative tolerance also scales with units.
        lifted_off = math.isclose(v, model.w * model.length, rel_tol=1e-12)
        if (v < model.w * model.length and not lifted_off and model.seabed_z is not None
                and anchor[2] > model.seabed_z):
            # The grounded branch rests the line at anchor elevation, which
            # would need support in midwater above an elevated anchor.
            raise ValueError(
                f"line from anchor {anchor[2] - model.seabed_z:.3f} m above the seabed "
                "reaches the grounded branch; seabed contact below an elevated "
                "anchor is not modelled")
        direction = horizontal / span if span > 0.0 else np.zeros(2)
        force = np.array([*(h * direction), -v])
        arm = fair - q[:3]
        total[:3] += force
        total[3:] += np.cross(arm, force)
        tension = math.hypot(h, v)
        lines.append({"horizontal": h, "vertical": v, "tension": tension,
                      "span": span, "grounded_length": max(model.length - v / model.w, 0.0),
                      "utilisation": None if model.mbl is None else tension / model.mbl})
    return total, lines


def hydro_and_weight(model: Model, q: np.ndarray) -> np.ndarray:
    """Linear hydrostatic plus weight load about the origin (global axes)."""
    load = np.zeros(6)
    buoyancy = model.rho * model.g * model.volume
    weight = model.mass * model.g
    load[2] = buoyancy - weight
    load[4] = weight * model.cog[0] - buoyancy * model.buoyancy_xy[0]
    load[3] = buoyancy * model.buoyancy_xy[1] - weight * model.cog[1]
    restoring = model.k_hydro @ np.array([q[2], q[3], q[4]])
    load[2] -= restoring[0]
    load[3] -= restoring[1]
    load[4] -= restoring[2]
    return load


def external(thrust: float, hub: np.ndarray, tilt_deg: float, q: np.ndarray) -> np.ndarray:
    tilt = math.radians(tilt_deg)
    r = rotation(q[3], q[4], q[5])
    force = r @ np.array([thrust * math.cos(tilt), 0.0, -thrust * math.sin(tilt)])
    arm = r @ hub
    return np.concatenate([force, np.cross(arm, force)])


def equilibrium(model: Model, thrust: float = 0.0, hub: np.ndarray | None = None,
                tilt_deg: float = 0.0, free: tuple[int, ...] = (0, 2, 4),
                steps: int = 20) -> dict:
    """Solve static equilibrium in the listed degrees of freedom (others held at zero).

    The thrust is applied in ``steps`` equal increments, each solve starting
    from the previous solution. ``thrust`` (N) and ``tilt_deg`` must be finite
    numbers, ``steps`` a positive integer and ``free`` distinct degrees of
    freedom 0 to 5; a boolean is refused (F36, issue 7105). ``hub`` (m, hull
    axes) is where the thrust acts; None places it at the hull origin. It must
    hold three finite real numbers and is taken as floats; a boolean, NaN or
    infinite entry, a text or a wrong shape is refused (F38, issue 7105).
    """
    for name, value in (("thrust", thrust), ("tilt_deg", tilt_deg)):
        if (isinstance(value, (bool, np.bool_)) or not isinstance(value, numbers.Real)
                or not math.isfinite(value)):
            raise ValueError(f"{name} must be a finite number, got {value!r}")
    if (isinstance(steps, (bool, np.bool_)) or not isinstance(steps, numbers.Integral)
            or steps < 1):
        raise ValueError(f"steps must be a positive integer, got {steps!r}")
    free = tuple(free)
    if (not free or len(set(free)) != len(free)
            or any(isinstance(j, (bool, np.bool_)) or not isinstance(j, numbers.Integral)
                   or not 0 <= j <= 5
                   for j in free)):
        raise ValueError(f"free must be distinct degrees of freedom 0 to 5, got {free!r}")
    hub = np.zeros(3) if hub is None else _check_hub(hub)
    x = np.zeros(len(free))
    for fraction in np.linspace(0.0, 1.0, steps + 1)[1:] if thrust else [0.0]:
        result = _equilibrium_step(model, thrust * fraction, hub, tilt_deg, free, x)
        x = result["position"][list(free)]
    return result


def _check_hub(hub) -> np.ndarray:
    """Three finite real numbers as floats; booleans, text and other shapes are refused."""
    message = f"hub must be three finite real numbers (m, hull axes), got {hub!r}"
    if np.ma.is_masked(hub) or (isinstance(hub, (list, tuple)) and any(
            isinstance(x, (bool, np.bool_)) or np.ma.is_masked(x) for x in hub)):
        raise ValueError(message)
    try:
        raw = np.asarray(hub)
    except ValueError as exc:
        raise ValueError(message) from exc
    if raw.shape != (3,) or raw.dtype.kind not in "iuf":
        raise ValueError(message)
    with np.errstate(over="ignore"):
        values = raw.astype(float)
    if not np.all(np.isfinite(values)):
        raise ValueError(message)
    return values


def _equilibrium_step(model: Model, thrust: float, hub: np.ndarray, tilt_deg: float,
                      free: tuple[int, ...], start: np.ndarray) -> dict:

    def residual(x):
        q = np.zeros(6)
        q[list(free)] = x
        total = mooring_loads(model, q)[0] + hydro_and_weight(model, q)
        if thrust:
            total = total + external(thrust, hub, tilt_deg, q)
        return total[list(free)]

    sol, info, ier, msg = fsolve(residual, start, full_output=True, xtol=1e-10)
    if ier != 1 and np.max(np.abs(residual(sol))) > 1.0:
        raise RuntimeError(f"equilibrium did not converge: {msg}")
    q = np.zeros(6)
    q[list(free)] = sol
    loads, lines = mooring_loads(model, q)
    return {"position": q, "lines": lines, "mooring_load": loads,
            "residual": residual(sol)}


def mooring_stiffness(model: Model, q0: np.ndarray, step: float = 0.01,
                      angle: float = 1e-4) -> np.ndarray:
    """6x6 mooring stiffness about the hull origin at ``q0`` by central differences.

    ``step`` (m) and ``angle`` (rad) are the finite-difference increments and
    must be finite and positive; a boolean is refused (F35, issue 7105).
    ``q0`` must hold six finite, unmasked real numbers. Copying them as floats
    preserves fractional steps at integer positions (F37, issue 7105).
    """
    for name, value in (("step", step), ("angle", angle)):
        if (isinstance(value, bool) or not isinstance(value, (int, float))
                or not math.isfinite(value) or value <= 0.0):
            raise ValueError(f"{name} must be a finite positive number, got {value!r}")
    if np.ma.is_masked(q0):
        raise ValueError("q0 must not contain masked positions")
    raw = np.asarray(q0)
    mixed_bool = any(
        isinstance(x, (bool, np.bool_)) for x in (q0 if isinstance(q0, (list, tuple)) else ()))
    if (raw.shape != (6,) or raw.dtype.kind not in "iuf" or mixed_bool
            or not np.all(np.isfinite(raw))):
        raise ValueError(f"q0 must be six finite real numbers, got {q0!r}")
    q0 = raw.astype(float)
    k = np.zeros((6, 6))
    for j in range(6):
        d = step if j < 3 else angle
        plus, minus = q0.copy(), q0.copy()
        plus[j] += d
        minus[j] -= d
        k[:, j] = -(mooring_loads(model, plus)[0] - mooring_loads(model, minus)[0]) / (2 * d)
    return k


# --------------------------------------------------------- natural periods
def added_mass_function(data: dict, rho: float):
    """Return A(omega) -> 6x6 (SI) from generator_data.yml, linear in omega.

    Rows hold 11, 33, 55, 15 and 66; 22, 44 and 24 follow three-fold symmetry.
    The zero-frequency matrix closes the table below its lowest frequency.
    """
    from digitalmodel.floating_wind.iea15_orcaflex_spec import _expand

    hydro = data["hydrodynamics"]
    rows = hydro["radiation_by_period_nondimensional"]["value"]
    zero = np.array(hydro["added_mass_zero_frequency_nondimensional"]["value"])
    omegas = [0.0] + [2 * math.pi / r[0] for r in rows]
    mats = [zero] + [np.array(_expand(r)[0]) for r in rows]
    order = np.argsort(omegas)
    omegas = np.array(omegas)[order]
    mats = np.array(mats)[order]

    def at(omega: float) -> np.ndarray:
        out = np.empty((6, 6))
        for i in range(6):
            for j in range(6):
                out[i, j] = np.interp(omega, omegas, mats[:, i, j])
        return rho * out

    return at


def rigid_mass_matrix(model: Model) -> np.ndarray:
    m, c = model.mass, model.cog
    skew = np.array([[0, -c[2], c[1]], [c[2], 0, -c[0]], [-c[1], c[0], 0]])
    mass = np.zeros((6, 6))
    mass[:3, :3] = m * np.eye(3)
    mass[:3, 3:] = -m * skew
    mass[3:, :3] = m * skew
    mass[3:, 3:] = model.inertia_cg + m * (np.dot(c, c) * np.eye(3) - np.outer(c, c))
    return mass


def check_spec_radiation(model: Model, data: dict, rtol: float = 1e-9) -> None:
    """Require the spec's added mass to be the data's, entry by entry.

    The periods are computed from the ``generator_data.yml`` table, which also
    holds the zero-frequency matrix that closes it below its lowest frequency
    (the spec has no zero-frequency entry). The generator emits the spec's
    radiation list, so the two must hold the same periods and added-mass
    matrices; otherwise the periods would not describe the generated model.
    Comparison is to ``rtol`` of each matrix's largest entry (conversion
    round-off only). Damping is not used by the period calculation and is not
    compared.
    """
    from digitalmodel.floating_wind.iea15_orcaflex_spec import _expand

    hydro = data["hydrodynamics"]
    expected = {0.0: model.rho * np.array(
        hydro["added_mass_infinite_frequency_nondimensional"]["value"])}
    for row in hydro["radiation_by_period_nondimensional"]["value"]:
        expected[row[0]] = model.rho * np.array(_expand(row)[0])
    actual = list(model.radiation_added_mass)
    periods = sorted(expected)
    if len(actual) != len(periods) or any(
            not math.isclose(p, q, rel_tol=rtol, abs_tol=0.0)
            for (p, _), q in zip(actual, periods)):
        raise ValueError("spec radiation periods differ from the generator data's "
                         f"({len(actual)} spec entries, {len(periods)} in the data)")
    for (period, matrix), key in zip(actual, periods):
        reference = expected[key]
        scale = float(np.max(np.abs(reference)))
        if not np.allclose(matrix, reference, rtol=rtol, atol=rtol * scale):
            raise ValueError(f"spec added mass differs from the generator data at period "
                             f"{period:g} s (0 = infinite frequency)")


def natural_periods(model: Model, data: dict, q0: np.ndarray, iterations: int = 50,
                    infinite_frequency_added_mass: bool = False) -> dict:
    """Coupled surge-heave-pitch and uncoupled yaw periods (s).

    By default each final modal frequency must lie within the radiation
    table, including its zero-frequency endpoint. With
    ``infinite_frequency_added_mass`` the infinite-frequency matrix is used
    for every mode, which reproduces time-domain models whose radiation
    memory does not recover the low-frequency added mass. In both cases the
    spec radiation is first checked against the data (``check_spec_radiation``).

    The coupled modes are assigned one to one to surge, heave and pitch by
    the assignment with the largest total mass-weighted share v_j (M v)_j,
    so a mode is never reported under another mode's name; two names that
    still resolve to the same period are refused. ``iterations`` is a positive
    integer; a mode that does not settle within it, or whose stiffness
    eigenvalue is not positive, is refused with ValueError.

    Yaw is uncoupled: ``K66 = omega^2 (M66 + A66(omega))``. The result's
    ``yaw_coupling`` gives the yaw column of ``M + A(omega)`` (``M16`` to
    ``M56``, SI) and of the stiffness (``K16`` to ``K56``) at the yaw
    frequency, lists the terms larger than ``1e-6 sqrt(|X_ii X_66|)``, and
    carries a note when any is listed, since the coupled mode may then differ
    from the reported yaw (F41). A listed term does not establish a
    difference: at the yaw frequency the mass and stiffness terms can cancel
    in ``K - omega^2 (M + A)``, leaving pure yaw a sway-roll-yaw mode, so the
    size of any difference is read from ``coupled_periods``. ``yaw_coupling["coupled_periods"]`` holds the
    coupled sway, roll and yaw periods, solved over sway, roll and yaw in the
    same way as surge-heave-pitch (the yaw mode starts from the uncoupled
    yaw); ``periods["yaw"]`` stays the uncoupled value.

    ``coupled_periods_6dof`` couples the two blocks. Its ``cross_terms``
    lists each term of K, and of M + A(omega) at the six block frequencies,
    that joins a surge-heave-pitch degree of freedom to a sway-roll-yaw one
    and exceeds ``1e-9 sqrt(|X_ii X_jj|)``. A centre of gravity off the x-z
    plane gives such terms (M16, M34, M45, M56). When there are none the
    matrices are block diagonal: ``basis`` is ``"blocks uncoupled"`` and
    ``periods`` are the block periods. Otherwise ``basis`` is ``"solved"``
    and the six periods are solved over all six degrees of freedom in the
    same way, each mode starting from its block period. ``periods`` and
    ``coupled_periods`` of the result stay the block values.

    Accepted inputs: ``q0`` holds six finite real numbers (``finite_values``);
    ``iterations`` is a positive Python or NumPy integer (``positive``);
    ``infinite_frequency_added_mass`` is a Python bool. Booleans (other than
    the flag), NumPy booleans, masked entries, NaN, None, time values,
    complex values and text are refused with ValueError.
    """
    try:
        validate.positive("iterations", iterations)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"iterations must be a positive integer, got {iterations!r}") from exc
    if not isinstance(iterations, numbers.Integral):
        raise ValueError(f"iterations must be a positive integer, got {iterations!r}")
    try:
        checked_q0 = validate.finite_values("q0", q0)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"q0 must be six finite real numbers, got {q0!r}") from exc
    if checked_q0.shape != (6,):
        raise ValueError(f"q0 must be six finite real numbers, got {q0!r}")
    q0 = checked_q0
    if not isinstance(infinite_frequency_added_mass, bool):
        raise ValueError("infinite_frequency_added_mass must be boolean")
    check_spec_radiation(model, data)
    if infinite_frequency_added_mass:
        a_inf = model.rho * np.array(
            data["hydrodynamics"]["added_mass_infinite_frequency_nondimensional"]["value"])

        def added(omega: float) -> np.ndarray:
            return a_inf
    else:
        rows = data["hydrodynamics"]["radiation_by_period_nondimensional"]["value"]
        if not rows:
            raise ValueError("natural periods require finite-frequency radiation rows")
        shortest = min(row[0] for row in rows)
        added = added_mass_function(data, model.rho)
    stiffness = mooring_stiffness(model, q0)
    stiffness[2:5, 2:5] += model.k_hydro
    mass = rigid_mass_matrix(model)
    periods = _coupled_periods(stiffness, mass, added, [0, 2, 4],
                               {"surge": 140.0, "heave": 20.0, "pitch": 28.0}, iterations)
    if not stiffness[5, 5] > 0.0:
        raise ValueError(f"yaw stiffness is not positive ({stiffness[5, 5]:.6g})")
    period = 90.0
    for _ in range(iterations):
        omega = 2 * math.pi / period
        new = 2 * math.pi * math.sqrt((mass[5, 5] + added(omega)[5, 5]) / stiffness[5, 5])
        if abs(new - period) < 1e-9:
            break
        period = new
    else:
        raise ValueError(f"yaw period did not settle in {iterations} iterations")
    periods["yaw"] = new
    coupling = _yaw_coupling(mass + added(2 * math.pi / new), stiffness)
    coupling["coupled_periods"] = _coupled_periods(
        stiffness, mass, added, [1, 3, 5], {"sway": 140.0, "roll": 28.0, "yaw": new},
        iterations)
    lateral = coupling["coupled_periods"]
    blocks = {"surge": periods["surge"], "sway": lateral["sway"],
              "heave": periods["heave"], "roll": lateral["roll"],
              "pitch": periods["pitch"], "yaw": lateral["yaw"]}
    cross = _cross_block_terms(stiffness, [mass + added(2 * math.pi / t)
                                           for t in blocks.values()])
    if cross:
        six = {"basis": "solved", "cross_terms": cross,
               "periods": _coupled_periods(stiffness, mass, added, [0, 1, 2, 3, 4, 5],
                                           blocks, iterations)}
    else:
        six = {"basis": "blocks uncoupled", "cross_terms": [], "periods": blocks}
    # Trial frequencies may start outside the table. Only report supported roots.
    if not infinite_frequency_added_mass:
        for modes in (periods, lateral, six["periods"]):
            for name, t in modes.items():
                if t < shortest and not math.isclose(t, shortest, rel_tol=0, abs_tol=1e-9):
                    raise ValueError(f"{name} period {t:g} s is below the shortest "
                                     f"radiation period {shortest:g} s")
    return {"periods": periods, "mooring_stiffness": stiffness - _hydro6(model),
            "yaw_coupling": coupling, "coupled_periods_6dof": six}


def _cross_block_terms(stiffness: np.ndarray, masses: list[np.ndarray]) -> list[str]:
    """Terms joining surge-heave-pitch to sway-roll-yaw above 1e-9 of their diagonal."""
    found = []
    for prefix, matrices in (("K", [stiffness]), ("M", masses)):
        for matrix in matrices:
            missing = np.argwhere(~np.isfinite(matrix))
            if missing.size:
                i, j = missing[0]
                raise ValueError(f"{prefix}{i + 1}{j + 1} must be finite to assess coupling")
        for i in (0, 2, 4):
            for j in (1, 3, 5):
                if any(abs(x[i, j]) > 1e-9 * math.sqrt(abs(x[i, i] * x[j, j]))
                       or abs(x[j, i]) > 1e-9 * math.sqrt(abs(x[i, i] * x[j, j]))
                       for x in matrices):
                    found.append(f"{prefix}{min(i, j) + 1}{max(i, j) + 1}")
    return found


def _coupled_periods(stiffness: np.ndarray, mass: np.ndarray, added, dofs: list[int],
                     guesses: dict[str, float], iterations: int) -> dict[str, float]:
    """Periods (s) of the modes coupled over ``dofs``, one per name in ``guesses``.

    Each mode iterates T -> 2 pi / sqrt(lambda) with the added mass at its own
    frequency, from its guess. Modes are assigned one to one to the names by the
    assignment with the largest total mass-weighted share v_j (M v)_j; a
    non-positive eigenvalue, a mode that does not settle in ``iterations`` or
    two names on the same mode are refused with ValueError. Two names are on
    the same mode when their periods agree within 1e-9 and their mode shapes
    are parallel (|cos| > 1 - 1e-6); distinct shapes with equal or nearly
    equal periods, as on a symmetric hull, are kept.
    """
    sub = np.ix_(dofs, dofs)
    periods, shapes = {}, {}
    for index, (name, guess) in enumerate(guesses.items()):
        period = guess
        for _ in range(iterations):
            omega = 2 * math.pi / period
            m_sub = (mass + added(omega))[sub]
            values, vectors = eig(stiffness[sub], m_sub)
            vectors = np.real(vectors)
            share = vectors * (m_sub @ vectors)
            share = np.abs(share) / np.sum(np.abs(share), axis=0)
            # One mode per degree of freedom: the assignment with the largest
            # total share, so two names never take the same eigenpair.
            best = max(itertools.permutations(range(len(dofs))),
                       key=lambda perm: sum(share[i, perm[i]] for i in range(len(dofs))))
            pick = best[index]
            value = values[pick]
            if not (np.isfinite(value) and abs(value.imag) <= 1e-9 * abs(value.real)
                    and value.real > 0.0):
                raise ValueError(f"{name} stiffness eigenvalue is not positive ({value.real:.6g})")
            new = 2 * math.pi / math.sqrt(value.real)
            if abs(new - period) < 1e-9:
                break
            period = new
        else:
            raise ValueError(f"{name} period did not settle in {iterations} iterations")
        periods[name] = new
        shapes[name] = vectors[:, pick] / np.linalg.norm(vectors[:, pick])
    for (name_a, t_a), (name_b, t_b) in itertools.combinations(list(periods.items()), 2):
        parallel = abs(float(shapes[name_a] @ shapes[name_b])) > 1.0 - 1e-6
        if math.isclose(t_a, t_b, rel_tol=1e-9) and parallel:
            raise ValueError(f"{name_a} and {name_b} resolve to the same mode ({t_a:g} s)")
    return periods


_DOF_NAMES = ("surge", "sway", "heave", "roll", "pitch")


def _and(items: list[str]) -> str:
    return items[0] if len(items) == 1 else ", ".join(items[:-1]) + " and " + items[-1]


def _yaw_coupling(total_mass: np.ndarray, stiffness: np.ndarray) -> dict:
    """Yaw column of M + A and K at the yaw frequency, and the terms that couple.

    Both inputs are 6x6 arrays of finite real numbers (``finite_values``); a
    non-finite entry is named in the ValueError. A listed term means the
    coupled mode may differ from the uncoupled yaw, not that it does: mass
    and stiffness terms can cancel at the yaw frequency.
    """
    mass_terms, stiffness_terms, coupled = {}, {}, []
    for prefix, matrix, terms in (("M", total_mass, mass_terms), ("K", stiffness, stiffness_terms)):
        try:
            matrix = validate.finite_values(f"{prefix} matrix", matrix)
        except ValueError:
            raw = np.asarray(matrix)
            missing = np.argwhere(~np.isfinite(raw)) if raw.dtype.kind == "f" else []
            if len(missing):
                i, j = missing[0]
                raise ValueError(
                    f"{prefix}{i + 1}{j + 1} must be finite to assess yaw coupling") from None
            raise
        if matrix.shape != (6, 6):
            raise ValueError(f"{prefix} must be a 6x6 matrix, got shape {matrix.shape}")
        for i in range(5):
            key = f"{prefix}{i + 1}6"
            value = float(matrix[i, 5])
            terms[key] = value
            if abs(value) > 1e-6 * math.sqrt(abs(matrix[i, i] * matrix[5, 5])):
                coupled.append(key)
    note = None
    if coupled:
        dofs = sorted({_DOF_NAMES[int(key[1]) - 1] for key in coupled},
                      key=_DOF_NAMES.index)
        verb = "couples" if len(coupled) == 1 else "couple"
        note = ("yaw is the uncoupled period from K66 and M66 + A66; "
                f"{_and(coupled)} {verb} yaw with {_and(dofs)}, so the "
                "coupled mode may differ; the sway-roll-yaw solve is in coupled_periods")
    return {"basis": "uncoupled", "mass_terms": mass_terms,
            "stiffness_terms": stiffness_terms, "coupled_terms": coupled, "note": note}


def _hydro6(model: Model) -> np.ndarray:
    out = np.zeros((6, 6))
    out[2:5, 2:5] = model.k_hydro
    return out


def run_checks(spec: dict, data: dict, thrust: float | None, hub: list[float] | None,
               tilt_deg: float = 0.0) -> dict:
    """All licence-free checks for one fowt spec; SI units in the result.

    With ``thrust`` None the thrust-loaded equilibria are not computed.
    """
    model = model_from_spec(spec)
    still = equilibrium(model)
    periods = natural_periods(model, data, still["position"])
    loaded = held = None
    if thrust is not None:
        checked_hub = _check_hub(hub)
        loaded = equilibrium(model, thrust, checked_hub, tilt_deg)
        held = equilibrium(model, thrust, checked_hub, 0.0, free=(0,))
    return {
        "still_water": still,
        "natural": periods,
        "thrust": thrust,
        "loaded_free": loaded,
        "loaded_surge_only": held,
        "net_buoyancy": model.rho * model.g * model.volume - model.mass * model.g,
    }


# The flexible-body helpers live in fowt_flexible_body, which imports this
# module; their names stay importable from here without an import cycle.
_FLEXIBLE_NAMES = ("combine_mass_properties", "flexible_mass_properties",
                   "tower_top_deflection")


def __getattr__(name: str):
    if name in _FLEXIBLE_NAMES:
        from digitalmodel.floating_wind import fowt_flexible_body

        return getattr(fowt_flexible_body, name)
    raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
