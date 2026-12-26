"""Landing-string joints: cited catalogue and joint-by-joint tension screen (#7294).

The catalogue in ``data/landing_string_joints/`` holds one row per public
landing-string data sheet: tube, tool joint and operational data in the sheet's
own units, "New" column, with the "Premium, 80 % remaining body wall" column in
``premium``. The first rows are the two 6-5/8 in TWDP S-135 landing-string
sheets DP-6.625-04 and DP-6.625-05 of Odfjell Technology.

Joint model
-----------
The sheets give no tool-joint tong lengths or upset dimensions (``gaps``), so a
joint is not split into tube, upsets and tool joints. ``equivalent_section``
writes one joint type as a uniform section that carries the sheet's own
per-metre totals over the built-in length (shoulder to shoulder):

* outer area = closed-end displacement, bore area = capacity, so the steel area
  is the open-end displacement;
* steel density = adjusted weight / open-end displacement, so the weight in air
  per metre is the sheet's adjusted weight (tube, upsets and tool joints).

``tension_screen`` stacks joint types top to bottom and solves the static axial
ledger of ``digitalmodel.drilling_riser.landing_string`` (hydrostatic fluids,
effective payload): hook load and effective tension are therefore exact for the
sheet weights and volumes. At the top of each joint type it reports the tube
wall tension ``Tw = Te - p_o A_o + p_i A_i`` with the tube body areas, and two
utilisations against the sheet's tensile yields times the caller's allowable
ratio: tube body and tool joint. The criterion is ``Tw <= ratio x tensile
yield``; the ratio is a caller input with a named source, not a code value.

Combined check: ``tube_von_mises`` gives the von Mises stress of the tube body
under the wall tension, the hydrostatic bore and outside pressures (thick-wall
Lame) and a torque (``tau = T r / J``), at the bore and at the outer surface,
and returns the larger. ``tension_screen`` applies it at the top of each joint
type with the caller's surface torque carried unchanged down the string (a
vertical string with no wall contact, so no torque is lost to friction). The
tube yield stress is the sheet's tensile yield over the tube area from its OD
and wall (the sheet's printed area agrees to 1e-4), and the
criterion is ``sigma_vm <= ratio x yield stress``. Comparator: under pure
torsion the sheet's torsional yield gives sigma_vm equal to that yield stress.

Slip crush (optional): ``slip_crush_ratio`` gives the hoop-to-tension stress
ratio of a tube gripped by tapered slips in the Reinhold and Spiri form
(Reinhold, W.B. and Spiri, W.H., "Why does drill pipe fail in the slip area?",
World Oil, October 1959):

    Sh/St = sqrt(1 + D K / (2 Ls) + (D K / (2 Ls))^2),
    K = (1 - mu tan(alpha)) / (mu + tan(alpha)) = 1 / tan(alpha + atan(mu)),

with D the tube OD, Ls the slip length, alpha the slip taper angle and mu the
slip-to-bowl friction coefficient. All three slip inputs are caller inputs
with no defaults; the page and equation locator in the paper are not checked
here. When ``tension_screen`` is given ``slips``, the slip load is the tube
wall tension at the top of the string less the overpull (the string hangs in
the slips), and the criterion is ``slip load x Sh/St <= ratio x tube tensile
yield`` of the top joint type.

Torque loss to wall friction (optional): with ``wall_contact`` the string
leans on the riser or casing wall at a constant inclination ``theta`` and
turns off bottom, so the wall friction acts as torque only. In the
soft-string form of Johancsik, Friesen and Dawson (1984), "Torque and Drag in
Directional Wells - Prediction and Measurement", JPT 36(6), SPE-11380-PA, an
element of buoyed weight ``W`` on a straight path (no dogleg, so no tension
term) has the normal force ``N = |W| sin(theta)`` and the torque loss
``mu N r``. With the optional ``turn_rate_deg_per_30m`` the path keeps its
inclination and turns in azimuth at a constant rate ``a``, so the element
normal force ``sqrt((T da sin(theta))^2 + (T dtheta + W sin(theta))^2)``
becomes ``sin(theta) sqrt((a T)^2 + W^2)`` per metre, with ``T`` the
effective tension at each joint midpoint (one element per joint). With the
optional ``build_rate_deg_per_30m`` (``b``, positive for a build, negative for
a drop) the inclination changes with depth, ``theta = theta_top + b z``, with
``inclination_deg`` the inclination at the top of the string. A string under
tension ``T`` on a path of curvature ``b`` carries a lateral load ``T b`` per
metre toward the centre of curvature, which in a build lies on the high side,
so the element normal force per metre is
``sqrt((a T sin(theta))^2 + (W sin(theta) - b T)^2)``: the tension term
opposes the weight in a build and adds to it in a drop. In a build the term
``W sin(theta) - b T`` can change sign inside a joint, so each joint is
integrated in pieces split at that sign change (8-point Gauss-Legendre per
piece) rather than from one midpoint value. The sign of the
paper's ``T dtheta`` term follows its element convention, which is not checked
here; the sign used is the curvature-load sign above. The inclination at the
bottom of the string must stay in ``0 <= theta < 90``.
Here ``W`` per metre is the sheet weight in air less the
closed-end displacement plus the capacity times their fluid weights, and
``r`` is half the sheet tool-joint OD (the tool joints touch the wall). The
torque falls linearly along each joint type, from the surface torque toward
zero, and stops at zero: the string then does not turn to the bottom. The
torque screens of each joint type use the torque left at its top. The
friction factor and inclination are caller inputs with no defaults; the
equation numbers in the paper are not checked here. By default the axial
ledger stays vertical (the weight component ``cos(theta)`` is not applied).

Inclined axial ledger and drag (optional): ``wall_contact["axial"]`` set to
``"rotating"``, ``"pick_up"`` or ``"slack_off"`` replaces the vertical ledger
by the soft-string tension balance of the same paper: over an element the
effective tension changes by ``W cos(theta)`` plus ``mu N`` when the string is
picked up, less ``mu N`` when it is slacked off, and with no friction term when
it rotates off bottom (the friction then acts as torque only). ``N`` is the
normal force per metre above, now evaluated with this tension. The balance is
solved from the bottom of the string (payload plus overpull) to the top.
For rotation, also selected by ``inclined_axial_ledger=True``, the tension
gain is the buoyed weight per metre times the change in true vertical depth.
For sliding, 16 fourth-order Runge-Kutta steps per joint include drag.
Hydrostatic pressures in the tube wall tension, von Mises check and stretch
use the true vertical depth ``TVD(z)`` of the path, ``z cos(theta)`` on a straight path and
``(sin(theta_top + b z) - sin(theta_top)) / b`` with a build or drop. The hook
load is the effective tension at the top. Picking up or slacking off slides
the string without turning it, so the surface torque must then be zero. The
default ``"vertical"`` keeps the vertical ledger unchanged.

The stretch is an upper bound: it takes the whole length as tube body (tool
joints and upsets are stiffer). Not established: slip crush unless slip
inputs are given, dynamic heave loads, torque loss to wall friction unless
wall-contact inputs are given, shoulder separation, and bending.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any

import numpy as np
import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    _citation_address,
    _finite,
    _unique_pairs,
    _UniqueSafeLoader,
)
from digitalmodel.drilling_riser.landing_string import (
    LandingStringCase,
    Payload,
    Quantity,
    StringSection,
    analyse_landing_string,
)

DATABASE = "landing_string_joints"
ROOT = Path(__file__).resolve().parents[3]
DATABASE_DIR = ROOT / "data" / DATABASE

IN = 0.0254  # m per in
FT = 0.3048  # m per ft
LB = 0.45359237  # kg per lb
LBF = 4.4482216152605  # N per lbf
L_PER_M = 1.0e-3  # m3/m per l/m
CONDITIONS = ("new", "premium")
AXIAL_MODES = ("vertical", "rotating", "pick_up", "slack_off")
DRAG_SIGN = {"rotating": 0.0, "pick_up": 1.0, "slack_off": -1.0}
STEPS_PER_JOINT = 16
NOT_ESTABLISHED = (
    "slip crush: the sheets give no slip-crush capacity; it is screened only when the "
    "caller gives the slip length, taper angle and friction coefficient",
    "dynamic heave loads, bending and shoulder separation: not checked",
    "tool joint torque: screened against the sheet's New-column make-up torque and "
    "tool-joint torsional yield only; the premium column gives no tool-joint torque "
    "values, so with condition='premium' the tool-joint torque is not screened",
    "torque loss to wall friction: without wall_contact the surface torque is carried "
    "unchanged down the string; with it, an inclination with constant azimuth turn and "
    "build or drop rates (soft string: no pipe stiffness, no contact-force distribution "
    "between tool joints). The axial ledger is vertical by default. Either "
    "inclined_axial_ledger=True or a nonvertical axial mode enables the inclined "
    "ledger. Only pick_up and slack_off include drag",
    "combined motion (rotating while tripping, where friction splits between torque and "
    "drag): not established",
    "tool joint and upset lengths: the joint is one equivalent section, so the stretch is an upper bound",
)


def load_joints(directory: str | Path = DATABASE_DIR) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation``.

    Raises:
        CatalogueValidationError: files, schema, citations or geometry fail.
    """
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"),
                            object_pairs_hook=_unique_pairs)
        Draft202012Validator.check_schema(schema)
        if schema["properties"]["database"]["const"] != DATABASE:
            raise CatalogueValidationError("schema database does not match request")
        data = json.loads((directory / "data.json").read_text(encoding="utf-8"),
                          object_pairs_hook=_unique_pairs)
        sources = yaml.load((directory / "sources.yml").read_text(encoding="utf-8"),
                            Loader=_UniqueSafeLoader)
        _finite(data)
        Draft202012Validator(schema).validate(data)
        Draft202012Validator({"$ref": "#/$defs/sources", "$defs": schema["$defs"]}).validate(sources)
    except CatalogueValidationError:
        raise
    except ValidationError as exc:
        location = ".".join(str(part) for part in exc.absolute_path) or "document"
        raise CatalogueValidationError(f"{location}: {exc.validator} validation failed") from None
    except (OSError, ValueError, TypeError, KeyError, RecursionError,
            yaml.YAMLError, SchemaError):
        raise CatalogueValidationError("cannot read catalogue files or schema") from None
    citations = sources["citations"]
    seen: set[str] = set()
    used: set[str] = set()
    rows = []
    for row in data["records"]:
        if row["id"] in seen:
            raise CatalogueValidationError("duplicate row id")
        seen.add(row["id"])
        if row["citation_id"] not in citations:
            raise CatalogueValidationError("unresolved row citation")
        used.add(row["citation_id"])
        citation = citations[row["citation_id"]]
        _citation_address(citation["url"])
        if row["tube_id_in"] >= row["tube_od_in"] or row["tool_joint_id_in"] >= row["tool_joint_od_in"]:
            raise CatalogueValidationError("bore must be below outer diameter")
        if row["capacity_l_m"] >= row["closed_end_displacement_l_m"]:
            raise CatalogueValidationError("capacity must be below closed-end displacement")
        rows.append({**row, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return rows


def joint_row(row_id: str, directory: str | Path = DATABASE_DIR) -> dict[str, Any]:
    """Return one validated row by id."""
    for row in load_joints(directory):
        if row["id"] == row_id:
            return row
    raise KeyError(row_id)


def equivalent_section(row: dict[str, Any]) -> dict[str, float]:
    """Uniform section in SI carrying the sheet's weight, capacity and displacement."""
    a_o = row["closed_end_displacement_l_m"] * L_PER_M
    a_i = row["capacity_l_m"] * L_PER_M
    return {
        "outer_diameter_m": math.sqrt(4 * a_o / math.pi),
        "inner_diameter_m": math.sqrt(4 * a_i / math.pi),
        "steel_density_kg_m3": row["adjusted_weight_lb_ft"] * LB / FT / (a_o - a_i),
        "joint_length_m": row["built_in_length_ft"] * FT,
    }


def _number(value: Any, name: str, *, positive: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    if value < 0 or (positive and value == 0):
        raise ValueError(f"{name} must be {'> 0' if positive else '>= 0'}")
    return float(value)


def slip_crush_ratio(od_m: float, slip_length_m: float, taper_angle_deg: float,
                     friction_coefficient: float) -> float:
    """Hoop-to-tension stress ratio Sh/St of a tube held in tapered slips.

    Reinhold and Spiri (1959) form, see the module docstring. ``od_m`` and
    ``slip_length_m`` in m, ``taper_angle_deg`` in degrees (0 < alpha < 90),
    ``friction_coefficient`` dimensionless (>= 0). Returns Sh/St (>= 1): the
    tension the slips can hold is the tube tensile capacity divided by it.
    """
    d = _number(od_m, "od_m", positive=True)
    ls = _number(slip_length_m, "slip_length_m", positive=True)
    alpha = _number(taper_angle_deg, "taper_angle_deg", positive=True)
    if alpha >= 90.0:
        raise ValueError("taper_angle_deg must be < 90")
    mu = _number(friction_coefficient, "friction_coefficient")
    t = math.tan(math.radians(alpha))
    k = (1.0 - mu * t) / (mu + t)
    if k <= 0.0:
        raise ValueError("slip taper and friction give no radial grip (alpha + atan(mu) >= 90 deg)")
    x = d * k / (2.0 * ls)
    return math.sqrt(1.0 + x + x * x)


def tube_von_mises(od_m: float, wall_m: float, *, axial_force_n: float,
                   inside_pressure_pa: float, outside_pressure_pa: float,
                   torque_n_m: float) -> dict[str, Any]:
    """Von Mises stress of a tube under wall tension, pressure and torque.

    With bore radius a and outer radius b, the Lame stresses at radius r are
    ``sigma_r = k - m / r^2`` and ``sigma_t = k + m / r^2``, where
    ``k = (p_i a^2 - p_o b^2) / (b^2 - a^2)`` and
    ``m = (p_i - p_o) a^2 b^2 / (b^2 - a^2)``. The axial stress is the wall
    tension over the steel area and the shear is ``T r / J`` with
    ``J = pi (b^4 - a^4) / 2``. Tension and pressures are positive; the torque
    sign does not matter. Returns the larger of the bore and outer values.
    """
    od = _number(od_m, "od_m", positive=True)
    t = _number(wall_m, "wall_m", positive=True)
    if 2 * t >= od:
        raise ValueError("wall_m must be below half of od_m")
    for value, name in ((axial_force_n, "axial_force_n"), (torque_n_m, "torque_n_m")):
        if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
            raise ValueError(f"{name} must be a finite number")
    p_i = _number(inside_pressure_pa, "inside_pressure_pa")
    p_o = _number(outside_pressure_pa, "outside_pressure_pa")
    b = od / 2
    a = b - t
    d = b * b - a * a
    sa = axial_force_n / (math.pi * d)
    k = (p_i * a * a - p_o * b * b) / d
    m = (p_i - p_o) * a * a * b * b / d
    j = math.pi / 2 * (b**4 - a**4)
    out = {}
    for surface, r in (("bore", a), ("outer", b)):
        st, sr = k + m / r**2, k - m / r**2
        tau = torque_n_m * r / j
        out[surface] = math.sqrt(((sa - st) ** 2 + (st - sr) ** 2 + (sr - sa) ** 2) / 2
                                 + 3 * tau * tau)
    surface = "bore" if out["bore"] >= out["outer"] else "outer"
    return {"von_mises_pa": out[surface], "surface": surface,
            "bore_pa": out["bore"], "outer_pa": out["outer"]}


def _tool_joint_torque(row: dict[str, Any], condition: str, torque_n_m: float,
                       ratio: float) -> dict[str, float | None]:
    """Tool-joint torque utilisations from the sheet's New column.

    The make-up torque utilisation is |T| / sheet maximum make-up torque; the
    torsion utilisation is |T| / (ratio x sheet tool-joint torsional yield).
    The premium column holds no tool-joint torque values, so both are None.
    """
    if condition != "new":
        return {"make_up_torque_max_n_m": None, "tool_joint_torsional_yield_n_m": None,
                "make_up_torque_utilisation": None, "tool_joint_torsion_utilisation": None}
    make_up = row["make_up_torque_max_lbf_ft"] * LBF * FT
    tj_torsion = row["tool_joint_torsional_yield_lbf_ft"] * LBF * FT
    t = abs(torque_n_m)
    return {"make_up_torque_max_n_m": make_up, "tool_joint_torsional_yield_n_m": tj_torsion,
            "make_up_torque_utilisation": t / make_up,
            "tool_joint_torsion_utilisation": t / (ratio * tj_torsion)}


_GL_X, _GL_W = (tuple(v) for v in np.polynomial.legendre.leggauss(8))


def _build_normal_force_integral(w_e: float, te_top: float, te_bottom: float, z_top: float,
                                 length: float, count: int, theta_top: float, b: float,
                                 a: float, inclined: bool = False) -> float:
    """Integral over one joint type of sqrt((a T sin(theta))^2 + (w sin(theta) - b T)^2).

    ``theta = theta_top + b z`` with ``z`` the depth from the top of the string
    (``theta_top`` is the inclination at the string top, so the inclination
    carries on across joint types) and ``T`` falls linearly from ``te_top`` at
    ``z_top`` to ``te_bottom``. The signed lateral load ``g = w sin(theta) - b T`` can change
    sign inside a joint (the tension load cancels the weight), where the
    magnitude has a kink. Each joint is split at the stationary point of ``g``
    (``cos(theta) = T'/w``), so ``g`` is monotone on each piece, then at its
    zero, found by bisection; each piece takes an 8-point Gauss-Legendre rule.

    With ``inclined`` the tension follows the inclined ledger,
    ``T(z) = te_bottom + w (tvd(z_bottom) - tvd(z))``, so ``T' = -w cos(theta)``
    and ``g' = 2 b w cos(theta)``, which does not vanish for 0 <= theta < 90:
    ``g`` is monotone and only its zero splits a joint.
    """
    slope = (te_bottom - te_top) / length
    z_bottom = z_top + length

    def tension(z: float) -> float:
        if inclined:
            return te_bottom + w_e * (math.sin(theta_top + b * z_bottom)
                                      - math.sin(theta_top + b * z)) / b
        return te_top + slope * (z - z_top)

    def g(z: float) -> float:
        return w_e * math.sin(theta_top + b * z) - b * tension(z)

    def n(z: float) -> float:
        s_th = math.sin(theta_top + b * z)
        return math.hypot(a * tension(z) * s_th, g(z))

    stationary = []
    if not inclined and w_e != 0.0 and abs(slope / w_e) <= 1.0:
        th = math.acos(slope / w_e)
        for t in (th, -th):  # theta is in [0, 90) deg here; both signs for safety
            stationary.append((t - theta_top) / b)
    total = 0.0
    dl = length / count
    for j in range(count):
        z0, z1 = z_top + j * dl, z_top + (j + 1) * dl
        cuts = sorted({z0, z1, *(z for z in stationary if z0 < z < z1)})
        points = [cuts[0]]
        for lo, hi in zip(cuts, cuts[1:]):
            g_lo, g_hi = g(lo), g(hi)
            if g_lo * g_hi < 0.0:
                x0, x1 = lo, hi
                for _ in range(100):
                    mid = 0.5 * (x0 + x1)
                    if mid in (x0, x1):
                        break
                    if g(x0) * g(mid) > 0.0:
                        x0 = mid
                    else:
                        x1 = mid
                points.append(0.5 * (x0 + x1))
            points.append(hi)
        for lo, hi in zip(points, points[1:]):
            half, centre = 0.5 * (hi - lo), 0.5 * (hi + lo)
            total += half * sum(wt * n(centre + half * x) for x, wt in zip(_GL_X, _GL_W))
    return total


def _true_vertical_depth(z: float, theta_top: float, b: float) -> float:
    """True vertical depth at measured depth ``z`` on ``theta = theta_top + b z``."""
    if b == 0.0:
        return z * math.cos(theta_top)
    return (math.sin(theta_top + b * z) - math.sin(theta_top)) / b


def _inclined_ledger(spans: list[tuple[float, float, float, int]], te_bottom: float,
                     theta_top: float, b: float, a: float, mu: float,
                     drag_sign: float) -> list[dict[str, Any]]:
    """Soft-string tension balance integrated from the bottom of the string up.

    ``spans`` lists (depth top, depth bottom, buoyed weight per metre, joint
    count) per joint type, top to bottom. Over an element
    ``dT = W cos(theta) dz + drag_sign mu N dz`` going up, with
    ``N = sqrt((a T sin(theta))^2 + (W sin(theta) - b T)^2)`` per metre; the
    rotating case has an exact tension and integrates N for torque loss.
    Sliding uses fourth-order Runge-Kutta for tension and no torque.
    Nodes are (measured depth, effective tension, normal force integrated
    from the section bottom for rotation), in top-to-bottom order.
    """
    out: list[dict[str, Any]] = [{} for _ in spans]
    t = te_bottom
    for k in range(len(spans) - 1, -1, -1):
        z_top, z_bot, w, count = spans[k]

        def slope(z: float, te: float, w: float = w) -> float:
            th = theta_top + b * z
            s_th = math.sin(th)
            n = math.hypot(a * te * s_th, w * s_th - b * te)
            return -(w * math.cos(th) + drag_sign * mu * n)

        m = count * STEPS_PER_JOINT
        h = (z_top - z_bot) / m
        z, t_bot, integral = z_bot, t, 0.0
        nodes = [(z, t, 0.0)]
        v_bot = _true_vertical_depth(z_bot, theta_top, b)
        for i in range(m):
            z_next = z_top if i == m - 1 else z_bot + (i + 1) * h
            if drag_sign:
                k1 = slope(z, t)
                k2 = slope(z + h / 2, t + h / 2 * k1)
                k3 = slope(z + h / 2, t + h / 2 * k2)
                k4 = slope(z + h, t + h * k3)
                t += h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
            else:
                t_next = t_bot + w * (v_bot - _true_vertical_depth(z_next, theta_top, b))
                if b:
                    integral += _build_normal_force_integral(
                        w, t_next, t, z_next, z - z_next, 1, theta_top, b, a, inclined=True)
                else:
                    # Keep the constant-inclination model's one midpoint per joint.
                    if i % STEPS_PER_JOINT == 0:
                        t_mid = t - w * math.cos(theta_top) * h * STEPS_PER_JOINT / 2
                        normal = math.sin(theta_top) * math.hypot(a * t_mid, w)
                    integral += normal * (z - z_next)
                t = t_next
            z = z_next
            nodes.append((z, t, integral))
        out[k] = {"te_top": t, "te_bottom": t_bot, "normal_force_integral": integral,
                  "nodes": nodes[::-1]}
    return out


def tension_screen(stack: list[tuple[str, int]], *, payload_n: float, overpull_n: float,
                   inside_fluid_density_kg_m3: float, outside_fluid_density_kg_m3: float,
                   surface_pressure_pa: float, gravity_m_s2: float, youngs_modulus_pa: float,
                   allowable_ratio: float, source: str, condition: str = "new",
                   surface_torque_n_m: float = 0.0, slips: dict[str, float] | None = None,
                   wall_contact: dict[str, float | str | bool] | None = None,
                   directory: str | Path = DATABASE_DIR) -> dict[str, Any]:
    """Static tension screen of a joint-by-joint stack, listed top to bottom.

    ``stack`` is a list of (row id, number of joints). ``payload_n`` is an
    effective force (weight in fluid of hanger and completion). ``condition``
    selects the sheet's "new" or "premium" (80 % remaining body wall) tensile
    yields; weights and volumes are the sheet's single operational column.
    ``source`` names where the caller's numbers come from; it is required.
    ``surface_torque_n_m`` is carried unchanged down the string into the
    combined (von Mises) check of the tube body; it is zero unless given.
    ``slips`` (optional) holds ``slip_length_m``, ``taper_angle_deg`` and
    ``friction_coefficient`` for the slip-crush check of the top joint type.
    ``wall_contact`` (optional) holds ``inclination_deg`` (0 <= theta < 90)
    and ``friction_factor`` (>= 0), and optionally ``turn_rate_deg_per_30m``
    (>= 0, azimuth turn) and ``build_rate_deg_per_30m`` (signed, + build,
    - drop; ``inclination_deg`` is then the top inclination), for the torque
    loss to wall friction. Without wall contact the torque is carried unchanged.
    ``wall_contact["axial"]`` (optional) is ``"vertical"`` (default),
    ``"rotating"``, ``"pick_up"`` or ``"slack_off"``: the last three replace
    the vertical ledger by the inclined soft-string tension balance, with drag
    for picking up or slacking off (surface torque then zero).
    The Boolean ``inclined_axial_ledger`` alone selects ``"rotating"`` when
    true and ``"vertical"`` when false. If both keys are given they must agree
    on whether the ledger is inclined.
    """
    if not isinstance(source, str) or not source.strip():
        raise ValueError("source of the caller inputs is required")
    if condition not in CONDITIONS:
        raise ValueError(f"condition must be one of {CONDITIONS}")
    ratio = _number(allowable_ratio, "allowable_ratio", positive=True)
    if ratio > 1.0:
        raise ValueError("allowable_ratio must be <= 1")
    if not stack:
        raise ValueError("stack: at least one joint type is required")
    rows = {r["id"]: r for r in load_joints(directory)}
    rho_i = _number(inside_fluid_density_kg_m3, "inside_fluid_density_kg_m3")
    rho_o = _number(outside_fluid_density_kg_m3, "outside_fluid_density_kg_m3")
    p_s = _number(surface_pressure_pa, "surface_pressure_pa")
    g = _number(gravity_m_s2, "gravity_m_s2", positive=True)
    e = _number(youngs_modulus_pa, "youngs_modulus_pa", positive=True)
    payload = _number(payload_n, "payload_n")
    overpull = _number(overpull_n, "overpull_n")
    torque = surface_torque_n_m
    if isinstance(torque, bool) or not isinstance(torque, (int, float)) or not math.isfinite(torque):
        raise ValueError("surface_torque_n_m must be a finite number")
    src = source.strip()
    if slips is not None:
        if not isinstance(slips, dict) or set(slips) != {
                "slip_length_m", "taper_angle_deg", "friction_coefficient"}:
            raise ValueError("slips must give slip_length_m, taper_angle_deg and "
                             "friction_coefficient, and nothing else")
    sin_theta = mu_w = turn_rad_m = build_rad_m = theta_rad = 0.0
    axial = "vertical"
    if wall_contact is not None:
        if not isinstance(wall_contact, dict) or not (
                {"inclination_deg", "friction_factor"} <= set(wall_contact)
                <= {"inclination_deg", "friction_factor", "turn_rate_deg_per_30m",
                    "build_rate_deg_per_30m", "axial", "inclined_axial_ledger"}):
            raise ValueError("wall_contact must give inclination_deg and friction_factor, "
                             "optionally turn_rate_deg_per_30m, build_rate_deg_per_30m, "
                             "axial and inclined_axial_ledger, and nothing else")
        theta = _number(wall_contact["inclination_deg"], "inclination_deg")
        if theta >= 90.0:
            raise ValueError("inclination_deg must be < 90")
        mu_w = _number(wall_contact["friction_factor"], "friction_factor")
        theta_rad = math.radians(theta)
        sin_theta = math.sin(theta_rad)
        if "turn_rate_deg_per_30m" in wall_contact:
            turn = _number(wall_contact["turn_rate_deg_per_30m"], "turn_rate_deg_per_30m")
            turn_rad_m = math.radians(turn) / 30.0
        if "build_rate_deg_per_30m" in wall_contact:
            build = wall_contact["build_rate_deg_per_30m"]
            if (isinstance(build, bool) or not isinstance(build, (int, float))
                    or not math.isfinite(build)):
                raise ValueError("build_rate_deg_per_30m must be a finite number")
            build_rad_m = math.radians(build) / 30.0
        flag = wall_contact.get("inclined_axial_ledger", False)
        if not isinstance(flag, bool):
            raise ValueError("inclined_axial_ledger must be True or False")
        axial = wall_contact.get("axial", "rotating" if flag else "vertical")
        if not isinstance(axial, str) or axial not in AXIAL_MODES:
            raise ValueError(f"wall_contact['axial'] must be one of {AXIAL_MODES}")
        if "inclined_axial_ledger" in wall_contact and flag != (axial != "vertical"):
            raise ValueError("inclined_axial_ledger conflicts with axial mode")
        if axial in ("pick_up", "slack_off") and torque != 0.0:
            raise ValueError(f"axial={axial!r} slides the string without rotating it, so "
                             "surface_torque_n_m must be 0; use 'rotating' for torque")

    def q(value: float, unit: str, status: str = "assumed", basis: str = src) -> Quantity:
        return Quantity(value, unit, status, basis)

    used, sections = [], []
    for row_id, count in stack:
        if isinstance(count, bool) or not isinstance(count, int) or count < 1:
            raise ValueError("joint count must be a positive integer")
        row = rows[row_id]
        eq = equivalent_section(row)
        cited = f"data/{DATABASE} row {row_id}: {row['citation']['publisher']} {row['spec_no']}"
        sections.append(StringSection(
            f"{row_id} x {count}", q(eq["outer_diameter_m"], "m", "cited", cited),
            q((eq["outer_diameter_m"] - eq["inner_diameter_m"]) / 2, "m", "cited", cited),
            q(count * eq["joint_length_m"], "m", "cited", cited),
            q(eq["steel_density_kg_m3"], "kg/m3", "cited", cited), q(e, "Pa")))
        used.append((row, count))
    result = analyse_landing_string(LandingStringCase(
        tuple(sections), Payload(q(payload, "N"), "effective"), q(rho_i, "kg/m3"),
        q(rho_o, "kg/m3"), q(p_s, "Pa"), q(overpull, "N"), q(g, "m/s2")))

    out, stretch = [], 0.0
    t_left = abs(torque)
    sign = -1.0 if torque < 0 else 1.0
    if build_rad_m != 0.0:
        theta_bottom = math.degrees(theta_rad + build_rad_m * result.sections[-1].depth_bottom_m)
        if not 0.0 <= theta_bottom < 90.0:
            raise ValueError(f"inclination at the bottom of the string is {theta_bottom:g} deg; "
                             "the build rate must keep it in 0 <= theta < 90")

    def buoyed_weight(row: dict[str, Any]) -> float:
        eq_a_o = row["closed_end_displacement_l_m"] * L_PER_M
        eq_a_i = row["capacity_l_m"] * L_PER_M
        return g * (row["adjusted_weight_lb_ft"] * LB / FT - rho_o * eq_a_o + rho_i * eq_a_i)

    inclined = axial != "vertical"
    sliding = axial in ("pick_up", "slack_off")
    ledger: list[dict[str, Any]] = []
    spans = [(sec.depth_top_m, sec.depth_bottom_m, buoyed_weight(row), count)
             for (row, count), sec in zip(used, result.sections)]
    if inclined:
        ledger = _inclined_ledger(spans, payload + overpull, theta_rad, build_rad_m,
                                  turn_rad_m, mu_w, DRAG_SIGN[axial])

    def tvd(z: float) -> float:
        return _true_vertical_depth(z, theta_rad, build_rad_m) if inclined else z

    for k, ((row, count), sec) in enumerate(zip(used, result.sections)):
        w_e = spans[k][2]
        length = sec.depth_bottom_m - sec.depth_top_m
        r_tj = row["tool_joint_od_in"] * IN / 2
        te_top = ledger[k]["te_top"] if inclined else sec.effective_tension_top_n
        te_bottom = ledger[k]["te_bottom"] if inclined else sec.effective_tension_bottom_n
        if inclined:
            # Rotating off bottom: friction acts as torque; tripping: as drag only.
            loss = (mu_w * r_tj * ledger[k]["normal_force_integral"]
                    if axial == "rotating" else 0.0)
        elif build_rad_m != 0.0:
            # The tension term T b opposes the weight in a build, so the signed
            # lateral load can change sign inside a joint; the integral is split
            # there (see _build_normal_force_integral).
            loss = mu_w * r_tj * _build_normal_force_integral(
                w_e, te_top, te_bottom, sec.depth_top_m, length, count, theta_rad,
                build_rad_m, turn_rad_m)
        elif turn_rad_m == 0.0:
            loss = mu_w * abs(w_e) * sin_theta * length * r_tj
        else:
            # One element per joint, effective tension at the joint midpoint.
            dl = length / count
            te_t, te_b = te_top, te_bottom
            loss = mu_w * sin_theta * r_tj * dl * sum(
                math.hypot(turn_rad_m * (te_t + (te_b - te_t) * (j + 0.5) / count), w_e)
                for j in range(count))
        t_top, t_left = t_left, max(t_left - loss, 0.0)
        t_sec = sign * t_top
        tube = row if condition == "new" else row["premium"]
        od = tube["tube_od_in"] * IN
        bore = od - 2 * tube["tube_wall_in"] * IN
        a_o, a_i = math.pi * od**2 / 4, math.pi * bore**2 / 4

        def wall(te: float, z: float) -> float:
            d = tvd(z)
            return te - rho_o * g * d * a_o + (p_s + rho_i * g * d) * a_i

        tw_top = wall(te_top, sec.depth_top_m)
        tw_bot = wall(te_bottom, sec.depth_bottom_m)

        def von_mises(tw: float, z_md: float, torque_n_m: float) -> dict[str, Any]:
            d = tvd(z_md)
            return tube_von_mises(od, tube["tube_wall_in"] * IN, axial_force_n=tw,
                                  inside_pressure_pa=p_s + rho_i * g * d,
                                  outside_pressure_pa=rho_o * g * d, torque_n_m=torque_n_m)

        vm = von_mises(tw_top, sec.depth_top_m, t_sec)
        tw_max, gov_depth, vm_max = tw_top, sec.depth_top_m, vm["von_mises_pa"]
        if inclined:
            # The tension need not be largest at the top (slacking off on a steep
            # path it rises toward the bottom), so every ledger node is screened.
            nodes = ledger[k]["nodes"]
            tws = [wall(t, z_n) for z_n, t, _ in nodes]
            if sliding:
                stretch += sum((tw0 + tw1) / 2 * (n1[0] - n0[0]) for tw0, tw1, n0, n1
                               in zip(tws, tws[1:], nodes, nodes[1:])) / (e * (a_o - a_i))
            total = ledger[k]["normal_force_integral"]
            for (z_n, _, cum), tw in zip(nodes, tws):
                if tw > tw_max:
                    tw_max, gov_depth = tw, z_n
                t_node = t_top
                if axial == "rotating":
                    t_node = max(t_top - mu_w * r_tj * (total - cum), 0.0)
                vm_max = max(vm_max, von_mises(tw, z_n, sign * t_node)["von_mises_pa"])
        if axial == "rotating" and build_rad_m != 0.0:
            # Wall tension is linear in TVD along an arc. Integrate over measured depth.
            half, centre = length / 2, sec.depth_top_m + length / 2
            v_bot = tvd(sec.depth_bottom_m)
            stretch += half * sum(
                wt * wall(te_bottom + w_e * (v_bot - tvd(centre + half * x)), centre + half * x)
                for x, wt in zip(_GL_X, _GL_W)) / (e * (a_o - a_i))
        elif not sliding:
            stretch += (tw_top + tw_bot) / 2 * length / (e * (a_o - a_i))
        tube_yield = tube["tube_tensile_yield_lbf"] * LBF
        tj_yield = tube["tool_joint_tensile_yield_lbf"] * LBF
        yield_pa = tube_yield / (a_o - a_i)
        out.append({
            "joint_id": row["id"], "joints": count,
            "torque_top_n_m": t_sec, "torque_bottom_n_m": sign * t_left,
            "depth_top_m": sec.depth_top_m, "depth_bottom_m": sec.depth_bottom_m,
            "true_vertical_depth_top_m": tvd(sec.depth_top_m),
            "true_vertical_depth_bottom_m": tvd(sec.depth_bottom_m),
            "effective_tension_top_n": te_top,
            "tube_wall_tension_top_n": tw_top,
            "tube_wall_tension_max_n": tw_max, "governing_depth_m": gov_depth,
            "tube_tensile_yield_n": tube_yield, "tool_joint_tensile_yield_n": tj_yield,
            "tube_utilisation": tw_max / (ratio * tube_yield),
            "tool_joint_utilisation": tw_max / (ratio * tj_yield),
            "tube_yield_stress_pa": yield_pa,
            "von_mises_top_pa": vm["von_mises_pa"], "von_mises_surface": vm["surface"],
            "von_mises_max_pa": vm_max,
            "combined_utilisation": vm_max / (ratio * yield_pa),
            **_tool_joint_torque(row, condition, t_sec, ratio),
        })
    slip = None
    if slips is not None:
        top_row = used[0][0] if condition == "new" else used[0][0]["premium"]
        sh_st = slip_crush_ratio(top_row["tube_od_in"] * IN, **slips)
        top_yield = out[0]["tube_tensile_yield_n"]
        if sliding:
            # Drag depends on tension, so taking the overpull off afterwards would
            # leave its friction behind: integrate a ledger with no overpull.
            te0 = _inclined_ledger(spans, payload, theta_rad, build_rad_m, turn_rad_m,
                                   mu_w, DRAG_SIGN[axial])[0]["te_top"]
            od0 = top_row["tube_od_in"] * IN
            bore0 = od0 - 2 * top_row["tube_wall_in"] * IN
            load = te0 + p_s * math.pi * bore0**2 / 4
        else:
            load = out[0]["tube_wall_tension_top_n"] - overpull
        slip = {"hoop_to_tension_ratio": sh_st, "slip_load_n": load,
                "allowable_slip_load_n": ratio * top_yield / sh_st,
                "utilisation": load * sh_st / (ratio * top_yield),
                "inputs": dict(slips),
                "method": "Reinhold and Spiri (1959), World Oil, Sh/St on the tube OD",
                "criterion": f"slip load x Sh/St <= {ratio} x tube tensile yield "
                             f"({condition} column) of the top joint type"}
    contact = None
    if wall_contact is not None:
        reference = "Johancsik, Friesen and Dawson (1984), JPT 36(6), SPE-11380-PA, "
        if sliding:
            op = "+" if axial == "pick_up" else "-"
            method = (
                f"soft string, inclined axial ledger ({axial}): dT = W cos(theta) dz "
                f"{op} mu N dz (drag), N = sqrt((a T sin(theta))^2 + (W sin(theta) - b T)^2) "
                f"per metre, 4th-order Runge-Kutta from the bottom up, {STEPS_PER_JOINT} "
                "steps per joint, hydrostatics at true vertical depth")
        else:
            method = (
                "soft string: N = |W| sin(theta), torque loss mu N r, "
                "r = tool-joint OD / 2, "
                + ("build or drop of inclination (b, + build) with azimuth "
                   "turn a: N = sqrt((a T sin(theta))^2 + (W sin(theta) - b T)^2) "
                   "per metre, theta = theta_top + b z, integrated along each "
                   "joint (8-point Gauss-Legendre, split where "
                   "W sin(theta) - b T changes sign)" if build_rad_m != 0.0 else
                   "straight inclined path" if turn_rad_m == 0.0 else
                   "constant inclination with an azimuth turn (dogleg): "
                   "N = sin(theta) sqrt((T a)^2 + W^2) per metre, T the "
                   "effective tension at each joint midpoint")
                + ("; inclined axial ledger (rotating) dTe/ds = W cos(theta), "
                   "pressures at true vertical depth" if inclined else
                   "; vertical axial ledger"))
        contact = {"inputs": dict(wall_contact), "axial": axial,
                   "torque_reaches_bottom": t_left > 0.0 or torque == 0.0,
                   "method": reference + method}
    keys = ("tube_utilisation", "tool_joint_utilisation", "combined_utilisation")
    gov = max(out, key=lambda s: max(s[k] for k in keys))
    tkeys = ("make_up_torque_utilisation", "tool_joint_torsion_utilisation")
    gov_t = None
    if condition == "new":
        t_sec = max(out, key=lambda s: max(s[k] for k in tkeys))
        gov_t = {"section": t_sec["joint_id"],
                 "utilisation": max(t_sec[k] for k in tkeys)}
    return {
        "axial_ledger": "inclined" if inclined else "vertical",
        "hook_load_n": ledger[0]["te_top"] if inclined else result.hook_load_n,
        "string_length_m": result.sections[-1].depth_bottom_m,
        "true_vertical_depth_m": tvd(result.sections[-1].depth_bottom_m),
        "axial_stretch_upper_bound_m": stretch,
        "sections": out,
        "governing": {"section": gov["joint_id"],
                      "utilisation": max(gov[k] for k in keys)},
        "criterion": (f"tube wall tension at the top of each joint type (at every ledger "
                      f"node with an inclined axial ledger) <= {ratio} x sheet "
                      f"tensile yield ({condition} column), tube body and tool joint; "
                      f"tube von Mises stress (tension, Lame pressure, torque) <= {ratio} x "
                      f"sheet tensile yield / tube area"),
        "governing_torque": gov_t,
        "torque_criterion": (f"|surface torque| <= sheet maximum make-up torque, and "
                             f"<= {ratio} x sheet tool-joint torsional yield (New column), with "
                             f"the torque at the top of each joint type"
                             + ("" if wall_contact is not None
                                else "; no torque loss to wall friction")),
        "torque_at_bottom_n_m": sign * t_left,
        "wall_contact": contact,
        "input_source": src,
        "slips": slip,
        "not_established": list(NOT_ESTABLISHED),
    }
