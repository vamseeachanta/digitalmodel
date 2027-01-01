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
sheet weights and volumes. At each joint type it reports the top and maximum tube
wall tension ``Tw = Te - p_o A_o + p_i A_i`` with the tube body areas, and two
utilisations against the sheet's tensile yields times the caller's allowable
ratio: tube body and tool joint. The criterion is ``Tw <= ratio x tensile
yield``; the ratio is a caller input with a named source, not a code value.

Combined check: ``tube_von_mises`` gives the von Mises stress of the tube body
under the wall tension, the hydrostatic bore and outside pressures (thick-wall
Lame) and a torque (``tau = T r / J``), at the bore and at the outer surface,
and returns the larger. ``tension_screen`` applies it at both ends of each joint
type using the torque there. Without wall contact the caller's surface torque
is carried unchanged down the string (no torque is lost to friction). The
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
inclination and turns in azimuth at a constant rate ``a``. The orthogonal
loads from turning and weight give ``sin(theta) sqrt((a T)^2 + W^2)``
per metre, integrated exactly for linear effective tension ``T``. With the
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
piece) rather than from one midpoint value. Agreement of the curvature-load
sign with the paper's element convention is assumed pending verification.
The bottom inclination must stay in ``0 <= theta < 90``.
Here ``W`` per metre is the sheet weight in air less the
closed-end displacement plus the capacity times their fluid weights, and
``r`` is half the tool-joint OD for the selected condition. Torque magnitude
falls toward zero, linearly within each joint type on straight runs only.
At each section boundary the screen compares the applied torque magnitude
with the exact sum of the computed friction losses. A fixed set of losses
has the same sum in any order. On a curved path, rearranging sections can
change the tension and inclination at each joint and thus the losses.
For a positive cumulative loss, a remainder within 4 n units in the last
place of the larger of the applied magnitude and cumulative loss counts as
zero. Splitting a section increases the number of losses n and can change
the decision near this cutoff. Only nonzero torque reaches bottom.
Each section's torque checks use the torque left at its top. The friction
factor and inclination are caller inputs with no defaults. The equation
numbers in the paper are not checked here.

Inclined axial ledger (optional): by default the axial ledger stays vertical
(the weight component ``cos(theta)`` is not applied). With
``inclined_axial_ledger: True`` in ``wall_contact`` the soft string, rotating
off bottom so the friction goes to torque only, gains effective tension
upward. For measured depth ``s`` increasing downward,
``dTe/ds = -W cos(theta(s))``, and the hydrostatic pressures of the tube wall
tension, the von Mises check and the stretch act at the true vertical depth
``tvd(s) = integral of cos(theta) ds`` (``s cos(theta)`` at a constant
inclination, ``(sin(theta_top + b s) - sin(theta_top)) / b`` with a build or
drop). The torque-loss terms then use that tension.

Axial drag (optional): with the inclined ledger, ``trip`` in ``wall_contact``
set to ``"pick_up"`` or ``"slack_off"`` slides the string without rotating it,
so the wall friction acts as drag. The upward tension increment per metre
is ``W cos(theta) + mu N`` when picking up and ``W cos(theta) - mu N``
when slacking off, with ``N`` the normal force per metre above evaluated with
that tension. Because ``N`` depends on ``Te`` on a curved path, the balance is
integrated from the bottom up by fourth-order Runge-Kutta, ``STEPS_PER_JOINT``
steps per joint. Slacking off on a steep path the tension can rise toward the
bottom, so the tension and von Mises checks of a tripping string are made at
every integration node, not only at the top of each joint type, and the slip
load comes from a second ledger without the overpull (taking the overpull off
afterwards would leave its drag behind). Without speeds, tripping requires
zero surface torque.

Rotation while tripping (optional): assume steady sliding at the tool-joint
radius r, isotropic kinetic friction, axial speed v and rim speed u = omega r.
Resolve one friction force opposite the local velocity. For V = hypot(v, u)
the drag magnitude per metre is mu N v/V and the torque loss per metre is
mu N r u/V. This is the Coulomb split of Tikhonov et al. (2012), WIT
Transactions on Engineering Sciences 76, doi:10.2495/TD120061, p. 67,
eqs (2) and (3) (after Samuel, IADC/SPE 128059, 2010), with equal hoop and
axial friction factors and hoop speed 0.5 omega d at the tool joint. See
also OpenStax, University Physics Vol. 1, revision 12ebc76 (2026-12-08),
§§6.2 and 10.3 (m58304 and m58328). Isotropic friction and the curvature
sign are assumed. Whirl is not modelled: the paper notes (p. 67) that
under whirl the contact-point speed can fall toward zero, so the axial
drag can return toward the full mu N that this split reduces. A published combined
landing-string case and the SPE-11380-PA equation locators are not
established. The screen
requires positive residual torque for the assumed rotation along the string.
It does not predict stall depth, stick-slip, or a change of speed.

The stretch is an upper bound: it takes the whole length as tube body (tool
joints and upsets are stiffer). Not established: slip crush unless slip
inputs are given, dynamic heave loads, torque loss to wall friction unless
wall-contact inputs are given, shoulder separation, and bending.
"""

from __future__ import annotations

import json
import math
from dataclasses import replace
from decimal import Decimal
from fractions import Fraction
from pathlib import Path
from typing import Any, NamedTuple

import numpy as np
import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.common import validate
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
TRIPS = {"pick_up": 1.0, "slack_off": -1.0}
STEPS_PER_JOINT = 16
NOT_ESTABLISHED = (
    "slip crush: the sheets give no slip-crush capacity; it is screened only when the "
    "caller gives the slip length, taper angle and friction coefficient",
    "dynamic heave loads, bending and shoulder separation: not checked",
    "torque loss to wall friction: only evaluated with wall_contact, assuming contact "
    "at the tool-joint radius on a constant-rate path",
    "axial ledger: vertical (no cos(theta) weight component) unless wall_contact sets "
    "inclined_axial_ledger; the path is a single constant-rate arc from the top",
    "axial drag: only with trip='pick_up' or 'slack_off'. Steady speeds and isotropic "
    "friction are assumed. Stick-slip and stall depth are not established",
    "operating torque limit at maximum make-up is assumed. Code clause, SPE-11380-PA "
    "equation locators and slip-crush page number are not established",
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
    def positive(key: str) -> float:
        return _number(row[key], key, positive=True)

    a_o = positive("closed_end_displacement_l_m") * L_PER_M
    a_i = positive("capacity_l_m") * L_PER_M
    if a_i >= a_o:
        raise ValueError("capacity_l_m must be below closed_end_displacement_l_m")
    return {
        "outer_diameter_m": math.sqrt(4 * a_o / math.pi),
        "inner_diameter_m": math.sqrt(4 * a_i / math.pi),
        "steel_density_kg_m3": positive("adjusted_weight_lb_ft") * LB / FT / (a_o - a_i),
        "joint_length_m": positive("built_in_length_ft") * FT,
    }


def _finite_number(value: Any, name: str) -> float:
    """``validate.finite``, with its type refusal kept as this module's ValueError."""
    try:
        return validate.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from None


def _number(value: Any, name: str, *, positive: bool = False) -> float:
    """``validate.positive`` or ``validate.non_negative``, refusals as ValueError."""
    check = validate.positive if positive else validate.non_negative
    try:
        return check(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from None


class _TorqueLedger:
    """Exact cumulative loss and section count for one stack."""

    def __init__(self) -> None:
        self.total = Fraction(0)
        self.count = 0


def _torque_left(applied: float, losses: list[float], *,
                 ledger: _TorqueLedger | None = None) -> float:
    """Torque magnitude left below ``losses``, zero when they use it all up.

    Accepted domain: ``applied`` a non-negative finite real scalar and ``losses``
    a non-empty list of non-negative finite reals (``validate.non_negative`` and
    ``validate.non_negative_values``; booleans, NaN, None, timedelta, datetime,
    complex, masked entries and text are refused with ValueError). A supplied
    ``_TorqueLedger`` accumulates new losses across calls for the same stack.
    Otherwise the sum starts at zero. For positive total loss a remainder
    within 4 n ulp(max(applied, total loss)) of zero counts as rounding,
    where n includes all losses so far.
    """
    try:
        applied = validate.non_negative("surface torque magnitude", applied)
        values = validate.non_negative_values("torque losses", losses)
    except TypeError as exc:
        raise ValueError(str(exc)) from None
    if values.ndim != 1 or values.size == 0:
        raise ValueError("torque losses must be a non-empty list")
    if ledger is None:
        ledger = _TorqueLedger()
    elif not isinstance(ledger, _TorqueLedger):
        raise ValueError("ledger must be a torque ledger")
    for value in values:
        if value:
            ledger.total += Fraction(float(value))
    ledger.count += values.size
    if ledger.total == 0:
        return applied
    # A positive remainder implies applied is the larger magnitude.
    left = Fraction(applied) - ledger.total
    if left <= 4 * ledger.count * math.ulp(applied):
        return 0.0
    return float(left)


def _require_torque_reserve(applied: float, drag_nodes: list[list[_Node]], ledger: str) -> None:
    """Refuse combined motion whose integrated torque loss uses up the applied torque."""
    required = math.fsum(nodes[0].loss_below for nodes in drag_nodes)
    # Refuse a residual within integration precision of exhaustion.
    if applied <= required or math.isclose(applied, required, rel_tol=1e-9, abs_tol=1e-8):
        raise ValueError(f"surface_torque_n_m cannot sustain combined motion to bottom "
                         f"({ledger}: {applied:.6g} N m applied, {required:.6g} N m required)")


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


def _tool_joint_torque(row: dict[str, Any], torque_n_m: float, ratio: float) -> dict[str, float]:
    """Torque utilisations against the limits for the selected joint condition."""
    make_up = row["make_up_torque_max_lbf_ft"] * LBF * FT
    tj_torsion = row["tool_joint_torsional_yield_lbf_ft"] * LBF * FT
    t = abs(torque_n_m)
    return {"make_up_torque_max_n_m": make_up, "tool_joint_torsional_yield_n_m": tj_torsion,
            "make_up_torque_utilisation": t / make_up,
            "tool_joint_torsion_utilisation": t / (ratio * tj_torsion)}


def _turn_mean_load(w: float, x: float, y: float) -> float:
    """Mean hypot(w, a*T) for linear tension, with x and y the end values of a*T.

    Divide the change in (u*hypot(w,u) + w²*asinh(u/|w|))/2 by x-y.
    Rationalize the first difference and use the half-angle identity for
    the second to avoid cancellation at small turns or nearly equal tensions.
    """
    if x == y:
        return math.hypot(w, x)
    s = math.hypot(w, x) + math.hypot(w, y)
    mean = (s + (x + y)**2 / s) / 4
    if w == 0.0:
        return mean
    d = (x - y) / s
    if abs(d) < 0.5:
        return mean + w**2 / s * (math.atanh(d) / d if d else 1.0)
    # For widely separated ends d can round to ±1.
    return mean + w**2 * (math.asinh(x / abs(w)) - math.asinh(y / abs(w))) / (2 * (x - y))


_GL_X, _GL_W = (tuple(v) for v in np.polynomial.legendre.leggauss(8))


def _vertical_rise(theta: float, b: float, length: float) -> float:
    """Integral of cos(theta + b s) over length, stable through zero build."""
    half = b * length / 2
    return length * math.cos(theta + half) * (math.sin(half) / half if half else 1.0)


def _build_normal_force_integral(w_e: float, te_top: float, te_bottom: float, z_top: float,
                                 length: float, count: int, theta_top: float, b: float,
                                 a: float, inclined: bool = False) -> float:
    """Integral over one joint type of sqrt((a T sin(theta))^2 + (w sin(theta) - b T)^2).

    ``theta = theta_top + b z`` with ``z`` the depth from the top of the string
    (``theta_top`` is the inclination at the string top, so the inclination
    carries on across joint types) and ``T`` falls linearly from ``te_top`` at
    ``z_top`` to ``te_bottom``. The signed lateral load ``g = w sin(theta) - b T`` can change
    sign inside a joint (the tension load cancels the weight), where the
    magnitude has a kink without turn or a narrow minimum with turn. Split
    each joint at the stationary point of ``g`` (``cos(theta) = T'/w``), then
    at its zero by bisection on each monotone piece. With turn, refine the
    8-point Gauss-Legendre integral by comparing whole and half intervals.

    With ``inclined`` the tension follows the inclined ledger,
    ``T(z) = te_bottom + w (tvd(z_bottom) - tvd(z))``, so ``T' = -w cos(theta)``
    and ``g' = 2 b w cos(theta)``, which does not vanish for 0 <= theta < 90:
    ``g`` is monotone and only its zero splits a joint.
    """
    slope = (te_bottom - te_top) / length
    z_bottom = z_top + length

    def tension(z: float) -> float:
        if inclined:
            return te_bottom + w_e * _vertical_rise(theta_top + b * z, b, z_bottom - z)
        return te_top + slope * (z - z_top)

    def g(z: float) -> float:
        return w_e * math.sin(theta_top + b * z) - b * tension(z)

    def n(z: float) -> float:
        s_th = math.sin(theta_top + b * z)
        return math.hypot(a * tension(z) * s_th, g(z))

    def gauss(lo: float, hi: float) -> float:
        half, centre = 0.5 * (hi - lo), 0.5 * (hi + lo)
        return half * math.fsum(wt * n(centre + half * x) for x, wt in zip(_GL_X, _GL_W))

    def refine(lo: float, hi: float, whole: float) -> float:
        # A turn rounds the zero into a minimum narrower than the node spacing.
        mid = (lo + hi) / 2
        left, right = gauss(lo, mid), gauss(mid, hi)
        if mid in (lo, hi) or math.isclose(left + right, whole, rel_tol=1e-11, abs_tol=1e-12):
            return left + right
        return refine(lo, mid, left) + refine(mid, hi, right)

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
            whole = gauss(lo, hi)
            total += refine(lo, hi, whole) if a else whole
    return total


class _Node(NamedTuple):
    depth: float
    tension: float
    # Friction torque from this node to the bottom of its section.
    loss_below: float = 0.0


def _friction_components(mu: float, speed: float, rpm: float, radius: float) -> tuple[float, float]:
    """Axial and circumferential coefficients for one tool-joint radius."""
    rim = rpm * (math.tau / 60) * radius
    total = math.hypot(speed, rim)
    if not math.isfinite(total) or min(speed / total, rim / total) <= 0:
        raise ValueError("trip_speed_m_s and rotation_rpm give an unrepresentable speed ratio")
    return mu * (speed / total), mu * (rim / total)


def _drag_ledger(spans: list[tuple[float, float, float, int]], te_bottom: float,
                 theta_top: float, b: float, a: float, mu: float,
                 drag_sign: float, radii: list[float],
                 motion: tuple[float, float] | None) -> list[list[_Node]]:
    """Soft-string tension balance with drag, integrated from the bottom up.

    ``spans`` lists (depth top, depth bottom, buoyed weight per metre, joint
    count) per joint type, top to bottom. The upward increment per metre
    is ``W cos(theta) + drag_sign mu N`` with normal load
    ``N = sqrt((a T sin(theta))^2 + (W sin(theta) - b T)^2)`` per metre and ``theta = theta_top + b s``. Pure trips use fixed-step RK4.
    For combined motion, integrate both components together with adaptive
    RK45 and sample the same screening nodes, top to bottom.
    """
    out: list[list[_Node]] = [[] for _ in spans]
    t = te_bottom
    for k in range(len(spans) - 1, -1, -1):
        z_top, z_bot, w, count = spans[k]

        def normal(z: float, te: float, w: float = w) -> float:
            s_th = math.sin(theta_top + b * z)
            return math.hypot(a * te * s_th, w * s_th - b * te)

        m = count * STEPS_PER_JOINT
        h = (z_top - z_bot) / m
        if motion is not None:
            from scipy.integrate import solve_ivp

            radius = radii[k]
            axial, circum = _friction_components(mu, *motion, radius)

            def balance(z: float, state: np.ndarray) -> tuple[float, float]:
                n = normal(z, float(state[0]))
                dt = -(w * math.cos(theta_top + b * z) + drag_sign * axial * n)
                dq = -circum * radius * n
                if not math.isfinite(dt) or not math.isfinite(dq):
                    raise ValueError("combined motion exceeds the finite load range")
                return dt, dq

            solution = solve_ivp(balance, (z_bot, z_top), (t, 0.0),
                                 t_eval=np.linspace(z_bot, z_top, m + 1),
                                 max_step=-h, rtol=1e-11, atol=1e-10)
            if not solution.success or not np.isfinite(solution.y).all():
                raise ValueError("combined motion integration failed")
            if np.any(solution.y[0] < 0):
                raise ValueError("combined motion requires nonnegative effective tension")
            out[k] = [_Node(float(z), float(te), float(loss))
                      for z, te, loss in zip(solution.t, *solution.y)][::-1]
            t = out[k][0].tension
            continue

        def f(z: float, te: float, w: float = w) -> float:
            return -(w * math.cos(theta_top + b * z) + drag_sign * mu * normal(z, te))

        z = z_bot
        nodes = [_Node(z, t)]
        for i in range(m):
            k1 = f(z, t)
            k2 = f(z + h / 2, t + h / 2 * k1)
            k3 = f(z + h / 2, t + h / 2 * k2)
            k4 = f(z + h, t + h * k3)
            t += h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
            z = z_bot + (i + 1) * h
            nodes.append(_Node(z, t))
        nodes[-1] = _Node(z_top, t)
        out[k] = nodes[::-1]
    return out


def tension_screen(stack: list[tuple[str, int]], *, payload_n: float, overpull_n: float,
                   inside_fluid_density_kg_m3: float, outside_fluid_density_kg_m3: float,
                   surface_pressure_pa: float, gravity_m_s2: float, youngs_modulus_pa: float,
                   allowable_ratio: float, source: str, condition: str = "new",
                   surface_torque_n_m: float = 0.0, slips: dict[str, float] | None = None,
                   wall_contact: dict[str, float | str] | None = None,
                   directory: str | Path = DATABASE_DIR) -> dict[str, Any]:
    """Static tension screen of a joint-by-joint stack, listed top to bottom.

    ``stack`` is a list of (row id, number of joints). ``payload_n`` is an
    effective force (weight in fluid of hanger and completion). ``condition``
    selects the sheet's "new" or "premium" (80 % remaining body wall) tensile
    yields and torque limits. Weights and volumes use the single operational column.
    ``source`` names where the caller's numbers come from; it is required.
    ``surface_torque_n_m`` defaults to zero. The tube von Mises check
    uses local torque after any loss to wall friction.
    ``slips`` (optional) holds ``slip_length_m``, ``taper_angle_deg`` and
    ``friction_coefficient`` for the slip-crush check of the top joint type.
    ``wall_contact`` (optional) holds ``inclination_deg`` (0 <= theta < 90)
    and ``friction_factor`` (>= 0), and optionally ``turn_rate_deg_per_30m``
    (>= 0, azimuth turn) and ``build_rate_deg_per_30m`` (signed, + build,
    - drop; ``inclination_deg`` is then the top inclination), for the torque
    loss to wall friction, and optionally ``inclined_axial_ledger`` (bool,
    default False) for the ``cos(theta)`` axial ledger at true vertical depth,
    and, with it, ``trip`` (``"pick_up"`` or ``"slack_off"``) for axial drag.
    For rotation during a trip, supply both ``trip_speed_m_s`` and
    ``rotation_rpm`` as positive magnitudes. The trip and surface torque
    sign set the directions. A trip without speeds requires zero torque.
    For combined motion the applied magnitude must exceed the integrated
    loss by more than max(1e-8 N m, 1e-9 of applied torque), an assumed
    numerical tolerance. Compression is outside this tension model. With
    ``slips`` the same reserve is required of the slip ledger without
    overpull, since on a build less tension can need more torque.

    Accepted domain. Every numeric input is a real finite scalar checked by
    ``digitalmodel.common.validate`` (Python or NumPy real, Decimal, Fraction,
    0-d numeric array); booleans, NumPy booleans, masked values, NaN, inf,
    None, timedelta, datetime, complex and text are refused with ValueError.
    Joint counts are Python or NumPy integers >= 1; row ids are catalogue ids;
    ``condition``, ``trip`` and ``source`` are text; ``inclined_axial_ledger``
    is a Python bool. Ranges are as stated above.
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
    torque = _finite_number(surface_torque_n_m, "surface_torque_n_m")
    src = source.strip()
    if slips is not None:
        if not isinstance(slips, dict) or set(slips) != {
                "slip_length_m", "taper_angle_deg", "friction_coefficient"}:
            raise ValueError("slips must give slip_length_m, taper_angle_deg and "
                             "friction_coefficient, and nothing else")
    sin_theta = mu_w = turn_rad_m = build_rad_m = theta_rad = 0.0
    inclined = False
    trip = None
    motion = None
    if wall_contact is not None:
        if not isinstance(wall_contact, dict) or not (
                {"inclination_deg", "friction_factor"} <= set(wall_contact)
                <= {"inclination_deg", "friction_factor", "turn_rate_deg_per_30m",
                    "build_rate_deg_per_30m", "inclined_axial_ledger", "trip",
                    "trip_speed_m_s", "rotation_rpm"}):
            raise ValueError("wall_contact must give inclination_deg and friction_factor, "
                             "optionally turn_rate_deg_per_30m, build_rate_deg_per_30m, "
                             "inclined_axial_ledger, trip, trip_speed_m_s and rotation_rpm")
        if "inclined_axial_ledger" in wall_contact:
            inclined = wall_contact["inclined_axial_ledger"]
            if not isinstance(inclined, bool):
                raise ValueError("inclined_axial_ledger must be True or False")
        if "trip_speed_m_s" in wall_contact or "rotation_rpm" in wall_contact:
            if not {"trip", "trip_speed_m_s", "rotation_rpm"} <= wall_contact.keys():
                raise ValueError("combined motion needs trip, trip_speed_m_s and rotation_rpm")
            motion = (_number(wall_contact["trip_speed_m_s"], "trip_speed_m_s", positive=True),
                      _number(wall_contact["rotation_rpm"], "rotation_rpm", positive=True))
            if torque == 0:
                raise ValueError("combined motion needs nonzero surface_torque_n_m")
        if "trip" in wall_contact:
            trip = wall_contact["trip"]
            if not isinstance(trip, str) or trip not in TRIPS:
                raise ValueError(f"trip must be one of {sorted(TRIPS)}")
            if not inclined:
                raise ValueError("trip needs inclined_axial_ledger: True (drag acts along "
                                 "the inclined path)")
            if motion is None and torque != 0.0:
                raise ValueError(f"trip={trip!r} slides the string without rotating it, so "
                                 "surface_torque_n_m must be 0")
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
            build = _finite_number(wall_contact["build_rate_deg_per_30m"], "build_rate_deg_per_30m")
            build_rad_m = math.radians(build) / 30.0

    def q(value: float, unit: str, status: str = "assumed", basis: str = src) -> Quantity:
        return Quantity(value, unit, status, basis)

    used, sections = [], []
    for entry in stack:
        if not isinstance(entry, (tuple, list)) or len(entry) != 2:
            raise ValueError("stack entries must be (row id, number of joints)")
        row_id, count = entry
        # validate refuses bool, NumPy bool, timedelta64 and masked values first.
        if (not isinstance(count, (int, np.integer))
                or _number(count, "joint count", positive=True) != count):
            raise ValueError("joint count must be a positive integer")
        count = int(count)
        if not isinstance(row_id, str) or row_id not in rows:
            raise ValueError(f"stack row id {row_id!r} is not in data/{DATABASE}")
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
    torque_ledger = _TorqueLedger()
    t_left = abs(torque)
    sign = -1.0 if torque < 0 else 1.0
    if build_rad_m != 0.0:
        # Check the decimal inputs in degrees. An endpoint
        # rounded across either boundary changes the validity of the whole path.
        length_ft = sum(Decimal(str(row["built_in_length_ft"])) * count for row, count in used)
        theta_bottom = Decimal(str(theta)) + Decimal(str(build)) * length_ft * Decimal(str(FT)) / 30
        if not 0 <= theta_bottom < 90:
            raise ValueError(f"inclination at the bottom of the string is {theta_bottom:g} deg; "
                             "the build rate must keep it in 0 <= theta < 90")

    def tvd(s: float) -> float:
        return _vertical_rise(theta_rad, build_rad_m, s)

    weights = []
    for row, _ in used:
        eq_a_o = row["closed_end_displacement_l_m"] * L_PER_M
        eq_a_i = row["capacity_l_m"] * L_PER_M
        weights.append(g * (row["adjusted_weight_lb_ft"] * LB / FT - rho_o * eq_a_o
                            + rho_i * eq_a_i))
    # Effective tension at the joint-type ends: the vertical ledger as solved,
    # or the inclined ledger dTe/ds = -W cos(theta), integrated bottom up.
    tensions = [(s.effective_tension_top_n, s.effective_tension_bottom_n)
                for s in result.sections]
    hook_load = result.hook_load_n
    if inclined and trip is None:
        te, tensions = payload + overpull, []
        for w_e, sec in zip(reversed(weights), reversed(result.sections)):
            te_top = te + w_e * (tvd(sec.depth_bottom_m) - tvd(sec.depth_top_m))
            tensions.append((te_top, te))
            te = te_top
        tensions.reverse()
    # Summing then subtracting mixed lengths can leave a negative surface
    # depth of a few ulps. Anchor both the integrator and pressures at zero.
    sections = (replace(result.sections[0], depth_top_m=0.0), *result.sections[1:])
    spans = [(sec.depth_top_m, sec.depth_bottom_m, w_e, count)
             for w_e, sec, (_, count) in zip(weights, sections, used)]
    radii = [(row if condition == "new" else row["premium"])["tool_joint_od_in"] * IN / 2
             for row, _ in used]
    drag_nodes: list[list[_Node]] = []
    if trip is not None:
        drag_nodes = _drag_ledger(spans, payload + overpull, theta_rad, build_rad_m,
                                  turn_rad_m, mu_w, TRIPS[trip], radii, motion)
        tensions = [(nodes[0].tension, nodes[-1].tension) for nodes in drag_nodes]
        if motion is not None:
            _require_torque_reserve(t_left, drag_nodes, "ledger with overpull")
    if inclined:
        hook_load = tensions[0][0]  # zero external head, internal end thrust removed
    for k, ((row, count), sec, w_e, (te_top_s, te_bot_s)) in enumerate(
            zip(used, sections, weights, tensions)):
        length = sec.depth_bottom_m - sec.depth_top_m
        tube = row if condition == "new" else row["premium"]
        r_tj = radii[k]
        if trip is not None:
            loss = drag_nodes[k][0].loss_below
        elif build_rad_m != 0.0:
            # The tension term T b opposes the weight in a build, so the signed
            # lateral load can change sign inside a joint; the integral is split
            # there (see _build_normal_force_integral).
            loss = mu_w * r_tj * _build_normal_force_integral(
                w_e, te_top_s, te_bot_s, sec.depth_top_m, length, count, theta_rad,
                build_rad_m, turn_rad_m, inclined)
        elif turn_rad_m == 0.0:
            loss = mu_w * abs(w_e) * sin_theta * length * r_tj
        else:
            loss = mu_w * sin_theta * r_tj * length * _turn_mean_load(
                w_e, turn_rad_m * te_top_s, turn_rad_m * te_bot_s)
        t_top = t_left
        t_left = _torque_left(abs(torque), [loss], ledger=torque_ledger)
        t_sec = sign * t_top
        od = tube["tube_od_in"] * IN
        bore = od - 2 * tube["tube_wall_in"] * IN
        a_o, a_i = math.pi * od**2 / 4, math.pi * bore**2 / 4

        def wall(te: float, z: float) -> float:
            return te - rho_o * g * z * a_o + (p_s + rho_i * g * z) * a_i

        # The default vertical ledger uses measured depth for hydrostatics.
        v_top, v_bot = ((tvd(sec.depth_top_m), tvd(sec.depth_bottom_m)) if inclined
                        else (sec.depth_top_m, sec.depth_bottom_m))
        tw_top = wall(te_top_s, v_top)
        tw_bot = wall(te_bot_s, v_bot)
        if trip is not None:
            nodes = drag_nodes[k]
            tws = [wall(node.tension, tvd(node.depth)) for node in nodes]
            stretch += sum((tw0 + tw1) / 2 * (n1.depth - n0.depth) for tw0, tw1, n0, n1
                           in zip(tws, tws[1:], nodes, nodes[1:])) / (e * (a_o - a_i))
        elif inclined and build_rad_m != 0.0:
            # Tw is linear in tvd, not in s, on an arc: 8-point Gauss-Legendre along s.
            half, centre = length / 2, sec.depth_top_m + length / 2
            stretch += half * sum(
                wt * wall(te_bot_s + w_e * (v_bot - tvd(centre + half * x)),
                          tvd(centre + half * x))
                for x, wt in zip(_GL_X, _GL_W)) / (e * (a_o - a_i))
        else:
            stretch += (tw_top + tw_bot) / 2 * length / (e * (a_o - a_i))
        tube_yield = tube["tube_tensile_yield_lbf"] * LBF
        tj_yield = tube["tool_joint_tensile_yield_lbf"] * LBF
        z = v_top
        vm = tube_von_mises(od, tube["tube_wall_in"] * IN, axial_force_n=tw_top,
                            inside_pressure_pa=p_s + rho_i * g * z,
                            outside_pressure_pa=rho_o * g * z, torque_n_m=t_sec)
        yield_pa = tube_yield / (a_o - a_i)
        tw_max, gov_depth, vm_max = tw_top, sec.depth_top_m, vm["von_mises_pa"]
        if trip is None:
            if tw_bot > tw_max:
                tw_max, gov_depth = tw_bot, sec.depth_bottom_m
            vm_max = max(vm_max, tube_von_mises(
                od, tube["tube_wall_in"] * IN, axial_force_n=tw_bot,
                inside_pressure_pa=p_s + rho_i * g * v_bot, outside_pressure_pa=rho_o * g * v_bot,
                torque_n_m=t_left)["von_mises_pa"])
        else:
            # Slacking off on a steep path the tension rises toward the bottom,
            # so every ledger node is screened, not only the top.
            vm_depth = sec.depth_top_m
            for node, tw in zip(drag_nodes[k], tws):
                z_n = node.depth
                if tw > tw_max:
                    tw_max, gov_depth = tw, z_n
                d = tvd(z_n)
                stress = tube_von_mises(
                    od, tube["tube_wall_in"] * IN, axial_force_n=tw,
                    inside_pressure_pa=p_s + rho_i * g * d, outside_pressure_pa=rho_o * g * d,
                    torque_n_m=t_left + node.loss_below)["von_mises_pa"]
                if stress > vm_max:
                    vm_max, vm_depth = stress, z_n
        tube_util = tw_max / (ratio * tube_yield)
        joint_util = tw_max / (ratio * tj_yield)
        combined = vm_max / (ratio * yield_pa)
        if trip is not None and combined > max(tube_util, joint_util):
            gov_depth = vm_depth
        out.append({
            "joint_id": row["id"], "joints": count,
            "torque_top_n_m": t_sec, "torque_bottom_n_m": sign * t_left,
            "depth_top_m": sec.depth_top_m, "depth_bottom_m": sec.depth_bottom_m,
            "true_vertical_depth_top_m": tvd(sec.depth_top_m),
            "true_vertical_depth_bottom_m": tvd(sec.depth_bottom_m),
            "effective_tension_top_n": te_top_s,
            "tube_wall_tension_top_n": tw_top,
            "tube_wall_tension_max_n": tw_max, "governing_depth_m": gov_depth,
            "tube_tensile_yield_n": tube_yield, "tool_joint_tensile_yield_n": tj_yield,
            "tube_utilisation": tube_util,
            "tool_joint_utilisation": joint_util,
            "tube_yield_stress_pa": yield_pa,
            "von_mises_top_pa": vm["von_mises_pa"], "von_mises_surface": vm["surface"],
            "von_mises_max_pa": vm_max,
            "combined_utilisation": combined,
            **_tool_joint_torque(tube, t_sec, ratio),
        })
    slip = None
    if slips is not None:
        top_row = used[0][0] if condition == "new" else used[0][0]["premium"]
        sh_st = slip_crush_ratio(top_row["tube_od_in"] * IN, **slips)
        top_yield = out[0]["tube_tensile_yield_n"]
        if trip is not None:
            # Drag depends on tension, so taking the overpull off afterwards would
            # leave its friction behind: integrate a ledger with no overpull.
            # On a build, less tension can raise the normal load, so the slip
            # ledger needs its own torque reserve (#8668 after-merge read).
            nodes0 = _drag_ledger(spans, payload, theta_rad, build_rad_m, turn_rad_m, mu_w,
                                  TRIPS[trip], radii, motion)
            if motion is not None:
                _require_torque_reserve(abs(torque), nodes0, "slip ledger without overpull")
            te0 = nodes0[0][0].tension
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
        contact = {"inputs": dict(wall_contact), "torque_reaches_bottom": t_left > 0.0}
        if motion is not None:
            contact["method"] = (
                f"Steady rotation during {trip}, assumed isotropic sliding. "
                "Velocity split of Tikhonov et al. (2012), WIT Trans. Eng. Sci. 76, "
                "doi:10.2495/TD120061, p. 67, eqs (2) and (3), with equal hoop and axial factors; "
                "OpenStax University Physics Vol. 1 (rev 12ebc76), §§6.2, 10.3. "
                "Soft-string normal load per metre N = hypot(a T sin(theta), W sin(theta) - b T), "
                "build sign assumed. With tool-joint rim speed u and trip speed v, "
                "drag = mu N v/hypot(v,u), torque loss = mu N r u/hypot(v,u) per metre. "
                f"Adaptive RK45, {STEPS_PER_JOINT} screening intervals per joint at true vertical depth."
            )
        elif trip is not None:
            contact["method"] = (
                "Johancsik, Friesen and Dawson (1984), JPT 36(6), SPE-11380-PA, "
                f"inclined axial ledger with drag ({trip}), upward tension increment per metre "
                f"W cos(theta) {'+' if trip == 'pick_up' else '-'} mu N, "
                "N = hypot(a T sin(theta), W sin(theta) - b T), build sign assumed. "
                f"4th-order Runge-Kutta, {STEPS_PER_JOINT} steps per joint, "
                "pressures at true vertical depth.")
        else:
            contact["method"] = (
                "Johancsik, Friesen and Dawson (1984), JPT 36(6), SPE-11380-PA, "
                "soft string (element sign convention assumed), torque loss mu N r per metre, "
                "r = tool-joint OD / 2, "
                + ("build or drop of inclination (b, + build) with azimuth "
                   "turn a: N = sqrt((a T sin(theta))^2 + (W sin(theta) - b T)^2) "
                   "per metre, theta = theta_top + b z, integrated along each "
                   "joint (8-point Gauss-Legendre, split where "
                   "W sin(theta) - b T changes sign, refined with turn)" if build_rad_m != 0.0 else
                   "straight inclined path, N = |W| sin(theta) per metre"
                   if turn_rad_m == 0.0 else
                   "constant inclination with an azimuth turn (dogleg): "
                   "N = sin(theta) sqrt((T a)^2 + W^2) per metre, integrated "
                   "for linear effective tension")
                + ("; inclined axial ledger dTe/ds = -W cos(theta), pressures "
                   "at true vertical depth" if inclined else
                   "; vertical axial ledger"))
    keys = ("tube_utilisation", "tool_joint_utilisation", "combined_utilisation")
    gov = max(out, key=lambda s: max(s[k] for k in keys))
    tkeys = ("make_up_torque_utilisation", "tool_joint_torsion_utilisation")
    t_sec = max(out, key=lambda s: max(s[k] for k in tkeys))
    gov_t = {"section": t_sec["joint_id"],
             "utilisation": max(t_sec[k] for k in tkeys)}
    return {
        "hook_load_n": hook_load,
        "notice": "Screening result. Verify with a qualified engineer before use.",
        "axial_ledger": "inclined" if inclined else "vertical",
        "trip": trip,
        "string_length_m": result.sections[-1].depth_bottom_m,
        "axial_stretch_upper_bound_m": stretch,
        "sections": out,
        "governing": {"section": gov["joint_id"],
                      "utilisation": max(gov[k] for k in keys)},
        "criterion": (f"tube wall tension at both ends of each joint type (at every ledger "
                      f"node when tripping) <= {ratio} x sheet "
                      f"tensile yield ({condition} column), tube body and tool joint; "
                      f"tube von Mises stress (tension, Lame pressure, torque) <= {ratio} x "
                      f"sheet tensile yield / tube area"),
        "governing_torque": gov_t,
        "torque_criterion": (f"|local torque| <= sheet maximum make-up torque, and "
                             f"<= {ratio} x sheet tool-joint torsional yield ({condition.title()} column), with "
                             f"the torque at the top of each joint type"
                             + ("" if wall_contact is not None
                                else "; no torque loss to wall friction")),
        "torque_at_bottom_n_m": sign * t_left,
        "wall_contact": contact,
        "input_source": src,
        "slips": slip,
        "not_established": list(NOT_ESTABLISHED),
    }
