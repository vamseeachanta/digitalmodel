"""Tapered stress joint at the wellhead in the TTR static screen (#7292).

The stress joint keeps the riser bore and tapers its wall linearly from a
caller-supplied base wall at the wellhead to the riser wall at the top of the
joint, so its outer diameter, ``EI(z)`` and submerged weight vary along it.
The wellhead end of the joint is clamped (``y(0) = y'(0) = 0``) and the top of
the riser is pinned at the host offset. The static beam

``(EI(z) y'')'' - (T(z) y')' = w``,   ``T(z) = T_base + integral_0^z w_s``,

is solved in mixed form (``M = EI y''`` and ``M'' - (T y')' = w``) by central
finite differences on a uniform grid (ghost nodes for the clamp, ``M = 0`` at
the top), at spacings h and h/2; the base moment is Richardson-extrapolated. Bending stress at a section is ``M (OD / 2) / I``.

With the gauge internal pressure at the riser top given, a single casing (no inner strings) also gets the true wall tension
along the joint from the effective tension by the Sparks relation
``T_tw = T_eff + p_i A_i - p_e A_e`` (C. P. Sparks, ASME J. Energy Resour.
Technol. 106(1), 1984), with hydrostatic ``p_i = p_top + rho_c g (L - z)`` and
``p_e = rho_w g max(depth - z, 0)``. The default water depth is L. The
axial stress ``s_a = T_tw / A_steel``
and the extreme-fibre axial-plus-bending stress on the tension side,
``s_a + |M| (OD / 2) / I``, and on the compression side, ``s_a - |M| (OD / 2) / I``,
follow. The peak is the largest magnitude over both fibres, with its sign: when
``T_tw < 0`` the compression fibre governs.
Hoop and radial stress at the bore and outer surface follow the Lame
thick-wall solution under ``p_i`` and ``p_e`` (Timoshenko and Goodier, Theory
of Elasticity, 3rd ed., 1970, thick-walled cylinder). The von Mises stress of
the three principal stresses (axial with bending ``M r / I`` on the tension and
compression sides, hoop, radial; no shear or torsion) is the largest of the
four wall points of each section.

With a caller-supplied allowable stress, the von Mises utilisation of each
section is its von Mises stress over the allowable. Caller-supplied stress
concentration factors at the two joint ends (wellhead end and joint top)
multiply the axial-plus-bending stress of the end section, since the geometric
discontinuity acts on the longitudinal stress; hoop and radial stress are not
factored. The end-section demand is the larger of the nominal and the factored
von Mises stress.

API STD 2RD is the method basis, as in :mod:`.ttr_screening`. The stress-joint
length and base wall are caller inputs; this module holds no stress-joint
geometry, stress concentration factor or allowable stress. SI units.
"""
from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass

import numpy as np
from scipy.sparse.linalg import spsolve

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.subsea.riser.ttr_screening import NOT_ESTABLISHED as _SCREEN_GAPS
from digitalmodel.subsea.riser.ttr_screening import STANDARD_GRAVITY, submerged_weight_n_per_m

#: Gaps of the tapered stress-joint screen: the pinned-base line of the
#: uniform screen is replaced by the limits of the joint model.
TAPERED_JOINT_NOT_ESTABLISHED = (
    _SCREEN_GAPS[0],
    "Only bending stress is reported in the stress joint: axial stress from true wall tension, "
    "stress concentration at the joint ends and an allowable stress are not established.",
    "Pressure end-cap and hoop stress and von Mises utilisation are not established.",
    "A linear wall taper at constant bore with the riser's Young's modulus is assumed; "
    "other joint profiles and titanium joints are not modelled.",
) + _SCREEN_GAPS[3:]

#: Gaps when the true wall tension and axial stress in the joint are reported.
TAPERED_JOINT_AXIAL_NOT_ESTABLISHED = (
    TAPERED_JOINT_NOT_ESTABLISHED[0],
    "Stress concentration at the joint ends and an allowable stress in the joint are not established; "
    "the combined stress is axial plus bending at the extreme fibre, without hoop or radial stress.",
) + TAPERED_JOINT_NOT_ESTABLISHED[2:]

#: Gaps when hoop, radial and von Mises stress in the joint are reported.
TAPERED_JOINT_PRESSURE_NOT_ESTABLISHED = (
    TAPERED_JOINT_NOT_ESTABLISHED[0],
    "Stress concentration at the joint ends, an allowable stress in the joint and the von Mises "
    "utilisation against it are not established.",
) + TAPERED_JOINT_NOT_ESTABLISHED[3:]

#: Gaps when the von Mises utilisation against a caller allowable is reported.
TAPERED_JOINT_UTILISATION_NOT_ESTABLISHED = (
    TAPERED_JOINT_NOT_ESTABLISHED[0],
    "The allowable stress and the stress concentration factors at the joint ends are caller inputs "
    "(assumed); the factors act on the axial and bending stress only, and without them the joint ends "
    "carry the nominal stress.",
) + TAPERED_JOINT_NOT_ESTABLISHED[3:]

_MIN_INTERVALS = 400
_MAX_INTERVALS = 100_000


@dataclass(frozen=True)
class TTRTaperedJointResult:
    """Static screen with a tapered stress joint at the wellhead (SI units)."""

    submerged_weight_n_per_m: float
    total_submerged_weight_n: float
    top_tension_n: float
    base_tension_n: float
    tension_factor: float
    minimum_tension_factor: float
    stress_joint_length_m: float
    stress_joint_base_wall_thickness_m: float
    z_m: np.ndarray
    deflection_m: np.ndarray
    bending_moment_nm: np.ndarray
    effective_tension_n: np.ndarray
    #: Moment at the clamped wellhead end [N.m], Richardson-extrapolated.
    base_moment_nm: float
    angle_upper_rad: float
    joint_z_m: np.ndarray
    joint_outer_diameter_m: np.ndarray
    joint_bending_moment_nm: np.ndarray
    joint_bending_stress_pa: np.ndarray
    peak_joint_bending_stress_pa: float
    peak_joint_bending_stress_location_m: float
    #: Peak bending stress in the uniform riser above the joint [Pa].
    peak_riser_bending_stress_pa: float
    peak_riser_bending_stress_location_m: float
    geometric_stroke_m: float
    stroke_capacity_m: float
    #: True wall tension at the ``joint_z_m`` sections [N]; None without pressures.
    joint_true_wall_tension_n: np.ndarray | None = None
    #: ``T_tw / A_steel`` at the joint sections [Pa]; None without pressures.
    joint_axial_stress_pa: np.ndarray | None = None
    #: Tension-side extreme-fibre axial stress ``T_tw / A_steel + |sigma_b|`` [Pa]; None without pressures.
    joint_combined_axial_stress_pa: np.ndarray | None = None
    #: Largest magnitude of the axial-plus-bending stress over both extreme fibres [Pa] (positive).
    peak_joint_combined_axial_stress_pa: float | None = None
    peak_joint_combined_axial_stress_location_m: float | None = None
    #: Compression-side extreme-fibre axial stress ``T_tw / A_steel - |sigma_b|`` [Pa]; None without pressures.
    joint_compression_side_axial_stress_pa: np.ndarray | None = None
    #: The peak with its sign: negative when the compression fibre governs [Pa].
    peak_joint_combined_axial_stress_signed_pa: float | None = None
    #: Lame hoop stress at the bore and at the outer surface [Pa]; None without pressures.
    joint_hoop_stress_inner_pa: np.ndarray | None = None
    joint_hoop_stress_outer_pa: np.ndarray | None = None
    #: Radial stress at the bore (``-p_i``) and outer surface (``-p_e``) [Pa]; None without pressures.
    joint_radial_stress_inner_pa: np.ndarray | None = None
    joint_radial_stress_outer_pa: np.ndarray | None = None
    #: Largest von Mises stress of the four wall points of each section [Pa]; None without pressures.
    joint_von_mises_stress_pa: np.ndarray | None = None
    peak_joint_von_mises_stress_pa: float | None = None
    peak_joint_von_mises_stress_location_m: float | None = None
    #: Caller allowable von Mises stress [Pa]; None when not given.
    allowable_stress_pa: float | None = None
    #: Caller stress concentration factors (wellhead end, joint top); None when not given.
    joint_end_stress_concentration_factors: tuple[float, float] | None = None
    #: Von Mises stress at (wellhead end, joint top) with the factors on the axial and bending stress [Pa].
    joint_end_von_mises_stress_pa: tuple[float, float] | None = None
    #: Demand over allowable at each joint section, end sections with the factors; None without an allowable.
    joint_von_mises_utilisation: np.ndarray | None = None
    peak_joint_von_mises_utilisation: float | None = None
    peak_joint_von_mises_utilisation_location_m: float | None = None
    not_established: tuple[str, ...] = TAPERED_JOINT_NOT_ESTABLISHED

    @property
    def tension_factor_within_criterion(self) -> bool:
        return within_limit(self.minimum_tension_factor, self.tension_factor)

    @property
    def joint_von_mises_within_allowable(self) -> bool | None:
        """Peak joint von Mises demand at most the caller allowable; None without one."""
        if self.allowable_stress_pa is None:
            return None
        return within_limit(self.peak_joint_von_mises_utilisation * self.allowable_stress_pa,
                            self.allowable_stress_pa)

    @property
    def geometric_stroke_ratio(self) -> float:
        return self.geometric_stroke_m / self.stroke_capacity_m


def _solve(L, X, w, n, ei_of, tension_of):
    """Nodal deflection and moment on ``n`` uniform intervals (clamped base, pinned top).

    Mixed form, second order: ``M = EI y''`` and ``M'' - (T y')' = w`` at
    nodes 0..n-1, with ghost nodes ``y_-1 = y_1`` (clamp) and ``M_-1``; ``M_n = 0``.
    Unknowns are interleaved (y_k, M_k) for k = -1..n so the matrix is banded.
    """
    h = L / n
    z = np.linspace(0.0, L, n + 1)
    ei = ei_of(z)
    t_half = tension_of(np.linspace(-0.5 * h, L - 0.5 * h, n + 1))  # T at k - 1/2, k = 0..n
    size = 2 * (n + 2)

    def iy(k):
        return 2 * (k + 1)

    def im(k):
        return 2 * (k + 1) + 1

    rows, cols, vals = [], [], []
    rhs = np.zeros(size)
    r = 0

    def put(row, col, val):
        rows.append(row)
        cols.append(col)
        vals.append(val)

    inv_h2 = 1.0 / (h * h)
    for k in range(n):
        # equilibrium at node k
        put(r, im(k - 1), inv_h2)
        put(r, im(k), -2.0 * inv_h2)
        put(r, im(k + 1), inv_h2)
        tl, tr = t_half[k], t_half[k + 1]
        put(r, iy(k - 1), -tl * inv_h2)
        put(r, iy(k), (tl + tr) * inv_h2)
        put(r, iy(k + 1), -tr * inv_h2)
        rhs[r] = w
        r += 1
        # moment-curvature at node k
        put(r, im(k), 1.0)
        put(r, iy(k - 1), -ei[k] * inv_h2)
        put(r, iy(k), 2.0 * ei[k] * inv_h2)
        put(r, iy(k + 1), -ei[k] * inv_h2)
        r += 1
    for col, val, b in ((iy(0), 1.0, 0.0), (iy(n), 1.0, X), (im(n), 1.0, 0.0)):
        put(r, col, val)
        rhs[r] = b
        r += 1
    put(r, iy(-1), 1.0)
    put(r, iy(1), -1.0)
    r += 1
    from scipy.sparse import csr_matrix

    a = csr_matrix((vals, (rows, cols)), shape=(size, size))
    sol = spsolve(a, rhs)
    y = sol[2::2]
    moment = sol[3::2]
    angle_upper = (y[n] - y[n - 1]) / h + h * moment[n - 1] / (6.0 * ei[n - 1])
    return z, y, moment, angle_upper


def screen_ttr_tapered_stress_joint(
    *,
    length_m: float,
    outer_diameter_m: float,
    wall_thickness_m: float,
    inner_strings: Sequence[tuple[float, float]],
    steel_density_kg_m3: float,
    youngs_modulus_pa: float,
    contents_density_kg_m3: float,
    seawater_density_kg_m3: float,
    top_offset_m: float,
    current_load_n_per_m: float,
    minimum_tension_factor: float,
    stroke_capacity_m: float,
    stress_joint_length_m: float,
    stress_joint_base_wall_thickness_m: float,
    top_tension_n: float | None = None,
    tension_factor: float | None = None,
    n_joint_points: int = 61,
    top_internal_pressure_pa: float | None = None,
    allowable_stress_pa: float | None = None,
    joint_end_stress_concentration_factors: Sequence[float] | None = None,
    water_depth_m: float | None = None,
) -> TTRTaperedJointResult:
    """Screen one TTR with a tapered stress joint clamped at the wellhead.

    Inputs are those of :func:`~digitalmodel.subsea.riser.ttr_screening.screen_ttr`
    plus the joint length and its wall at the wellhead (at least the riser wall);
    the bore is the riser bore throughout. The submerged weight of the joint
    enters the total weight, the tension factor and ``T(z)``. Buoyancy ends at
    ``water_depth_m`` above the wellhead (default at the riser top). ``joint_*`` arrays
    sample the joint at ``n_joint_points`` equally spaced sections from the
    wellhead to the joint top. Peaks use the solver grid and both joint ends.

    With ``top_internal_pressure_pa`` (gauge, at the riser top) a single casing gets the ``joint_true_wall_tension_n``,
    ``joint_axial_stress_pa``, ``joint_combined_axial_stress_pa`` (tension-side
    fibre) and ``joint_compression_side_axial_stress_pa`` arrays, the peak
    magnitude over both fibres (``peak_joint_combined_axial_stress_pa``) and the
    same peak with its sign (``peak_joint_combined_axial_stress_signed_pa``),
    the Lame hoop and radial stress at the bore and outer surface, and the
    von Mises stress (``joint_von_mises_stress_pa``) with its peak.
    With inner strings the tension sharing between strings is not
    established, so the pressures are refused.

    ``allowable_stress_pa`` (caller value, assumed; this module holds none and
    does not check it against a standard. API STD 2RD Method 1 is a tension and
    moment interaction with the pressures, not this von Mises check) adds the von
    Mises utilisation of each joint section and the
    ``joint_von_mises_within_allowable`` verdict; it needs the pressures.
    ``joint_end_stress_concentration_factors`` (wellhead end, joint top; each at
    least 1, caller values) multiply the axial-plus-bending stress at the two
    end sections; they need the allowable.

    Accepted inputs (checked with :mod:`digitalmodel.common.validate`; for a
    scalar input, a bool, NumPy bool, None (where None is not an option), text,
    complex, masked, datetime or timedelta value raises TypeError, and NaN,
    infinity or a value outside its domain raises ValueError; a malformed
    ``inner_strings`` (None, text, a wrong shape, or an element that is a bool,
    None, text, complex, masked, time, NaN or not positive) raises ValueError;
    a ``joint_end_stress_concentration_factors`` element of the wrong type
    raises TypeError, as each factor is checked as a scalar, and a wrong count,
    NaN, infinity or a factor below 1 raises ValueError):
    ``length_m``, ``outer_diameter_m``, ``wall_thickness_m`` (below half the
    OD), ``steel_density_kg_m3``, ``youngs_modulus_pa``,
    ``seawater_density_kg_m3``, ``minimum_tension_factor``,
    ``stroke_capacity_m``, ``stress_joint_length_m`` (shorter than the riser)
    and ``stress_joint_base_wall_thickness_m`` (at least the riser wall) are
    finite and positive. Water depth ``water_depth_m`` is finite and positive
    when supplied and defaults to the riser length. ``contents_density_kg_m3`` is finite and
    nonnegative; ``top_offset_m`` and ``current_load_n_per_m`` are finite and
    of either sign; exactly one of ``top_tension_n`` and ``tension_factor``
    is given, finite and positive; ``inner_strings`` is empty or (OD, wall)
    pairs, each finite and positive; ``n_joint_points`` is a Python or NumPy
    integer of at least 2; ``top_internal_pressure_pa`` is None or finite and
    nonnegative; ``allowable_stress_pa`` is None or finite and positive;
    ``joint_end_stress_concentration_factors`` is None or two finite values,
    each at least 1. Python and NumPy integers and floats are accepted alike.
    """
    L = validate.positive("length_m", length_m)
    depth = L if water_depth_m is None else validate.positive("water_depth_m", water_depth_m)
    outer_diameter_m = validate.positive("outer_diameter_m", outer_diameter_m)
    wall_thickness_m = validate.positive("wall_thickness_m", wall_thickness_m)
    steel_density_kg_m3 = validate.positive("steel_density_kg_m3", steel_density_kg_m3)
    E = validate.positive("youngs_modulus_pa", youngs_modulus_pa)
    contents_density_kg_m3 = validate.non_negative("contents_density_kg_m3", contents_density_kg_m3)
    seawater_density_kg_m3 = validate.positive("seawater_density_kg_m3", seawater_density_kg_m3)
    top_offset_m = validate.finite("top_offset_m", top_offset_m)
    current_load_n_per_m = validate.finite("current_load_n_per_m", current_load_n_per_m)
    X, w = top_offset_m, current_load_n_per_m
    minimum_tension_factor = validate.positive("minimum_tension_factor", minimum_tension_factor)
    stroke_capacity_m = validate.positive("stroke_capacity_m", stroke_capacity_m)
    lj = validate.positive("stress_joint_length_m", stress_joint_length_m)
    tj = validate.positive("stress_joint_base_wall_thickness_m", stress_joint_base_wall_thickness_m)
    if top_tension_n is not None:
        top_tension_n = validate.positive("top_tension_n", top_tension_n)
    if tension_factor is not None:
        tension_factor = validate.positive("tension_factor", tension_factor)
    validate.positive("n_joint_points", n_joint_points)  # refuses bool, timedelta64, NaN and text
    p_top = None
    if top_internal_pressure_pa is not None:
        p_top = validate.non_negative("top_internal_pressure_pa", top_internal_pressure_pa)
    if allowable_stress_pa is not None:
        allowable_stress_pa = validate.positive("allowable_stress_pa", allowable_stress_pa)
    if not isinstance(n_joint_points, (int, np.integer)) or n_joint_points < 2:
        raise ValueError(f"n_joint_points must be a whole number of at least 2, got {n_joint_points!r}")
    n_joint_points = int(n_joint_points)
    if inner_strings is None or isinstance(inner_strings, (str, bytes)):
        raise ValueError(f"inner_strings must be (OD, wall) pairs in m, got {inner_strings!r}")
    pairs = validate.finite_values("inner_strings", inner_strings)
    if pairs.shape != (0,) and (pairs.ndim != 2 or pairs.shape[1] != 2):
        raise ValueError(f"inner_strings must be (OD, wall) pairs in m, got shape {pairs.shape}")
    if (pairs <= 0).any():
        raise ValueError("inner_strings OD and wall must be finite and positive")
    inner_strings = [(float(od), float(wall)) for od, wall in pairs.reshape(-1, 2)]
    if 2.0 * wall_thickness_m >= outer_diameter_m:
        raise ValueError(f"wall_thickness_m {wall_thickness_m} m must be below half of OD {outer_diameter_m} m")
    if (top_tension_n is None) == (tension_factor is None):
        raise ValueError("give exactly one of top_tension_n or tension_factor")
    if lj >= L:
        raise ValueError(f"stress_joint_length_m {lj} m must be shorter than the riser {L} m")
    if tj < wall_thickness_m:
        raise ValueError(f"stress-joint base wall {tj} m is below the riser wall {wall_thickness_m} m")
    pressures = p_top is not None
    if pressures and inner_strings:
        raise ValueError("true wall tension with inner strings needs the tension sharing between strings, "
                         "which is not established; give no pressures or no inner strings")
    if allowable_stress_pa is not None and not pressures:
        raise ValueError("the von Mises utilisation needs top_internal_pressure_pa")
    scf = None
    if joint_end_stress_concentration_factors is not None:
        if allowable_stress_pa is None:
            raise ValueError("joint_end_stress_concentration_factors need allowable_stress_pa")
        # Each factor is checked on its own, as on main: a wrong-type factor raises TypeError.
        scf = tuple(validate.finite("joint_end_stress_concentration_factors", f)
                    for f in joint_end_stress_concentration_factors)
        if len(scf) != 2:
            raise ValueError("give two stress concentration factors: wellhead end and joint top")
        if not all(f >= 1.0 for f in scf):
            raise ValueError(f"stress concentration factors must be finite and at least 1, got {scf}")
    bore = outer_diameter_m - 2.0 * wall_thickness_m
    dens = dict(inner_strings=inner_strings, steel_density_kg_m3=steel_density_kg_m3,
                contents_density_kg_m3=contents_density_kg_m3,
                seawater_density_kg_m3=seawater_density_kg_m3)
    w_r = submerged_weight_n_per_m(outer_diameter_m=outer_diameter_m,
                                   wall_thickness_m=wall_thickness_m, **dens)
    if w_r <= 0:
        raise ValueError(f"submerged weight {w_r:.3f} N/m is not positive; tension factor undefined")

    def wall(z):
        return tj + (wall_thickness_m - tj) * np.minimum(z, lj) / lj

    def ws_scalar(z):
        t = float(wall(z))
        return submerged_weight_n_per_m(outer_diameter_m=bore + 2.0 * t, wall_thickness_m=t, **dens)

    # w_s is quadratic in z along the joint (areas in OD^2, OD linear), so
    # Simpson's rule on [0, z] integrates it exactly.
    w0, w_mid, w_top = ws_scalar(0.0), ws_scalar(0.5 * lj), ws_scalar(lj)
    c2 = 2.0 * (w0 - 2.0 * w_mid + w_top) / lj**2
    c1 = (w_top - w0) / lj - c2 * lj
    buoyancy = seawater_density_kg_m3 * STANDARD_GRAVITY * math.pi / 4

    def cumulative_weight(z):
        z = np.asarray(z, dtype=float)
        zj = np.minimum(z, lj)
        inside = w0 * zj + c1 * zj**2 / 2.0 + c2 * zj**3 / 3.0
        weight = inside + w_r * np.maximum(z - lj, 0.0)
        if depth >= L:
            return weight
        # Integral of diameter squared over the dry part of the linear taper.
        a, b = bore + 2 * wall(depth), bore + 2 * wall(zj)
        dry_joint = np.maximum(zj - depth, 0.0) * (a**2 + a * b + b**2) / 3
        dry_uniform = np.maximum(z - max(lj, depth), 0.0) * outer_diameter_m**2
        return weight + buoyancy * (dry_joint + dry_uniform)

    total = float(cumulative_weight(L))
    t_top = float(top_tension_n) if top_tension_n is not None else float(tension_factor) * total
    t_base = t_top - total
    if t_base <= 0:
        raise ValueError(f"base effective tension {t_base:.1f} N is not positive")

    def od_of(z):
        return bore + 2.0 * wall(z)

    def ei_of(z):
        return E * math.pi / 64.0 * (od_of(z) ** 4 - bore**4)

    def tension_of(z):
        return t_base + cumulative_weight(z)

    lam = math.sqrt(float(ei_of(lj)) / t_top)
    h_target = min(lam / 40.0, lj / 50.0)
    n = int(min(max(math.ceil(L / h_target), _MIN_INTERVALS), _MAX_INTERVALS // 2))
    _, _, m_coarse, _ = _solve(L, X, w, n, ei_of, tension_of)
    z, y, moment, angle_upper = _solve(L, X, w, 2 * n, ei_of, tension_of)
    base_moment = float((4.0 * moment[0] - m_coarse[0]) / 3.0)

    output_z = np.linspace(0.0, lj, n_joint_points)
    grid = np.append(z[z < lj], lj)
    joint_z = np.union1d(grid, output_z)
    internal = np.searchsorted(joint_z, grid)
    output = np.searchsorted(joint_z, output_z)

    def peak(values):
        return internal[np.argmax(values[internal])]

    def samples(values):
        result = values[output]
        result.flags.writeable = False
        return result

    joint_od = od_of(joint_z)
    joint_m = np.interp(joint_z, z, moment)
    joint_m[0] = base_moment
    joint_i = math.pi / 64.0 * (joint_od**4 - bore**4)
    joint_s = joint_m * (joint_od / 2.0) / joint_i
    k = peak(np.abs(joint_s))
    above = z > lj
    riser_s = moment[above] * (outer_diameter_m / 2.0) / (math.pi / 64.0 * (outer_diameter_m**4 - bore**4))
    kr = int(np.argmax(np.abs(riser_s)))
    axial = {}
    if pressures:
        g = STANDARD_GRAVITY
        a_i = math.pi / 4.0 * bore**2
        p_i = float(p_top) + contents_density_kg_m3 * g * (L - joint_z)
        p_e = seawater_density_kg_m3 * g * np.maximum(depth - joint_z, 0.0)
        t_tw = tension_of(joint_z) + p_i * a_i - p_e * math.pi / 4.0 * joint_od**2
        s_a = t_tw / (math.pi / 4.0 * (joint_od**2 - bore**2))
        s_c = s_a + np.abs(joint_s)  # tension-side fibre
        s_cc = s_a - np.abs(joint_s)  # compression-side fibre
        kc = peak(np.maximum(np.abs(s_c), np.abs(s_cc)))
        peak_signed = float(s_c[kc]) if abs(s_c[kc]) >= abs(s_cc[kc]) else float(s_cc[kc])
        ri, ro = bore / 2.0, joint_od / 2.0
        span = ro**2 - ri**2
        lame_a = (p_i * ri**2 - p_e * ro**2) / span
        lame_b = (p_i - p_e) * ri**2 * ro**2 / span
        hoop_in, hoop_out = lame_a + lame_b / ri**2, lame_a + lame_b / ro**2
        rad_in, rad_out = lame_a - lame_b / ri**2, lame_a - lame_b / ro**2
        m_over_i = np.abs(joint_m) / joint_i
        vm = np.zeros_like(joint_z)
        for r_wall, hoop, radial in ((ri, hoop_in, rad_in), (ro, hoop_out, rad_out)):
            for sign in (1.0, -1.0):
                ax = s_a + sign * m_over_i * r_wall
                vm = np.maximum(vm, np.sqrt(0.5 * ((ax - hoop) ** 2 + (hoop - radial) ** 2 + (radial - ax) ** 2)))
        kv = peak(vm)
        extra = {}
        if allowable_stress_pa is not None:
            demand = vm.copy()
            end_vm = None
            if scf is not None:
                end_vm = []
                for k_end, f in ((0, scf[0]), (len(joint_z) - 1, scf[1])):
                    best = 0.0
                    for r_wall, hoop, radial in ((ri, hoop_in, rad_in), (ro, hoop_out, rad_out)):
                        rw = r_wall if np.ndim(r_wall) == 0 else r_wall[k_end]
                        for sign in (1.0, -1.0):
                            ax = f * (s_a[k_end] + sign * m_over_i[k_end] * rw)
                            h_, r_ = hoop[k_end], radial[k_end]
                            best = max(best, math.sqrt(0.5 * ((ax - h_) ** 2 + (h_ - r_) ** 2 + (r_ - ax) ** 2)))
                    end_vm.append(best)
                    demand[k_end] = max(demand[k_end], best)
                end_vm = (end_vm[0], end_vm[1])
            util = demand / float(allowable_stress_pa)
            ku = peak(util)
            extra = dict(
                allowable_stress_pa=float(allowable_stress_pa),
                joint_end_stress_concentration_factors=scf,
                joint_end_von_mises_stress_pa=end_vm,
                joint_von_mises_utilisation=samples(util),
                peak_joint_von_mises_utilisation=float(util[ku]),
                peak_joint_von_mises_utilisation_location_m=float(joint_z[ku]),
                not_established=TAPERED_JOINT_UTILISATION_NOT_ESTABLISHED,
            )
        axial = dict(
            joint_true_wall_tension_n=samples(t_tw),
            joint_axial_stress_pa=samples(s_a),
            joint_combined_axial_stress_pa=samples(s_c),
            peak_joint_combined_axial_stress_pa=abs(peak_signed),
            peak_joint_combined_axial_stress_location_m=float(joint_z[kc]),
            joint_compression_side_axial_stress_pa=samples(s_cc),
            peak_joint_combined_axial_stress_signed_pa=peak_signed,
            joint_hoop_stress_inner_pa=samples(hoop_in),
            joint_hoop_stress_outer_pa=samples(hoop_out),
            joint_radial_stress_inner_pa=samples(rad_in),
            joint_radial_stress_outer_pa=samples(rad_out),
            joint_von_mises_stress_pa=samples(vm),
            peak_joint_von_mises_stress_pa=float(vm[kv]),
            peak_joint_von_mises_stress_location_m=float(joint_z[kv]),
            not_established=TAPERED_JOINT_PRESSURE_NOT_ESTABLISHED,
        )
        axial.update(extra)
        axial["not_established"] += (
            f"The water surface is {depth:g} m above the wellhead. "
            "External gauge pressure is zero at and above the water surface.",
        )
    for arr in (z, y, moment, output_z):
        arr.flags.writeable = False
    return TTRTaperedJointResult(
        submerged_weight_n_per_m=w_r,
        total_submerged_weight_n=total,
        top_tension_n=t_top,
        base_tension_n=t_base,
        tension_factor=t_top / total,
        minimum_tension_factor=float(minimum_tension_factor),
        stress_joint_length_m=lj,
        stress_joint_base_wall_thickness_m=tj,
        z_m=z,
        deflection_m=y,
        bending_moment_nm=moment,
        effective_tension_n=tension_of(z),
        base_moment_nm=base_moment,
        angle_upper_rad=float(angle_upper),
        joint_z_m=output_z,
        joint_outer_diameter_m=samples(joint_od),
        joint_bending_moment_nm=samples(joint_m),
        joint_bending_stress_pa=samples(joint_s),
        peak_joint_bending_stress_pa=float(abs(joint_s[k])),
        peak_joint_bending_stress_location_m=float(joint_z[k]),
        peak_riser_bending_stress_pa=float(abs(riser_s[kr])),
        peak_riser_bending_stress_location_m=float(z[above][kr]),
        geometric_stroke_m=X * X / (math.hypot(L, X) + L),
        stroke_capacity_m=float(stroke_capacity_m),
        **axial,
    )
