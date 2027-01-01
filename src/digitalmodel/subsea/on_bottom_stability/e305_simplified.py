# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""SI simplified stability primitives with explicit parity conventions.

The weight-demand equation follows the supplied calculation basis. Geometry
and Morison algebra follow the existing on-bottom stability implementation.
No licensed tables or coefficient defaults are distributed. Edition-specific
E305 equivalence and the OS-F101 comparator are not established; see the
workflow README. A demand ratio alone is not overall qualification.
The gamma_st input is recorded only and does not enter the demand.
The added_mass_kg_m input is extra structural mass multiplied by g and added
to the weight; it is not hydrodynamic added mass.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, fields, replace
from collections.abc import Callable, Sequence

import numpy as np

from digitalmodel.citations.schema import Citation
from digitalmodel.common.limits import within_limit


_REAL_TYPES = (int, float, np.integer, np.floating)


def _real(name: str, value: float) -> float:
    """Return ``value`` as a finite Python float.

    Accepted: int, float and NumPy integer or floating scalars (issue 6030).
    Refused: bool, numpy.bool_, NumPy time types (``timedelta64`` is a NumPy
    integer subclass), Fraction, Decimal, strings, arrays and None. Callers
    use only the returned float, so no NumPy precision or integer wrap
    reaches the arithmetic (#6098 after-merge read, point 1).
    """
    if (isinstance(value, (bool, np.timedelta64))
            or not isinstance(value, _REAL_TYPES)):
        raise ValueError(f"{name} must be a finite number")
    try:
        converted = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be a finite number") from None
    if not math.isfinite(converted):
        raise ValueError(f"{name} must be a finite number")
    return converted


def _finite(name: str, value: float, *, positive: bool = False) -> float:
    """Return ``value`` as a float after checking its bounds.

    The sign is checked on the original value, because narrowing can round a
    tiny negative to -0.0; a positive value that narrows to zero is refused
    (#6098 after-merge read, point 2).
    """
    converted = _real(name, value)
    if value < 0 or (positive and (value == 0 or converted == 0)):
        raise ValueError(f"{name} must be finite and {'positive' if positive else 'nonnegative'}")
    return converted


@dataclass(frozen=True)
class Pipe:
    """Length-weighted layers; inside corrosion and mass-fraction absorption."""

    steel_od_m: float
    wall_m: float
    corrosion_allowance_m: float
    steel_density_kg_m3: float
    corrosion_coating_m: float
    corrosion_coating_density_kg_m3: float
    concrete_m: float
    concrete_density_kg_m3: float
    absorption_mass_fraction: float
    marine_growth_m: float
    marine_growth_density_kg_m3: float
    field_joint_fraction: float
    field_joint_m: float
    field_joint_density_kg_m3: float
    contents_density_kg_m3: float
    added_mass_kg_m: float
    water_density_kg_m3: float

    def __post_init__(self) -> None:
        """Validate finite inputs and the declared physical domain."""
        joint_fraction = self.field_joint_fraction
        positive = ('steel_od_m', 'wall_m', 'steel_density_kg_m3', 'water_density_kg_m3')
        for item in fields(self):
            object.__setattr__(self, item.name, _finite(
                item.name, getattr(self, item.name), positive=item.name in positive))
        # Rounding to nearest is monotone, so the >= checks below hold on the
        # floats; a strict > check needs the original value as well.
        absorbed_kg_m3 = self.absorption_mass_fraction * self.concrete_density_kg_m3
        if self.concrete_m > 0 and absorbed_kg_m3 > self.water_density_kg_m3:
            raise ValueError("absorption_mass_fraction exceeds the concrete volume available for water")
        if joint_fraction > 1:
            raise ValueError('field_joint_fraction must be at most one')
        if self.wall_m * 2 >= self.steel_od_m:
            raise ValueError('wall must leave a positive bore')
        if self.corrosion_allowance_m >= self.wall_m:
            raise ValueError('corrosion allowance must be less than wall')
        # A zero density under a positive thickness counts the layer as
        # buoyancy with no mass; refuse it as F109 does (issue 6336).
        layers = (('corrosion_coating_m', 'corrosion_coating_density_kg_m3', True),
                  ('concrete_m', 'concrete_density_kg_m3', True),
                  ('field_joint_m', 'field_joint_density_kg_m3', self.field_joint_fraction > 0),
                  ('marine_growth_m', 'marine_growth_density_kg_m3', True))
        for thickness, density, present in layers:
            if present and getattr(self, thickness) > 0 and getattr(self, density) == 0:
                raise ValueError(f'{density} must be positive when {thickness} is positive')


@dataclass(frozen=True)
class WeightResult:
    """Mass and submerged weight per metre with local-diameter buoyancy."""

    component_mass_kg_m: tuple[tuple[str, float], ...]
    mass_kg_m: float
    weight_n_m: float
    buoyancy_n_m: float
    submerged_weight_n_m: float
    hydrodynamic_diameter_m: float
    g_m_s2: float


def _annulus(outer: float, inner: float) -> float:
    try:
        return math.pi * (outer**2 - inner**2) / 4
    except OverflowError:
        # Finite inputs can still overflow a square (issue 6335).
        raise ValueError('pipe diameter overflows the layer area') from None


def weight_build_up(pipe: Pipe, *, g: float) -> WeightResult:
    """Compute layer masses, contents, added mass and displaced-water weight."""
    g = _finite('g', g, positive=True)
    bore = pipe.steel_od_m - 2 * (pipe.wall_m - pipe.corrosion_allowance_m)
    corrosion_od = pipe.steel_od_m + 2 * pipe.corrosion_coating_m
    concrete_od = corrosion_od + 2 * pipe.concrete_m
    joint_od = corrosion_od + 2 * pipe.field_joint_m
    grown_od = concrete_od + 2 * pipe.marine_growth_m
    grown_joint_od = joint_od + 2 * pipe.marine_growth_m
    joint = pipe.field_joint_fraction
    body = 1 - joint
    masses = (
        ('steel', _annulus(pipe.steel_od_m, bore) * pipe.steel_density_kg_m3),
        ('corrosion_coating', _annulus(corrosion_od, pipe.steel_od_m) * pipe.corrosion_coating_density_kg_m3),
        ('concrete', body * _annulus(concrete_od, corrosion_od) * pipe.concrete_density_kg_m3 * (1 + pipe.absorption_mass_fraction)),
        ('field_joint', joint * _annulus(joint_od, corrosion_od) * pipe.field_joint_density_kg_m3),
        ('marine_growth', (body * _annulus(grown_od, concrete_od) + joint * _annulus(grown_joint_od, joint_od)) * pipe.marine_growth_density_kg_m3),
        ('contents', _annulus(bore, 0) * pipe.contents_density_kg_m3),
        ('added', pipe.added_mass_kg_m),
    )
    mass = sum(value for _, value in masses)
    buoyancy = (body * _annulus(grown_od, 0) + joint * _annulus(grown_joint_od, 0)) * pipe.water_density_kg_m3 * g
    diameter = max(grown_od if body > 0 else 0, grown_joint_od if joint > 0 else 0)
    for name, value in (('mass_kg_m', mass), ('buoyancy_n_m', buoyancy),
                        ('submerged_weight_n_m', mass * g - buoyancy)):
        if not math.isfinite(value):
            raise ValueError(f'{name} overflows for the supplied pipe')
    return WeightResult(masses, mass, mass * g, buoyancy, mass * g - buoyancy, diameter, g)


@dataclass(frozen=True)
class Case:
    """Explicit regular-wave parity inputs, with no empirical defaults."""

    role: str
    wave_velocity_m_s: float
    current_m_s: float
    period_s: float
    R: float
    Fw: float
    cd: float
    cm: float
    cl: float
    mu: float
    target_safety_factor: float
    gamma_st: float
    reduction_application: str
    duplicate_current: bool = False
    phase_rad: float | None = None
    phase_count: int = 720  # Numerical angular resolution, not a standard value.

    def __post_init__(self) -> None:
        """Validate finite inputs and the declared physical domain."""
        for name in ('wave_velocity_m_s', 'current_m_s', 'cd', 'cm', 'cl'):
            object.__setattr__(self, name, _finite(name, getattr(self, name)))
        for name in ('period_s', 'R', 'Fw', 'mu', 'target_safety_factor', 'gamma_st'):
            object.__setattr__(self, name, _finite(name, getattr(self, name), positive=True))
        if self.role not in ('extreme_wave', 'extreme_current'):
            raise ValueError('case role must be extreme_wave or extreme_current')
        if self.reduction_application not in ('wave_velocity', 'wave_and_current'):
            raise ValueError('an explicit reduction_application is required')
        if not isinstance(self.duplicate_current, bool):
            raise ValueError('duplicate_current must be boolean')
        if type(self.phase_count) is not int or self.phase_count < 4:
            raise ValueError('phase_count must be an integer of at least four')
        if self.phase_rad is not None and (
            isinstance(self.phase_rad, bool)
            or not isinstance(self.phase_rad, (int, float))
            or not math.isfinite(self.phase_rad)
        ):
            raise ValueError('phase_rad must be finite or None')
        if self.phase_rad is not None:
            object.__setattr__(self, 'phase_rad', float(self.phase_rad))


@dataclass(frozen=True)
class CaseResult:
    """Governing simultaneous demand; qualification remains incomplete."""

    role: str
    required_weight_n_m: float
    unfactored_weight_n_m: float
    available_weight_n_m: float
    utilization: float | None
    safety_factor: float | None
    demand_pass: bool
    phase_rad: float
    drag_n_m: float
    inertia_n_m: float
    lift_n_m: float
    K: float
    M: float | None
    R: float
    Fw: float
    period_s: float
    reduction_application: str
    duplicate_current: bool
    factor_source: str
    gamma_st_requested: float
    citations: tuple[Citation, ...] = ()
    os_f101_status: str = 'not_established'
    qualified: bool = False


def dimensionless_ratios(wave_velocity_m_s: float, period_s: float,
                         current_m_s: float, diameter_m: float) -> tuple[float, float | None]:
    """K=Uw*T/D and M=Uc/Uw, as documented by the legacy repository tests."""
    wave_velocity_m_s = _finite('wave_velocity_m_s', wave_velocity_m_s)
    current_m_s = _finite('current_m_s', current_m_s)
    period_s = _finite('period_s', period_s, positive=True)
    diameter_m = _finite('diameter_m', diameter_m, positive=True)
    return (wave_velocity_m_s * period_s / diameter_m,
            current_m_s / wave_velocity_m_s if wave_velocity_m_s > 0 else None)


def _phase_demand(case: Case, phase: float, diameter: float, rho: float) -> tuple:
    wave = case.wave_velocity_m_s * case.R
    current = case.current_m_s * (2 if case.duplicate_current else 1)
    if case.reduction_application == 'wave_and_current':
        current *= case.R
    velocity = current + wave * math.cos(phase)
    acceleration = -wave * (2 * math.pi / case.period_s) * math.sin(phase)
    drag = 0.5 * rho * case.cd * diameter * velocity * abs(velocity)
    inertia = rho * case.cm * math.pi / 4 * diameter**2 * acceleration
    lift = 0.5 * rho * case.cl * diameter * velocity**2
    demand = (abs(drag + inertia) + case.mu * lift) / case.mu * case.Fw
    return demand, phase, drag, inertia, lift


def _branch_terms(case: Case, diameter: float, rho: float) -> tuple:
    """Kinematic amplitudes and coefficients shared by the phase-search bounds."""
    wave = case.wave_velocity_m_s * case.R
    current = case.current_m_s * (2 if case.duplicate_current else 1)
    if case.reduction_application == 'wave_and_current':
        current *= case.R
    omega = 2 * math.pi / case.period_s
    kd = 0.5 * rho * case.cd * diameter
    km = rho * case.cm * math.pi / 4 * diameter**2
    kl = 0.5 * rho * case.cl * diameter
    return wave, current, omega, kd, km, kl


def _branch_values(terms: tuple, mu: float, phase: float) -> tuple:
    """Values and phase derivatives of h(+/-) = +/-(drag + inertia) + mu lift.

    Demand is max(h+, h-) / mu x Fw. Each branch is continuously
    differentiable, because v|v| is, so the kink of |drag + inertia| never lies
    inside a branch.
    """
    wave, current, omega, kd, km, kl = terms
    v = current + wave * math.cos(phase)
    dv = -wave * math.sin(phase)
    horizontal = kd * v * abs(v) - km * wave * omega * math.sin(phase)
    d_horizontal = 2 * kd * abs(v) * dv - km * wave * omega * math.cos(phase)
    lift, d_lift = kl * v * v, 2 * kl * v * dv
    return ((horizontal + mu * lift, d_horizontal + mu * d_lift),
            (-horizontal + mu * lift, -d_horizontal + mu * d_lift))


def _branch_curvature_bound(terms: tuple, mu: float) -> float:
    """Upper bound on |h''| for both branches (a Lipschitz constant of h').

    With w the reduced wave and c the current, |v| <= |c| + |w|, |v'| <= |w|
    and |v''| <= |w|; (v|v|)'' = 2 sign(v) v'^2 + 2|v| v'' and (v^2)'' =
    2 v'^2 + 2 v v'' are bounded by 2(w^2 + |w| Vmax); |a''| <= |w| omega.
    """
    wave, current, omega, kd, km, kl = terms
    w = abs(wave)
    quad = 2 * (w * w + w * (abs(current) + w))
    return abs(kd) * quad + abs(km) * w * omega + mu * abs(kl) * quad


def _branch_upper_bound(fa: float, da: float, fb: float, db: float,
                        width: float, curvature: float) -> float:
    """Bound a C1 branch on [a, b] from end values, slopes and |h''| <= M.

    h(a + s) <= fa + da s + M s^2/2 and h(b - s) <= fb - db s + M s^2/2; each
    convex majorant peaks at an end of the interval, and both majorants hold.
    """
    from_a = max(fa, fa + da * width + curvature * width**2 / 2)
    from_b = max(fb, fb - db * width + curvature * width**2 / 2)
    return min(from_a, from_b)


def _max_phase_demand(case: Case, diameter: float, rho: float, rel_tol: float = 1e-9) -> tuple:
    """Maximise demand over phase; between samples the maximum is bounded.

    The phase_count samples seed a branch-and-bound on the two smooth branches
    of demand. Each interval is bounded from its end values, slopes and a
    closed-form curvature bound, so the bound tightens as width squared even
    at a flat maximum, and intervals are split until none can beat the best
    value by more than rel_tol x best (#4277 item 45). A sampled maximum alone
    can miss the peak.
    """
    n = case.phase_count
    width = 2 * math.pi / n
    scale = case.Fw / case.mu
    terms = _branch_terms(case, diameter, rho)
    curvature = _branch_curvature_bound(terms, case.mu)
    phases = [width * i for i in range(n)]
    rows = [_phase_demand(case, p, diameter, rho) for p in phases]
    branches = [_branch_values(terms, case.mu, p) for p in phases]
    best = max(rows, key=lambda row: row[0])
    stack = [(phases[i], width, branches[i], branches[(i + 1) % n], 0) for i in range(n)]
    while stack:
        start, w, end_a, end_b, depth = stack.pop()
        bound = scale * max(
            _branch_upper_bound(end_a[k][0], end_a[k][1], end_b[k][0], end_b[k][1], w, curvature)
            for k in (0, 1)
        )
        limit = best[0] + rel_tol * abs(best[0])
        if bound <= limit:
            continue
        mid = start + w / 2
        row = _phase_demand(case, mid, diameter, rho)
        if row[0] > best[0]:
            best = row
        if depth >= 60:
            # Floating-point floor: report the bound, never a lower value.
            if bound > best[0]:
                best = (bound,) + tuple(best[1:])
            continue
        middle = _branch_values(terms, case.mu, mid)
        stack.append((start, w / 2, end_a, middle, depth + 1))
        stack.append((mid, w / 2, middle, end_b, depth + 1))
    return best


def evaluate_case(case: Case, *, diameter_m: float, rho_water_kg_m3: float,
                  available_weight_n_m: float, citations: tuple[Citation, ...] = (),
                  factor_source: str = 'typed_parity') -> CaseResult:
    """Maximize simultaneous demand (bounded between samples), then apply the factor.

    FD+FI is signed before taking its absolute lateral magnitude. Lift belongs
    to the same phase. No independent component maxima are combined. The
    requested gamma_st is recorded only and does not enter the demand.
    """
    diameter_m = _finite('diameter_m', diameter_m, positive=True)
    rho_water_kg_m3 = _finite('rho_water_kg_m3', rho_water_kg_m3, positive=True)
    available_weight_n_m = _real('available_weight_n_m', available_weight_n_m)
    if case.phase_rad is not None:
        row = _phase_demand(case, case.phase_rad, diameter_m, rho_water_kg_m3)
    else:
        row = _max_phase_demand(case, diameter_m, rho_water_kg_m3)
    demand, phase, drag, inertia, lift = row
    required = demand * case.target_safety_factor
    K, M = dimensionless_ratios(case.wave_velocity_m_s, case.period_s,
                                case.current_m_s, diameter_m)
    return CaseResult(
        role=case.role, required_weight_n_m=required, unfactored_weight_n_m=demand,
        available_weight_n_m=available_weight_n_m,
        utilization=required / available_weight_n_m if available_weight_n_m > 0 else None,
        safety_factor=available_weight_n_m / demand if demand > 0 else None,
        demand_pass=available_weight_n_m > 0 and within_limit(
            required, available_weight_n_m),
        phase_rad=phase, drag_n_m=drag, inertia_n_m=inertia, lift_n_m=lift,
        K=K, M=M, R=case.R, Fw=case.Fw, period_s=case.period_s,
        reduction_application=case.reduction_application,
        duplicate_current=case.duplicate_current, factor_source=factor_source,
        gamma_st_requested=case.gamma_st, citations=citations,
    )


def diameter_averaged_current(reference_current_m_s: float, *, reference_height_m: float,
                              diameter_m: float, roughness_m: float) -> float:
    """Integrate the repository's shifted log profile from bed to pipe top.

    U(z)/Uref=ln(1+z/z0)/ln(1+href/z0). This is an explicit profile
    convention; equivalence with E305 Appendix A remains unverified.
    """
    reference_current_m_s = _finite('reference_current_m_s', reference_current_m_s)
    reference_height_m = _finite('reference_height_m', reference_height_m, positive=True)
    diameter_m = _finite('diameter_m', diameter_m, positive=True)
    roughness_m = _finite('roughness_m', roughness_m, positive=True)
    ratio = diameter_m / roughness_m
    integral = (diameter_m + roughness_m) * math.log1p(ratio) - diameter_m
    return reference_current_m_s * integral / diameter_m / math.log1p(reference_height_m / roughness_m)


def wave_from_sea_state(*, Hs_m: float, Tp_s: float, depth_m: float,
                        elevation_m: float, g: float) -> tuple[float, float]:
    """Use the existing spectral helper only with its supported gravity."""
    from digitalmodel.subsea.pipeline.free_span import wave_velocity

    Hs_m = _finite('Hs_m', Hs_m)
    Tp_s = _finite('Tp_s', Tp_s, positive=True)
    depth_m = _finite('depth_m', depth_m, positive=True)
    elevation_m = _finite('elevation_m', elevation_m)
    g = _finite('g', g, positive=True)
    if elevation_m >= depth_m:
        raise ValueError('pipe elevation must be below water depth')
    if g != wave_velocity._G:
        raise ValueError('spectral helper has fixed gravity; use typed kinematics for another gravity')
    if Hs_m == 0:
        return 0.0, Tp_s
    result = wave_velocity.compute_wave_velocity(Hs_m, Tp_s, depth_m, elevation_m)
    return result.Uw_ms, result.Tu_s


@dataclass(frozen=True)
class InverseResult:
    """Bracket-limited solution; no global minimum or OS-F101 qualification."""

    thickness_m: float | None
    status: str
    converged: bool
    residual_n_m: float | None
    bracket_m: tuple[float, float]
    iterations: int
    qualified: bool = False


def _forward_margin(pipe: Pipe, builder: Callable, *, g: float, thickness: float) -> tuple[float, bool]:
    updated = replace(pipe, concrete_m=thickness)
    weight = weight_build_up(updated, g=g)
    cases = tuple(builder(updated, weight))
    if len(cases) != 2 or {case.role for case in cases} != {'extreme_wave', 'extreme_current'}:
        raise ValueError('both distinct load-case roles are required')
    results = [evaluate_case(case, diameter_m=weight.hydrodynamic_diameter_m,
                             rho_water_kg_m3=updated.water_density_kg_m3,
                             available_weight_n_m=weight.submerged_weight_n_m)
               for case in cases]
    margin = weight.submerged_weight_n_m - max(result.required_weight_n_m for result in results)
    if not math.isfinite(margin):
        raise ValueError('forward margin must be finite')
    # Plain comparison: the thickness search must not move with a rounding allowance.
    return margin, all(0 < result.available_weight_n_m >= result.required_weight_n_m
                       for result in results)


def inverse_concrete_thickness(pipe: Pipe,
                               case_builder: Callable[[Pipe, WeightResult], Sequence[Case]], *,
                               g: float, lower_m: float, upper_m: float,
                               tolerance_m: float = 1e-6, max_iterations: int = 100) -> InverseResult:
    """Bisect a caller bracket, rebuilding both cases at each trial diameter.

    The endpoint passing both forward cases is retained. Convergence bounds thickness
    error within the supplied bracket; it does not establish a smallest root
    when the diameter-dependent response is nonmonotone.
    """
    g = _finite('g', g, positive=True)
    tolerance_m = _finite('tolerance_m', tolerance_m, positive=True)
    lower_m = _finite('lower_m', lower_m)
    upper_m = _finite('upper_m', upper_m, positive=True)
    if upper_m <= lower_m or type(max_iterations) is not int or max_iterations < 1:
        raise ValueError('an increasing bracket and positive iteration count are required')
    low, low_pass = _forward_margin(pipe, case_builder, g=g, thickness=lower_m)
    high, high_pass = _forward_margin(pipe, case_builder, g=g, thickness=upper_m)
    bracket = (lower_m, upper_m)
    if low_pass:
        status = 'lower_endpoint' if low == 0 else 'lower_feasible'
        return InverseResult(lower_m, status, True, low, bracket, 0)
    if not high_pass:
        return InverseResult(None, 'unbracketed', False, high, bracket, 0)
    if high == 0:
        return InverseResult(upper_m, 'upper_endpoint', True, high, bracket, 0)
    for iteration in range(1, max_iterations + 1):
        midpoint = (lower_m + upper_m) / 2
        margin, midpoint_pass = _forward_margin(pipe, case_builder, g=g, thickness=midpoint)
        if midpoint_pass:
            upper_m, high = midpoint, margin
        else:
            lower_m = midpoint
        if upper_m - lower_m <= tolerance_m:
            return InverseResult(upper_m, 'converged', True, high,
                                 (lower_m, upper_m), iteration)
    return InverseResult(None, 'not_converged', False, high,
                         (lower_m, upper_m), max_iterations)
