"""
Lateral buckling of a pipeline with residual-curvature (RC) sections (SI).

Issue #5841.  An open benchmark of how the residual-curvature length ``L``
changes a strain-based screening index.  Reel-laid lines can be given short
sections of plastic residual curvature (the residual curvature method, RCM).
On the seabed each RC section rolls so that its curvature lies in the
horizontal plane, and it acts as a planned trigger for a lateral buckle.

Model (derived here, no licensed text used)
-------------------------------------------
* A planar pipe beam along a straight route of length ``route_length_m``
  (``x`` along the route, ``y`` lateral).  Two-node corotational
  Euler-Bernoulli elements carry large rotations and large lateral
  displacements; strains stay small.
* Each RC section of length ``L`` has a stress-free curvature
  ``kappa_0 = 1 / R_rc``; elsewhere ``kappa_0 = 0``.  Bending strain is taken
  from the mechanical curvature ``kappa - kappa_0``, so an RC section that
  bends further in its own direction is first unloaded.
* Seabed friction is a pair of elastic-perfectly-plastic springs at every
  node: axial (``mu_a W``, mobilised over ``axial_mobilisation_m``) and lateral
  (``mu_l W``, mobilised over ``lateral_mobilisation_m``).  Slip is
  path-dependent and tracked by return mapping.
* Pressure and temperature enter through the effective axial force: each
  element carries the stress-free axial strain
  ``alpha dT + dp_i A_i (1 - 2 nu) / (E A_s)``, so a restrained element has
  ``S_eff = H - dp_i A_i (1 - 2 nu) - E A_s alpha dT`` (tension positive; this
  is the classical fully restrained effective force).  The residual lay
  tension ``H`` is applied first.
* Load states: (1) lay (``H`` and the RC curvature applied with friction
  active), (2) pressure ramp to operation, (3) temperature ramp to operation,
  (4) hold.  The lateral snap of a buckle is a limit point in temperature, so
  each step carries implicit viscous stabilisation on the lateral and axial
  displacements; the hold steps remove it, so the reported state is in static
  equilibrium to the tolerance.
* Moment-curvature is linear elastic (``"elastic"``) or the
  Ramberg-Osgood ring section (``"ramberg_osgood"``), integrated through the
  wall and treated as nonlinear elastic (monotonic loading, no unloading
  hysteresis and no axial-force interaction).

Screening criterion (switchable input)
--------------------------------------
``StrainLimit`` (the default) divides the compressive strain by an
allowable strain; its default is f_y / E, an elastic screening threshold (with
the Ramberg-Osgood law the total strain at f_y is f_y / E + ro_offset, e.g.
0.002174 + 0.005 = 0.007174 for the default pipe).

``DnvDisplacementControlled`` is the DNV-ST-F101 (2017 edition basis)
local buckling check for displacement-controlled conditions with internal
overpressure, ``p_min >= p_e``, as published by Orcina for its ST-F101 code
check:

    eps_c   = alpha_epsc alpha_p alpha_mat eps_tilde
    eps_tilde = (t/D - 0.01) (0.85 / alpha_h)^1.5 alpha_gw
    alpha_p = 1 + 20/3 ((p_min - p_e) / p_b)^2
    p_b     = 2/sqrt(3) * 2 t / (D - t) * f_cb,  f_cb = min(f_y, f_u / 1.15)
    index   = gamma_eps gamma_F gamma_c eps / eps_c

It reproduces DNV's Sesam worked example (D 600 mm, t 28 mm, f_y 384 MPa,
alpha_h 0.93, alpha_gw 0.87, 11.91 MPa net: eps_c = 4.186 %; the class
defaults alpha_h 0.92 and alpha_gw 1.0 give 4.890 % for the same pipe).  The minimum sustained internal pressure is
an input of the criterion; the solver screens each state with
min(p_min, actual internal pressure of that state), so lay and pressure-ramp
states do not borrow the operating pressure.  The solver's
``internal_pressure_pa`` is the pressure change from as-laid; the actual
as-laid internal and external pressures are separate inputs.  External
overpressure (the combined branch with collapse) is not implemented: the
final state raises and an intermediate state's index is NaN.  The check is
applied only for 15 <= D/t <= 45 (Selker et al. 2022; Karamanos, sec.
8.3.5.1); other pipes raise.

Strain recovery: the compressive strain is ``|kappa - kappa_0| r_o - N / EA``
with the true wall force ``N = S_eff + p_i A_i - p_e A_o`` (Orcina, strain
reporting), using the actual pressures of the state.  The standard itself was not opened; factor defaults must be checked
against the edition the user applies.  ``"c107"`` is the criterion named in
the issue's source; no published definition was found, so it is a
placeholder that raises :class:`NotImplementedError`.

Limits: planar (no vertical lift-off or seabed profile), friction without a
breakout peak, uniform weight, no walking cycles, no residual stresses of
reeling other than the stress-free curvature.  This is a screening model,
not a design qualification.
"""
from __future__ import annotations

import math
import numbers
from dataclasses import dataclass, field, replace
from typing import Literal, Sequence

import numpy as np
from scipy.linalg import cholesky_banded
import scipy.sparse as sp
import scipy.sparse.linalg as spla

from digitalmodel.common import validate

__all__ = [
    "RCPipe",
    "Seabed",
    "RCLayout",
    "OperatingLoads",
    "SolverSettings",
    "DnvDisplacementControlled",
    "StrainLimit",
    "RCBuckleResult",
    "fully_restrained_force",
    "screening_criterion",
    "solve_rc_buckling",
    "crossover_length",
    "location_switch_length",
    "location_switch_bracket",
    "rc_length_table",
    "table_markdown",
    "TABLE_CASES",
    "TABLE_RC_LENGTHS_M",
    "straight_pipe_axial_force",
]


# ---------------------------------------------------------------------------
# Inputs
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class RCPipe:
    """Steel pipe section and material.

    od_m                    outside diameter D [m]
    wt_m                    wall thickness t [m]
    e_modulus_pa            Young's modulus E [Pa]
    poisson                 Poisson's ratio nu [-]
    expansion_per_K         thermal expansion coefficient alpha [1/K]
    smys_pa                 yield stress f_y used by the criterion and the
                            Ramberg-Osgood curve [Pa]
    submerged_weight_N_m    operating submerged weight W [N/m]
    ro_exponent             Ramberg-Osgood hardening exponent n [-]
    ro_offset               Ramberg-Osgood plastic strain at f_y [-]

    Defaults: a 12.75 in x 14.3 mm X65 line on a typical submerged weight;
    generic public values, not project data.
    """

    od_m: float = 0.3239
    wt_m: float = 0.0143
    e_modulus_pa: float = 207e9
    poisson: float = 0.3
    expansion_per_K: float = 1.17e-5
    smys_pa: float = 450e6
    submerged_weight_N_m: float = 800.0
    ro_exponent: float = 15.0
    ro_offset: float = 0.005

    def __post_init__(self) -> None:
        for name in ("od_m", "wt_m", "e_modulus_pa", "expansion_per_K",
                     "smys_pa", "submerged_weight_N_m", "ro_exponent"):
            _check_positive(name, getattr(self, name))
        if not 2.0 * self.wt_m < self.od_m:
            raise ValueError("wt_m must be less than od_m / 2")
        if not 0.0 <= self.poisson < 0.5:
            raise ValueError("poisson must be in [0, 0.5)")
        _check_non_negative("ro_offset", self.ro_offset)

    @property
    def id_m(self) -> float:
        """Inside diameter [m]."""
        return self.od_m - 2.0 * self.wt_m

    @property
    def area_m2(self) -> float:
        """Steel area A_s [m^2]."""
        return math.pi / 4.0 * (self.od_m**2 - self.id_m**2)

    @property
    def internal_area_m2(self) -> float:
        """Bore area A_i [m^2]."""
        return math.pi / 4.0 * self.id_m**2

    @property
    def inertia_m4(self) -> float:
        """Second moment of area I [m^4]."""
        return math.pi / 64.0 * (self.od_m**4 - self.id_m**4)

    @property
    def ea_N(self) -> float:
        return self.e_modulus_pa * self.area_m2

    @property
    def ei_Nm2(self) -> float:
        return self.e_modulus_pa * self.inertia_m4


@dataclass(frozen=True)
class Seabed:
    """Pipe-soil friction, elastic-perfectly-plastic.

    lateral_friction        lateral coefficient mu_l [-]
    axial_friction          axial coefficient mu_a [-]
    lateral_mobilisation_m  lateral displacement to full friction [m]
    axial_mobilisation_m    axial displacement to full friction [m]
    """

    lateral_friction: float = 0.6
    axial_friction: float = 0.4
    lateral_mobilisation_m: float = 0.05
    axial_mobilisation_m: float = 0.005

    def __post_init__(self) -> None:
        for name in ("lateral_friction", "axial_friction",
                     "lateral_mobilisation_m", "axial_mobilisation_m"):
            _check_positive(name, getattr(self, name))


@dataclass(frozen=True)
class RCLayout:
    """Route and residual-curvature sections.

    route_length_m      length of the straight route [m]
    rc_length_m         length L of each RC section [m]; 0 gives a straight pipe
    rc_spacing_m        centre-to-centre spacing of RC sections [m]
    rc_radius_m         stress-free radius of the residual curvature R_rc [m].
                        Keep R_rc above the elastic straightening radius
                        E D / (2 f_y) (75 m for the default pipe): the lay
                        step holds the RC section near straight, and the
                        nonlinear-elastic section law has no reverse
                        plasticity, so a smaller radius gives spurious
                        strain spikes.
    rc_count            number of RC sections, centred on the route; ``None``
                        fits as many as the spacing allows with half a
                        spacing to each end
    alternate           alternate the curvature direction between sections
    end_condition       "fixed": both ends held (a segment of a long line);
                        "free": ends free axially, held laterally
    """

    route_length_m: float = 1000.0
    rc_length_m: float = 40.0
    rc_spacing_m: float = 1000.0
    rc_radius_m: float = 150.0
    rc_count: int | None = None
    alternate: bool = False
    end_condition: Literal["fixed", "free"] = "fixed"

    def __post_init__(self) -> None:
        _check_positive("route_length_m", self.route_length_m)
        _check_non_negative("rc_length_m", self.rc_length_m)
        if self.rc_count is not None:
            _check_count("rc_count", self.rc_count, 0)
        _check_positive("rc_spacing_m", self.rc_spacing_m)
        _check_positive("rc_radius_m", self.rc_radius_m)
        if self.rc_length_m >= self.rc_spacing_m:
            raise ValueError("rc_length_m must be less than rc_spacing_m")
        if self.end_condition not in ("fixed", "free"):
            raise ValueError("end_condition must be 'fixed' or 'free'")

    def rc_centres_m(self) -> list[float]:
        """Centres of the RC sections along the route [m]."""
        n = self.rc_count
        if n is None:
            n = max(1, int(math.floor(self.route_length_m / self.rc_spacing_m + 1e-9)))
        span = (n - 1) * self.rc_spacing_m
        if span + self.rc_length_m > self.route_length_m:
            raise ValueError("RC sections do not fit on the route")
        start = 0.5 * (self.route_length_m - span)
        return [start + i * self.rc_spacing_m for i in range(n)]


@dataclass(frozen=True)
class OperatingLoads:
    """Operating state reached by the load ramps.

    temperature_rise_K      operating minus as-laid temperature dT [K]
    internal_pressure_pa    operating minus as-laid internal pressure dp_i [Pa]
                            (a pressure change; it drives the effective force)
    lay_tension_N           residual lay tension H [N], tension positive
                            (effective tension at lay)
    as_laid_internal_pressure_pa
                            actual internal pressure at lay p_i0 [Pa]; the
                            actual internal pressure of a state is
                            p_i0 + (pressure fraction) dp_i
    external_pressure_pa    actual external pressure p_e [Pa], constant
                            through all states

    The two actual pressures do not change the effective force (a constant
    p_e cancels from its change) but act on the wall: the true wall force is
    S_eff + p_i A_i - p_e A_o, which sets the axial strain.
    """

    temperature_rise_K: float = 120.0
    internal_pressure_pa: float = 15e6
    lay_tension_N: float = 50e3
    as_laid_internal_pressure_pa: float = 0.0
    external_pressure_pa: float = 0.0

    def __post_init__(self) -> None:
        for name in ("temperature_rise_K", "internal_pressure_pa",
                     "lay_tension_N", "as_laid_internal_pressure_pa",
                     "external_pressure_pa"):
            _check_non_negative(name, getattr(self, name))

    def internal_pressure_at(self, p_frac: float) -> float:
        """Actual internal pressure at a pressure-ramp fraction [Pa]."""
        return self.as_laid_internal_pressure_pa + p_frac * self.internal_pressure_pa


@dataclass(frozen=True)
class SolverSettings:
    """Numerical settings.

    element_length_m    target element length [m]
    lay_steps           steps that apply H and the RC curvature
    pressure_steps      steps of the pressure ramp
    temperature_steps   steps of the temperature ramp
    hold_steps_max      maximum hold steps at operation
    stabilisation       viscous stabilisation per node, as a fraction of the
                        lateral friction spring stiffness [-]
    material            "elastic" or "ramberg_osgood"
    tol                 force tolerance as a fraction of the largest nodal
                        lateral friction mu_l W l_e [-]; 1e-3 is 0.48 N for
                        the default seabed and a 1 m mesh.  Newton steps and
                        the static (undamped) residual of the hold use it.
    """

    element_length_m: float = 1.0
    lay_steps: int = 5
    pressure_steps: int = 10
    temperature_steps: int = 60
    hold_steps_max: int = 200
    stabilisation: float = 0.05
    material: Literal["elastic", "ramberg_osgood"] = "ramberg_osgood"
    tol: float = 1e-3

    def __post_init__(self) -> None:
        _check_positive("element_length_m", self.element_length_m)
        _check_positive("tol", self.tol)
        for name in ("lay_steps", "pressure_steps", "temperature_steps", "hold_steps_max"):
            _check_count(name, getattr(self, name), 1)
        if self.material not in ("elastic", "ramberg_osgood"):
            raise ValueError("material must be 'elastic' or 'ramberg_osgood'")


# ---------------------------------------------------------------------------
# Criteria
# ---------------------------------------------------------------------------


# D/t range of the displacement-controlled local buckling check
# (Selker et al. 2022, IJOPE jc828; Karamanos, sec. 8.3.5.1, Eqs. 8.46-8.47).
D_OVER_T_MIN = 15.0
D_OVER_T_MAX = 45.0


@dataclass(frozen=True)
class DnvDisplacementControlled:
    """DNV-ST-F101 local buckling, displacement-controlled, p_min >= p_e.

    Edition basis: DNV-ST-F101 (2017), as reproduced by DNV's Sesam worked
    example and Orcina's ST-F101 code check (module docstring).

    p_min_pa    minimum internal pressure sustained with the strain at
                operation [Pa]; required.  The solver screens each earlier
                state with min(p_min_pa, actual internal pressure of the
                state), so a lay or pressure-ramp state does not borrow the
                operating pressure benefit.
    p_e_pa      external pressure [Pa].  ``allowable_strain``, ``index``,
                ``at_state`` (and the solver) take the actual external
                pressure for ``None`` and raise for a different value.
                ``allowable_strain``, ``index`` and the solver's final state
                (through ``for_loads``) also raise when p_min_pa exceeds the
                operating internal pressure; ``at_state`` alone cannot check
                that, since it sees one state's pressures only.  ``at_state``
                raises for a nonfinite or negative pressure.
                ``strain_resistance`` is the pressure-only calculation.

    Valid for 15 <= D/t <= 45; other pipes raise ``ValueError``.
    gamma_eps   resistance strain factor gamma_SC,DC [-]; 2.5 is the value of
                DNV's medium safety class worked example, to be checked
    gamma_F     functional load effect factor [-], to be checked
    gamma_c     condition load effect factor [-], to be checked
    alpha_h     maximum yield-to-tensile ratio R_t0.5 / R_m [-]
    alpha_gw    girth weld factor [-]
    alpha_epsc  strain resistance factor [-]
    alpha_mat   material (Lueders) factor [-]; ``None`` applies the plateau
                rule 0.6 below 1.5 %, 1 above 2.5 % of alpha_p eps_tilde
    fy_pa       design yield stress [Pa]; ``None`` takes the pipe SMYS
    fu_pa       design tensile strength [Pa]; ``None`` gives f_cb = f_y
    """

    p_min_pa: float | None = None
    p_e_pa: float | None = None
    gamma_eps: float = 2.5
    gamma_F: float = 1.1
    gamma_c: float = 1.0
    alpha_h: float = 0.92
    alpha_gw: float = 1.0
    alpha_epsc: float = 1.0
    alpha_mat: float | None = None
    fy_pa: float | None = None
    fu_pa: float | None = None
    name: str = "dnv_st_f101_dcc"

    def __post_init__(self) -> None:
        for n in ("gamma_eps", "gamma_F", "gamma_c", "alpha_h", "alpha_gw",
                  "alpha_epsc"):
            _check_positive(n, getattr(self, n))
        for n in ("fy_pa", "fu_pa", "alpha_mat"):
            if getattr(self, n) is not None:
                _check_positive(n, getattr(self, n))
        if self.alpha_mat is not None and self.alpha_mat > 1.0:
            raise ValueError("alpha_mat must be in (0, 1]")
        for n in ("p_min_pa", "p_e_pa"):
            if getattr(self, n) is not None:
                _check_non_negative(n, getattr(self, n))

    def burst_resistance(self, pipe: RCPipe) -> float:
        """Pressure containment resistance p_b [Pa]."""
        d, t = pipe.od_m, pipe.wt_m
        fy = pipe.smys_pa if self.fy_pa is None else self.fy_pa
        f_cb = fy if self.fu_pa is None else min(fy, self.fu_pa / 1.15)
        return 2.0 / math.sqrt(3.0) * 2.0 * t / (d - t) * f_cb

    def strain_resistance(self, pipe: RCPipe) -> float:
        """Characteristic strain resistance eps_c [-] from this criterion's
        own pressures (pressure-only; ``allowable_strain`` and ``index``
        also check them against the operating loads)."""
        if self.p_min_pa is None or self.p_e_pa is None:
            raise ValueError("p_min_pa and p_e_pa are required for the DNV check")
        if self.p_min_pa < self.p_e_pa:
            raise NotImplementedError(
                "external overpressure (p_min < p_e) needs the combined "
                "collapse branch, which is not implemented")
        d, t = pipe.od_m, pipe.wt_m
        d_t = d / t
        if not D_OVER_T_MIN * (1 - 1e-9) <= d_t <= D_OVER_T_MAX * (1 + 1e-9):
            raise ValueError(
                f"D/t = {d_t:.4f} is outside the {D_OVER_T_MIN:g} to "
                f"{D_OVER_T_MAX:g} range of the displacement-controlled check")
        eps_t = (t / d - 0.01) * (0.85 / self.alpha_h) ** 1.5 * self.alpha_gw
        ratio = (self.p_min_pa - self.p_e_pa) / self.burst_resistance(pipe)
        alpha_p = 1.0 + 20.0 / 3.0 * ratio**2
        base = alpha_p * eps_t
        a_mat = self.alpha_mat
        if a_mat is None:
            a_mat = 1.0 if base > 0.025 else (0.6 if base < 0.015
                                              else 0.6 + 40.0 * (base - 0.015))
        eps_c = self.alpha_epsc * a_mat * base
        if not (math.isfinite(eps_c) and eps_c > 0.0):
            raise ValueError(f"strain resistance must be positive and finite, got {eps_c!r}")
        return eps_c

    def _external_pressure(self, p_actual_pa: float, what: str) -> float:
        """Actual external pressure p_e [Pa]; ``ValueError`` when a stored
        ``p_e_pa`` differs from it (shared by ``at_state`` and ``for_loads``)."""
        if self.p_e_pa is not None and (
                abs(self.p_e_pa - p_actual_pa) > 1e-9 * max(1.0, abs(p_actual_pa))):
            raise ValueError(
                f"criterion p_e_pa = {self.p_e_pa!r} differs from the "
                f"{what} = {p_actual_pa!r}")
        return p_actual_pa

    def at_state(self, p_internal_pa: float, p_external_pa: float):
        """Criterion for a state with actual pressures p_i, p_e [Pa].

        ``p_e_pa`` must equal p_e (``None`` takes it); otherwise
        ``ValueError``.  The sustained pressure is min(p_min_pa, p_i).
        Returns ``None`` when it is below p_e (external overpressure; the
        combined collapse branch is not implemented, so the index of that
        state is not available).
        """
        if self.p_min_pa is None:
            raise ValueError("p_min_pa and p_e_pa are required for the DNV check")
        # An unknown (NaN) pressure must not pass: min() and < keep the first
        # argument when the other is NaN, so check before clipping.
        _check_non_negative("p_internal_pa", p_internal_pa)
        _check_non_negative("p_external_pa", p_external_pa)
        p_e = self._external_pressure(p_external_pa, "state's p_external_pa")
        p_min = min(self.p_min_pa, p_internal_pa)
        if p_min < p_e:
            return None
        return replace(self, p_min_pa=p_min, p_e_pa=p_e)

    def for_loads(self, loads: OperatingLoads):
        """This criterion checked against the operating loads.

        ``p_e_pa`` must equal ``loads.external_pressure_pa`` (``None`` takes
        it) and ``p_min_pa`` must not exceed the operating internal pressure
        (as-laid + dp_i); otherwise ``ValueError``.  A state criterion from
        ``at_state`` passes, since its p_min is at most the state's pressure.
        """
        if self.p_min_pa is None:
            raise ValueError("p_min_pa and p_e_pa are required for the DNV check")
        p_e = self._external_pressure(loads.external_pressure_pa,
                                      "loads' external_pressure_pa")
        p_op = loads.internal_pressure_at(1.0)
        if self.p_min_pa > p_op * (1.0 + 1e-12):
            raise ValueError(
                f"p_min_pa = {self.p_min_pa!r} exceeds the operating internal "
                f"pressure {p_op!r} (as-laid + dp_i): a minimum sustained "
                "pressure cannot exceed the actual pressure")
        return replace(self, p_e_pa=p_e)

    def allowable_strain(self, pipe: RCPipe, loads: OperatingLoads) -> float:
        """Allowable compressive strain eps_c / (gamma_eps gamma_F gamma_c) [-]."""
        return (self.for_loads(loads).strain_resistance(pipe)
                / (self.gamma_eps * self.gamma_F * self.gamma_c))

    def index(self, strain: np.ndarray, pipe: RCPipe, loads: OperatingLoads) -> np.ndarray:
        return (self.gamma_eps * self.gamma_F * self.gamma_c * np.asarray(strain)
                / self.for_loads(loads).strain_resistance(pipe))


@dataclass(frozen=True)
class StrainLimit:
    """Index = compressive strain / allowable strain [-].

    allowable   allowable compressive strain [-]; ``None`` takes f_y / E of the
                pipe, an elastic screening threshold (not the strain at f_y of
                the Ramberg-Osgood law)
    """

    allowable: float | None = None
    name: str = "strain_limit"

    def __post_init__(self) -> None:
        if self.allowable is not None:
            _check_positive("allowable", self.allowable)

    def at_state(self, p_internal_pa: float, p_external_pa: float):
        """Pressure does not enter this criterion."""
        return self

    def allowable_strain(self, pipe: RCPipe, loads: OperatingLoads) -> float:
        if self.allowable is None:
            return pipe.smys_pa / pipe.e_modulus_pa
        return self.allowable

    def index(self, strain: np.ndarray, pipe: RCPipe, loads: OperatingLoads) -> np.ndarray:
        return strain / self.allowable_strain(pipe, loads)


def screening_criterion(name: str, **kwargs):
    """Criterion by name: ``"dnv_st_f101_dcc"``, ``"strain_limit"`` or ``"c107"``.

    ``"c107"`` is the criterion named in the public post behind issue #5841.
    It is assumed, not confirmed: no two published sources define it, so this
    placeholder raises instead of guessing.
    """
    key = name.lower()
    if key == "dnv_st_f101_dcc":
        return DnvDisplacementControlled(**kwargs)
    if key == "strain_limit":
        return StrainLimit(**kwargs)
    if key == "c107":
        raise NotImplementedError(
            "'C107' is an assumed placeholder: no two published sources define "
            "it (issue #5841). Use 'dnv_st_f101_dcc' or 'strain_limit'."
        )
    raise ValueError(f"unknown criterion {name!r}")


# ---------------------------------------------------------------------------
# Closed form
# ---------------------------------------------------------------------------


def fully_restrained_force(pipe: RCPipe, loads: OperatingLoads) -> float:
    """Fully restrained effective axial force S_fr [N], tension positive.

        S_fr = H - dp_i A_i (1 - 2 nu) - E A_s alpha dT
    """
    return (loads.lay_tension_N
            - loads.internal_pressure_pa * pipe.internal_area_m2 * (1.0 - 2.0 * pipe.poisson)
            - pipe.ea_N * pipe.expansion_per_K * loads.temperature_rise_K)


def straight_pipe_axial_force(
    x_m: np.ndarray, pipe: RCPipe, seabed: Seabed, loads: OperatingLoads,
    route_length_m: float,
) -> np.ndarray:
    """Effective axial force of a straight pipe with free ends [N], tension +.

    Classical profile (derived here): from each free end the compression grows
    by the friction ``f_a = mu_a W`` per metre until it reaches the fully
    restrained value; the end force is the lay tension ``H``.

        S(x) = max(S_fr, H - f_a * min(x, L_route - x))

    Accepted domain: ``route_length_m`` a finite positive real scalar, and
    ``x_m`` an array of finite real stations in [0, route_length_m].
    Masked entries (a missing survey station), booleans, time values,
    complex values and text are refused, because a cast would read a value
    that the input does not give.
    """
    route_length_m = validate.positive("route_length_m", route_length_m)
    x_m = validate.finite_values("x_m", x_m)
    if not np.all((x_m >= 0) & (x_m <= route_length_m)):
        raise ValueError("x_m must be finite and within the route")
    f_a = seabed.axial_friction * pipe.submerged_weight_N_m
    s_fr = fully_restrained_force(pipe, loads)
    dist = np.minimum(x_m, route_length_m - x_m)
    return np.maximum(s_fr, loads.lay_tension_N - f_a * dist)


# ---------------------------------------------------------------------------
# Section
# ---------------------------------------------------------------------------


class _Section:
    """Moment-curvature law M(k) and tangent EI_t(k), odd in k."""

    def __init__(self, pipe: RCPipe, material: str) -> None:
        self.ei = pipe.ei_Nm2
        self.material = material
        if material == "elastic":
            return
        # Ring section integrated through the wall: 24 rings x 72 angles.
        r_o, r_i = pipe.od_m / 2.0, pipe.id_m / 2.0
        nr, nt = 24, 72
        r_edges = np.linspace(r_i, r_o, nr + 1)
        r_mid = 0.5 * (r_edges[1:] + r_edges[:-1])
        dr = np.diff(r_edges)
        th = (np.arange(nt) + 0.5) * 2.0 * math.pi / nt
        y = (r_mid[:, None] * np.sin(th)[None, :]).ravel()
        da = (r_mid[:, None] * dr[:, None] * (2.0 * math.pi / nt)
              * np.ones((1, nt))).ravel()
        e, fy, n, a0 = pipe.e_modulus_pa, pipe.smys_pa, pipe.ro_exponent, pipe.ro_offset
        k_y = fy / e / r_o
        kmax = 200.0 * k_y
        kap = np.concatenate([[0.0], np.geomspace(1e-3 * k_y, kmax, 600)])
        eps = np.abs(kap[:, None] * y[None, :])
        sig = _ro_stress(eps, e, fy, n, a0) * np.sign(y)[None, :]
        mom = (sig * y[None, :] * da[None, :]).sum(axis=1)
        self.k_tab, self.m_tab = kap, mom
        self.t_tab = np.gradient(mom, kap)
        self.t_tab[0] = self.ei

    def moment(self, k: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
        if self.material == "elastic":
            return self.ei * k, np.full_like(k, self.ei)
        a = np.abs(k)
        m = np.interp(a, self.k_tab, self.m_tab)
        big = a > self.k_tab[-1]
        m = np.where(big, self.m_tab[-1] + self.t_tab[-1] * (a - self.k_tab[-1]), m)
        t = np.interp(a, self.k_tab, self.t_tab)
        return np.sign(k) * m, t


def _ro_stress(eps, e, fy, n, a0):
    """Invert eps = s/E + a0 (s/fy)^n for s >= 0 by Newton (vectorised)."""
    s = np.minimum(e * eps, fy * (eps / max(a0, 1e-12)) ** (1.0 / n) + 0.0)
    s = np.minimum(s, e * eps)
    for _ in range(60):
        g = s / e + a0 * (s / fy) ** n - eps
        dg = 1.0 / e + a0 * n / fy * (s / fy) ** (n - 1.0)
        s_new = np.clip(s - g / dg, 0.0, None)
        if np.max(np.abs(s_new - s)) < 1e-6 * fy:
            s = s_new
            break
        s = s_new
    return s


# ---------------------------------------------------------------------------
# Result
# ---------------------------------------------------------------------------


@dataclass
class RCBuckleResult:
    """Final state and screening of one case.

    Arrays are nodal: x [m], lateral y [m], axial u [m], curvature k [1/m],
    mechanical curvature k - k0 [1/m], effective force S [N] (tension +),
    compressive strain [-] and index [-].  ``state_peak_index`` is the peak
    index at the end of each lay, pressure and temperature step, each state
    screened with its own load fractions and its own sustained pressure
    (NaN where the DNV index is not available: external overpressure).
    ``converged`` requires the hold to settle laterally and the undamped residual ``static_residual_N`` on every
    free DOF to fall below ``tol_force_N``. A straight solution also requires
    positive lateral tangent stiffness.  ``rc_length_applied_m`` is the
    element length carrying the residual curvature in the first RC section.
    """

    x_m: np.ndarray
    lateral_m: np.ndarray
    axial_m: np.ndarray
    curvature_per_m: np.ndarray
    mech_curvature_per_m: np.ndarray
    effective_force_N: np.ndarray
    strain: np.ndarray
    index: np.ndarray
    rc_mask: np.ndarray
    allowable_strain: float
    criterion: str
    peak_index: float
    peak_x_m: float
    peak_location: str
    crown_x_m: float
    max_lateral_m: float
    state_peak_index: list[float] = field(default_factory=list)
    converged: bool = True
    hold_steps: int = 0
    static_residual_N: float = math.inf
    tol_force_N: float = 0.0
    rc_length_applied_m: float = 0.0


# ---------------------------------------------------------------------------
# Solver
# ---------------------------------------------------------------------------


def _check_count(name: str, value: int, minimum: int) -> None:
    if isinstance(value, bool) or not isinstance(value, numbers.Integral) or value < minimum:
        raise ValueError(f"{name} must be an integer >= {minimum}")


def _check_positive(name: str, value: float) -> None:
    if (isinstance(value, (bool, np.bool_)) or not isinstance(value, numbers.Real)
            or not math.isfinite(value) or value <= 0.0):
        raise ValueError(f"{name} must be positive and finite, got {value!r}")


def _check_non_negative(name: str, value: float) -> None:
    if (isinstance(value, (bool, np.bool_)) or not isinstance(value, numbers.Real)
            or not math.isfinite(value) or value < 0.0):
        raise ValueError(f"{name} must be zero or positive and finite, got {value!r}")


# Gauss points on [0, 1] and Hermite curvature shape functions.
_GP = np.array([0.5 - 0.5 / math.sqrt(3.0), 0.5 + 0.5 / math.sqrt(3.0)])
_GW = np.array([0.5, 0.5])


def _bvec(xi: np.ndarray | float, length: float):
    """d(kappa)/d(theta1_l), d(kappa)/d(theta2_l) at xi [1/m]."""
    return (-4.0 + 6.0 * xi) / length, (-2.0 + 6.0 * xi) / length


class _Model:
    def __init__(self, pipe, seabed, layout, loads, settings):
        self.pipe, self.seabed, self.layout = pipe, seabed, layout
        self.loads, self.s = loads, settings
        # Mesh: every RC end is a node; each segment between breakpoints is
        # split into equal elements no longer than element_length_m.
        route = layout.route_length_m
        centres = layout.rc_centres_m() if layout.rc_length_m > 0.0 else []
        half = 0.5 * layout.rc_length_m
        brk = sorted({0.0, route, *(c - half for c in centres),
                      *(c + half for c in centres)})
        xs = [np.array([0.0])]
        for a, b in zip(brk, brk[1:]):
            n = max(1, int(math.ceil((b - a) / settings.element_length_m - 1e-9)))
            if len(brk) == 2:
                n = max(2, n)
            xs.append(np.linspace(a, b, n + 1)[1:])
        self.x0 = np.concatenate(xs)
        self.nn = self.x0.size
        self.ne = ne = self.nn - 1
        self.l0 = np.diff(self.x0)  # element lengths [m]
        xm = 0.5 * (self.x0[1:] + self.x0[:-1])
        k0 = np.zeros(ne)
        self.rc_node = np.zeros(self.nn, dtype=bool)
        applied = []
        for i, c in enumerate(centres):
            sign = -1.0 if (layout.alternate and i % 2) else 1.0
            inside = np.abs(xm - c) < half
            k0[inside] = sign / layout.rc_radius_m
            applied.append(float(self.l0[inside].sum()))
            self.rc_node |= np.abs(self.x0 - c) <= half + 1e-9
        self.rc_applied_m = applied
        self.k0_full = k0
        self.ea, self.ei = pipe.ea_N, pipe.ei_Nm2
        self.section = _Section(pipe, settings.material)
        trib = np.zeros(self.nn)
        trib[:-1] += 0.5 * self.l0
        trib[1:] += 0.5 * self.l0
        w = pipe.submerged_weight_N_m
        self.f_lat = seabed.lateral_friction * w * trib
        self.f_ax = seabed.axial_friction * w * trib
        self.k_lat = self.f_lat / seabed.lateral_mobilisation_m
        self.k_ax = self.f_ax / seabed.axial_mobilisation_m
        self.c_stab = settings.stabilisation * self.k_lat
        self.ndof = 3 * self.nn
        fixed = [1, self.ndof - 2]  # lateral at both ends
        if layout.end_condition == "fixed":
            fixed += [0, self.ndof - 3]
        self.fixed = np.array(sorted(fixed))
        self.free = np.setdiff1d(np.arange(self.ndof), self.fixed)
        # Rotation entries of a free-DOF vector (DOF order u, v, theta).
        self.free_rot = self.free % 3 == 2
        # Element DOF map and sparse pattern.
        e = np.arange(ne)
        self.edof = np.stack([3 * e, 3 * e + 1, 3 * e + 2,
                              3 * e + 3, 3 * e + 4, 3 * e + 5], axis=1)
        self.rows = np.repeat(self.edof, 6, axis=1).ravel()
        self.cols = np.tile(self.edof, (1, 6)).ravel()
        self.tol_force = settings.tol * self.f_lat.max()

    # --- element internal forces and tangent -----------------------------
    def element(self, d, eps0, k0):
        u, v, th = d[0::3], d[1::3], d[2::3]
        # Element length plus the displacement difference: no cancellation
        # of the large route coordinates.
        dx = self.l0 + (u[1:] - u[:-1])
        dy = v[1:] - v[:-1]
        ln = np.hypot(dx, dy)
        c, s = dx / ln, dy / ln
        beta = np.arctan2(dy, dx)
        t1 = th[:-1] - beta
        t2 = th[1:] - beta
        l0 = self.l0
        n_ax = self.ea * ((ln - l0) / l0 - eps0)
        # Bending by 2-point Gauss on kappa(xi) - k0.
        m1 = np.zeros(self.ne)
        m2 = np.zeros(self.ne)
        k11 = np.zeros(self.ne)
        k12 = np.zeros(self.ne)
        k22 = np.zeros(self.ne)
        for xi, w in zip(_GP, _GW):
            b1, b2 = _bvec(xi, l0)
            kap = b1 * t1 + b2 * t2 - k0
            mom, eit = self.section.moment(kap)
            m1 += w * l0 * mom * b1
            m2 += w * l0 * mom * b2
            k11 += w * l0 * eit * b1 * b1
            k12 += w * l0 * eit * b1 * b2
            k22 += w * l0 * eit * b2 * b2
        zero = np.zeros(self.ne)
        one = np.ones(self.ne)
        r = np.stack([-c, -s, zero, c, s, zero], axis=1)
        z = np.stack([s, -c, zero, -s, c, zero], axis=1)
        b_th1 = -z / ln[:, None] + np.stack([zero, zero, one, zero, zero, zero], axis=1)
        b_th2 = -z / ln[:, None] + np.stack([zero, zero, zero, zero, zero, one], axis=1)
        f = n_ax[:, None] * r + m1[:, None] * b_th1 + m2[:, None] * b_th2
        ea_l = self.ea / l0
        k = ea_l[:, None, None] * np.einsum("ei,ej->eij", r, r)
        k = k + k11[:, None, None] * np.einsum("ei,ej->eij", b_th1, b_th1)
        k = k + k12[:, None, None] * (np.einsum("ei,ej->eij", b_th1, b_th2)
                                      + np.einsum("ei,ej->eij", b_th2, b_th1))
        k = k + k22[:, None, None] * np.einsum("ei,ej->eij", b_th2, b_th2)
        k = k + (n_ax / ln)[:, None, None] * np.einsum("ei,ej->eij", z, z)
        k = k + ((m1 + m2) / ln**2)[:, None, None] * (
            np.einsum("ei,ej->eij", r, z) + np.einsum("ei,ej->eij", z, r))
        return f, k, n_ax, t1, t2

    def assemble(self, d, eps0, k0):
        f_e, k_e, n_ax, t1, t2 = self.element(d, eps0, k0)
        f = np.zeros(self.ndof)
        np.add.at(f, self.edof.ravel(), f_e.ravel())
        kmat = sp.coo_matrix((k_e.ravel(), (self.rows, self.cols)),
                             shape=(self.ndof, self.ndof)).tocsr()
        return f, kmat, n_ax, t1, t2

    @staticmethod
    def spring(disp, plastic, k, fmax):
        trial = k * (disp - plastic)
        slip = np.abs(trial) > fmax
        force = np.where(slip, np.sign(trial) * fmax, trial)
        tangent = np.where(slip, 0.0, k)
        new_plastic = np.where(slip, disp - force / k, plastic)
        return force, tangent, new_plastic

    def static_residual(self, d, pl_ax, pl_lat, eps0, k0, f_ext):
        """Undamped residual on the free DOFs [N]."""
        f_int, *_ = self.assemble(d, eps0, k0)
        fa, _, _ = self.spring(d[0::3], pl_ax, self.k_ax, self.f_ax)
        fl, _, _ = self.spring(d[1::3], pl_lat, self.k_lat, self.f_lat)
        r = f_int - f_ext
        r[0::3] += fa
        r[1::3] += fl
        return r[self.free]

    def straight_stable(self, d, eps0):
        """Positive second variation on free lateral and rotation DOFs.

        At zero lateral displacement the axial block decouples. Include soil
        stiffness but no numerical damping. Two adjacent nodes span four DOFs.
        """
        _, tangent, *_ = self.assemble(d, eps0, self.k0_full)
        lateral = self.free[self.free % 3 != 0]
        block = tangent[lateral][:, lateral]
        bands = np.zeros((4, len(lateral)))
        for i in range(min(4, len(lateral))):
            bands[i, :len(lateral) - i] = block.diagonal(-i)
        translations = lateral % 3 == 1
        bands[0, translations] += self.k_lat[lateral[translations] // 3]
        try:
            cholesky_banded(bands, lower=True)
        except np.linalg.LinAlgError:
            return False
        return True

    # --- one load step ---------------------------------------------------
    def step(self, d, pl_ax, pl_lat, eps0, k0, f_ext, max_iter=40):
        d_prev = d.copy()
        d = d.copy()
        diag_idx = np.arange(self.ndof)
        for it in range(max_iter):
            f_int, kmat, *_ = self.assemble(d, eps0, k0)
            fa, ka, _ = self.spring(d[0::3], pl_ax, self.k_ax, self.f_ax)
            fl, kl, _ = self.spring(d[1::3], pl_lat, self.k_lat, self.f_lat)
            r = f_int - f_ext
            r[0::3] += fa + self.c_stab * 0.1 * (d[0::3] - d_prev[0::3])
            r[1::3] += fl + self.c_stab * (d[1::3] - d_prev[1::3])
            kd = np.zeros(self.ndof)
            kd[0::3] = ka + 0.1 * self.c_stab
            kd[1::3] = kl + self.c_stab
            kmat = kmat + sp.csr_matrix((kd, (diag_idx, diag_idx)),
                                        shape=(self.ndof, self.ndof))
            rf = r[self.free]
            if np.max(np.abs(rf)) < self.tol_force and it > 0:
                break
            kff = kmat[self.free][:, self.free].tocsc()
            dd = spla.spsolve(kff, -rf)
            # Limit the rotation increment to keep the corotation stable.
            scale = 1.0
            dth = np.abs(dd[self.free_rot]).max() if dd.size else 0.0
            if dth > 0.2:
                scale = 0.2 / dth
            d[self.free] += scale * dd
            if not np.all(np.isfinite(d)):
                return None
        else:
            return None
        _, _, pl_ax = self.spring(d[0::3], pl_ax, self.k_ax, self.f_ax)
        _, _, pl_lat = self.spring(d[1::3], pl_lat, self.k_lat, self.f_lat)
        return d, pl_ax, pl_lat


def _eps0(pipe: RCPipe, loads: OperatingLoads, p_frac: float, t_frac: float,
          lay_frac: float, end_condition: str) -> float:
    """Stress-free axial strain for the load state [-]."""
    e = (t_frac * pipe.expansion_per_K * loads.temperature_rise_K
         + p_frac * loads.internal_pressure_pa * pipe.internal_area_m2
         * (1.0 - 2.0 * pipe.poisson) / pipe.ea_N)
    # The residual lay tension H is locked in uniformly by friction at lay:
    # a shorter stress-free length.  Free ends also carry H as an end load.
    e -= lay_frac * loads.lay_tension_N / pipe.ea_N
    return e


def solve_rc_buckling(
    pipe: RCPipe | None = None,
    seabed: Seabed | None = None,
    layout: RCLayout | None = None,
    loads: OperatingLoads | None = None,
    criterion=None,
    settings: SolverSettings | None = None,
) -> RCBuckleResult:
    """Run lay, pressure, temperature and hold; screen the final state.

    Every argument has a documented default (see the dataclasses).  The
    criterion defaults to :class:`StrainLimit` (f_y / E).
    """
    pipe = pipe or RCPipe()
    seabed = seabed or Seabed()
    layout = layout or RCLayout()
    loads = loads or OperatingLoads()
    criterion = criterion or StrainLimit()
    settings = settings or SolverSettings()
    m = _Model(pipe, seabed, layout, loads, settings)

    d = np.zeros(m.ndof)
    pl_ax = np.zeros(m.nn)
    pl_lat = np.zeros(m.nn)
    crit_final = _state_criterion(criterion, loads, 1.0, final=True)
    allow = crit_final.allowable_strain(pipe, loads)

    def f_ext_for(lay_frac):
        f = np.zeros(m.ndof)
        if layout.end_condition == "free":
            f[0] = -lay_frac * loads.lay_tension_N
            f[m.ndof - 3] = lay_frac * loads.lay_tension_N
        return f

    schedule: list[tuple[float, float, float]] = []  # (lay, p, T) fractions
    for i in range(1, settings.lay_steps + 1):
        schedule.append((i / settings.lay_steps, 0.0, 0.0))
    for i in range(1, settings.pressure_steps + 1):
        schedule.append((1.0, i / settings.pressure_steps, 0.0))
    for i in range(1, settings.temperature_steps + 1):
        schedule.append((1.0, 1.0, i / settings.temperature_steps))

    state_peaks: list[float] = []
    converged = True
    prev = (0.0, 0.0, 0.0)
    for target in schedule:
        frac = 1.0
        cur = prev
        while True:
            trial = tuple(cur[j] + frac * (target[j] - cur[j]) for j in range(3))
            lay, pf, tf = trial
            out = m.step(d, pl_ax, pl_lat,
                         _eps0(pipe, loads, pf, tf, lay, layout.end_condition),
                         lay * m.k0_full, f_ext_for(lay))
            if out is None:
                frac *= 0.5
                if frac < 1e-3:
                    converged = False
                    break
                continue
            d, pl_ax, pl_lat = out
            cur = trial
            if all(abs(cur[j] - target[j]) < 1e-12 for j in range(3)):
                break
            frac = min(1.0, 2.0 * frac)
        if not converged:
            break
        prev = target
        crit_state = _state_criterion(criterion, loads, target[1])
        state_peaks.append(math.nan if crit_state is None else
                           _screen(m, d, crit_state, pipe, loads, target)[0])

    eps_final = _eps0(pipe, loads, 1.0, 1.0, 1.0, layout.end_condition)
    hold = 0
    residual = math.inf
    if converged:
        lat_tol = 1e-5 * max(seabed.lateral_mobilisation_m, 1e-3)
        for hold in range(1, settings.hold_steps_max + 1):
            out = m.step(d, pl_ax, pl_lat, eps_final, m.k0_full, f_ext_for(1.0))
            if out is None:
                converged = False
                break
            d_new, pl_ax, pl_lat = out
            change = np.max(np.abs(d_new[1::3] - d[1::3]))
            d = d_new
            residual = float(np.max(np.abs(m.static_residual(
                d, pl_ax, pl_lat, eps_final, m.k0_full, f_ext_for(1.0)))))
            if change < lat_tol and residual < m.tol_force:
                break
        else:
            converged = False

    if converged and not np.any(d[1::3]) and not np.any(d[2::3]):
        converged = m.straight_stable(d, eps_final)

    peak, idx_node, strain, index, kap, kmech, n_node = _screen(
        m, d, crit_final, pipe, loads, (1.0, 1.0, 1.0))
    v = d[1::3]
    location, crown_x = _classify(m.x0, v, kap, idx_node)
    return RCBuckleResult(
        x_m=m.x0.copy(), lateral_m=v.copy(), axial_m=d[0::3].copy(),
        curvature_per_m=kap, mech_curvature_per_m=kmech,
        effective_force_N=n_node, strain=strain, index=index,
        rc_mask=m.rc_node.copy(), allowable_strain=allow,
        criterion=getattr(criterion, "name", type(criterion).__name__),
        peak_index=peak, peak_x_m=float(m.x0[idx_node]),
        peak_location=location, crown_x_m=crown_x,
        max_lateral_m=float(np.max(np.abs(v))),
        state_peak_index=state_peaks, converged=converged, hold_steps=hold,
        static_residual_N=residual, tol_force_N=float(m.tol_force),
        rc_length_applied_m=(m.rc_applied_m[0] if m.rc_applied_m else 0.0),
    )


def _state_criterion(criterion, loads: OperatingLoads, p_frac: float,
                     final: bool = False):
    """Criterion for a state at pressure fraction ``p_frac``.

    ``None`` when the state's index is not available (DNV under external
    overpressure).  The final state raises instead, as does a minimum
    sustained pressure above the operating internal pressure.
    """
    at_state = getattr(criterion, "at_state", None)
    if at_state is None:
        return criterion
    if final and hasattr(criterion, "for_loads"):
        criterion.for_loads(loads)
    out = at_state(loads.internal_pressure_at(p_frac), loads.external_pressure_pa)
    if out is None and final:
        raise NotImplementedError(
            "external overpressure (p_min < p_e) needs the combined "
            "collapse branch, which is not implemented")
    return out


def _screen(m: _Model, d, criterion, pipe, loads, fracs):
    """Nodal curvature, compressive strain and index of the state ``d``.

    ``fracs`` = (lay, pressure, temperature) fractions of the state.
    """
    lay_f, p_f, t_f = fracs
    k0_state = lay_f * m.k0_full
    _, _, n_ax, t1, t2 = m.assemble(d, 0.0, k0_state)
    l0 = m.l0
    k_start = (-4.0 * t1 - 2.0 * t2) / l0
    k_end = (2.0 * t1 + 4.0 * t2) / l0
    kap = np.zeros(m.nn)
    cnt = np.zeros(m.nn)
    kap[:-1] += k_start
    kap[1:] += k_end
    cnt[:-1] += 1
    cnt[1:] += 1
    kap /= cnt
    # Mechanical curvature from element ends; nodes on an RC boundary take the
    # larger of the two sides.
    km = np.zeros(m.nn)
    km[:-1] = k_start - k0_state
    left = k_end - k0_state
    km[1:] = np.where(np.abs(left) > np.abs(km[1:]), left, km[1:])
    r_o = pipe.od_m / 2.0
    # Effective force at the state, then the true wall force for the strain.
    eps0 = _eps0(pipe, loads, p_f, t_f, lay_f, m.layout.end_condition)
    u, v = d[0::3], d[1::3]
    ln = np.hypot(l0 + np.diff(u), np.diff(v))
    s_eff = m.ea * ((ln - l0) / l0 - eps0)
    s_node = np.zeros(m.nn)
    s_node[:-1] += s_eff
    s_node[1:] += s_eff
    s_node /= cnt
    # True wall force N = S_eff + p_i A_i - p_e A_o with the actual pressures.
    a_o = math.pi / 4.0 * pipe.od_m**2
    n_true = (s_node + loads.internal_pressure_at(p_f) * pipe.internal_area_m2
              - loads.external_pressure_pa * a_o)
    eps_ax = n_true / m.ea  # tension positive
    strain = np.maximum(0.0, np.abs(km) * r_o - eps_ax)
    index = criterion.index(strain, pipe, loads)
    i = int(np.argmax(index))
    return float(index[i]), i, strain, index, kap, km, s_node


def _classify(x, v, kap, i_peak) -> tuple[str, float]:
    """'crown' if the peak lies in the crown lobe of its buckle, else 'side_lobe'.

    The crown is the node of largest lateral displacement within 150 m of the
    peak; the crown lobe is the run of nodes around it whose curvature has the
    crown's sign.
    """
    near = np.abs(x - x[i_peak]) <= 150.0
    cand = np.where(near)[0]
    ic = int(cand[np.argmax(np.abs(v[cand]))])
    sgn = np.sign(kap[ic]) if kap[ic] != 0 else -np.sign(v[ic])
    lo = ic
    while lo > 0 and np.sign(kap[lo - 1]) == sgn:
        lo -= 1
    hi = ic
    while hi < len(x) - 1 and np.sign(kap[hi + 1]) == sgn:
        hi += 1
    loc = "crown" if lo <= i_peak <= hi else "side_lobe"
    return loc, float(x[ic])


def with_rc_length(layout: RCLayout, rc_length_m: float) -> RCLayout:
    """Copy of ``layout`` with another RC length."""
    return replace(layout, rc_length_m=rc_length_m)


# ---------------------------------------------------------------------------
# Table over RC length
# ---------------------------------------------------------------------------

#: RC lengths of the published table [m].
TABLE_RC_LENGTHS_M: tuple[float, ...] = (10.0, 20.0, 30.0, 40.0, 50.0, 60.0, 70.0, 80.0)

#: Two friction cases x two temperature cases (generic public values).
#: (case name, lateral mu_l, axial mu_a, temperature rise dT [K])
TABLE_CASES: tuple[tuple[str, float, float, float], ...] = (
    ("low_friction_dT90", 0.6, 0.4, 90.0),
    ("low_friction_dT120", 0.6, 0.4, 120.0),
    ("high_friction_dT90", 1.0, 0.6, 90.0),
    ("high_friction_dT120", 1.0, 0.6, 120.0),
)


def _table_row(args):
    case, mu_l, mu_a, d_t, rc_len, pipe, seabed, layout, loads, criterion, settings = args
    res = solve_rc_buckling(
        pipe=pipe,
        seabed=replace(seabed, lateral_friction=mu_l, axial_friction=mu_a),
        layout=replace(layout, rc_length_m=rc_len),
        loads=replace(loads, temperature_rise_K=d_t),
        criterion=criterion, settings=settings,
    )
    return {
        "case": case,
        "lateral_friction": mu_l,
        "axial_friction": mu_a,
        "temperature_rise_K": d_t,
        "rc_length_m": rc_len,
        "rc_length_applied_m": res.rc_length_applied_m,
        "criterion": res.criterion,
        "allowable_strain": res.allowable_strain,
        "peak_strain": float(res.strain.max()),
        "peak_index": res.peak_index,
        "peak_x_m": res.peak_x_m,
        "peak_location": res.peak_location,
        "crown_x_m": res.crown_x_m,
        "max_lateral_m": res.max_lateral_m,
        "converged": res.converged,
    }


def rc_length_table(
    rc_lengths_m: Sequence[float] = TABLE_RC_LENGTHS_M,
    cases: Sequence[tuple[str, float, float, float]] = TABLE_CASES,
    pipe: RCPipe | None = None,
    seabed: Seabed | None = None,
    layout: RCLayout | None = None,
    loads: OperatingLoads | None = None,
    criterion=None,
    settings: SolverSettings | None = None,
    workers: int = 1,
) -> list[dict]:
    """Peak index and governing location for every (case, RC length).

    ``cases`` rows are ``(name, mu_l, mu_a, dT_K)``; they override the seabed
    friction and the temperature rise.  ``workers`` > 1 runs cases in
    separate processes.  Rows come back in case order, then RC length order.
    """
    pipe = pipe or RCPipe()
    seabed = seabed or Seabed()
    layout = layout or RCLayout()
    loads = loads or OperatingLoads()
    criterion = criterion or StrainLimit()
    settings = settings or SolverSettings()
    if len({c[0] for c in cases}) != len(cases):
        raise ValueError("duplicate RC case name")
    jobs = [(c[0], c[1], c[2], c[3], float(rc), pipe, seabed, layout, loads,
             criterion, settings) for c in cases for rc in rc_lengths_m]
    if workers > 1:
        from concurrent.futures import ProcessPoolExecutor

        with ProcessPoolExecutor(workers) as ex:
            return list(ex.map(_table_row, jobs))
    return [_table_row(j) for j in jobs]


def _ok_points(rc_lengths_m, values, converged):
    if converged is None:
        converged = [True] * len(rc_lengths_m)
    if not len(rc_lengths_m) == len(values) == len(converged):
        raise ValueError("lengths, values and converged must have equal lengths")
    if not all(isinstance(flag, (bool, np.bool_)) for flag in converged):
        raise ValueError("converged flags must be boolean")
    return sorted(zip(rc_lengths_m, values, converged), key=lambda p: p[0])


def crossover_length(rc_lengths_m: Sequence[float], index: Sequence[float],
                     level: float = 1.0,
                     converged: Sequence[bool] | None = None) -> float | None:
    """First RC length where the index falls through ``level`` [m].

    Linear interpolation between the bracketing table points; ``None`` when
    the index does not cross from above to at-or-below ``level``.  A bracket
    with an unconverged end point gives no threshold, and the search stops
    there (``converged`` flags per point; ``None`` takes all as converged).
    """
    pts = _ok_points(rc_lengths_m, index, converged)
    for (l1, i1, c1), (l2, i2, c2) in zip(pts, pts[1:]):
        if not (c1 and c2):
            return None
        if i1 > level >= i2:
            return l1 + (l2 - l1) * (i1 - level) / (i1 - i2)
    return None


def location_switch_bracket(rc_lengths_m: Sequence[float],
                            locations: Sequence[str],
                            converged: Sequence[bool] | None = None,
                            ) -> tuple[float, float] | None:
    """Table lengths (L1, L2) bracketing the first crown -> side_lobe change.

    The switch lies somewhere in (L1, L2]; ``None`` if there is no change or
    a bracket before it has an unconverged end point.
    """
    pts = _ok_points(rc_lengths_m, locations, converged)
    for (l1, a, c1), (l2, b, c2) in zip(pts, pts[1:]):
        if not (c1 and c2):
            return None
        if a == "crown" and b == "side_lobe":
            return (l1, l2)
    return None


def location_switch_length(rc_lengths_m: Sequence[float],
                           locations: Sequence[str],
                           converged: Sequence[bool] | None = None) -> float | None:
    """Mid-point estimate of the first crown -> side_lobe change [m].

    The mid-point of :func:`location_switch_bracket`; the switch itself is
    only known to lie within the bracket.
    """
    br = location_switch_bracket(rc_lengths_m, locations, converged)
    return None if br is None else 0.5 * (br[0] + br[1])


def table_markdown(rows: list[dict]) -> str:
    """Short markdown summary: one table per case plus crossover lengths."""
    out: list[str] = []
    cases: dict[str, list[dict]] = {}
    for r in rows:
        cases.setdefault(r["case"], []).append(r)
    out.append("| Case | mu_l | mu_a | dT [K] | Crossover L (index = 1) [m] "
               "| Crown to side lobe between L [m] |")
    out.append("|---|---|---|---|---|---|")
    for name, rs in cases.items():
        ls = [r["rc_length_m"] for r in rs]
        ok = [r["converged"] for r in rs]
        xo = crossover_length(ls, [r["peak_index"] for r in rs], converged=ok)
        br = location_switch_bracket(ls, [r["peak_location"] for r in rs], converged=ok)
        sw = ("none" if br is None
              else f"{br[0]:g} to {br[1]:g} (mid {0.5 * (br[0] + br[1]):.2f})")
        out.append(
            f"| {name} | {rs[0]['lateral_friction']:.2f} | {rs[0]['axial_friction']:.2f} "
            f"| {rs[0]['temperature_rise_K']:.0f} "
            f"| {'none' if xo is None else f'{xo:.1f}'} "
            f"| {sw} |")
    out.append("")
    out.append("Crossover and switch lengths per case. The crossover is linear "
               "between table points; the switch is the bracketing pair of table "
               "lengths with its mid-point. A bracket with an unconverged point "
               "gives none.")
    out.append("")
    header = "| L [m] | " + " | ".join(cases) + " |"
    out.append(header)
    out.append("|---" * (len(cases) + 1) + "|")
    lens = sorted({r["rc_length_m"] for r in rows})
    for length in lens:
        cells = []
        for rs in cases.values():
            hit = [r for r in rs if r["rc_length_m"] == length]
            if hit:
                r = hit[0]
                flag = "" if r["converged"] else " (not converged)"
                cells.append(f"{r['peak_index']:.3f} {r['peak_location']}{flag}")
            else:
                cells.append("")
        out.append(f"| {length:g} | " + " | ".join(cells) + " |")
    out.append("")
    out.append("Peak index and governing location against RC length L.")
    return "\n".join(out) + "\n"
