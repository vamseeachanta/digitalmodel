"""Static S-lay of a plain pipe on the in-house large-rotation beam solver.

One call answers the first S-lay question: for this pipe, water depth, stinger
and lay tension, what are the overbend, stinger-tip and sagbend strains, and
what tension is needed to meet a strain limit?

The pipe is solved by ``ils.beam.StaticBeam`` through ``ils.model.SlayModel``
without an in-line structure: corotational Euler-Bernoulli elements, the
Ramberg-Osgood moment-curvature of ``ils.section.PipeSection``, frictionless
penalty contact on the firing line, the stinger arc and the seabed.

Limits: static, plane (2D), no current, no vessel motion, frictionless stinger,
no pressure or ovalisation effect on the moment-curvature relation. The firing
line is horizontal and the lay tension acts along it. Results are a screening
estimate; they are not installation qualification.

Checks (``tests/installation/test_static_slay_9813.py`` and
``tests/installation/test_static_slay.py``):

* closed form: in deep water the sagbend curvature tends to the natural-catenary
  touchdown curvature w/H (the limit of the stiffened catenary as the bending
  length sqrt(EI/H) becomes small against the catenary parameter H/w);
* overbend: the strain on the stinger tends to D/(2R);
* equilibrium closure: lay tension = horizontal stinger reactions + the
  horizontal tension at the seabed anchor;
* mesh and contact-stiffness convergence.

A published S-lay example with full inputs from an open source is not
established: no such example has been opened and checked here, so no
validation is claimed. Every comparator above is closed-form, conservation or
a self-convergence check.
"""

from __future__ import annotations

import math
from collections.abc import Iterable
from dataclasses import asdict, dataclass, replace

import numpy as np

from digitalmodel.common import validate as _v
from digitalmodel.installation.pipelay.ils.beam import BeamConvergenceError, StaticBeam
from digitalmodel.installation.pipelay.ils.model import SlayCase, SlayModel
from digitalmodel.installation.pipelay.ils.section import PipeSection

GRAVITY_M_S2 = 9.80665  # standard gravity (CGPM 1901)
DEFAULT_SEAWATER_DENSITY_KG_M3 = 1025.0  # input default, override for the site
DEFAULT_STEEL_DENSITY_KG_M3 = 7850.0  # input default for carbon steel

LIMITS = (
    "static, plane (2D) solution",
    "no current and no vessel motion",
    "frictionless firing line, stinger and seabed",
    "horizontal firing line; lay tension applied along it",
    "moment-curvature in pure bending: no axial force, pressure or ovalisation effect",
    "pipe assumed empty unless submerged_weight_n_per_m is given; then the same weight "
    "is used above the water surface",
    "no published open S-lay example with full inputs has been checked: not validated",
)


@dataclass(frozen=True)
class StaticSlayResult:
    """Static S-lay answer in SI units; strains are outer-fibre bending strains."""

    overbend_strain: float  # largest hogging strain on and above the stinger, >= 0
    overbend_moment_nm: float
    tip_strain: float | None  # hogging positive, at the stinger tip; None without exit angle
    tip_moment_nm: float | None  # hogging positive
    sagbend_strain: float  # largest sagging strain in the suspended span, >= 0
    sagbend_moment_nm: float
    sagbend_height_m: float  # pipe centreline above the seabed at the sagbend peak
    departure_angle_deg: float  # pipe angle below horizontal at the last stinger contact
    lift_off_arc_m: float  # arc length along the stinger to the last contact
    touchdown_distance_m: float  # horizontal, from the stinger start to touchdown
    suspended_length_m: float  # along the pipe, last stinger contact to touchdown
    top_tension_n: float  # lay tension on the firing line
    bottom_tension_n: float  # effective axial tension at touchdown
    submerged_weight_n_per_m: float
    bending_length_m: float  # sqrt(EI / H)
    catenary_parameter_m: float  # H / w
    equilibrium_residual_n: float  # lay tension minus the horizontal reactions
    pipe_lifts_off_before_tip: bool | None
    iterations: int
    warnings: tuple[str, ...]
    limits: tuple[str, ...] = LIMITS

    def as_dict(self) -> dict:
        out = asdict(self)
        out["warnings"] = list(self.warnings)
        out["limits"] = list(self.limits)
        return out


def submerged_weight(*, outer_diameter_m: float, wall_thickness_m: float,
                     coating_thickness_m: float = 0.0, coating_density_kg_m3: float = 0.0,
                     steel_density_kg_m3: float = DEFAULT_STEEL_DENSITY_KG_M3,
                     seawater_density_kg_m3: float = DEFAULT_SEAWATER_DENSITY_KG_M3) -> float:
    """Submerged weight of an empty coated pipe, N/m (steel + coating - displaced water)."""
    for name, value in (("outer_diameter_m", outer_diameter_m),
                        ("wall_thickness_m", wall_thickness_m),
                        ("steel_density_kg_m3", steel_density_kg_m3),
                        ("seawater_density_kg_m3", seawater_density_kg_m3)):
        _v.positive(name, value)
    _v.non_negative("coating_thickness_m", coating_thickness_m)
    _v.non_negative("coating_density_kg_m3", coating_density_kg_m3)
    if wall_thickness_m >= outer_diameter_m / 2:
        raise ValueError("wall_thickness_m must be less than half the outer diameter")
    d, t, c = outer_diameter_m, wall_thickness_m, coating_thickness_m
    steel = math.pi / 4 * (d**2 - (d - 2 * t) ** 2)
    coating = math.pi / 4 * ((d + 2 * c) ** 2 - d**2)
    outside = math.pi / 4 * (d + 2 * c) ** 2
    mass = steel * steel_density_kg_m3 + coating * coating_density_kg_m3
    return (mass - outside * seawater_density_kg_m3) * GRAVITY_M_S2


def _case(*, outer_diameter_m, wall_thickness_m, smys_pa, water_depth_m, stinger_radius_m,
          tension_n, submerged_weight_n_per_m, coating_thickness_m, coating_density_kg_m3,
          stinger_exit_angle_deg, firing_line_height_m, youngs_modulus_pa,
          hardening_exponent, seabed_stiffness_n_per_m2) -> SlayCase:
    """Build one case; every input is checked with ``digitalmodel.common.validate``.

    Accepted domain: OD, wall, SMYS, E, depth, stinger radius, tension and
    seabed stiffness finite and positive; coating thickness, coating density and
    firing-line height finite and non-negative; submerged weight positive or
    None; hardening exponent positive (the section needs at least 3) or None;
    exit angle strictly between 0 and 90 degrees or None. The stinger tip must
    lie above the seabed, with a rounding allowance of 1e-9 of the drop.
    """
    for name, value in (("outer_diameter_m", outer_diameter_m),
                        ("wall_thickness_m", wall_thickness_m), ("smys_pa", smys_pa),
                        ("water_depth_m", water_depth_m),
                        ("stinger_radius_m", stinger_radius_m), ("tension_n", tension_n),
                        ("youngs_modulus_pa", youngs_modulus_pa),
                        ("seabed_stiffness_n_per_m2", seabed_stiffness_n_per_m2)):
        _v.positive(name, value)
    for name, value in (("coating_thickness_m", coating_thickness_m),
                        ("coating_density_kg_m3", coating_density_kg_m3),
                        ("firing_line_height_m", firing_line_height_m)):
        _v.non_negative(name, value)
    if submerged_weight_n_per_m is not None:
        _v.positive("submerged_weight_n_per_m", submerged_weight_n_per_m)
    if hardening_exponent is not None:
        _v.positive("hardening_exponent", hardening_exponent)
    if stinger_exit_angle_deg is not None:
        angle = _v.in_range("stinger_exit_angle_deg", stinger_exit_angle_deg, 0, 90,
                            low_inclusive=False, high_inclusive=False)
        drop = float(stinger_radius_m) * (1 - math.cos(math.radians(angle)))
        clearance = float(water_depth_m) + float(firing_line_height_m)
        # R (1 - cos 60 deg) computes as 99.99999999999997 for R = 200 m: a tip
        # exactly on the bed must not pass on a rounding error.
        if drop >= clearance or math.isclose(drop, clearance, rel_tol=1e-9):
            raise ValueError("stinger tip must clear the seabed: R (1 - cos angle) "
                             "reaches the water depth plus the firing-line height")
    section = PipeSection(outer_diameter_m, wall_thickness_m, smys_pa, youngs_modulus_pa,
                          hardening_exponent)
    weight_in_air = None
    if submerged_weight_n_per_m is None:
        weight_in_air = submerged_weight(
            outer_diameter_m=outer_diameter_m, wall_thickness_m=wall_thickness_m,
            coating_thickness_m=coating_thickness_m,
            coating_density_kg_m3=coating_density_kg_m3, seawater_density_kg_m3=1e-12)
        submerged_weight_n_per_m = submerged_weight(
            outer_diameter_m=outer_diameter_m, wall_thickness_m=wall_thickness_m,
            coating_thickness_m=coating_thickness_m,
            coating_density_kg_m3=coating_density_kg_m3)
        if submerged_weight_n_per_m <= 0:
            raise ValueError("the empty pipe floats: give submerged_weight_n_per_m "
                             "(for example with concrete coating)")
    return SlayCase(section, float(submerged_weight_n_per_m), water_depth_m,
                    firing_line_height_m, stinger_radius_m, tension_n,
                    stinger_exit_angle_deg=stinger_exit_angle_deg,
                    weight_in_air_n_per_m=weight_in_air,
                    seabed_stiffness_n_per_m2=seabed_stiffness_n_per_m2)


def _horizontal_stinger_reaction(model: SlayModel, supports, state) -> float:
    """Sum of the horizontal components of the stinger contact forces, N.

    The contact force acts along the outward normal of the support curve (arc or
    rounded nose), which the beam solver computes for each node.
    """
    beam = StaticBeam(model.case.section, model._mesh(None), supports, model.case.tension_n)
    _, nx, _, _ = beam._gap(state.x, state.y)
    return float(np.sum(state.stinger_contact * nx))


def _solve(case: SlayCase, *, fine_m: float = 0.5, coarse_m: float = 4.0,
           contact_scale: float = 1.0) -> StaticSlayResult:
    model = SlayModel(case, fine_m=fine_m, coarse_m=coarse_m)
    if contact_scale != 1.0:
        model.supports = replace(
            model.supports,
            stinger_stiffness_n_per_m2=model.supports.stinger_stiffness_n_per_m2 * contact_scale)
    mesh, state = model.solve(None)
    section = case.section
    moments = np.concatenate([state.moment_start, state.moment_end[-1:]])  # sagging +
    strains = model.strains(state)
    s = mesh.s
    on_stinger = np.flatnonzero(state.stinger_contact > 0)
    on_seabed = np.flatnonzero(state.contact - state.stinger_contact > 0)
    warnings: list[str] = []
    if on_stinger.size == 0:
        raise BeamConvergenceError("the pipe does not rest on the stinger")
    last = int(on_stinger[-1])
    seabed_after = on_seabed[(on_seabed > last) & (state.y[on_seabed] < case.top_height_m / 2)]
    if seabed_after.size == 0:
        raise BeamConvergenceError("the pipe does not reach the seabed")
    td = int(seabed_after[0])
    above = s <= s[last] + model.bending_length * 3  # stinger plus the lift-off zone
    hog_i = int(np.argmin(np.where(above, strains, np.inf)))
    span = (np.arange(s.size) > last) & (np.arange(s.size) <= td + 20)
    sag_i = int(np.argmax(np.where(span, strains, -np.inf)))
    tip_strain = tip_moment = None
    lifts = None
    if case.stinger_exit_angle_deg is not None:
        tip_s = math.radians(case.stinger_exit_angle_deg) * case.stinger_radius_m
        tip_strain = float(-np.interp(tip_s, s, strains))  # hogging positive
        tip_moment = float(-np.interp(tip_s, s, moments))
        lifts = bool(s[last] < tip_s - 2 * fine_m)
        if not lifts:
            warnings.append("the pipe bears on the stinger tip: the tip strain governs "
                            "and depends on the nose and contact model")
    angle = model._lift_off_deg(state)
    horizontal = model.line.horizontal_tension_n
    residual = case.tension_n - _horizontal_stinger_reaction(model, model.supports, state) \
        - float(state.axial[-1])
    overbend = max(0.0, float(-strains[hog_i]))
    sagbend = max(0.0, float(strains[sag_i]))
    yield_strain = section.smys_pa / section.youngs_modulus_pa
    if max(overbend, sagbend) > yield_strain:
        warnings.append("bending strain exceeds SMYS/E: the pipe yields in bending")
    if angle > 80:
        warnings.append("departure angle above 80 deg: the stinger is close to vertical")
    return StaticSlayResult(
        overbend_strain=overbend,
        overbend_moment_nm=float(-moments[hog_i]),  # hogging positive
        tip_strain=tip_strain, tip_moment_nm=tip_moment,
        sagbend_strain=sagbend, sagbend_moment_nm=float(moments[sag_i]),
        sagbend_height_m=float(state.y[sag_i]),
        departure_angle_deg=angle,
        lift_off_arc_m=float(s[last]),
        touchdown_distance_m=float(state.x[td]),
        suspended_length_m=float(s[td] - s[last]),
        top_tension_n=float(case.tension_n),
        bottom_tension_n=float(state.axial[min(td, state.axial.size - 1)]),
        submerged_weight_n_per_m=case.submerged_weight_n_per_m,
        bending_length_m=model.bending_length,
        catenary_parameter_m=horizontal / case.submerged_weight_n_per_m,
        equilibrium_residual_n=float(residual),
        pipe_lifts_off_before_tip=lifts,
        iterations=int(state.iterations),
        warnings=tuple(warnings),
    )


def static_slay(*, outer_diameter_m: float, wall_thickness_m: float, smys_pa: float,
                water_depth_m: float, stinger_radius_m: float, tension_n: float,
                submerged_weight_n_per_m: float | None = None,
                coating_thickness_m: float = 0.0, coating_density_kg_m3: float = 0.0,
                stinger_exit_angle_deg: float | None = None,
                firing_line_height_m: float = 10.0,
                youngs_modulus_pa: float = 207e9,
                hardening_exponent: float | None = 25.0,
                seabed_stiffness_n_per_m2: float = 2.0e5) -> StaticSlayResult:
    """Static S-lay of a plain pipe: strains, moments, geometry and tensions.

    ``submerged_weight_n_per_m`` overrides the empty-pipe weight computed from
    the steel and coating. ``stinger_exit_angle_deg`` is the stinger tip angle
    below horizontal; None means a stinger longer than the pipe needs.
    ``hardening_exponent=None`` gives a linear-elastic pipe.
    """
    case = _case(outer_diameter_m=outer_diameter_m, wall_thickness_m=wall_thickness_m,
                 smys_pa=smys_pa, water_depth_m=water_depth_m,
                 stinger_radius_m=stinger_radius_m, tension_n=tension_n,
                 submerged_weight_n_per_m=submerged_weight_n_per_m,
                 coating_thickness_m=coating_thickness_m,
                 coating_density_kg_m3=coating_density_kg_m3,
                 stinger_exit_angle_deg=stinger_exit_angle_deg,
                 firing_line_height_m=firing_line_height_m,
                 youngs_modulus_pa=youngs_modulus_pa, hardening_exponent=hardening_exponent,
                 seabed_stiffness_n_per_m2=seabed_stiffness_n_per_m2)
    return _solve(case)


def required_tension(*, sagbend_strain_limit: float, overbend_strain_limit: float | None = None,
                     tension_upper_n: float | None = None, relative_tolerance: float = 1e-3,
                     **pipe) -> dict:
    """Smallest lay tension whose sagbend strain meets ``sagbend_strain_limit``.

    ``pipe`` takes the keyword arguments of :func:`static_slay` except
    ``tension_n``. The sagbend strain falls as tension rises, so the answer is
    bracketed and bisected. The overbend strain is set mainly by the stinger
    radius; when ``overbend_strain_limit`` is given it is checked at the answer
    and reported, not solved for.
    """
    _v.positive("sagbend_strain_limit", sagbend_strain_limit)
    _v.positive("relative_tolerance", relative_tolerance)
    if "tension_n" in pipe:
        raise TypeError("required_tension takes no tension_n")

    def run(t: float) -> StaticSlayResult:
        return static_slay(tension_n=t, **pipe)

    probe = _case(tension_n=1.0, **_case_keys(pipe))
    w = probe.submerged_weight_n_per_m
    low = w * probe.top_height_m * 1.02 + 1.0
    high = tension_upper_n if tension_upper_n is not None else low * 20
    low_result = None
    try:
        low_result = run(low)
    except (ValueError, BeamConvergenceError):
        low_result = None
    if low_result is not None and low_result.sagbend_strain <= sagbend_strain_limit:
        answer, result = low, low_result
    else:
        high_result = run(high)
        if high_result.sagbend_strain > sagbend_strain_limit:
            raise ValueError(f"the sagbend strain limit is not met at {high:.0f} N; "
                             "raise tension_upper_n")
        answer, result = high, high_result
        while (high - low) > relative_tolerance * high:
            mid = (low + high) / 2
            try:
                r = run(mid)
            except (ValueError, BeamConvergenceError):
                low = mid
                continue
            if r.sagbend_strain <= sagbend_strain_limit:
                high, answer, result = mid, mid, r
            else:
                low = mid
    out = {
        "tension_n": answer,
        "sagbend_strain": result.sagbend_strain,
        "sagbend_strain_limit": sagbend_strain_limit,
        "overbend_strain": result.overbend_strain,
        "overbend_strain_limit": overbend_strain_limit,
        "overbend_ok": (None if overbend_strain_limit is None
                        else result.overbend_strain <= overbend_strain_limit),
        "result": result.as_dict(),
    }
    if overbend_strain_limit is not None and not out["overbend_ok"]:
        out["warning"] = ("the overbend strain exceeds its limit at this tension; a larger "
                          "stinger radius is needed, tension hardly changes it")
    return out


def _case_keys(pipe: dict) -> dict:
    keys = ("outer_diameter_m", "wall_thickness_m", "smys_pa", "water_depth_m",
            "stinger_radius_m", "submerged_weight_n_per_m", "coating_thickness_m",
            "coating_density_kg_m3", "stinger_exit_angle_deg", "firing_line_height_m",
            "youngs_modulus_pa", "hardening_exponent", "seabed_stiffness_n_per_m2")
    defaults = {"submerged_weight_n_per_m": None, "coating_thickness_m": 0.0,
                "coating_density_kg_m3": 0.0, "stinger_exit_angle_deg": None,
                "firing_line_height_m": 10.0, "youngs_modulus_pa": 207e9,
                "hardening_exponent": 25.0, "seabed_stiffness_n_per_m2": 2.0e5}
    unknown = set(pipe) - set(keys)
    if unknown:
        raise TypeError(f"unknown arguments: {sorted(unknown)}")
    return {k: pipe.get(k, defaults.get(k)) for k in keys}


def convergence_table(*, fine_steps_m=(1.0, 0.5, 0.25), contact_scales=(0.1, 1.0, 10.0),
                      **case_args) -> list[dict]:
    """Strains against mesh size and stinger contact stiffness for one case."""
    case = _case(**{**_case_keys({k: v for k, v in case_args.items() if k != "tension_n"}),
                    "tension_n": case_args["tension_n"]})
    rows = []
    for fine in fine_steps_m:
        r = _solve(case, fine_m=fine)
        rows.append({"fine_m": fine, "contact_scale": 1.0,
                     "overbend_strain": r.overbend_strain, "sagbend_strain": r.sagbend_strain,
                     "touchdown_distance_m": r.touchdown_distance_m})
    for scale in contact_scales:
        if scale == 1.0:
            continue
        r = _solve(case, contact_scale=scale)
        rows.append({"fine_m": 0.5, "contact_scale": scale,
                     "overbend_strain": r.overbend_strain, "sagbend_strain": r.sagbend_strain,
                     "touchdown_distance_m": r.touchdown_distance_m})
    return rows


def strain_spread(*, tension_n: float, water_depth_m: float, step: float = 0.1,
                  **pipe) -> list[dict]:
    """Sagbend and overbend strain at the user's point and at +/- ``step`` in tension and depth."""
    _v.positive("step", step)
    if not step < 1:
        raise ValueError("step must be below 1")
    rows = []
    for ft in (1 - step, 1.0, 1 + step):
        for fd in (1 - step, 1.0, 1 + step):
            r = static_slay(tension_n=tension_n * ft, water_depth_m=water_depth_m * fd, **pipe)
            rows.append({"tension_n": tension_n * ft, "water_depth_m": water_depth_m * fd,
                         "sagbend_strain": r.sagbend_strain,
                         "overbend_strain": r.overbend_strain})
    return rows


# Lookup table: bare, empty API 5L line pipe (OD x wall in inches), grade X65
# (SMYS 65 ksi = 448.2 MPa), stinger radius 150 m, firing line 10 m above water.
# The sizes are catalogue dimensions; the strains are this solver's output
# (comparator class: archived-run, a regression record, not validation).
TABLE_SIZES_IN = ((8.625, 0.500), (12.75, 0.625), (16.0, 0.750), (24.0, 1.000))
TABLE_DEPTHS_M = (50.0, 100.0, 200.0, 500.0, 1000.0)
TABLE_TENSION_FACTORS = (1.5, 2.0, 3.0, 5.0)  # lay tension over the column weight
TABLE_SMYS_PA = 65_000 * 6894.757293168  # 65 ksi
TABLE_STINGER_RADIUS_M = 150.0
INCH_M = 0.0254


def strain_table(*, sizes_in=TABLE_SIZES_IN, depths_m=TABLE_DEPTHS_M,
                 tension_factors=TABLE_TENSION_FACTORS,
                 stinger_radius_m: float = TABLE_STINGER_RADIUS_M) -> list[dict]:
    """Overbend and sagbend strain against tension and depth for common sizes."""
    rows = []
    for od_in, wt_in in sizes_in:
        od, wt = od_in * INCH_M, wt_in * INCH_M
        w = submerged_weight(outer_diameter_m=od, wall_thickness_m=wt)
        w_air = submerged_weight(outer_diameter_m=od, wall_thickness_m=wt,
                                 seawater_density_kg_m3=1e-12)
        for depth in depths_m:
            for f in tension_factors:
                # column weight: submerged below the water, in air for the 10 m above
                tension = f * (w * depth + w_air * 10.0)
                r = static_slay(outer_diameter_m=od, wall_thickness_m=wt, smys_pa=TABLE_SMYS_PA,
                                water_depth_m=depth, stinger_radius_m=stinger_radius_m,
                                tension_n=tension)
                rows.append({
                    "od_in": od_in, "wall_in": wt_in, "water_depth_m": depth,
                    "tension_factor": f, "tension_kn": round(tension / 1e3, 3),
                    "submerged_weight_n_per_m": round(w, 3),
                    "overbend_strain_pct": round(100 * r.overbend_strain, 4),
                    "sagbend_strain_pct": round(100 * r.sagbend_strain, 4),
                    "departure_angle_deg": round(r.departure_angle_deg, 2),
                    "touchdown_distance_m": round(r.touchdown_distance_m, 1),
                })
    return rows


def _peak_strain(result: StaticSlayResult) -> float:
    """Largest of the overbend, tip (magnitude) and sagbend strains."""
    tip = 0.0 if result.tip_strain is None else abs(result.tip_strain)
    return max(result.overbend_strain, tip, result.sagbend_strain)


MAX_GRID_POINTS = 10_000  # each solve takes about 0.1 s


def first_passing_tension(*, strain_limit: float, lower_n: float, upper_n: float,
                          step_n: float, tolerance_n: float | None = None,
                          **pipe) -> StaticSlayResult | None:
    """First lay tension on an ascending grid whose peak strain meets the limit.

    The grid is ``lower_n + i * step_n`` for i = 0, 1, ..., with ``upper_n``
    as the last point. The peak strain is the largest of the overbend, tip
    (magnitude) and sagbend strains, so unlike :func:`required_tension` the
    overbend and tip count too. No monotonicity is assumed; a pass band
    narrower than ``step_n`` can be missed. Only when ``tolerance_n`` is given
    is the first fail/pass interval bisected to it, keeping the passing side;
    without it the answer is a grid point. None means no grid point passed.
    Solver errors propagate. ``pipe`` takes the keyword arguments of
    :func:`static_slay` except ``tension_n``.

    Accepted domain (``digitalmodel.common.validate``): strain limit, bounds,
    step and tolerance finite and positive, ``lower_n <= upper_n``, at most
    10,000 grid points.
    """
    limit = _v.positive("strain_limit", strain_limit)
    lo = _v.positive("lower_n", lower_n)
    hi = _v.positive("upper_n", upper_n)
    step = _v.positive("step_n", step_n)
    tol = None if tolerance_n is None else _v.positive("tolerance_n", tolerance_n)
    if "tension_n" in pipe:
        raise TypeError("first_passing_tension takes no tension_n")
    if lo > hi:
        raise ValueError("lower_n must not exceed upper_n")
    count = math.ceil((hi - lo) / step) + 1
    if lo + step <= lo or count > MAX_GRID_POINTS:
        raise ValueError(f"step_n gives more than {MAX_GRID_POINTS} grid points")
    failed = None
    for i in range(count):
        result = static_slay(tension_n=min(lo + i * step, hi), **pipe)
        if _peak_strain(result) <= limit:
            if tol is not None and failed is not None:
                while result.top_tension_n - failed > tol:
                    mid = failed + (result.top_tension_n - failed) / 2
                    if not failed < mid < result.top_tension_n:
                        raise ValueError("tolerance_n is below floating-point resolution")
                    trial = static_slay(tension_n=mid, **pipe)
                    if _peak_strain(trial) <= limit:
                        result = trial
                    else:
                        failed = mid
            return result
        failed = result.top_tension_n
    return None


@dataclass(frozen=True)
class StrainLookup:
    """Results keyed by (water depth m, lay tension N), with the peak-strain range."""

    rows: dict
    minimum_peak_strain: float
    maximum_peak_strain: float


def strain_lookup(*, water_depth_m: float, tension_n: float, depths_m, tensions_n,
                  **pipe) -> StrainLookup:
    """Solve every depth x tension pair; the user's own point is always included.

    ``depths_m`` and ``tensions_n`` are one-dimensional iterables (empty is
    allowed). The peak strain is the largest of overbend, tip magnitude and
    sagbend. ``pipe`` takes the other keyword arguments of :func:`static_slay`.

    Accepted domain (``digitalmodel.common.validate``): the user's depth and
    tension finite and positive; axis values finite and positive
    (``finite_values``); booleans, masked, missing, complex, date and text
    values are refused.
    """
    depths = {_v.positive("water_depth_m", water_depth_m)}
    tensions = {_v.positive("tension_n", tension_n)}
    for name, axis, points in (("depths_m", depths_m, depths),
                               ("tensions_n", tensions_n, tensions)):
        if isinstance(axis, (str, bytes, bytearray, memoryview)) or not isinstance(
                axis, Iterable):
            raise TypeError(f"{name} must be an iterable of numbers")
        values = _v.finite_values(name, axis if isinstance(axis, np.ndarray) else tuple(axis))
        if values.ndim != 1 or np.any(values <= 0):
            raise ValueError(f"{name} must be a one-dimensional axis of positive values")
        points.update(float(v) for v in values.tolist())
    rows = {(d, t): static_slay(water_depth_m=d, tension_n=t, **pipe)
            for d in sorted(depths) for t in sorted(tensions)}
    peaks = [_peak_strain(r) for r in rows.values()]
    return StrainLookup(rows, min(peaks), max(peaks))
