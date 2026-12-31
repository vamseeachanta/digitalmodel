# ABOUTME: Feasibility screen of a four-column semisubmersible from its geometry: upright
# ABOUTME: hydrostatics, free-surface correction, ballast balance and one compartment flooded
"""Semisubmersible stability from geometry, intact and with one compartment flooded (#5464).

A screening engine for concept feasibility, built on the geometric hydrostatics that the
package already has (:mod:`compartment_flooding`, :mod:`heeled_hydrostatics`). It adds the
column-and-pontoon geometry, the tank bookkeeping and one report:

* The hull is four rectangular columns on a ring pontoon or on twin pontoons, assembled from
  non-overlapping boxes. Columns stand on the pontoons; the pontoon top is ``pontoon_height_m``
  above the keel. Hull frame: x forward, y to port, z up from the keel, origin on the centre
  of the column pattern at the keel.
* **Upright:** displacement at the given draft, waterplane area, centre of buoyancy and the
  transverse and longitudinal metacentric heights, ``GM = KB + I / V - KG - FSC``, with the
  free-surface correction ``FSC = sum(rho_t i_t) / Delta`` of each slack tank
  (``i_t = l b^3 / 12`` of its rectangular free surface).
* **Ballast balance:** water needed to reach the draft, ``Delta - W``, against the usable tank
  volume, also with each tank unavailable in turn; the worst one is reported. All tanks are
  filled to the same fraction of their usable height; their water sets the condition's G.
* **One compartment flooded:** lost-buoyancy equilibrium found at the actual heel by
  :func:`compartment_flooding.damaged_stability` (geometry clipped at each heel, free trim),
  reported as heel, draft at the column-pattern centre, trim and damaged GM. The small-angle
  value from the added-weight method, ``tan(phi) = w y_f / (Delta' GM')``, is reported beside
  it, and a note is raised when the two heels differ by more than 5 %.

Sources: the hydrostatic relations (KB, BM = I/V, free-surface correction, lost buoyancy and
added weight) are those of SNAME, Principles of Naval Architecture, Vol. I, Ch. II and III. The
wall-sided relation used for the closed-form box check is from the same text.

Limits, stated in every result: rectangular columns and pontoons, no braces, no deck box in
the buoyancy; G on the centreline (a ballast TCG is reported, not applied); one compartment
open to the sea at a time, with its permeability; quasi-static equilibrium in calm water, no
wind heeling moment. No class rule or criterion is applied or claimed as satisfied.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field, fields
from typing import Mapping, Optional, Sequence

import numpy as np

from digitalmodel.common.workflow_inputs import refuse_unknown_keys

from .compartment_flooding import (ClosedBody, Compartment, added_weight_equilibrium_from_geometry,
                                   box_body, damaged_stability, float_damaged)
from .heeled_hydrostatics import RHO_SEAWATER_T_M3
from .mesh_geometry import MeshContractError
from .hull_fixtures import box_mesh

SMALL_ANGLE_NOTE_FRACTION = 0.05  # #5464: say when the small-angle heel differs by more than 5 %
_SWEEP_LIMITS_DEG = (30.0, 20.0, 15.0, 10.0, 6.0, 3.0)

METHOD = ("Upright: geometric hydrostatics of the column and pontoon boxes at the given draft; "
          "GM = KB + I/V - KG - FSC with FSC = sum(rho_t l b^3/12)/Delta for slack tanks. "
          "Flooded: lost-buoyancy equilibrium solved at the actual heel with free trim "
          "(compartment_flooding.damaged_stability); small-angle added-weight heel "
          "tan(phi) = w y_f / (Delta' GM') reported beside it.")
SOURCE = ("SNAME, Principles of Naval Architecture, Vol. I, Ch. II (intact stability) and Ch. III "
          "(subdivision and damaged stability).")
LIMITS = (
    "Feasibility screen only; no class rule or criterion is applied or claimed as satisfied.",
    "Four rectangular columns on a ring or twin rectangular pontoons; no braces, deck box or "
    "appurtenances in the buoyancy.",
    "Draft between the pontoon top and the column top.",
    "G on the centreline; a transverse offset of the ballast is reported, not applied.",
    "One compartment open to the sea at a time; calm water, quasi-static, no wind moment.",
    "Tanks are rectangular boxes; their free surface is taken at the upright fill level.",
)


def _require(name: str, value, *, positive: bool = True) -> float:
    if value is None:
        raise ValueError(f"missing input: {name}")
    if isinstance(value, (bool, np.bool_)):
        raise ValueError(f"{name} must be numeric")
    v = float(value)
    if not math.isfinite(v) or (positive and v <= 0.0):
        raise ValueError(f"{name} must be finite{' and positive' if positive else ''}, got {value!r}")
    return v


def _range(name: str, rng) -> tuple[float, float]:
    if rng is None:
        raise ValueError(f"missing input: {name}")
    a, b = (float(rng[0]), float(rng[1]))
    if not (math.isfinite(a) and math.isfinite(b)) or not b > a:
        raise ValueError(f"{name} must be a finite increasing pair, got {rng!r}")
    return a, b


@dataclass(frozen=True)
class Tank:
    """A rectangular ballast tank in the hull frame; ``usable_fraction`` of its height is usable."""

    name: str
    x_m: tuple[float, float]
    y_m: tuple[float, float]
    z_m: tuple[float, float]
    usable_fraction: float = 1.0
    density_t_m3: float = RHO_SEAWATER_T_M3

    def __post_init__(self) -> None:
        for axis in ("x_m", "y_m", "z_m"):
            object.__setattr__(self, axis, _range(f"tank {self.name!r} {axis}", getattr(self, axis)))
        if not 0.0 < float(self.usable_fraction) <= 1.0:
            raise ValueError(f"tank {self.name!r}: usable_fraction must be in (0, 1]")
        _require(f"tank {self.name!r} density_t_m3", self.density_t_m3)

    @property
    def plan_area_m2(self) -> float:
        return (self.x_m[1] - self.x_m[0]) * (self.y_m[1] - self.y_m[0])

    @property
    def usable_volume_m3(self) -> float:
        return self.plan_area_m2 * (self.z_m[1] - self.z_m[0]) * self.usable_fraction


@dataclass(frozen=True)
class FloodedSpace:
    """A rectangular compartment that may be open to the sea, with its permeability."""

    name: str
    x_m: tuple[float, float]
    y_m: tuple[float, float]
    z_m: tuple[float, float]
    permeability: float = 0.95

    def __post_init__(self) -> None:
        for axis in ("x_m", "y_m", "z_m"):
            object.__setattr__(self, axis, _range(f"compartment {self.name!r} {axis}", getattr(self, axis)))

    def compartment(self) -> Compartment:
        return Compartment(self.name, box_body(self.x_m, self.y_m, self.z_m), self.permeability)


@dataclass(frozen=True)
class SemiInput:
    """Four-column semisubmersible: geometry, condition and spaces (metres, tonnes).

    ``weight_t`` and ``kg_m`` / ``lcg_m`` are the condition without ballast water; the
    ballast needed to reach ``draft_m`` is found and added to the tanks.
    """

    pontoon: str
    column_length_m: float
    column_width_m: float
    column_spacing_long_m: float
    column_spacing_trans_m: float
    column_top_m: float
    pontoon_width_m: float
    pontoon_height_m: float
    draft_m: float
    weight_t: float
    kg_m: float
    lcg_m: float = 0.0
    tanks: tuple[Tank, ...] = ()
    compartments: tuple[FloodedSpace, ...] = ()
    rho_t_m3: float = RHO_SEAWATER_T_M3

    def __post_init__(self) -> None:
        if self.pontoon not in ("ring", "twin"):
            raise ValueError(f"pontoon must be 'ring' or 'twin', got {self.pontoon!r}")
        for name in ("column_length_m", "column_width_m", "column_spacing_long_m",
                     "column_spacing_trans_m", "column_top_m", "pontoon_width_m",
                     "pontoon_height_m", "draft_m", "weight_t", "kg_m", "rho_t_m3"):
            object.__setattr__(self, name, _require(name, getattr(self, name)))
        object.__setattr__(self, "lcg_m", _require("lcg_m", self.lcg_m, positive=False))
        if self.column_width_m > self.pontoon_width_m:
            raise ValueError("column_width_m must not exceed pontoon_width_m: columns stand on "
                             "the pontoons")
        if self.column_spacing_trans_m <= self.pontoon_width_m:
            raise ValueError("column_spacing_trans_m must exceed pontoon_width_m")
        if self.column_spacing_long_m <= self.column_length_m:
            raise ValueError("column_spacing_long_m must exceed column_length_m")
        if self.pontoon == "ring" and self.column_spacing_long_m <= self.pontoon_width_m:
            raise ValueError("column_spacing_long_m must exceed pontoon_width_m: the ring's cross "
                             "pontoons would overlap")
        if not self.pontoon_height_m < self.draft_m < self.column_top_m:
            raise ValueError("draft_m must lie between pontoon_height_m and column_top_m")
        object.__setattr__(self, "tanks", tuple(self.tanks))
        object.__setattr__(self, "compartments", tuple(self.compartments))
        names = [t.name for t in self.tanks]
        if len(set(names)) != len(names):
            raise ValueError("tank names must be unique")
        if len({c.name for c in self.compartments}) != len(self.compartments):
            raise ValueError("compartment names must be unique")
        self._check_spaces()

    def _check_spaces(self) -> None:
        """Sum intersections with the disjoint hull boxes, allowing shared faces."""
        def overlap(a, b):
            return math.prod(max(0.0, min(hi, end) - max(lo, start))
                             for (lo, hi), (start, end) in zip(a, b))

        boxes = self.boxes()
        tanks = []
        for space in (*self.tanks, *self.compartments):
            bounds = space.x_m, space.y_m, space.z_m
            inside = math.fsum(overlap(bounds, box) for box in boxes)
            if not math.isclose(inside, overlap(bounds, bounds), rel_tol=1e-12):
                raise ValueError(f"space {space.name!r} extends outside the hull")
            if isinstance(space, Tank):
                for name, other in tanks:
                    if overlap(bounds, other) > 0:
                        raise ValueError(f"tanks {space.name!r} and {name!r} overlap")
                tanks.append((space.name, bounds))
            elif any(overlap(bounds, other) > 0 for _, other in tanks):
                raise ValueError(f"compartment {space.name!r} overlaps a ballast tank")

    @classmethod
    def from_dict(cls, data: Mapping) -> "SemiInput":
        """Build from plain data; a missing required input is refused by name."""
        refuse_unknown_keys("semi", data, (f.name for f in fields(cls)))
        required = ("pontoon", "column_length_m", "column_width_m", "column_spacing_long_m",
                    "column_spacing_trans_m", "column_top_m", "pontoon_width_m",
                    "pontoon_height_m", "draft_m", "weight_t", "kg_m")
        for name in required:
            if data.get(name) is None:
                raise ValueError(f"missing input: {name}")
        tanks = tuple(Tank(**t) for t in data.get("tanks", ()))
        comps = tuple(FloodedSpace(**c) for c in data.get("compartments", ()))
        extra = {k: data[k] for k in ("lcg_m", "rho_t_m3") if data.get(k) is not None}
        return cls(**{k: data[k] for k in required}, tanks=tanks, compartments=comps, **extra)

    # -- geometry ---------------------------------------------------------------------------
    def boxes(self) -> list[tuple[tuple[float, float], tuple[float, float], tuple[float, float]]]:
        """Non-overlapping hull boxes: pontoons from the keel, columns on top of them."""
        lc, bc = self.column_length_m, self.column_width_m
        sl, st = self.column_spacing_long_m, self.column_spacing_trans_m
        wp, hp, top = self.pontoon_width_m, self.pontoon_height_m, self.column_top_m
        x_end = 0.5 * sl + 0.5 * lc
        out = []
        for ys in (-0.5 * st, 0.5 * st):
            out.append(((-x_end, x_end), (ys - 0.5 * wp, ys + 0.5 * wp), (0.0, hp)))
        if self.pontoon == "ring":
            y_in = 0.5 * st - 0.5 * wp
            for xs in (-0.5 * sl, 0.5 * sl):
                out.append(((xs - 0.5 * wp, xs + 0.5 * wp), (-y_in, y_in), (0.0, hp)))
        for xs in (-0.5 * sl, 0.5 * sl):
            for ys in (-0.5 * st, 0.5 * st):
                out.append(((xs - 0.5 * lc, xs + 0.5 * lc), (ys - 0.5 * bc, ys + 0.5 * bc),
                            (hp, top)))
        return out

    def hull_body(self) -> ClosedBody:
        verts, faces = [], []
        base = 0
        for (x0, x1), (y0, y1), (z0, z1) in self.boxes():
            v, f = box_mesh(x1 - x0, y1 - y0, z1 - z0)
            verts.append(v + np.array([0.5 * (x0 + x1), 0.5 * (y0 + y1), z0]))
            faces.append(f + base)
            base += v.shape[0]
        return ClosedBody(np.vstack(verts), np.vstack(faces))

    @property
    def x_ap(self) -> float:
        return -(0.5 * self.column_spacing_long_m + 0.5 * self.column_length_m)

    @property
    def length_m(self) -> float:
        return self.column_spacing_long_m + self.column_length_m


@dataclass(frozen=True)
class BallastBalance:
    required_t: float
    usable_t: float
    worst_unavailable_tank: Optional[str]
    usable_with_one_unavailable_t: float
    margin_with_one_unavailable_t: float
    fill_fraction: float
    sufficient_with_one_unavailable: bool
    ballast_kg_m: Optional[float]
    ballast_lcg_m: Optional[float]
    ballast_tcg_m: Optional[float]


@dataclass(frozen=True)
class FloodedResult:
    """One compartment open to the sea.

    ``equilibrium_heel_deg`` is positive to starboard, negative to port; ``draft_m`` is the
    draft at the centre of the column pattern on the centreline; ``gm_damaged_m`` is the
    transverse metacentric height at the equilibrium (lost-buoyancy basis). ``None`` values
    mean no equilibrium was found within ``swept_to_deg``; ``note`` says why.
    """

    compartment: str
    permeability: float
    equilibrium_heel_deg: Optional[float]
    draft_m: Optional[float]
    trim_by_stern_m: Optional[float]
    gm_damaged_m: float
    flooded_volume_m3: float
    small_angle_heel_deg: Optional[float]
    small_angle_differs_more_than_5pct: Optional[bool]
    swept_to_deg: float
    note: str


@dataclass(frozen=True)
class SemiStabilityResult:
    displacement_t: float
    volume_m3: float
    waterplane_area_m2: float
    kb_m: float
    lcb_m: float
    bm_trans_m: float
    bm_long_m: float
    kg_m: float
    free_surface_correction_m: float
    free_surface_correction_long_m: float
    gm_trans_m: float
    gm_long_m: float
    ballast: BallastBalance
    flooded: tuple[FloodedResult, ...]
    method: str = METHOD
    source: str = SOURCE
    limits: tuple[str, ...] = LIMITS
    notes: tuple[str, ...] = field(default=())


def ballast_balance(semi: SemiInput, displacement_t: float) -> BallastBalance:
    """Reserve with one tank unavailable. Negative ballast gives a weight deficit in tonnes."""
    displacement_t = _require("displacement_t", displacement_t)
    required = displacement_t - semi.weight_t
    usable = [t.usable_volume_m3 * t.density_t_m3 for t in semi.tanks]
    total = math.fsum(usable)
    if semi.tanks:
        without = [(total - u, t.name) for u, t in zip(usable, semi.tanks)]
        remaining, worst = min(without)
    else:
        remaining, worst = 0.0, None
    # Subtracting the light weight from displacement loses precision on the
    # displacement scale. A few ulps can switch a full or empty tank to slack.
    boundary = min((0.0, remaining, total), key=lambda mass: abs(required - mass))
    if abs(required - boundary) <= 4 * math.ulp(displacement_t):
        required = boundary
    margin = remaining - required if required >= 0.0 else required
    fill = required / total if total > 0.0 and required > 0.0 else 0.0
    kg = lcg = tcg = None
    if required > 0.0 and 0.0 < fill <= 1.0:
        moments = np.zeros(3)
        for t, u in zip(semi.tanks, usable):
            h = (t.z_m[1] - t.z_m[0]) * t.usable_fraction * fill
            centre = np.array([0.5 * sum(t.x_m), 0.5 * sum(t.y_m), t.z_m[0] + 0.5 * h])
            moments += u * fill * centre
        lcg, tcg, kg = (float(c) for c in moments / required)
    return BallastBalance(
        required_t=required, usable_t=total, worst_unavailable_tank=worst,
        usable_with_one_unavailable_t=remaining, margin_with_one_unavailable_t=margin,
        fill_fraction=fill, sufficient_with_one_unavailable=margin >= 0.0,
        ballast_kg_m=kg, ballast_lcg_m=lcg, ballast_tcg_m=tcg)


def free_surface_correction(semi: SemiInput, fill_fraction: float,
                            displacement_t: float) -> tuple[float, float]:
    """Transverse and longitudinal corrections, metres, over the slack tanks.

    Transverse ``sum(rho_t l b^3 / 12) / Delta`` and longitudinal ``sum(rho_t b l^3 / 12) /
    Delta`` (``l`` along x, ``b`` along y). A tank is slack while its water stands below the
    tank top: ``0 < fill_fraction x usable_fraction < 1``, so a tank full to its usable height
    keeps its free surface.
    """
    trans = long = 0.0
    if fill_fraction > 1.0:
        return trans, long  # the ballast does not fit; no ballast is added
    for t in semi.tanks:
        if 0.0 < fill_fraction * t.usable_fraction < 1.0:
            length, breadth = t.x_m[1] - t.x_m[0], t.y_m[1] - t.y_m[0]
            trans += t.density_t_m3 * length * breadth ** 3 / 12.0
            long += t.density_t_m3 * breadth * length ** 3 / 12.0
    return trans / displacement_t, long / displacement_t


def flooded_equilibrium(hull, space: FloodedSpace, displacement_t: float, *, lcg_from_ap_m: float,
                        kg_fluid_m: float, x_ap: float, lpp: float,
                        rho_t_m3: float = RHO_SEAWATER_T_M3,
                        max_heels_deg: Sequence[float] = _SWEEP_LIMITS_DEG,
                        kg_fluid_long_m: Optional[float] = None,
                        ) -> FloodedResult:
    """One compartment open to the sea: equilibrium at the actual heel and the small-angle value.

    ``kg_fluid_m`` carries the transverse free-surface correction (heel); ``kg_fluid_long_m``
    the longitudinal one (trim, #6198), defaulting to ``kg_fluid_m``.

    The heel sweep (0.5 deg steps) is shortened when, at a large heel, the free-trim
    equilibrium has no stable solution (a pontoon or column end leaving the water); the
    range actually swept is reported.
    """
    comp = space.compartment()
    kw = dict(x_ap=x_ap, lpp=lpp, rho_t_m3=rho_t_m3)
    kg_long = kg_fluid_m if kg_fluid_long_m is None else kg_fluid_long_m
    res, swept, last_error = None, None, None
    for limit in max_heels_deg:
        heels = tuple(float(h) for h in np.arange(0.0, float(limit) + 1e-9, 0.5))
        try:
            res = damaged_stability(hull, [comp], displacement_t, lcg_m=lcg_from_ap_m,
                                    kg_fluid_m=kg_fluid_m, kg_fluid_long_m=kg_long,
                                    heel_deg=heels, **kw)
        except MeshContractError as error:
            last_error = error
            continue
        swept = float(limit)
        break
    if res is None:
        # Near upright the damaged condition has no stable free-trim position (a negative
        # damaged longitudinal GM, for example). Report the fixed-trim upright values.
        fixed = float_damaged(hull, [comp], displacement_t, 0.0, lcg_m=lcg_from_ap_m,
                              vcg_m=kg_fluid_m, free_trim=False, **kw)
        gm_long = fixed.i_long_m4 / fixed.volume_m3 + float(
            fixed.plane_normal @ (fixed.buoyancy_centre - np.array([fixed.g_m[0], 0.0, kg_long])))
        return FloodedResult(
            compartment=space.name, permeability=comp.permeability, equilibrium_heel_deg=None,
            draft_m=None, trim_by_stern_m=None, gm_damaged_m=fixed.gm_m(kg_fluid_m),
            flooded_volume_m3=sum(v for _, v in fixed.flooded_m3), small_angle_heel_deg=None,
            small_angle_differs_more_than_5pct=None, swept_to_deg=0.0,
            note=("not solved: the damaged condition has no stable free-trim equilibrium near "
                  f"upright (damaged GM_L at level trim {gm_long:.3f} m; {last_error})"))
    eq = res.equilibrium
    aw = added_weight_equilibrium_from_geometry(hull, [comp], displacement_t, lcg_m=lcg_from_ap_m,
                                                kg_fluid_m=kg_fluid_m, **kw)
    w = sum(fc.floodwater_t(rho_t_m3) for fc in aw.floodwater)
    y_f = (sum(fc.floodwater_t(rho_t_m3) * fc.tcg_m for fc in aw.floodwater) / w) if w > 0 else 0.0
    small = None
    if aw.gm_added_weight_m > 0.0:
        small = math.degrees(math.atan(abs(w * y_f) / (aw.displacement_aw_t * aw.gm_added_weight_m)))
    flooded = sum(v for _, v in (eq or res.positions[0]).flooded_m3)
    if eq is None:
        note = (f"no equilibrium within the swept heel of {swept:g} deg: the righting arm stays "
                "negative")
        differs = None
    else:
        actual = abs(res.equilibrium_heel_deg)
        differs = None if small is None else (
            abs(small - actual) > SMALL_ANGLE_NOTE_FRACTION * max(actual, 1e-9) and actual > 1e-6)
        note = ("the small-angle heel differs from the heel solved at the actual angle by more "
                "than 5 %" if differs else "the small-angle heel is within 5 % of the solved heel"
                if small is not None else "the added-weight GM is not positive; no small-angle heel")
    return FloodedResult(
        compartment=space.name, permeability=comp.permeability,
        equilibrium_heel_deg=None if eq is None else res.side * res.equilibrium_heel_deg,
        draft_m=None if eq is None else eq.draft_mid_m,
        trim_by_stern_m=None if eq is None else eq.trim_by_stern_m,
        gm_damaged_m=res.gm_m, flooded_volume_m3=flooded,
        small_angle_heel_deg=small, small_angle_differs_more_than_5pct=differs,
        swept_to_deg=swept, note=note)


def semisub_stability(semi: SemiInput) -> SemiStabilityResult:
    """Upright hydrostatics, ballast balance and each listed compartment flooded in turn."""
    hull = semi.hull_body()
    rho = semi.rho_t_m3
    # Displacement at the stated level draft; the geometric float below must return that draft.
    level = box_volume_below(semi, semi.draft_m)
    disp = rho * level
    notes = []
    ballast = ballast_balance(semi, disp)
    if ballast.required_t < 0.0:
        notes.append(f"the weight exceeds the displacement at the draft by {-ballast.required_t:.1f} t; "
                     "no ballast is added and the upright figures are for the stated draft")
    if ballast.required_t > ballast.usable_t:
        notes.append("the tanks cannot hold the ballast needed for the draft")
    kg, lcg = semi.kg_m, semi.lcg_m
    if ballast.ballast_kg_m is not None:
        kg = (semi.weight_t * semi.kg_m + ballast.required_t * ballast.ballast_kg_m) / disp
        lcg = (semi.weight_t * semi.lcg_m + ballast.required_t * ballast.ballast_lcg_m) / disp
        if abs(ballast.ballast_tcg_m) > 1e-9:
            notes.append(f"the ballast TCG is {ballast.ballast_tcg_m:+.3f} m; G is kept on the "
                         "centreline (stated limit)")
    fsc, fsc_long = free_surface_correction(semi, ballast.fill_fraction, disp)
    pos = float_damaged(hull, (), disp, 0.0, lcg_m=lcg - semi.x_ap, vcg_m=kg,
                        trim_vcg_m=kg + fsc_long, x_ap=semi.x_ap,
                        lpp=semi.length_m, rho_t_m3=rho)
    if abs(pos.draft_mid_m - semi.draft_m) > 1e-3 + abs(pos.trim_by_stern_m):
        notes.append(f"the condition floats at {pos.draft_mid_m:.3f} m at the column centre, "
                     f"trimmed {pos.trim_by_stern_m:.3f} m by the stern")
    v = pos.volume_m3
    kb = float(pos.buoyancy_centre[2])
    bm_t, bm_l = pos.i_trans_m4 / v, pos.i_long_m4 / v
    # GM at the solved waterplane: I / V + n . (B - G). At level trim n . (B - G) = KB - KG; when
    # trimmed, KB - KG is n . (B - G) cos(trim), which overstated GM with B below G (review
    # note on website #455, PRO-166).
    b_minus_g = float(pos.plane_normal @ (pos.buoyancy_centre - pos.g_m))
    if abs(pos.trim_angle_deg) > 0.01:
        end = "stern" if pos.trim_by_stern_m > 0 else "head"
        notes.append(f"the intact condition is trimmed {abs(pos.trim_by_stern_m):.3f} m by the {end} "
                     f"({abs(pos.trim_angle_deg):.2f} deg); GM and BM are taken at that waterplane")
    flooded = tuple(
        flooded_equilibrium(hull, space, disp, lcg_from_ap_m=lcg - semi.x_ap, kg_fluid_m=kg + fsc,
                            kg_fluid_long_m=kg + fsc_long, x_ap=semi.x_ap, lpp=semi.length_m,
                            rho_t_m3=rho)
        for space in semi.compartments)
    return SemiStabilityResult(
        displacement_t=disp, volume_m3=v, waterplane_area_m2=pos.waterplane_area_m2, kb_m=kb,
        lcb_m=float(pos.buoyancy_centre[0]), bm_trans_m=bm_t, bm_long_m=bm_l, kg_m=kg,
        free_surface_correction_m=fsc, free_surface_correction_long_m=fsc_long,
        gm_trans_m=bm_t + b_minus_g - fsc, gm_long_m=bm_l + b_minus_g - fsc_long, ballast=ballast, flooded=flooded, notes=tuple(notes))


def box_volume_below(semi: SemiInput, draft_m: float) -> float:
    """Displaced volume of the hull boxes below a level waterline at ``draft_m``."""
    return math.fsum((x1 - x0) * (y1 - y0) * max(0.0, min(z1, draft_m) - z0)
                     for (x0, x1), (y0, y1), (z0, z1) in semi.boxes())


# Invented proportions for the example and the tests; not a real unit.
EXAMPLE_INPUT = {
    "pontoon": "ring",
    "column_length_m": 12.0, "column_width_m": 12.0,
    "column_spacing_long_m": 60.0, "column_spacing_trans_m": 60.0,
    "column_top_m": 36.0, "pontoon_width_m": 12.0, "pontoon_height_m": 8.0,
    "draft_m": 20.0, "weight_t": 23000.0, "kg_m": 24.0, "lcg_m": 0.0,
    # Four tanks in each side pontoon, 16 m x 11 m x 7 m, 98 % usable.
    "tanks": [
        {"name": f"pontoon {side} {n}", "x_m": (x0, x0 + 16.0), "y_m": (y - 5.5, y + 5.5),
         "z_m": (0.5, 7.5), "usable_fraction": 0.98}
        for side, y in (("port", 30.0), ("starboard", -30.0))
        for n, x0 in enumerate((-35.0, -17.0, 1.0, 19.0), start=1)
    ],
    "compartments": [
        {"name": "port pontoon, mid-length void", "x_m": (-1.0, 1.0), "y_m": (24.0, 36.0),
         "z_m": (0.0, 8.0), "permeability": 0.95},
    ],
}
