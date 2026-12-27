"""Benchmark structures run through several wind bases (issue #4974, phase 2).

Four structures: a steel stack, a pipe-rack bay, a moored ship and a jacket
topsides block. Each structure is a set of :class:`Element` areas. For every
basis each element goes through the phase 1 runner
(:func:`~digitalmodel.wind.comparison.evaluate_basis`) and the forces are summed.

The total is then split into steps, so that the spread can be assigned::

    F = F0 x [averaging and gust] x [height profile] x [air density]
           x [force coefficient] x [shielding]

``F0`` is the sum of ``0.5 rho0 U_design^2 A`` at a nominal ``rho0``. The averaging conversion
and the gust factor form one step because codes divide the same gust between
them in different ways (EN: 10 min mean with a large factor; ASCE: 3 s gust
with a factor near 1). The multipliers telescope: their product is ``F / F0``
exactly. The share of a step in the spread is ``ln(m_max / m_min)`` over
``ln(F_max / F_min)`` for the two governing bases; shares sum to 1 and a
negative share means the step narrows the gap. For a structure of several
elements the split depends slightly on the order above.

Geometry, mass and design wind are inputs of the benchmark. Code numbers come
from the register. Results are nominal wind forces before load factors.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field, replace
from typing import Callable, Mapping, Sequence

from digitalmodel.wind import coefficients as co
from digitalmodel.wind.averaging import FroyaTypeModel, GustCurveModel, period_seconds
from digitalmodel.wind.comparison import CylinderStructure, DesignWind, WindBasis, evaluate_basis
from digitalmodel.wind.crosswind import CrossWindResponse, en1991_crosswind
from digitalmodel.wind.gust import (
    asce7_flexible_gust_factor,
    en1991_aerodynamic_decrement,
    en1991_cscd,
)
from digitalmodel.wind.profiles import PowerLawProfile
from digitalmodel.wind.sources import Register, as_number, load_register
from digitalmodel.wind.table import ResultsTable

KNOT = 1852.0 / 3600.0  #: m/s per knot (definition)
RHO0 = 1.225  #: kg/m3, nominal density that normalises F0; it cancels out of every result

GUST, PROFILE, DENSITY, COEFFICIENT, SHIELDING = STEPS = (
    "averaging and gust",
    "height profile",
    "air density",
    "force coefficient",
    "shielding",
)


@dataclass(frozen=True)
class Element:
    """One projected area, evaluated at ``height`` (or at ``top`` where a code says so)."""

    name: str
    height: float
    projected_area: float
    top: float | None = None
    diameter: float | None = None  #: round member; ``None`` for flat-sided
    plane: int = 0  #: 0 is the windward plane
    solidity: float | None = None  #: of the plane the element belongs to
    distance: float = 0.0  #: downwind distance from the windward plane


@dataclass(frozen=True)
class BenchmarkBasis:
    """A named basis: for each element, the phase 1 ``WindBasis`` and evaluation height."""

    name: str
    build: Callable[[Element], tuple[WindBasis, float]]
    note: str = ""


@dataclass(frozen=True)
class CaseResult:
    title: str
    design: DesignWind
    table: ResultsTable
    multipliers: Mapping[str, Mapping[str, float]]  #: basis -> step -> multiplier
    shares: Mapping[str, float]  #: step -> share of ln(F_max/F_min)
    max_basis: str
    min_basis: str
    ratio: float

    @property
    def governing_step(self) -> str:
        """The step with the largest share of the spread."""
        return max(self.shares, key=lambda k: self.shares[k])

    def step_range(self, step: str) -> float:
        """max/min of one step multiplier over all bases."""
        values = [m[step] for m in self.multipliers.values()]
        return max(values) / min(values)


def _factor_step(name: str) -> str:
    return SHIELDING if name == "shielding" else GUST


def run_case(title: str, bases: Sequence[BenchmarkBasis], design: DesignWind,
             elements: Sequence[Element], *, include_moment: bool = True) -> CaseResult:
    """Force per basis, step multipliers and the spread between the bases."""
    rows, multipliers = [], {}
    columns = ["period_s", "F_kN"]
    if include_moment:
        columns.append("M_base_kNm")
    for plan in bases:
        stages = [0.0] * (len(STEPS) + 1)
        moment = 0.0
        period = None
        for element in elements:
            basis, height = plan.build(element)
            row = evaluate_basis(basis, design, replace(element, height=height))
            group = {GUST: (row["U_ref_m_s"] / design.speed) ** 2,
                     PROFILE: (row["U_z_m_s"] / row["U_ref_m_s"]) ** 2,
                     DENSITY: as_number(basis.rho, "rho") / RHO0,
                     COEFFICIENT: as_number(basis.force_coefficient, "coefficient"),
                     SHIELDING: 1.0}
            for name, value in basis.factors.items():
                group[_factor_step(name)] *= as_number(value, name)
            running = 0.5 * RHO0 * design.speed**2 * element.projected_area
            stages[0] += running
            for k, step in enumerate(STEPS, start=1):
                running *= group[step]
                stages[k] += running
            if not math.isclose(running, row["F_N"], rel_tol=1e-9):
                raise AssertionError(f"{plan.name}: steps do not reproduce the runner force")
            if include_moment:
                moment += row["F_N"] * element.height
            period = period_seconds(basis.period)
        multipliers[plan.name] = {s: stages[k + 1] / stages[k] for k, s in enumerate(STEPS)}
        result = {"basis": plan.name, "period_s": period, "F_kN": stages[-1] / 1e3}
        if include_moment:
            result["M_base_kNm"] = moment / 1e3
        rows.append({**result, **multipliers[plan.name]})
    table = ResultsTable(label="basis", columns=[*columns, *STEPS], rows=rows)
    spread = table.spread()["F_kN"]
    high, low = multipliers[spread.max_row], multipliers[spread.min_row]
    total = math.log(spread.ratio)
    shares = {s: (math.log(high[s] / low[s]) / total if total else 0.0) for s in STEPS}
    return CaseResult(title, design, table, multipliers, shares, spread.max_row, spread.min_row,
                      spread.ratio)


def _models(reg: Register) -> dict[str, object]:
    return {
        "durst": GustCurveModel.from_sourced("Durst curve, ASCE 7-02 Fig. C6-2", reg["durst.asce7.curve"]),
        "dnv": FroyaTypeModel.from_mapping("DNV-RP-C205 2.3.2.12", reg["froya.dnv.coefficients"]),
        "api": FroyaTypeModel.from_mapping("API 2INT-MET 4.1.1", reg["froya.api2int.coefficients"]),
    }


def require_reference_height(wind: DesignWind) -> None:
    if wind.height != 10.0:
        raise ValueError("design wind must be specified at 10 m")


def _en_basic_speed(wind: DesignWind, reg: Register) -> float:
    """Design wind as the 10 min mean that EN 1991-1-4 expects (Durst, as in the EN basis)."""
    require_reference_height(wind)
    return _models(reg)["durst"].convert(wind.speed, wind.period, "10 min", wind.height)


# ------------------------------------------------------------------- 1. steel stack


@dataclass(frozen=True)
class Stack:
    """Inputs of the stack benchmark. Uniform, unlined, welded, uninsulated steel."""

    height: float = 50.0
    diameter: float = 2.0
    thickness: float = 0.012
    steel_density: float = 7850.0
    attached_mass: float = 60.0  #: kg/m, ladder and platforms
    strips: int = 10
    wind: DesignWind = field(default_factory=lambda: DesignWind(28.0, "10 min", 10.0))

    @property
    def shell_mass(self) -> float:
        return math.pi * (self.diameter - self.thickness) * self.thickness * self.steel_density

    @property
    def mass_per_length(self) -> float:
        return self.shell_mass + self.attached_mass

    def natural_frequency(self, reg: Register) -> float:
        """EN 1991-1-4 Expression (F.3)."""
        eps1 = reg["stack.en1991.eps1"].require()["steel"]
        return (eps1 * self.diameter / self.height**2
                * math.sqrt(self.shell_mass / self.mass_per_length))

    def elements(self) -> list[Element]:
        dz = self.height / self.strips
        return [Element(f"strip {k + 1}", (k + 0.5) * dz, self.diameter * dz, top=(k + 1) * dz,
                        diameter=self.diameter) for k in range(self.strips)]


@dataclass(frozen=True)
class StackDynamics:
    natural_frequency: float
    structural_decrement: float
    aerodynamic_decrement: float
    cscd: float
    gust_factor: float
    cf_en: float
    cs: float = math.nan  #: EN size factor; ``cscd / cs`` is the dynamic factor cd
    gust_quasi_static: float = math.nan  #: ASCE ``Gf`` with R = 0


def stack_dynamics(stack: Stack, reg: Register) -> StackDynamics:
    """Gust response factors, both with the same total damping (structural + F.18)."""
    n1 = stack.natural_frequency(reg)
    profile = co.EN1991Profile.from_register(reg, "II")
    rho = reg["loads.en1991.air_density"].require()
    ds = reg["stack.en1991.log_decrement"].require()["unlined_welded_no_insulation"]
    h, b, vb = stack.height, stack.diameter, _en_basic_speed(stack.wind, reg)
    cf = _en_stack_cf(stack, reg, profile, h)
    vm = vb * profile.roughness_factor(0.6 * h)
    da = en1991_aerodynamic_decrement(cf=cf, rho=rho, width=b, mean_speed=vm, natural_frequency=n1,
                                      mass_per_length=stack.mass_per_length)
    en = en1991_cscd(reg, profile, basic_speed=vb, height=h, width=b, natural_frequency=n1,
                     log_decrement=ds + da)
    v3 = _models(reg)["durst"].convert(stack.wind.speed, stack.wind.period, "3 s")
    gf = asce7_flexible_gust_factor(gust_speed=v3, height=h, width=b, depth=b, natural_frequency=n1,
                                    damping_ratio=(ds + da) / (2.0 * math.pi),
                                    exposure=reg["gust.asce7.exposure_c"].require())
    return StackDynamics(n1, ds, da, en.value, gf.value, cf, en.size_factor, gf.quasi_static)


def _en_peak_factor(reg: Register, profile: co.EN1991Profile, z: float) -> float:
    return 1.0 + reg["gust.en1991.peak"].require() * profile.turbulence_intensity(z)


def _en_peak_speed(reg: Register, profile: co.EN1991Profile, vb: float, z: float) -> float:
    """``sqrt(2 qp / rho)``, the speed of the Figure 7.28 Reynolds number."""
    return vb * profile.roughness_factor(z) * math.sqrt(_en_peak_factor(reg, profile, z))


def _en_stack_cf(stack: Stack, reg: Register, profile: co.EN1991Profile, z: float) -> float:
    k = reg["cylinder.en1991.roughness_mm"].require()["bright_steel"] / 1000.0
    re = (_en_peak_speed(reg, profile, _en_basic_speed(stack.wind, reg), z) * stack.diameter
          / reg["viscosity.en1991"].require())
    cf0 = co.en1991_cylinder_cf0(reg, re, k / stack.diameter)
    slenderness = co.en1991_effective_slenderness(stack.height, stack.diameter)
    return cf0 * co.en1991_end_effect(reg, slenderness)


def stack_bases(stack: Stack, reg: Register) -> list[BenchmarkBasis]:
    models = _models(reg)
    dyn = stack_dynamics(stack, reg)
    en, asce = co.EN1991Profile.from_register(reg, "II"), co.ASCE7Profile.from_register(reg)
    slenderness = stack.height / stack.diameter
    # API RP 2A-WSD 2.3.2.b.3: the total-load gust lengthens above 50 m.
    gust_period = reg["loads.api.gust_period"].require()[
        "total_over_50_m" if stack.height > 50.0 else "total_under_50_m"]

    def en_build(e: Element):
        # 7.9.2(5): reference height is the top of the section considered.
        return WindBasis("EN 1991-1-4", "10 min", models["durst"], reg["loads.en1991.air_density"],
                         _en_stack_cf(stack, reg, en, e.top), en,
                         {"peak gust": _en_peak_factor(reg, en, e.top), "cscd": dyn.cscd}), e.top

    cf_asce = co.interpolate(slenderness, reg["loads.asce7.chimney_cf"].require())
    rho_asce = 2.0 * reg["loads.asce7.q_constant"].require()

    def asce_regime(speed: float, q: float) -> None:
        # The 5.3 (m, N/m2) threshold is assumed pending verification of
        # ASCE 7-02 Figure 6-19 (#8838 after-merge read, point 6).
        if stack.diameter * math.sqrt(q) <= 5.3:
            raise ValueError("ASCE 7-02 Fig. 6-19 registered chimney Cf requires D sqrt(q) > 5.3 "
                             "(threshold assumed pending verification)")

    def asce_build(e: Element):
        return WindBasis("ASCE 7-02", "3 s", models["durst"], rho_asce, cf_asce, asce,
                         {"Gf": dyn.gust_factor}, regime=asce_regime), e.height

    cf_dnv = (co.dnv_cylinder_cds(reg, reg["cylinder.dnv.roughness_m"].require()["new_uncoated"]
                                  / stack.diameter)
              * co.dnv_finite_length(reg, 2.0 * slenderness))  # 5.4.3: one end abutting, l/d doubled

    nu_dnv = reg["viscosity.dnv"].require()

    def dnv_regime(speed: float, q: float) -> None:
        if speed * stack.diameter / nu_dnv <= 1e6:
            raise ValueError("DNV-RP-C205 6.7.1.5 registered cylinder drag requires Re > 1e6")

    def dnv_build(e: Element):
        return WindBasis("DNV-RP-C205", gust_period, models["dnv"], reg["loads.dnv.air_density"],
                         cf_dnv, regime=dnv_regime), e.height

    cf_api = reg["loads.api.shape"].require()["cylindrical_sections"]

    def api_build(e: Element):
        return WindBasis("API RP 2A-WSD", gust_period, models["api"], reg["loads.api.air_density"],
                         cf_api), e.height

    return [BenchmarkBasis("EN 1991-1-4", en_build), BenchmarkBasis("ASCE 7-02", asce_build),
            BenchmarkBasis("DNV-RP-C205", dnv_build), BenchmarkBasis("API RP 2A-WSD", api_build)]


def run_stack(stack: Stack | None = None, reg: Register | None = None) -> CaseResult:
    stack, reg = stack or Stack(), reg or load_register()
    return run_case("Steel stack, along-wind", stack_bases(stack, reg), stack.wind, stack.elements())


def stack_vortex_table(stack: Stack | None = None, reg: Register | None = None) -> ResultsTable:
    """Vortex-shedding check at the top speed through the phase 1 runner.

    ``lock_in`` is the codes' "shall be investigated" flag: the design speed
    exceeds the onset speed and the Scruton number is below the limit, if the
    code gives one. EN 1991-1-4 E.1.2(2): onset at ``Vcrit / 1.25``.
    DNV-RP-C205 9.5.4.6 to 9.5.4.8: onset at ``0.8 Vcrit``; limit ``Ks = 15``, applied
    only when the Reynolds number at onset is at least 5e5 (9.5.4.8). Below that the
    exemption is not taken: the intermediate-Reynolds criterion is not transcribed.
    The band is open upward because every speed below the design speed also occurs.
    DNV states its check for the 1-year 1 min wind; the design wind is used here.
    """
    stack, reg = stack or Stack(), reg or load_register()
    models = _models(reg)
    ds = reg["stack.en1991.log_decrement"].require()["unlined_welded_no_insulation"]
    cylinder = CylinderStructure("stack top", stack.diameter, stack.height, stack.diameter,
                                 stack.natural_frequency(reg), stack.mass_per_length, log_decrement=ds)
    st_en = reg["vortex.en1991.strouhal"].require()
    en = WindBasis("EN 1991-1-4", "10 min", models["durst"], reg["loads.en1991.air_density"], 1.0,
                   co.EN1991Profile.from_register(reg, "II"), strouhal=st_en,
                   lock_in_band=(1.0 / st_en / reg["vortex.en1991.investigate_ratio"].require(), math.inf))
    dnv = WindBasis("DNV-RP-C205", "1 min", models["dnv"], reg["loads.dnv.air_density"], 1.0,
                    strouhal=reg["vortex.dnv.strouhal"],
                    lock_in_band=(reg["vortex.dnv.lock_in_band"].require()[0], math.inf),
                    scruton_limit=reg["vortex.dnv.scruton_limit"],
                    scruton_limit_min_reynolds=reg["vortex.dnv.scruton_limit_min_re"],
                    kinematic_viscosity=reg["viscosity.dnv"])
    rows = [evaluate_basis(b, stack.wind, cylinder) for b in (en, dnv)]
    return ResultsTable("basis", ["period_s", "U_z_m_s", "f_s_Hz", "U_cr_m_s", "Vr", "Sc", "lock_in"], rows)


def stack_crosswind(stack: Stack | None = None, reg: Register | None = None,
                    log_decrement: float | None = None) -> list[CrossWindResponse]:
    """Both EN 1991-1-4 Annex E approaches, at the structural decrement unless one is given."""
    stack, reg = stack or Stack(), reg or load_register()
    if log_decrement is None:
        log_decrement = reg["stack.en1991.log_decrement"].require()["unlined_welded_no_insulation"]
    top = (_en_basic_speed(stack.wind, reg)
           * co.EN1991Profile.from_register(reg, "II").roughness_factor(stack.height))
    return [en1991_crosswind(reg, approach, height=stack.height, diameter=stack.diameter,
                             natural_frequency=stack.natural_frequency(reg),
                             mass_per_length=stack.mass_per_length, log_decrement=log_decrement,
                             mean_speed_top=top) for approach in (1, 2)]


# ------------------------------------------------------------------- 2. pipe-rack bay


@dataclass(frozen=True)
class PipeRack:
    """Inputs of the pipe-rack bay; wind normal to the pipe run.

    The windward and leeward lines each carry one column per bay and one
    longitudinal beam per level. Beams parallel to the wind are left out.
    Pipes at one offset on all levels form one plane.
    """

    bay: float = 6.0
    height: float = 7.0
    width: float = 6.0
    levels: tuple[float, ...] = (4.5, 6.5)
    column_width: float = 0.30
    beam_depth: float = 0.30
    offsets: tuple[float, ...] = (0.8, 1.7, 2.6, 3.5, 4.4, 5.2)
    pipes: tuple[tuple[float, ...], ...] = (
        (0.508, 0.406, 0.324, 0.324, 0.219, 0.168),
        (0.610, 0.324, 0.324, 0.219, 0.168, 0.114),
    )
    wind: DesignWind = field(default_factory=lambda: DesignWind(28.0, "10 min", 10.0))

    def elements(self) -> list[Element]:
        if len(self.pipes) != len(self.levels) or any(len(row) != len(self.offsets) for row in self.pipes):
            raise ValueError("pipes require one row per level and one diameter per offset")
        gross = self.bay * self.height
        beam_length = self.bay - self.column_width
        line_area = self.column_width * self.height + len(self.levels) * self.beam_depth * beam_length
        out = []
        for plane, x in ((0, 0.0), (len(self.offsets) + 1, self.width)):
            phi = line_area / gross
            out.append(Element(f"column, plane {plane}", self.height / 2, self.column_width * self.height,
                               plane=plane, solidity=phi, distance=x))
            out += [Element(f"beam at {z} m, plane {plane}", z, self.beam_depth * beam_length,
                            plane=plane, solidity=phi, distance=x) for z in self.levels]
        for k, x in enumerate(self.offsets):
            phi = sum(row[k] for row in self.pipes) * self.bay / gross
            out += [Element(f"pipe {row[k]:.3f} m at {z} m, plane {k + 1}", z, row[k] * self.bay,
                            diameter=row[k], plane=k + 1, solidity=phi, distance=x)
                    for z, row in zip(self.levels, self.pipes)]
        return out


SHIELDING_RULES = ("none", "DNV Table 5-1", "windward plane only")


def rack_shielding(rack: PipeRack, reg: Register, rule: str, element: Element) -> float:
    """Shielding factor of an element behind the windward plane.

    ``none``: every plane carries its full force. ``DNV Table 5-1``: every plane
    behind the first takes eta of the second frame (5.3.3), from the solidity of
    the windward line and the spacing over the rack height (the least overall
    dimension of the frame across the wind, since the rack runs on past the bay).
    ``windward plane only``: lower bound, not a code rule.
    """
    if rule not in SHIELDING_RULES:
        raise ValueError(f"rule must be one of {SHIELDING_RULES}")
    if rule == "none" or element.plane == 0:
        return 1.0
    if rule == "windward plane only":
        return 0.0
    windward = rack.elements()[0]
    return co.dnv_shielding(reg, element.distance / rack.height, windward.solidity, "flat")


def rack_bases(rack: PipeRack, reg: Register, shielding: str | None = None) -> list[BenchmarkBasis]:
    """Four bases. ``shielding`` forces one rule on all; by default only DNV applies its table."""
    models = _models(reg)
    en, asce = co.EN1991Profile.from_register(reg, "II"), co.ASCE7Profile.from_register(reg)
    vb = _en_basic_speed(rack.wind, reg)
    short_gust = reg["loads.api.gust_period"].require()["total_under_50_m"]

    def shield(e: Element, default: str) -> dict[str, float]:
        return {"shielding": rack_shielding(rack, reg, shielding or default, e)}

    def en_build(e: Element):
        if e.diameter is None:
            cf = reg["loads.en1991.sharp_edged_cf0"].require()
        else:
            k = reg["cylinder.en1991.roughness_mm"].require()["bright_steel"] / 1000.0
            re = _en_peak_speed(reg, en, vb, e.height) * e.diameter / reg["viscosity.en1991"].require()
            cf = co.en1991_cylinder_cf0(reg, re, k / e.diameter)
        # cs cd = 1: height below 15 m, 6.2(1)a
        return WindBasis("EN 1991-1-4", "10 min", models["durst"], reg["loads.en1991.air_density"], cf, en,
                         {"peak gust": _en_peak_factor(reg, en, e.height), **shield(e, "none")}), e.height

    v3 = models["durst"].convert(rack.wind.speed, rack.wind.period, "3 s")
    q_constant = reg["loads.asce7.q_constant"].require()

    def asce_build(e: Element):
        cf = co.asce7_lattice_cf(reg, e.solidity, round_diameter=e.diameter,
                                 q=q_constant * asce.kz(e.height) * v3**2)
        return WindBasis("ASCE 7-02", "3 s", models["durst"], 2.0 * q_constant, cf, asce,
                         {"G": reg["gust.asce7.rigid"], **shield(e, "none")}), e.height

    def dnv_build(e: Element):
        model = models["dnv"]
        u0 = model.reference_speed(rack.wind.speed, rack.wind.period, rack.wind.height)
        re = (None if e.diameter is None else
              model.speed(u0, short_gust, e.height) * e.diameter / reg["viscosity.dnv"].require())
        return WindBasis("DNV-RP-C205", short_gust, model, reg["loads.dnv.air_density"],
                         co.dnv_frame_ce(reg, e.solidity, re), None,
                         shield(e, "DNV Table 5-1")), e.height

    shape = reg["loads.api.shape"].require()

    def api_build(e: Element):
        cf = shape["beams"] if e.diameter is None else shape["cylindrical_sections"]
        return WindBasis("API RP 2A-WSD", short_gust, models["api"], reg["loads.api.air_density"], cf, None,
                         shield(e, "none")), e.height

    return [BenchmarkBasis("EN 1991-1-4", en_build), BenchmarkBasis("ASCE 7-02", asce_build),
            BenchmarkBasis("DNV-RP-C205", dnv_build), BenchmarkBasis("API RP 2A-WSD", api_build)]


def run_pipe_rack(rack: PipeRack | None = None, reg: Register | None = None,
                  shielding: str | None = None) -> CaseResult:
    rack, reg = rack or PipeRack(), reg or load_register()
    return run_case("Pipe-rack bay", rack_bases(rack, reg, shielding), rack.wind, rack.elements())


# ------------------------------------------------------------------- 3. moored ship


@dataclass(frozen=True)
class MooredShip:
    """Inputs of the moored-ship benchmark; wind on the beam.

    The design wind is the MEG4 criterion (OCIMF MEG4 section 3.2.2): 60 kn, 30 s
    mean at 10 m. MEG4 is not public, so the number is an input here.
    """

    waterline_length: float = 230.0
    hull_area: float = 2300.0
    superstructure_area: float = 600.0
    superstructure_height: float = 30.0
    ship_type: str = "typical"
    wind: DesignWind = field(default_factory=lambda: DesignWind(60.0 * KNOT, "30 s", 10.0))

    @property
    def area(self) -> float:
        return self.hull_area + self.superstructure_area

    def drag(self, reg: Register, ship_type: str | None = None) -> float:
        c = reg["ship.ufc.c"].require()[ship_type or self.ship_type]
        return co.ufc_transverse_drag(reg, c, self.hull_area, self.superstructure_area,
                                      self.waterline_length, self.superstructure_height)


#: (row name, averaging period, conversion model); same storm, same ship.
SHIP_BASES = (
    ("30 s (MEG4, UFC)", "30 s", "durst"),
    ("1 min, Durst", "1 min", "durst"),
    ("1 min, Froya", "1 min", "dnv"),
    ("1 h, Durst", "1 h", "durst"),
    ("1 h, Froya", "1 h", "dnv"),
)


def run_ship(ship: MooredShip | None = None, reg: Register | None = None) -> CaseResult:
    ship, reg = ship or MooredShip(), reg or load_register()
    models = _models(reg)
    require_reference_height(ship.wind)
    # Equation 4-2 holds the height profile inside Cyw, so the force is evaluated at 10 m.
    flat = PowerLawProfile("inside Cyw", 0.0)

    def plan(name: str, period: str, model: str) -> BenchmarkBasis:
        basis = WindBasis(name, period, models[model], reg["loads.ufc.air_density"], ship.drag(reg), flat)
        return BenchmarkBasis(name, lambda e: (basis, e.height))

    element = Element("ship, beam wind", 10.0, ship.area)
    # The force application height is unknown.
    return run_case("Moored ship, beam wind", [plan(*b) for b in SHIP_BASES], ship.wind,
                    [element], include_moment=False)


def ship_mislabel_table(ship: MooredShip | None = None, reg: Register | None = None) -> ResultsTable:
    """Force error when 60 kn is read as another mean and then converted to 30 s."""
    ship, reg = ship or MooredShip(), reg or load_register()
    models = _models(reg)
    rows = []
    for label in ("30 s", "1 min", "10 min", "1 h"):
        row: dict[str, object] = {"60 kn read as": label}
        for key, name in (("durst", "Durst"), ("dnv", "Froya")):
            u30 = models[key].convert(ship.wind.speed, label, "30 s", 10.0)
            row[f"{name}, force factor"] = (u30 / ship.wind.speed) ** 2
        rows.append(row)
    return ResultsTable("60 kn read as", ["Durst, force factor", "Froya, force factor"], rows)


# ------------------------------------------------------------------- 4. topsides block


@dataclass(frozen=True)
class Topsides:
    """Inputs of the jacket topsides block; wind on the long side."""

    breadth: float = 40.0  #: across the wind
    depth: float = 25.0  #: along the wind
    height: float = 15.0
    underside: float = 20.0  #: above mean sea level
    layers: int = 3
    wind: DesignWind = field(default_factory=lambda: DesignWind(35.0, "1 h", 10.0))

    def elements(self) -> list[Element]:
        dz = self.height / self.layers
        return [Element(f"layer {k + 1}", self.underside + (k + 0.5) * dz, self.breadth * dz)
                for k in range(self.layers)]


def topsides_bases(topsides: Topsides, reg: Register) -> list[BenchmarkBasis]:
    """The six topsides bases: API / ISO, NORSOK and DNV periods and shape coefficients."""
    models = _models(reg)
    period = reg["loads.api.gust_period"].require()
    shape = reg["loads.api.shape"].require()
    tar = reg["compare.tar677.global_period"].require()
    if topsides.height > topsides.breadth:
        raise ValueError("the transcribed row of DNV Table 5-5 covers h/b up to 1")
    c_dnv = co.interpolate(topsides.breadth / topsides.depth, reg["block.dnv.shape"].require())
    rho_api = reg["loads.api.air_density"]
    overall = shape["overall_projected_area"]

    def plan(name, t, model, rho, c) -> BenchmarkBasis:
        basis = WindBasis(name, t, models[model], rho, c)
        return BenchmarkBasis(name, lambda e: (basis, e.height))

    plans = [
        plan("API / ISO, 1 h static", period["with_wave_static"], "api", rho_api, overall),
        plan("API / ISO, 1 min dynamic", period["with_wave_dynamic"], "api", rho_api, overall),
        plan("NORSOK N-003, 1 min", tar["norsok"], "api", rho_api, overall),
        plan("DNV-RP-C205, 1 min", 60.0, "dnv", reg["loads.dnv.air_density"], c_dnv),
        plan("API, 5 s gust", period["total_under_50_m"], "api", rho_api, overall),
        plan("API, 1 min, sides of buildings", period["with_wave_dynamic"], "api", rho_api,
             shape["sides_of_buildings"]),
    ]
    return plans


def run_topsides(topsides: Topsides | None = None, reg: Register | None = None) -> CaseResult:
    topsides, reg = topsides or Topsides(), reg or load_register()
    return run_case("Jacket topsides block", topsides_bases(topsides, reg), topsides.wind,
                    topsides.elements())


def run_all(reg: Register | None = None) -> dict[str, CaseResult]:
    reg = reg or load_register()
    return {"stack": run_stack(reg=reg), "pipe_rack": run_pipe_rack(reg=reg),
            "ship": run_ship(reg=reg), "topsides": run_topsides(reg=reg)}
