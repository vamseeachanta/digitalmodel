"""Uncertainty (spread) study of the wind benchmarks (issue #4974, phase 3).

Phase 2 (:mod:`.benchmarks`) ran each benchmark structure through several code
bases, each with the averaging-period conversion the code is usually paired
with. Phase 3 crosses every code basis with every averaging-period model, so a
structure gives ``n_codes x n_models`` runs, and splits each force into the
steps a design calculation takes::

    F = F0 x [averaging conversion] x [height profile] x [air density]
           x [gust factor] x [shape coefficient] x [dynamic factor] x [shielding]

``F0`` is ``sum 0.5 rho0 U_design^2 A`` with the design speed as stated (the
same for every run). The multipliers telescope, so their product is ``F / F0``
exactly; :func:`run_spread` checks that against the phase 1 runner.

* averaging conversion: ``(U_ref / U_design)^2``, the stated speed converted to
  the averaging period of the basis at the stated height;
* height profile: ``(U_z / U_ref)^2``;
* gust factor: the quasi-static gust part of a code factor (EN ``1 + 7 Iv``
  and ``cs``; ASCE ``G`` or ``Gf`` with R = 0);
* dynamic factor: the resonant part (EN ``cd``; ASCE ``Gf`` over its R = 0 value);
* shape coefficient: the force coefficient.

Only the averaging conversion of the stated speed is swapped between models.
The code's profile, coefficients and gust factors keep the evaluation of the
phase 2 basis, so a step's change between two runs belongs to that step only.
A basis whose phase 2 profile came from its Froya model keeps that model's
height ratio (:class:`FroyaHeightProfile`) when another model converts the
period.

The largest jump of a structure is the step with the largest share of
``ln(F_max / F_min)`` between its highest and lowest runs (as in phase 2). The
range of each step over all runs is reported as well.
"""

from __future__ import annotations

import math
import statistics
from dataclasses import dataclass, replace
from typing import Callable, Iterable, Mapping, Sequence

from digitalmodel.common import validate
from digitalmodel.wind import benchmarks as bm
from digitalmodel.wind.averaging import ConversionModel, FroyaTypeModel, period_seconds
from digitalmodel.wind.comparison import DesignWind, WindBasis, evaluate_basis
from digitalmodel.wind.profiles import PowerLawProfile
from digitalmodel.wind.sources import Register, as_number, load_register, positive_number

RHO0 = bm.RHO0

AVERAGING, PROFILE, DENSITY, GUST, SHAPE, DYNAMIC, SHIELDING = STEPS = (
    "averaging conversion",
    "height profile",
    "air density",
    "gust factor",
    "shape coefficient",
    "dynamic factor",
    "shielding",
)

#: Code factor name -> step. A name not listed here is an error, not a guess.
FACTOR_STEPS: Mapping[str, str] = {
    "peak gust": GUST,  # EN 1991-1-4 (4.8): 1 + 7 Iv
    "cs": GUST,  # EN 1991-1-4 (6.2)
    "G": GUST,  # ASCE 7-02 6.5.8.1, rigid
    "Gf, R = 0": GUST,  # ASCE 7-02 Eq. 6-8 without the resonant term
    "cd": DYNAMIC,  # EN 1991-1-4 (6.3)
    "Gf / Gf(R = 0)": DYNAMIC,
    "shielding": SHIELDING,
}

ONSHORE, OFFSHORE = "onshore", "offshore"


@dataclass(frozen=True)
class AveragingModel:
    key: str
    label: str
    model: ConversionModel
    setting: str  #: where the model was calibrated


def averaging_models(reg: Register) -> list[AveragingModel]:
    """The averaging-period models with register coefficients, in a fixed order."""
    models = bm._models(reg)
    return [AveragingModel("durst", "Durst curve", models["durst"], ONSHORE),
            AveragingModel("dnv", "Froya, DNV", models["dnv"], OFFSHORE),
            AveragingModel("api", "Froya, API", models["api"], OFFSHORE)]


@dataclass(frozen=True)
class FroyaHeightProfile:
    """Height ratio of a Froya-type model at a fixed ``U0``, applied to any reference speed."""

    model: FroyaTypeModel
    u0: float
    period: float | str
    name: str = "Froya height ratio"

    def speed(self, u_ref: float, z_ref: float, z: float) -> float:
        return u_ref * self.model.speed(self.u0, self.period, z) / self.model.speed(self.u0, self.period, z_ref)


@dataclass(frozen=True)
class CodeBasis:
    """A phase 2 basis, and the key of the model it is paired with there (``None``: no pairing)."""

    plan: bm.BenchmarkBasis
    native: str | None


@dataclass(frozen=True)
class Structure:
    key: str
    title: str
    setting: str  #: onshore, offshore or both
    design: DesignWind
    elements: Sequence[bm.Element]
    bases: Sequence[CodeBasis]
    splits: Mapping[str, Mapping[str, float]]  #: phase 2 factor -> its parts


@dataclass(frozen=True)
class Run:
    code: str
    model: str
    native: bool | None
    in_setting: bool
    period_s: float
    force_kN: float
    multipliers: Mapping[str, float]


@dataclass(frozen=True)
class SpreadResult:
    structure: Structure
    runs: Sequence[Run]

    def _pick(self, runs: Sequence[Run] | None) -> Sequence[Run]:
        return self.runs if runs is None else runs

    def forces(self, runs: Sequence[Run] | None = None) -> list[float]:
        return [r.force_kN for r in self._pick(runs)]

    @property
    def in_setting(self) -> list[Run]:
        return [r for r in self.runs if r.in_setting]

    def _extreme(self, value: float) -> Run:
        """The run at ``value``; among equal forces, a phase 2 pairing, then a model in its setting."""
        tied = [r for r in self.runs if math.isclose(r.force_kN, value, rel_tol=1e-6)]
        return min(tied, key=lambda r: (not r.native, not r.in_setting))

    @property
    def lowest(self) -> Run:
        return self._extreme(self.minimum())

    @property
    def highest(self) -> Run:
        return self._extreme(self.maximum())

    def minimum(self, runs: Sequence[Run] | None = None) -> float:
        return min(self.forces(runs))

    def maximum(self, runs: Sequence[Run] | None = None) -> float:
        return max(self.forces(runs))

    def median(self, runs: Sequence[Run] | None = None) -> float:
        return statistics.median(self.forces(runs))

    @property
    def ratio(self) -> float:
        return self.maximum() / self.minimum()

    @property
    def shares(self) -> dict[str, float]:
        """Share of ``ln(F_max/F_min)`` of each step, between the highest and the lowest run."""
        high, low = self.highest.multipliers, self.lowest.multipliers
        total = math.log(self.highest.force_kN / self.lowest.force_kN)
        return {s: (math.log(high[s] / low[s]) / total if total else 0.0) for s in STEPS}

    @property
    def largest_jump(self) -> str:
        shares = self.shares
        return max(shares, key=lambda s: shares[s])

    def step_range(self, step: str) -> tuple[float, float]:
        """Lowest and highest multiplier of one step over all runs."""
        values = [r.multipliers[step] for r in self.runs]
        return min(values), max(values)


def _split(factors: Mapping[str, object], splits: Mapping[str, Mapping[str, float]]) -> dict[str, float]:
    out: dict[str, float] = {}
    for name, value in factors.items():
        number = as_number(value, name)
        if name in splits:
            parts = dict(splits[name])
            if not math.isclose(math.prod(parts.values()), number, rel_tol=1e-9):
                raise ValueError(f"the parts of {name!r} do not multiply to its value")
            out.update(parts)
        else:
            out[name] = number
    unknown = sorted(set(out) - set(FACTOR_STEPS))
    if unknown:
        raise ValueError(f"no step is assigned to the factors {unknown}; add them to FACTOR_STEPS")
    return out


def crossed_build(basis_build: Callable[[bm.Element], tuple[WindBasis, float]], design: DesignWind,
                  model: ConversionModel, splits: Mapping[str, Mapping[str, float]]
                  ) -> Callable[[bm.Element], tuple[WindBasis, float]]:
    """The phase 2 build with the averaging model swapped and the code factors split by step."""

    def build(element: bm.Element) -> tuple[WindBasis, float]:
        basis, height = basis_build(element)
        profile = basis.profile
        if profile is None:
            if not isinstance(basis.conversion, FroyaTypeModel):
                raise ValueError(f"{basis.name}: no height profile to keep")
            native = basis.conversion
            profile = FroyaHeightProfile(
                native, native.reference_speed(design.speed, design.period, design.height), basis.period)
        return replace(basis, conversion=model, profile=profile, factors=_split(basis.factors, splits)), height

    return build


def decompose(basis_build: Callable[[bm.Element], tuple[WindBasis, float]], design: DesignWind,
              elements: Iterable[bm.Element]) -> tuple[float, dict[str, float], float]:
    """Force (N), step multipliers and averaging period (s) of one run.

    Raises if the product of the steps does not give the phase 1 runner's force.

    Accepted inputs: ``design.speed`` a finite real scalar above zero; ``elements``
    any iterable (a list, a tuple or a one-shot iterator) of elements whose
    projected areas are finite and at least zero, at least one above zero.
    Booleans, NaN, None, time values, complex numbers and text are refused for
    the speed and for every area (``digitalmodel.common.validate``). The
    elements are read once into a tuple before any check, so an iterator gives
    the force of the same list (#8838 after-merge read).
    """
    validate.positive("design speed", design.speed)
    elements = tuple(elements)
    areas = [validate.non_negative(f"{e.name} projected area", e.projected_area) for e in elements]
    if not any(a > 0 for a in areas):
        raise ValueError("elements must provide positive projected area")
    stages = [0.0] * (len(STEPS) + 1)
    period = math.nan
    for element in elements:
        basis, height = basis_build(element)
        row = evaluate_basis(basis, design, replace(element, height=height))
        group = {AVERAGING: (row["U_ref_m_s"] / design.speed) ** 2,
                 PROFILE: (row["U_z_m_s"] / row["U_ref_m_s"]) ** 2,
                 DENSITY: as_number(basis.rho, "rho") / RHO0,
                 GUST: 1.0,
                 SHAPE: as_number(basis.force_coefficient, "coefficient"),
                 DYNAMIC: 1.0,
                 SHIELDING: 1.0}
        for name, value in basis.factors.items():
            group[FACTOR_STEPS[name]] *= as_number(value, name)
        running = 0.5 * RHO0 * design.speed**2 * element.projected_area
        stages[0] += running
        for k, step in enumerate(STEPS, start=1):
            running *= group[step]
            stages[k] += running
        if not math.isclose(running, row["F_N"], rel_tol=1e-9):
            raise AssertionError(f"{basis.name}: the steps do not reproduce the runner force")
        period = period_seconds(basis.period)
    if any(value <= 0 for value in stages):
        raise ValueError("spread ratios require positive forces at every stage")
    multipliers = {s: stages[k + 1] / stages[k] for k, s in enumerate(STEPS)}
    return stages[-1], multipliers, period


def run_spread(structure: Structure, models: Sequence[AveragingModel]) -> SpreadResult:
    """Every code basis of the structure with every averaging model."""
    if not models or not structure.bases:
        raise ValueError("at least one code basis and one averaging model are required")
    runs = []
    for code in structure.bases:
        for m in models:
            build = crossed_build(code.plan.build, structure.design, m.model, structure.splits)
            force, multipliers, period = decompose(build, structure.design, structure.elements)
            runs.append(Run(code=code.plan.name, model=m.label,
                            native=None if code.native is None else code.native == m.key,
                            in_setting=structure.setting in ("both", m.setting), period_s=period,
                            force_kN=force / 1e3, multipliers=multipliers))
    return SpreadResult(structure, runs)


# ----------------------------------------------------------------- structures


def _native(plan: bm.BenchmarkBasis, element: bm.Element, models: Sequence[AveragingModel]) -> str | None:
    name = plan.build(element)[0].conversion.name
    return next((m.key for m in models if m.model.name == name), None)


def _codes(plans: Sequence[bm.BenchmarkBasis], element: bm.Element,
           models: Sequence[AveragingModel]) -> list[CodeBasis]:
    return [CodeBasis(p, _native(p, element, models)) for p in plans]


def stack_structure(reg: Register, stack: bm.Stack | None = None) -> Structure:
    stack = stack or bm.Stack()
    dyn = bm.stack_dynamics(stack, reg)
    splits = {"cscd": {"cs": dyn.cs, "cd": dyn.cscd / dyn.cs},
              "Gf": {"Gf, R = 0": dyn.gust_quasi_static, "Gf / Gf(R = 0)": dyn.gust_factor / dyn.gust_quasi_static}}
    elements = stack.elements()
    return Structure("stack", "Steel stack, along-wind", ONSHORE, stack.wind, elements,
                     _codes(bm.stack_bases(stack, reg), elements[0], averaging_models(reg)), splits)


def pipe_rack_structure(reg: Register, rack: bm.PipeRack | None = None) -> Structure:
    rack = rack or bm.PipeRack()
    elements = rack.elements()
    return Structure("pipe_rack", "Pipe-rack bay", ONSHORE, rack.wind, elements,
                     _codes(bm.rack_bases(rack, reg), elements[0], averaging_models(reg)), {})


#: Averaging periods a mooring analysis may take the ship's wind as (phase 2 ``SHIP_BASES``).
SHIP_PERIODS = (("30 s (MEG4, UFC)", "30 s"), ("1 min", "1 min"), ("1 h", "1 h"))


def ship_structure(reg: Register, ship: bm.MooredShip | None = None) -> Structure:
    """The averaging period is the basis; no model is paired with a period (``native`` is ``None``)."""
    ship = ship or bm.MooredShip()
    bm.require_reference_height(ship.wind)
    flat = PowerLawProfile("inside Cyw", 0.0)  # UFC Eq. 4-2 holds the profile in Cyw
    placeholder = averaging_models(reg)[0].model  # replaced in every run

    def plan(name: str, period: str) -> CodeBasis:
        basis = WindBasis(name, period, placeholder, reg["loads.ufc.air_density"], ship.drag(reg), flat)
        return CodeBasis(bm.BenchmarkBasis(name, lambda e: (basis, e.height)), None)

    return Structure("ship", "Moored ship, beam wind", "both", ship.wind,
                     [bm.Element("ship, beam wind", 10.0, ship.area)], [plan(*p) for p in SHIP_PERIODS], {})


def topsides_structure(reg: Register, topsides: bm.Topsides | None = None) -> Structure:
    topsides = topsides or bm.Topsides()
    elements = topsides.elements()
    plans = bm.topsides_bases(topsides, reg)
    return Structure("topsides", "Jacket topsides block", OFFSHORE, topsides.wind, elements,
                     _codes(plans, elements[0], averaging_models(reg)), {})


def structures(reg: Register | None = None) -> list[Structure]:
    reg = reg or load_register()
    return [stack_structure(reg), pipe_rack_structure(reg), ship_structure(reg), topsides_structure(reg)]


def run_all(reg: Register | None = None) -> dict[str, SpreadResult]:
    reg = reg or load_register()
    models = averaging_models(reg)
    return {s.key: run_spread(s, models) for s in structures(reg)}


# ----------------------------------------------------------------- 1 m2 lookup


#: Stated averaging periods of the design wind in the lookup table.
LOOKUP_PERIODS = ("3 s", "1 min", "10 min", "1 h")
#: Design speeds (m/s, as stated) over which the speed-dependent Froya models are sampled.
LOOKUP_SPEEDS = (20.0, 30.0, 40.0, 50.0)


@dataclass(frozen=True)
class UnitBasis:
    """Force on 1 m2 at 10 m with a shape coefficient of 1, by one code basis."""

    code: str
    setting: str
    period: float | str  #: averaging period the code uses for this load
    rho: float
    factor: Callable[[float], float]  #: gust (and pressure) factor of the code at 10 m, given U_ref
    note: str = ""


def unit_bases(reg: Register) -> list[UnitBasis]:
    from digitalmodel.wind import coefficients as co

    def coefficient(key: str) -> float:
        return positive_number(reg[key], key)

    peak = coefficient("gust.en1991.peak")
    api_period = reg["loads.api.gust_period"].require()
    out = []
    for category, setting in (("II", ONSHORE), ("0", OFFSHORE)):
        profile = co.EN1991Profile.from_register(reg, category)
        ce = (1.0 + peak * profile.turbulence_intensity(10.0)) * profile.roughness_factor(10.0) ** 2
        out.append(UnitBasis(f"EN 1991-1-4, category {category}", setting, "10 min",
                             coefficient("loads.en1991.air_density"), lambda u, ce=ce: ce,
                             "peak velocity pressure qp(10 m); cs cd = 1"))
    asce = co.ASCE7Profile.from_register(reg)
    g = coefficient("gust.asce7.rigid")
    out.append(UnitBasis("ASCE 7-02, exposure C", ONSHORE, "3 s", 2.0 * coefficient("loads.asce7.q_constant"),
                         lambda u: asce.kz(10.0) * g, "q = 0.613 Kz V^2 with G = 0.85 (rigid)"))
    out.append(UnitBasis("UFC 4-159-03 (mooring)", "both", reg["ship.ufc.period"].require(),
                         coefficient("loads.ufc.air_density"), lambda u: 1.0, "30 s mean at 10 m"))
    rho_api, rho_dnv = coefficient("loads.api.air_density"), coefficient("loads.dnv.air_density")
    for label, key in (("member", "member"), ("global, with waves, dynamic", "with_wave_dynamic"),
                       ("global, with waves, static", "with_wave_static")):
        out.append(UnitBasis(f"API RP 2A-WSD, {label}", OFFSHORE, api_period[key], rho_api, lambda u: 1.0,
                             f"2.3.2.b.3: {api_period[key]:g} s"))
    out.append(UnitBasis("DNV-RP-C205, member", OFFSHORE, api_period["member"], rho_dnv, lambda u: 1.0,
                         "API member period; the DNV period was not read"))
    return out


@dataclass(frozen=True)
class LookupRow:
    code: str
    setting: str
    stated: str
    k_min: float
    k_max: float
    models: tuple[str, ...]
    note: str


def unit_force_factor(unit: UnitBasis, model: ConversionModel, speed: float, stated: str) -> float:
    """``F / (0.5 rho0 U^2 x 1 m2)`` for the speed ``U`` stated as a ``stated`` mean at 10 m."""
    speed = positive_number(speed, "speed")
    u_ref = model.convert(speed, stated, unit.period, 10.0)
    rho = positive_number(unit.rho, "rho")
    factor = positive_number(unit.factor(u_ref), "gust factor")
    return rho / RHO0 * (u_ref / speed) ** 2 * factor


def lookup_table(reg: Register | None = None, speeds: Sequence[float] = LOOKUP_SPEEDS,
                 periods: Sequence[str] = LOOKUP_PERIODS) -> list[LookupRow]:
    """Range of the 1 m2 force factor over the in-setting averaging models and the speeds."""
    reg = reg or load_register()
    models = averaging_models(reg)
    rows = []
    for unit in unit_bases(reg):
        usable = [m for m in models if unit.setting in ("both", m.setting)]
        for stated in periods:
            values = [unit_force_factor(unit, m.model, u, stated) for m in usable for u in speeds]
            rows.append(LookupRow(unit.code, unit.setting, stated, min(values), max(values),
                                  tuple(m.label for m in usable), unit.note))
    return rows
