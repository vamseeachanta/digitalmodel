# ABOUTME: Solver-neutral lateral buckling case specs from parameter ranges (#7299).
# ABOUTME: Expands pipe x temperature x pressure x friction; screens by Hobbs (1984).
"""Lateral buckling screening case generator, Hobbs (1984).

``constants_from_catalogue`` reads the Table 1 mode coefficients of
``data/lateral_buckling`` (lateral modes 1-4). ``expand_cases`` turns pipe
sections and parameter ranges (temperature rise, internal pressure, axial
and lateral friction) into solver-neutral case specs (geometry, material,
environment, soil, load case, criteria). ``evaluate_case`` screens one spec
with the existing engine: the fully restrained effective axial force by
:func:`effective_driving_force` against the snap-through force of every
finite mode by :func:`screen_modes`. A spec whose geometry gives the line
length, both end conditions and the seabed elevation range along the line
(``line_length_m``, ``end_a``, ``end_b``, ``seabed_elevation_range_m``) has
that force capped by :func:`friction_limited_force` at
W * (mu_a * L + dz) with one free end, or W * (mu_a * L / 2 + dz) with both
ends free, dz being the elevation range. The cap is a screening upper
bound: where it does not govern, a line with a free end is assumed fully
restrained for screening, not shown to be (#7468 after-merge read).

Expansion refuses a catalogue whose coefficients differ from the engine's
``MODE_CONSTANTS``, so the cases and the engine cannot drift apart.

Pipe sections, submerged weights, the elastic and thermal properties, the
lay tension and the friction coefficients are caller inputs. The catalogue
holds the mode coefficients only.

``friction_pairs_for_scenario`` reads ``data/f110_friction_bounds``
(DNV-RP-F110 (2007) Table 4-1): the axial and lateral friction bounds (LB, BE,
UB) to analyse for each design scenario; ``expand_cases`` then runs only those
pairs. The bound values themselves stay caller inputs.

Not established in this slice (see #7299): friction ranges from a published
pipe-soil source (the coefficients are caller inputs); the DNV-RP-F110
initiation and acceptance criteria (the Hobbs snap-through force is neither
an initiation prediction nor a design allowable); route curvature and buckle
initiators; thermal and pressure profiles along the route; a solver writer.
"""

from __future__ import annotations

import itertools
import math
from pathlib import Path
from typing import Any

from digitalmodel.common import validate as _v
from digitalmodel.data_systems.engineering_databases import (
    load_f110_friction_bounds,
    load_lateral_buckling,
)

from .hobbs_lateral import effective_driving_force, screen_modes
from .models import MODE_CONSTANTS, HobbsMode, PipeSection, SoilResistance

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[5] / "data" / "lateral_buckling"
DEFAULT_FRICTION_BOUNDS_CATALOGUE = DEFAULT_CATALOGUE.parent / "f110_friction_bounds"
F110_TABLE_4_1 = "DNV-RP-F110 (2007) Table 4-1"
BOUND_ORDER = ("LB", "BE", "UB")
NOT_ESTABLISHED = "not established"
METHOD = "Hobbs (1984)"
FINITE_MODES = (HobbsMode.MODE_1, HobbsMode.MODE_2, HobbsMode.MODE_3, HobbsMode.MODE_4)
COEFFICIENTS = ("k1", "k2", "k3", "k4", "k5")
# Catalogue precision policy: seven significant digits.
_RTOL = 1e-6

# Top-level keys of every case spec, in order.
CASE_SCHEMA = (
    "case_id", "status", "geometry", "material", "environment", "soil",
    "load_case", "criteria", "method",
)
_FRICTION_GAP = (
    f"{NOT_ESTABLISHED}: axial and lateral friction ranges from a published pipe-soil "
    "source were not read in this slice; the coefficients are caller inputs"
)
_CRITERIA_GAP = (
    f"{NOT_ESTABLISHED}: DNV-RP-F110 initiation and acceptance criteria; the Hobbs "
    "snap-through force is neither an initiation prediction nor a design allowable"
)


def _pair_basis(pair: dict[str, Any]) -> str:
    return (
        f"{F110_TABLE_4_1}, {pair['design_scenario']}: axial {pair['axial_bound']} with "
        f"lateral {pair['lateral_bound']}; the friction values are caller inputs"
    )


def constants_from_catalogue(
    directory: str | Path = DEFAULT_CATALOGUE,
) -> dict[str, dict[str, dict[str, Any]]]:
    """Return ``{mode: {coefficient: {value, source}}}`` for modes 1-4.

    Raises ValueError naming the gap when a mode lacks a coefficient.
    """
    result: dict[str, dict[str, dict[str, Any]]] = {}
    for row in load_lateral_buckling(directory):
        citation = row["citation"]
        source = f"{METHOD} {citation['table']}, mode {row['mode']}"
        result.setdefault(row["mode"], {})[row["coefficient"]] = {
            "value": row["value"], "source": source,
        }
    for mode in FINITE_MODES:
        missing = [k for k in COEFFICIENTS if k not in result.get(mode.value, {})]
        if missing:
            raise ValueError(
                f"mode {mode.value} {', '.join(missing)}: {NOT_ESTABLISHED} in "
                "data/lateral_buckling"
            )
    return result


def _check_engine(constants: dict[str, dict[str, dict[str, Any]]]) -> None:
    for mode in FINITE_MODES:
        engine = MODE_CONSTANTS[mode]
        for name in COEFFICIENTS:
            value = constants[mode.value][name]["value"]
            if not math.isclose(value, getattr(engine, name), rel_tol=_RTOL):
                raise ValueError(
                    f"catalogue mode {mode.value} {name} = {value!r} differs from the "
                    f"engine MODE_CONSTANTS ({getattr(engine, name)!r})"
                )


def _numbers(name: str, values: Any, *, positive: bool) -> list[float]:
    values = list(values)
    if not values:
        raise ValueError(f"{name} must not be empty")
    out = []
    for value in values:
        if isinstance(value, bool) or not isinstance(value, (int, float)) \
                or not math.isfinite(value):
            raise ValueError(f"{name} values must be finite numbers")
        if value < 0 or (positive and value == 0):
            raise ValueError(f"{name} values must be {'positive' if positive else 'non-negative'}")
        out.append(float(value))
    return out


def friction_bounds_from_mean(mean: float, sd: float, *, n_sd: float = 2.0) -> dict[str, float]:
    """Return ``{"LB", "BE", "UB"}`` as mean -/+ ``n_sd`` standard deviations.

    DNV-RP-F110 (2007) Sec. 4.3, page 19 (text under Table 4-1): LB and UB are
    normally the mean -/+ 2 standard deviations, and the range may be altered
    within the design procedure. The mean and standard deviation are caller
    inputs; no friction value is held here.
    """
    mean_, n_ = _numbers("mean and n_sd", [mean, n_sd], positive=True)
    (sd_,) = _numbers("sd", [sd], positive=False)  # sd = 0: a deterministic value
    lower = mean_ - n_ * sd_
    # A decimal zero can leave one unit in the last place after subtraction.
    if lower <= math.ulp(mean_):
        raise ValueError("the lower bound mean - n_sd * sd must be positive")
    return {"LB": lower, "BE": mean_, "UB": mean_ + n_ * sd_}


def _bounds(name: str, bounds: dict[str, float]) -> dict[str, float]:
    if not isinstance(bounds, dict) or not bounds:
        raise ValueError(f"{name} bounds must be a non-empty mapping of LB, BE or UB")
    unknown = set(bounds) - set(BOUND_ORDER)
    if unknown:
        raise ValueError(f"{name} bounds take only LB, BE and UB, not {sorted(unknown)}")
    keys = [k for k in BOUND_ORDER if k in bounds]
    values = _numbers(f"{name} bounds", [bounds[k] for k in keys], positive=True)
    if any(b < a for a, b in zip(values, values[1:])):
        raise ValueError(f"{name} bounds must satisfy LB <= BE <= UB")
    return dict(zip(keys, values))


def friction_pairs_for_scenario(
    design_scenario: str,
    axial_bounds: dict[str, float],
    lateral_bounds: dict[str, float],
    catalogue: str | Path = DEFAULT_FRICTION_BOUNDS_CATALOGUE,
) -> list[dict[str, Any]]:
    """Return the axial and lateral friction pairs Table 4-1 names for a scenario.

    ``design_scenario`` is ``no_global_buckling``, ``maybe_global_buckling`` or
    ``global_buckling`` (DNV-RP-F110 (2007) Table 4-1, pipelines left exposed
    on the seabed). ``axial_bounds`` and ``lateral_bounds`` map LB, BE and UB
    to the caller's friction coefficients; only the bounds the scenario uses
    are required. Pass the result to :func:`expand_cases` as ``friction_pairs``.
    """
    axial = _bounds("axial", axial_bounds)
    lateral = _bounds("lateral", lateral_bounds)
    rows = load_f110_friction_bounds(catalogue)
    own = [row for row in rows if row["design_scenario"] == design_scenario]
    if not own:
        scenarios = sorted({row["design_scenario"] for row in rows})
        raise ValueError(
            f"design scenario {design_scenario!r} is not in {F110_TABLE_4_1} ({', '.join(scenarios)})"
        )
    pairs = []
    for row in own:
        for name, given, bound in (("axial", axial, row["axial_bound"]),
                                   ("lateral", lateral, row["lateral_bound"])):
            if bound not in given:
                raise ValueError(f"{design_scenario} needs the {name} {bound} friction coefficient")
        pairs.append({
            "axial_bound": row["axial_bound"], "lateral_bound": row["lateral_bound"],
            "axial_friction": axial[row["axial_bound"]],
            "lateral_friction": lateral[row["lateral_bound"]],
            "design_scenario": design_scenario, "source": F110_TABLE_4_1,
        })
    return pairs


def _check_pipe(pipe: dict[str, Any]) -> None:
    keys = ("od_m", "wt_m", "submerged_weight_n_per_m")
    for key in ("name", *keys):
        if key not in pipe:
            raise ValueError(f"pipe needs {key!r}")
    od, wt, _ = _numbers("pipe od_m, wt_m and submerged weight", [pipe[k] for k in keys],
                         positive=True)
    if 2 * wt >= od:
        raise ValueError(f"pipe {pipe['name']!r}: wall must be less than half the OD")


def expand_cases(
    *,
    pipes: list[dict[str, Any]],
    temperature_rises_K: Any,
    internal_pressures_pa: Any,
    axial_frictions: Any = None,
    lateral_frictions: Any = None,
    friction_pairs: list[dict[str, Any]] | None = None,
    e_modulus_pa: float,
    thermal_expansion_per_K: float,
    poisson_ratio: float,
    residual_lay_tension_N: float,
    water_depth_m: float | None = None,
    catalogue: str | Path = DEFAULT_CATALOGUE,
) -> list[dict[str, Any]]:
    """Expand pipes and ranges into solver-neutral lateral buckling case specs.

    Returns one dict per combination, in the order pipe, temperature rise,
    internal pressure, axial friction, lateral friction; keys as in
    ``CASE_SCHEMA``. Each pipe gives ``name``, steel ``od_m`` and ``wt_m`` and
    ``submerged_weight_n_per_m`` (coatings and contents included). There are
    no material or friction defaults.

    Give either ``axial_frictions`` and ``lateral_frictions`` (every axial
    value with every lateral value) or ``friction_pairs`` from
    :func:`friction_pairs_for_scenario` (only the DNV-RP-F110 Table 4-1 pairs,
    with their bound labels in the case id and soil block).
    """
    if not pipes:
        raise ValueError("pipes must not be empty")
    for pipe in pipes:
        _check_pipe(pipe)
    temperatures = _numbers("temperature_rises_K", temperature_rises_K, positive=True)
    pressures = _numbers("internal_pressures_pa", internal_pressures_pa, positive=False)
    ranges = axial_frictions is not None or lateral_frictions is not None
    if ranges == (friction_pairs is not None):
        raise ValueError(
            "give either axial_frictions and lateral_frictions, or friction_pairs"
        )
    if friction_pairs is not None:
        if not friction_pairs:
            raise ValueError("friction_pairs must not be empty")
        soils = []
        for pair in friction_pairs:
            fa, fl = _numbers("friction_pairs frictions",
                              [pair["axial_friction"], pair["lateral_friction"]], positive=True)
            soils.append({
                "label": f"fa{pair['axial_bound']}-fl{pair['lateral_bound']}",
                "soil": {"axial_friction": fa, "lateral_friction": fl,
                         "axial_bound": pair["axial_bound"],
                         "lateral_bound": pair["lateral_bound"],
                         "friction_basis": _pair_basis(pair)},
            })
    else:
        axial = _numbers("axial_frictions", axial_frictions, positive=True)
        lateral = _numbers("lateral_frictions", lateral_frictions, positive=True)
        soils = [{"label": f"fa{fa:g}-fl{fl:g}",
                  "soil": {"axial_friction": fa, "lateral_friction": fl,
                           "friction_basis": _FRICTION_GAP}}
                 for fa, fl in itertools.product(axial, lateral)]
    _numbers("e_modulus_pa and thermal_expansion_per_K",
             [e_modulus_pa, thermal_expansion_per_K], positive=True)
    _numbers("residual_lay_tension_N", [residual_lay_tension_N], positive=False)
    if isinstance(poisson_ratio, bool) or not isinstance(poisson_ratio, (int, float)) \
            or not -1.0 < poisson_ratio <= 0.5:
        raise ValueError("poisson_ratio must be a number in (-1, 0.5]")
    if water_depth_m is not None:
        _numbers("water_depth_m", [water_depth_m], positive=True)
    constants = constants_from_catalogue(catalogue)
    _check_engine(constants)
    criteria = {mode.value: dict(constants[mode.value]) for mode in FINITE_MODES}

    cases = []
    for pipe, dt, p, soil in itertools.product(pipes, temperatures, pressures, soils):
        cases.append({
            "case_id": f"{pipe['name']}-dt{dt:g}-p{p / 1e6:g}-{soil['label']}",
            "status": "incomplete",
            "geometry": {"pipe": pipe["name"], "od_m": float(pipe["od_m"]),
                         "wt_m": float(pipe["wt_m"]),
                         "submerged_weight_n_per_m": float(pipe["submerged_weight_n_per_m"])},
            "material": {"type": "steel line pipe", "e_modulus_pa": float(e_modulus_pa),
                         "thermal_expansion_per_K": float(thermal_expansion_per_K),
                         "poisson_ratio": float(poisson_ratio)},
            "environment": {"water_depth_m": water_depth_m},
            "soil": dict(soil["soil"]),
            "load_case": {"type": "lateral_buckling_screening", "temperature_rise_K": dt,
                          "internal_pressure_pa": p,
                          "residual_lay_tension_N": float(residual_lay_tension_N)},
            "criteria": {"modes": criteria, "acceptance": _CRITERIA_GAP},
            "method": f"{METHOD} Table 1, Eqs. 26-29, lateral modes 1-4",
        })
    if len({case["case_id"] for case in cases}) != len(cases):
        raise ValueError("duplicate case_id in buckling cases")
    return cases


RESTRAINED_ENDS = ("Anchored", "Fixed")
FREE_END = "Free"
_END_KEYS = ("line_length_m", "end_a", "end_b", "seabed_elevation_range_m")
_FULLY_RESTRAINED = "fully restrained"
_SCREENING_RESTRAINED = "fully restrained assumed for screening"
_ASSUMED_RESTRAINED = (
    f"{_FULLY_RESTRAINED} (assumed: the case gives no line length, end conditions "
    "and seabed elevation range)"
)


def friction_limited_force(
    *,
    axial_friction: float,
    submerged_weight_N_m: float,
    line_length_m: float,
    end_a: str,
    end_b: str,
    seabed_elevation_range_m: float,
) -> float:
    """Upper bound [N] on the effective axial force friction and slope can build.

    A free end carries no effective axial force. Moving in from it, each metre
    adds at most the axial friction mu_a * W (mu_a * W * cos(slope) on a slope)
    plus the weight component along the seabed, W * sin(slope), whose sum over
    any part of the line is at most W * dz, with dz the seabed elevation range
    (highest minus lowest point) along the line. A heated line anchored at
    the lower end and free at the upper end expands uphill; friction and the
    weight component then both act towards the anchor. So the force cannot
    exceed W * (mu_a * L + dz) with one end free, or W * (mu_a * L / 2 + dz)
    with both ends free. Expanding downhill, gravity assists movement: on a
    profile falling steadily from the anchor towards the free end, with
    gradient below mu_a, the force is at most W * (mu_a * L - dz), so the
    bound is not attained. It is a screening upper bound for either
    direction and does not show that a free-end line reaches full
    restraint. With both ends restrained ("Anchored" or "Fixed")
    friction sets no limit and the result is ``math.inf``. On a flat seabed
    (dz = 0) the bound is mu_a * W * L (or mu_a * W * L / 2).

    The bound uses the line's seabed friction only. Supports with their own
    friction (such as sleepers) are not included: where their friction
    coefficient exceeds mu_a, the bound can be below the real force.

    Domain: ``axial_friction``, ``submerged_weight_N_m`` and ``line_length_m``
    are finite and positive real scalars, and ``seabed_elevation_range_m`` is
    a finite non-negative real scalar (Python or NumPy integers and floats;
    booleans, NaN, None, time, complex and text values are refused by
    ``digitalmodel.common.validate``). ``end_a`` and ``end_b`` are
    "Anchored", "Fixed" or "Free" (OrcaFlex connection names,
    case-sensitive); any other end, such as a vessel, is refused as not
    established.
    """
    mu = _v.positive("axial_friction", axial_friction)
    weight = _v.positive("submerged_weight_N_m", submerged_weight_N_m)
    length = _v.positive("line_length_m", line_length_m)
    rise = _v.non_negative("seabed_elevation_range_m", seabed_elevation_range_m)
    free = 0
    for name, end in (("end_a", end_a), ("end_b", end_b)):
        if not isinstance(end, str):
            raise TypeError(f"{name} must be a string, got {end!r}")
        if end == FREE_END:
            free += 1
        elif end not in RESTRAINED_ENDS:
            raise ValueError(
                f"{name} {end!r}: axial restraint {NOT_ESTABLISHED}; give "
                f"{', '.join(RESTRAINED_ENDS)} or {FREE_END}"
            )
    if free == 0:
        return math.inf
    return weight * (mu * length / free + rise)


def evaluate_case(case: dict[str, Any]) -> dict[str, Any]:
    """Screen one case against the snap-through force of modes 1-4.

    The status stays ``incomplete``: the friction coefficients are caller
    inputs and the DNV-RP-F110 criteria are not established.

    The driving force is the fully restrained effective axial force, capped
    by :func:`friction_limited_force` when the geometry gives
    ``line_length_m``, ``end_a``, ``end_b`` and ``seabed_elevation_range_m``
    (all four or none; without them the line is assumed fully restrained). The
    driving force is min(fully restrained force, cap). The cap is a screening
    upper bound, not a proof of full restraint: it adds W * dz with dz the
    unsigned elevation range, which is exact only where friction and the
    weight component both act towards the restrained end (expansion uphill).
    Expanding downhill, gravity assists movement and the force stays lower.
    So ``restraint`` reads "fully restrained" only with both ends Anchored or
    Fixed; for a line with a free end whose cap does not govern it reads
    "fully restrained assumed for screening", and whether full restraint is
    attained is not established. Susceptibility compares this driving force with the
    critical snap-through force: a case is susceptible when the driving force
    reaches the critical force, whichever of the two forces set it. The
    driving force is the largest along the line; the force at a given buckle
    site may be lower.

    Domain: the friction coefficients are finite positive real scalars; the
    pipe, material and load values are checked by :class:`PipeSection` and
    :func:`effective_driving_force` (finite; positive dimensions, weight,
    modulus and expansion; non-negative temperature rise, pressure and lay
    tension; Poisson ratio in (-1, 0.5]); all through
    ``digitalmodel.common.validate``.
    """
    g, m, soil_spec, load = case["geometry"], case["material"], case["soil"], case["load_case"]
    axial_friction = _v.positive("axial_friction", soil_spec["axial_friction"])
    lateral_friction = _v.positive("lateral_friction", soil_spec["lateral_friction"])
    ends = [key for key in _END_KEYS if key in g]
    if ends and len(ends) != len(_END_KEYS):
        raise ValueError(
            f"case {case['case_id']!r}: end conditions need {', '.join(_END_KEYS)} "
            f"together, got only {', '.join(ends)}"
        )
    pipe = PipeSection.from_dimensions(
        e_modulus_pa=m["e_modulus_pa"], od_m=g["od_m"], wt_m=g["wt_m"],
        submerged_weight_N_m=g["submerged_weight_n_per_m"],
        thermal_expansion_per_K=m["thermal_expansion_per_K"],
    )
    soil = SoilResistance(axial_friction=axial_friction, lateral_friction=lateral_friction)
    restrained = effective_driving_force(
        pipe, temperature_rise_K=load["temperature_rise_K"],
        internal_pressure_pa=load["internal_pressure_pa"], poisson_ratio=m["poisson_ratio"],
        residual_lay_tension_N=load["residual_lay_tension_N"],
    )
    driving, restraint = restrained, _ASSUMED_RESTRAINED
    if ends:
        limit = friction_limited_force(
            axial_friction=axial_friction, submerged_weight_N_m=pipe.submerged_weight_N_m,
            line_length_m=g["line_length_m"], end_a=g["end_a"], end_b=g["end_b"],
            seabed_elevation_range_m=g["seabed_elevation_range_m"],
        )
        ends_text = f"End A {g['end_a']}, End B {g['end_b']}"
        half = " / 2" if g["end_a"] == g["end_b"] == FREE_END else ""
        if limit < restrained:
            driving = limit
            restraint = (f"friction-limited ({ends_text}, seabed elevation range "
                         f"{float(g['seabed_elevation_range_m']):.6g} m): "
                         f"W * (mu_a * L{half} + dz) = {limit:.6g} N "
                         f"is below the fully restrained {restrained:.6g} N")
        elif math.isinf(limit):
            restraint = f"{_FULLY_RESTRAINED} ({ends_text})"
        else:
            # The cap is an upper bound only: it uses the unsigned elevation
            # range, so it does not show that a free-end line reaches full
            # restraint (downhill expansion builds less force).
            restraint = (f"{_SCREENING_RESTRAINED} ({ends_text}): the upper bound "
                         f"W * (mu_a * L{half} + dz) = {limit:.6g} N does not govern; "
                         f"whether the line attains the fully restrained {restrained:.6g} N is not established")
    # A line in net tension (zero driving force) cannot buckle; the governing
    # mode is still the one with the lowest snap-through force.
    governing = screen_modes(pipe, soil, driving if driving > 0.0 else 1.0,
                             modes=FINITE_MODES)[0]
    critical = governing.critical_state.far_field_force_N
    utilisation = governing.utilisation if driving > 0.0 else 0.0
    susceptible = governing.susceptible if driving > 0.0 else False
    return {
        "case_id": case["case_id"],
        "status": "incomplete",
        "driving_force_N": driving,
        "fully_restrained_force_N": restrained,
        "restraint": restraint,
        "governing_mode": governing.mode.value,
        "critical_force_N": critical,
        "critical_buckle_length_m": governing.critical_state.buckle_length_m,
        "utilisation": utilisation,
        "susceptible": susceptible,
        "gaps": [soil_spec["friction_basis"], case["criteria"]["acceptance"]],
        "method": case["method"],
    }
