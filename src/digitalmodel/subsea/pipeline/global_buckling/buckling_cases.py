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
finite mode by :func:`screen_modes`.

Expansion refuses a catalogue whose coefficients differ from the engine's
``MODE_CONSTANTS``, so the cases and the engine cannot drift apart.

Pipe sections, submerged weights, the elastic and thermal properties, the
lay tension and the friction coefficients are caller inputs. The catalogue
holds the mode coefficients only.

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

from digitalmodel.data_systems.engineering_databases import load_lateral_buckling

from .hobbs_lateral import effective_driving_force, screen_modes
from .models import MODE_CONSTANTS, HobbsMode, PipeSection, SoilResistance

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[5] / "data" / "lateral_buckling"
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
    axial_frictions: Any,
    lateral_frictions: Any,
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
    """
    if not pipes:
        raise ValueError("pipes must not be empty")
    for pipe in pipes:
        _check_pipe(pipe)
    temperatures = _numbers("temperature_rises_K", temperature_rises_K, positive=True)
    pressures = _numbers("internal_pressures_pa", internal_pressures_pa, positive=False)
    axial = _numbers("axial_frictions", axial_frictions, positive=True)
    lateral = _numbers("lateral_frictions", lateral_frictions, positive=True)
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
    for pipe, dt, p, fa, fl in itertools.product(pipes, temperatures, pressures, axial, lateral):
        cases.append({
            "case_id": f"{pipe['name']}-dt{dt:g}-p{p / 1e6:g}-fa{fa:g}-fl{fl:g}",
            "status": "incomplete",
            "geometry": {"pipe": pipe["name"], "od_m": float(pipe["od_m"]),
                         "wt_m": float(pipe["wt_m"]),
                         "submerged_weight_n_per_m": float(pipe["submerged_weight_n_per_m"])},
            "material": {"type": "steel line pipe", "e_modulus_pa": float(e_modulus_pa),
                         "thermal_expansion_per_K": float(thermal_expansion_per_K),
                         "poisson_ratio": float(poisson_ratio)},
            "environment": {"water_depth_m": water_depth_m},
            "soil": {"axial_friction": fa, "lateral_friction": fl,
                     "friction_basis": _FRICTION_GAP},
            "load_case": {"type": "lateral_buckling_screening", "temperature_rise_K": dt,
                          "internal_pressure_pa": p,
                          "residual_lay_tension_N": float(residual_lay_tension_N)},
            "criteria": {"modes": criteria, "acceptance": _CRITERIA_GAP},
            "method": f"{METHOD} Table 1, Eqs. 26-29, lateral modes 1-4",
        })
    return cases


def evaluate_case(case: dict[str, Any]) -> dict[str, Any]:
    """Screen one case against the snap-through force of modes 1-4.

    The status stays ``incomplete``: the friction coefficients are caller
    inputs and the DNV-RP-F110 criteria are not established.
    """
    g, m, soil_spec, load = case["geometry"], case["material"], case["soil"], case["load_case"]
    pipe = PipeSection.from_dimensions(
        e_modulus_pa=m["e_modulus_pa"], od_m=g["od_m"], wt_m=g["wt_m"],
        submerged_weight_N_m=g["submerged_weight_n_per_m"],
        thermal_expansion_per_K=m["thermal_expansion_per_K"],
    )
    soil = SoilResistance(axial_friction=soil_spec["axial_friction"],
                          lateral_friction=soil_spec["lateral_friction"])
    driving = effective_driving_force(
        pipe, temperature_rise_K=load["temperature_rise_K"],
        internal_pressure_pa=load["internal_pressure_pa"], poisson_ratio=m["poisson_ratio"],
        residual_lay_tension_N=load["residual_lay_tension_N"],
    )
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
        "governing_mode": governing.mode.value,
        "critical_force_N": critical,
        "critical_buckle_length_m": governing.critical_state.buckle_length_m,
        "utilisation": utilisation,
        "susceptible": susceptible,
        "gaps": [soil_spec["friction_basis"], case["criteria"]["acceptance"]],
        "method": case["method"],
    }
