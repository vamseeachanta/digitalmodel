# ABOUTME: Solver-neutral free-span case specs from parameter ranges (#7298).
# ABOUTME: Expands pipe x span length x gap x current (x sea state); screens by DNV-RP-F105 (2006).
"""Free-span screening case generator, DNV-RP-F105 (February 2006).

``factors_from_catalogue`` reads the cited screening and safety factors of
``data/free_span`` (Table 2-1 and Table 2-2); ``fatigue_criteria_from_catalogue``
reads the fatigue criteria eta (Table 2-2) and gamma_f by free-span type
(Table 2-3). ``expand_cases`` turns pipe
sections and parameter ranges into solver-neutral case specs (geometry,
material, environment, soil, load case, criteria). ``evaluate_case`` screens
one spec with the existing engine: natural frequencies by
:class:`SpanNaturalFrequency` (fundamental mode, Sec. 6.7.2 assumed) and the allowable span by
:class:`SpanAllowableLength` (Sec. 2.3 assumed). The modified in-line screen uses
Uc + Uw even when the current fraction falls below 0.6.

Pipe sections, steel and content densities, span lengths, gaps, currents and
the effective axial force are caller inputs. The catalogue holds factors only.

Optional ``sea_states`` (Hs, Tp pairs, caller inputs) add a last axis. Each
case then carries the significant wave-induced velocity Uw and its period Tu
at the pipe centre (gap + OD/2) from the existing engine
:func:`~.wave_velocity.compute_wave_velocity` (JONSWAP spectrum, linear wave
theory), with the same elevation convention as ``FreespanVIVFatigue``.

:func:`effective_span_for_case` gives Leff/L of Sec. 6.7.9 from the recorded
KV and KL (:func:`effective_span_ratio`). :func:`seabed_span_frequency_for_case`
uses the Table 6-1 single span on seabed coefficients (C1 3.56, C2 4.0, C3 0.4
cross-flow only; February 2006 edition, p. 33), and :func:`seabed_span_stress_for_case`
its C4 (shoulder 14.1 (L/Leff)^2, mid-span 8.6) in the Sec. 6.7.5 unit stress amplitude;
:func:`seabed_span_fatigue_screen_case` runs the fatigue screen with both.

Not established in this slice (see #7298): the use of the shoulder soil
stiffness in the boundary condition, so every case is ``incomplete`` and its
boundary condition is a caller choice. :func:`soil_stiffness_for_case` gives
the Sec. 7.4.10 dynamic stiffness KV and KL of a case (from
``data/pipe_soil_dynamic_stiffness``, Tables 7-5 and 7-6) and
:func:`with_soil_stiffness` records it under ``soil``; the screens do not
apply it. Sea states by
region beyond the one cited scatter. The catalogue holds Table 2-2 for safety
classes low, normal and high (gamma_k and eta by class; gamma_s and gamma_on
for all) and Table 2-3 gamma_f by class and free-span type. The cases carry
the screening factors and the allowable fatigue damage eta under ``criteria``.
``evaluate_case`` computes no fatigue damage; :func:`fatigue_screen_case`
does, for a caller span type and exposure: gamma_f on the natural frequency
in the response (Table 2-3), the Sec. 2.6.2 damage and the Sec. 2.4.1
criterion eta T_life >= T_exposure. ``gamma_f_from_catalogue`` reads the
frequency factor separately when the span type is known.

:func:`to_modular_spec` writes a pinned-pinned case as a modular-generator
spec (a line between two anchors); static equilibrium is not run, see
``MODULAR_BRIDGE_GAPS``.

Coating and concrete layers (``pipe["coatings"]``, caller inputs: name,
thickness, density, from the steel outwards) enter the submerged weight,
the effective mass (their mass) and, through the outer coated diameter, the
added mass, the gap ratio e/D and the onset reduced velocities. Bending
stiffness is the steel pipe's unless the case carries the opt-in key
``geometry.concrete_stiffness_factor`` (CSF, for example the ``csf`` of
:func:`concrete_stiffness_for_case`); :func:`evaluate_case` then applies it as
assumed for F105 Sec. 6.7.2. Positive CSF needs a concrete coating layer, named
by ``geometry.concrete_layer`` (default ``"concrete"``). A coated case without
the key names the stiffening gap.

:func:`region_sea_states` reads them by region of ``data/regional_metocean``,
following the region's scatter references. Regions without a scatter raise
``not established``.

:func:`scatter_sea_states` reads the sea states from a cited row of
``data/wave_scatter`` (first row: NDBC station 44008, 2023), each with its
bin occurrence (hours, probability) and basis, which ``expand_cases`` keeps
under ``environment.sea_state``. A caller sea state may carry the same keys.
"""

from __future__ import annotations

import itertools
import math
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.common import validate
from digitalmodel.data_systems import wave_scatter
from digitalmodel.data_systems.engineering_databases import load_free_span
from digitalmodel.geotechnical.f105_soil_stiffness import (
    f105_soil_stiffness,
    soil_class_from_strength,
)

from .concrete_stiffening import concrete_stiffness_factor
from .models import (
    BoundaryConditionF105,
    PipeSpanInput,
    hydrodynamic_diameter,
    validated_csf,
)
from .span_allowable_length import SpanAllowableLength
from .span_natural_frequency import SpanNaturalFrequency
from .span_onset_screening import SpanOnsetScreening
from .wave_velocity import compute_wave_velocity, jonswap_gamma

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[5] / "data" / "free_span"
NOT_ESTABLISHED = "not established"
STANDARD = "DNV-RP-F105 (2006)"
GRAVITY_M_S2 = 9.80665  # standard gravity, CGPM 1901

# Top-level keys of every case spec, in order.
CASE_SCHEMA = (
    "case_id", "status", "geometry", "material", "environment", "soil",
    "load_case", "criteria", "method",
)
WAVE_METHOD = (
    "significant velocity Uw = 2 sqrt(M0) of the JONSWAP spectrum through linear wave "
    "theory at the pipe centre (free_span.wave_velocity.compute_wave_velocity)"
)
FACTORS = ("gamma_IL", "gamma_CF", "gamma_on_IL", "gamma_on_CF", "gamma_k", "gamma_s")
CRITERIA = FACTORS + ("eta",)  # Table 2-2 damage limit, excluded from PipeSpanInput
# DNV-RP-F105 (2006) Table 2-3 rows, the free-span types of its guidance note.
SPAN_TYPES = ("very_well_defined", "well_defined", "not_well_defined")
_SOIL_GAP = (
    f"{NOT_ESTABLISHED}: F105 dynamic soil stiffness at the span shoulders was not "
    "read from the standard in this slice; the boundary condition is a caller choice"
)


def factors_from_catalogue(
    safety_class: str = "normal", directory: str | Path = DEFAULT_CATALOGUE,
    *, include_eta: bool = False,
) -> dict[str, dict[str, Any]]:
    """Read the six screening factors, optionally including the Table 2-2 damage limit."""
    if not isinstance(include_eta, bool):
        raise ValueError("include_eta must be a boolean")
    return _catalogue_values(CRITERIA if include_eta else FACTORS, safety_class, directory)


def _catalogue_values(
    names: tuple[str, ...], safety_class: str, directory: str | Path,
    span_type: str | None = None,
) -> dict[str, dict[str, Any]]:
    """Require one unambiguous value and source for each requested criterion."""
    if not isinstance(safety_class, str) or safety_class not in ("low", "normal", "high"):
        raise ValueError(f"safety_class {safety_class!r}: {NOT_ESTABLISHED} in data/free_span")
    if "gamma_f" in names and (not isinstance(span_type, str) or span_type not in SPAN_TYPES):
        raise ValueError(f"span_type {span_type!r}: {NOT_ESTABLISHED} in data/free_span")
    if not isinstance(directory, (str, Path)) or not directory:
        raise ValueError("directory must be a non-empty catalogue path")
    result: dict[str, dict[str, Any]] = {}
    for row in load_free_span(directory):
        name = row["factor"]
        if name not in names or row["safety_class"] not in ("all", safety_class):
            continue
        if name == "gamma_f" and row["span_type"] != span_type:
            continue
        if name in result:
            raise ValueError(f"duplicate {name} for safety class {safety_class} in data/free_span")
        result[name] = {"value": row["value"], "source": _row_source(row)}
    missing = [name for name in names if name not in result]
    if missing:
        where = f"safety class {safety_class!r}"
        if span_type is not None:
            where += f" and span type {span_type!r}"
        raise ValueError(f"{', '.join(missing)} for {where}: {NOT_ESTABLISHED} in data/free_span")
    return result


def _row_source(row: dict[str, Any]) -> str:
    citation = row["citation"]
    source = f"{citation['catalogue_number']} ({citation['date'][:4]}) {citation['table']}"
    if row["safety_class"] != "all":
        source += f", safety class {row['safety_class']}"
    if "span_type" in row:
        source += f", span type {row['span_type']}"
    return source


def fatigue_criteria_from_catalogue(
    safety_class: str, span_type: str, directory: str | Path = DEFAULT_CATALOGUE
) -> dict[str, dict[str, Any]]:
    """Return eta and gamma_f, each with its value and source, for one span.

    eta is the allowable fatigue damage of DNV-RP-F105 (2006) Table 2-2 for the
    safety class; gamma_f is the Table 2-3 safety factor on the natural
    frequency (fn / gamma_f) for the class and free-span type, one of
    ``SPAN_TYPES``. Raises ValueError naming the gap when the catalogue holds
    no value for the class or span type.
    """
    return _catalogue_values(("eta", "gamma_f"), safety_class, directory, span_type)


def gamma_f_from_catalogue(
    safety_class: str, span_type: str, directory: str | Path = DEFAULT_CATALOGUE
) -> dict[str, Any]:
    """Read the DNV-RP-F105 (2006) Table 2-3 divisor for natural frequency and its source."""
    return _catalogue_values(("gamma_f",), safety_class, directory, span_type)["gamma_f"]


def _numbers(name: str, values: Any, *, positive: bool) -> list[float]:
    """Return a non-empty 1-D sequence of finite reals as floats.

    Accepted domain: Python or NumPy real numbers (NumPy integer and float
    types included), each greater than zero when ``positive`` and at least
    zero otherwise. ``digitalmodel.common.validate`` refuses booleans,
    masked entries, NaN, infinities, None, time values, complex values and
    text; a scalar where a sequence is due, and an empty sequence, are
    refused here.
    """
    numbers = validate.non_negative_values(name, values)
    if numbers.ndim != 1:
        raise ValueError(f"{name} must be a one-dimensional sequence of numbers")
    if numbers.size == 0:
        raise ValueError(f"{name} must not be empty")
    if positive:
        return [validate.positive(name, value) for value in numbers]
    return [validate.non_negative(name, value) for value in numbers]


_COATING_KEYS = {"name", "thickness_m", "density_kgm3"}


def _check_pipe(pipe: dict[str, Any]) -> dict[str, Any]:
    for key in ("name", "od_m", "wt_m"):
        if key not in pipe:
            raise ValueError(f"pipe needs {key!r}")
    od, wt = _numbers("pipe od_m and wt_m", [pipe["od_m"], pipe["wt_m"]], positive=True)
    if 2 * wt >= od:
        raise ValueError(f"pipe {pipe['name']!r}: wall must be less than half the OD")
    return {**pipe, "coatings": _coatings(pipe)}


def _coatings(pipe: dict[str, Any]) -> list[dict[str, Any]]:
    """Validated coating layers of a pipe, from the steel outwards."""
    layers = []
    for layer in pipe.get("coatings", []) or []:
        if not isinstance(layer, dict) or set(layer) != _COATING_KEYS:
            raise ValueError(f"pipe {pipe['name']!r}: a coating needs exactly "
                             f"{sorted(_COATING_KEYS)}")
        thickness, density = _numbers("coating thickness_m and density_kgm3",
                                      [layer["thickness_m"], layer["density_kgm3"]],
                                      positive=True)
        layers.append({"name": str(layer["name"]), "thickness_m": thickness,
                       "density_kgm3": density})
    return layers


def _check_submerged(depth: float, crown: float) -> None:
    if validate.positive("water_depth_m", depth) < crown and not math.isclose(depth, crown, rel_tol=1e-15):
        raise ValueError("water_depth_m must reach the crown for a fully submerged span")


def expand_cases(
    *,
    pipes: list[dict[str, Any]],
    span_lengths_m: Any,
    gaps_m: Any,
    current_velocities_ms: Any,
    water_depth_m: float | None = None,
    effective_axial_force_n: float = 0.0,
    boundary_condition: str = "pinned-pinned",
    steel_density_kgm3: float = 7850.0,
    content_density_kgm3: float = 900.0,
    water_density_kgm3: float = 1025.0,
    safety_class: str = "normal",
    catalogue: str | Path = DEFAULT_CATALOGUE,
    sea_states: list[dict[str, float]] | None = None,
) -> list[dict[str, Any]]:
    """Expand pipes and ranges into solver-neutral free-span case specs.

    Returns one dict per combination, in the order pipe, span length, gap,
    current (then sea state, when given); keys as in ``CASE_SCHEMA``.
    Densities are caller inputs; the defaults are those of
    :class:`PipeSpanInput`, not catalogue values.

    ``sea_states`` is a list of ``{"hs_m": Hs, "tp_s": Tp}`` and needs
    ``water_depth_m``. Each case then gets ``environment.sea_state``, the
    wave-induced velocity ``wave_velocity_ms`` and its period
    ``wave_period_tu_s`` at the pipe centre. Without it, cases carry zero wave
    velocity, as before. A sea state may also carry ``probability``,
    ``hours``, ``basis`` and ``scatter_case`` (see :func:`scatter_sea_states`);
    other keys are refused.

    A pipe may carry ``coatings``: a list of ``{"name", "thickness_m",
    "density_kgm3"}`` from the steel outwards (caller inputs). Each case then
    records them with ``geometry.outer_diameter_m``; they enter the submerged
    weight only (see the module note).
    """
    if not pipes:
        raise ValueError("pipes must not be empty")
    pipes = [_check_pipe(pipe) for pipe in pipes]
    spans = _numbers("span_lengths_m", span_lengths_m, positive=True)
    gaps = _numbers("gaps_m", gaps_m, positive=False)
    currents = _numbers("current_velocities_ms", current_velocities_ms, positive=False)
    # An empty pipe (as-laid interpretation of F105 Sec. 2.3.1 assumed)
    # is a valid case, as in the engine; steel and water must be positive.
    steel_density_kgm3 = validate.positive("steel_density_kgm3", steel_density_kgm3)
    content_density_kgm3 = validate.non_negative("content_density_kgm3", content_density_kgm3)
    water_density_kgm3 = validate.positive("water_density_kgm3", water_density_kgm3)
    if water_depth_m is not None:
        water_depth_m = validate.positive("water_depth_m", water_depth_m)
    effective_axial_force_n = validate.finite("effective_axial_force_n", effective_axial_force_n)
    BoundaryConditionF105(boundary_condition)
    factors = factors_from_catalogue(safety_class, catalogue, include_eta=True)
    states = _sea_states(sea_states, water_depth_m)

    cases = []
    for pipe, span, gap, current, state in itertools.product(pipes, spans, gaps, currents,
                                                             states):
        case_id = f"{pipe['name']}-l{span:g}-e{gap:g}-u{current:g}"
        environment: dict[str, Any] = {
            "water_depth_m": water_depth_m, "current_velocity_ms": current,
            "wave_velocity_ms": 0.0, "water_density_kgm3": float(water_density_kgm3)}
        coatings = [layer.copy() for layer in pipe["coatings"]]
        outer_diameter = float(pipe["od_m"]) + 2 * sum(c["thickness_m"] for c in coatings)
        if water_depth_m is not None:
            _check_submerged(water_depth_m, gap + outer_diameter)
        method = (f"{STANDARD} Sec. 2.3 screening, "
                  "Sec. 6.7.2 natural frequency (fundamental mode, clause assumed)")
        if state is not None:
            method += (". The modified in-line screen uses Uc + Uw without a minimum current "
                       "fraction (Sec. 2.3.3 assumed pending edition verification)")
            case_id += f"-hs{state['hs_m']:g}-tp{state['tp_s']:g}"
            # Kinematics at the centre of the coated pipe (gap + outer diameter / 2).
            wave = compute_wave_velocity(Hs=state["hs_m"], Tp=state["tp_s"],
                                         water_depth_m=water_depth_m,
                                         pipe_elevation_m=gap, pipe_od_m=outer_diameter)
            environment.update(sea_state=dict(state), wave_velocity_ms=wave.Uw_ms,
                               wave_period_tu_s=wave.Tu_s, wave_velocity_method=WAVE_METHOD)
        cases.append({
            "case_id": case_id,
            "status": "incomplete",
            "geometry": {
                "pipe": pipe["name"], "od_m": float(pipe["od_m"]), "wt_m": float(pipe["wt_m"]),
                "coatings": coatings, "outer_diameter_m": outer_diameter,
                "span_length_m": span, "seabed_gap_m": gap, "sag_m": 0.0,
                "boundary_condition": boundary_condition,
            },
            "material": {"type": "steel line pipe", "e_modulus_pa": 207e9,
                         "steel_density_kgm3": float(steel_density_kgm3)},
            "environment": environment,
            "soil": {"dynamic_stiffness": _SOIL_GAP},
            "load_case": {"type": "free_span_viv_screening",
                          "content_density_kgm3": float(content_density_kgm3),
                          "effective_axial_force_n": float(effective_axial_force_n)},
            "criteria": {"safety_class": safety_class,
                         **{name: dict(factors[name]) for name in CRITERIA}},
            "method": method,
        })
    if len({case["case_id"] for case in cases}) != len(cases):
        raise ValueError("duplicate case_id in free-span cases")
    return cases


def _sea_states(sea_states: Any, water_depth_m: float | None) -> list[Any]:
    if sea_states is None:
        return [None]
    if not isinstance(sea_states, (list, tuple)) or not sea_states:
        raise ValueError("sea_states must be a non-empty list of {'hs_m', 'tp_s'}")
    if water_depth_m is None:
        raise ValueError("sea_states need water_depth_m")
    states = []
    for index, state in enumerate(sea_states):
        if not isinstance(state, dict):
            raise ValueError(f"sea_states[{index}] must be a mapping with hs_m and tp_s")
        for key in ("hs_m", "tp_s"):
            if key not in state:
                raise ValueError(f"sea_states[{index}] needs {key!r}")
            _numbers(f"sea_states[{index}] {key}", [state[key]], positive=True)
        unknown = sorted(set(state) - {"hs_m", "tp_s", *_OCCURRENCE_KEYS})
        if unknown:
            raise ValueError(f"sea_states[{index}]: unknown key {unknown[0]!r}")
        clean = {"hs_m": float(state["hs_m"]), "tp_s": float(state["tp_s"])}
        clean.update(_occurrence(state, index))
        states.append(clean)
    return states


# Optional occurrence keys of a sea state read from a scatter (scatter_sea_states).
_OCCURRENCE_KEYS = ("probability", "hours", "basis", "scatter_case")


def _occurrence(state: dict[str, Any], index: int) -> dict[str, Any]:
    out: dict[str, Any] = {}
    if "probability" in state:
        value = state["probability"]
        try:
            out["probability"] = validate.in_range(
                f"sea_states[{index}] probability", value, 0.0, 1.0)
        except TypeError as exc:
            raise ValueError(f"sea_states[{index}] probability must lie in [0, 1]") from exc
    if "hours" in state:
        value = state["hours"]
        if isinstance(value, bool) or not isinstance(value, int) or value < 0:
            raise ValueError(f"sea_states[{index}] hours must be a non-negative integer")
        out["hours"] = value
    for key in ("basis", "scatter_case"):
        if key in state:
            if not isinstance(state[key], str) or not state[key].strip():
                raise ValueError(f"sea_states[{index}] {key} must be a non-empty string")
            out[key] = state[key]
    return out


def scatter_sea_states(row_id: str, *, min_probability: float = 0.0,
                       directory: str | Path | None = None) -> dict[str, Any]:
    """Sea states for ``expand_cases`` from a cited row of ``data/wave_scatter``.

    One sea state per non-empty Hs-Tp bin with probability >= ``min_probability``
    (bin centres, the convention of ``wave_scatter.sea_state_cases``), each with
    its ``hours``, ``probability`` (over the valid hours of the record), the
    scatter ``basis`` statement and ``scatter_case`` id. Bins below the floor
    are left out and their probability is not redistributed.

    Returns ``{"water_depth_m": station depth, "sea_states": [...]}``. The
    station depth is the record's; a site at another depth is a caller choice
    passed as ``water_depth_m`` to ``expand_cases``.
    """
    kwargs = {} if directory is None else {"directory": directory}
    cases = wave_scatter.sea_state_cases(row_id, min_probability=min_probability, **kwargs)
    states = []
    depth = None
    for case in cases:
        environment = case["environment"]
        depth = environment["water_depth_m"]
        occurrence = environment["occurrence"]
        states.append({
            "hs_m": environment["wave"]["hs_m"], "tp_s": environment["wave"]["tp_s"],
            "hours": occurrence["hours"], "probability": occurrence["probability"],
            "basis": case["basis"]["statement"], "scatter_case": case["case_id"],
        })
    if not states:
        raise ValueError(f"{row_id}: no scatter bin reaches min_probability {min_probability:g}")
    return {"water_depth_m": float(depth), "sea_states": states}


def region_sea_states(region_id: str, *, min_probability: float = 0.0) -> dict[str, Any]:
    """Sea states for ``expand_cases`` from a region of ``data/regional_metocean``.

    Follows the region's ``scatter_diagrams`` references to ``data/wave_scatter``
    and returns the sea states of :func:`scatter_sea_states` for each of them, in
    the listed order. Raises ValueError for an unknown region, for a region that
    lists no scatter (``not established``) and for references whose station water
    depths differ (one depth per case set).

    Returns ``{"region", "water_depth_m", "scatter_records", "sea_states"}``.
    """
    from digitalmodel.data_systems import regional_metocean

    catalogue = regional_metocean.load_regional_metocean()
    if region_id not in catalogue.regions:
        raise ValueError(f"unknown region {region_id!r} in data/regional_metocean")
    region = catalogue.regions[region_id]
    refs = [ref["record_id"] for ref in region["scatter_diagrams"]]
    if not refs:
        raise ValueError(f"{region_id}: sea states {NOT_ESTABLISHED}; the region lists no "
                         "scatter diagram in data/regional_metocean")
    depths: set[float] = set()
    states: list[dict[str, Any]] = []
    for record_id in refs:
        out = scatter_sea_states(record_id, min_probability=min_probability)
        depths.add(out["water_depth_m"])
        states.extend(out["sea_states"])
    if len(depths) > 1:
        raise ValueError(f"{region_id}: scatter stations lie in different water depths "
                         f"{sorted(depths)} m; pass one record to scatter_sea_states")
    return {"region": region_id, "water_depth_m": depths.pop(),
            "scatter_records": refs, "sea_states": states}


def _span_input(case: dict[str, Any]) -> PipeSpanInput:
    g, m, env, load = case["geometry"], case["material"], case["environment"], case["load_case"]
    if env.get("sea_state") is not None and env.get("wave_velocity_ms") is None:
        raise ValueError("wave_velocity_ms must be resolved for a sea state")
    crit = {name: case["criteria"][name]["value"] for name in FACTORS}
    # Check the stiffness credit (and its layer) before the coating mass uses it.
    csf = case_concrete_stiffness_factor(case)
    return PipeSpanInput(
        od_m=g["od_m"], wt_m=g["wt_m"], span_length_m=g["span_length_m"],
        e_modulus_pa=m["e_modulus_pa"], steel_density_kgm3=m["steel_density_kgm3"],
        content_density_kgm3=load["content_density_kgm3"],
        water_density_kgm3=env["water_density_kgm3"],
        current_velocity_ms=env["current_velocity_ms"],
        wave_velocity_ms=env["wave_velocity_ms"],
        seabed_gap_m=g["seabed_gap_m"], bc=BoundaryConditionF105(g["boundary_condition"]),
        sag_m=g["sag_m"], effective_axial_force_N=load["effective_axial_force_n"],
        coating_mass_kgm=coating_mass_kg_per_m(case),
        hydrodynamic_od_m=_outer_diameter(g),
        concrete_stiffness_factor=csf,
        **crit,
    )


def case_concrete_stiffness_factor(case: dict[str, Any]) -> float:
    """The case's opt-in ``geometry.concrete_stiffness_factor`` (CSF), 0 when absent.

    A caller input, for example the ``csf`` of :func:`concrete_stiffness_for_case`;
    the screen accepts finite CSF >= 0 (F105 Sec. 6.2.5 assumed), see
    :func:`~.models.validated_csf`. Positive CSF credits the stiffness of a
    concrete layer, so it needs one: a coating named by the optional
    ``geometry.concrete_layer`` (text, default ``"concrete"``), the same name
    :func:`concrete_stiffness_for_case` takes as ``layer``. A case whose
    coatings are, for example, fusion-bonded epoxy only is refused. The first
    layer of that name is the one credited (as in
    :func:`concrete_stiffness_for_case`); its ``thickness_m`` must be a finite
    real scalar > 0 (``digitalmodel.common.validate.positive``), so a zero,
    negative, NaN, infinite, missing, Boolean, text, complex, datetime or
    timedelta thickness is refused with ValueError when CSF is positive.
    """
    g = case["geometry"]
    name = f"case {case.get('case_id')!r}: geometry.concrete_stiffness_factor"
    value = validated_csf(g.get("concrete_stiffness_factor", 0.0), name)
    if value > 0:
        layer = g.get("concrete_layer", "concrete")
        if not isinstance(layer, str) or not layer.strip():
            raise ValueError(f"case {case.get('case_id')!r}: geometry.concrete_layer "
                             f"must be a nonempty layer name, got {layer!r}")
        coatings = g.get("coatings") or []
        if not coatings:
            raise ValueError(f"{name} requires geometry.coatings when positive")
        credited = next((c for c in coatings if isinstance(c, dict)
                         and c.get("name") == layer), None)
        if credited is None:
            raise ValueError(f"{name} requires a concrete coating layer named {layer!r} "
                             f"(geometry.concrete_layer) when positive")
        # A zero-thickness ring has no area and no bending stiffness to credit.
        thickness = f"case {case.get('case_id')!r}: coating {layer!r} thickness_m"
        try:
            validate.positive(thickness, credited.get("thickness_m"))
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
    return value


def _outer_diameter(g: dict[str, Any]) -> float:
    """Use the same coating rings for displaced water and shoulder stiffness."""
    if not g.get("coatings"):
        return g.get("outer_diameter_m", g["od_m"])
    return g["od_m"] + 2 * sum(layer["thickness_m"] for layer in g["coatings"])


def coating_mass_kg_per_m(case: dict[str, Any]) -> float:
    """Mass of the coating layers per metre [kg/m], each a ring on the diameter below it."""
    g = case["geometry"]
    diameter, mass = g["od_m"], 0.0
    for layer in g.get("coatings", []):
        outside = diameter + 2 * layer["thickness_m"]
        mass += math.pi / 4 * (outside**2 - diameter**2) * layer["density_kgm3"]
        diameter = outside
    return mass


def submerged_weight_n_per_m(case: dict[str, Any]) -> float:
    """Steel, contents and coating layers minus displaced water [N/m].

    Each layer is a ring on the diameter below it; the water displaced is that
    of the outer (coated) diameter. A case without ``coatings`` is the bare pipe.
    """
    g, m, env, load = case["geometry"], case["material"], case["environment"], case["load_case"]
    od, wt = g["od_m"], g["wt_m"]
    steel = math.pi / 4 * (od**2 - (od - 2 * wt) ** 2)
    bore = math.pi / 4 * (od - 2 * wt) ** 2
    mass = (steel * m["steel_density_kgm3"] + bore * load["content_density_kgm3"]
            + coating_mass_kg_per_m(case))
    diameter = od + 2 * sum(layer["thickness_m"] for layer in g.get("coatings", []))
    return GRAVITY_M_S2 * (mass - math.pi / 4 * diameter**2 * env["water_density_kgm3"])


def concrete_stiffness_for_case(
    case: dict[str, Any],
    *,
    layer: str,
    concrete_strength_pa: float,
    corrosion_coating: str,
    pipe_joint_length_m: float | None = None,
    field_joint_length_m: float | None = None,
) -> dict[str, Any]:
    """CSF of the case's coating layer named ``layer`` (F105 Sec. 6.2.5 and 6.2.7, assumed).

    The concrete sits on the diameter below it (steel OD plus inner layers).
    Reported only: :func:`evaluate_case` keeps the steel bending stiffness, as
    F105 Sec. 6.2.3 (assumed pending verification against the publisher's
    edition) normally disregards the coating's stiffening, unless the caller
    sets ``case["geometry"]["concrete_stiffness_factor"]`` to its ``csf``.

    Domain: ``layer`` is nonempty text naming exactly one of
    ``case["geometry"]["coatings"]``; ``geometry.od_m`` and the ``thickness_m``
    of each layer inside the named one pass ``digitalmodel.common.validate.positive``
    (TypeError for Boolean, None, text, complex, datetime or timedelta,
    ValueError for NaN, infinity, zero or negative). The numbers handed to
    :func:`~.concrete_stiffening.concrete_stiffness_factor` meet its domain.
    """
    g, m = case["geometry"], case["material"]
    if not isinstance(layer, str) or not layer.strip():
        raise ValueError(f"layer must be a nonempty layer name, got {layer!r}")
    diameter = validate.positive("geometry.od_m", g["od_m"])
    coatings = g.get("coatings") or []
    if sum(coating["name"] == layer for coating in coatings) > 1:
        raise ValueError(f"multiple coating layers named {layer!r}")
    for coating in coatings:
        if coating["name"] == layer:
            return concrete_stiffness_factor(
                steel_od_m=g["od_m"], steel_wt_m=g["wt_m"],
                steel_e_modulus_pa=m["e_modulus_pa"],
                concrete_inner_diameter_m=diameter,
                concrete_thickness_m=coating["thickness_m"],
                concrete_strength_pa=concrete_strength_pa,
                corrosion_coating=corrosion_coating,
                pipe_joint_length_m=pipe_joint_length_m,
                field_joint_length_m=field_joint_length_m,
            )
        diameter += 2 * validate.positive(f"coating {coating['name']!r} thickness_m",
                                          coating["thickness_m"])
    raise ValueError(f"case {case['case_id']!r} has no coating layer named {layer!r}")


_SOIL_APPLIED_GAP = (
    f"{NOT_ESTABLISHED}: the shoulder soil stiffness under soil.dynamic_stiffness "
    f"({STANDARD} Sec. 7.4.10) is recorded, not applied; the boundary condition "
    "and the natural frequency coefficients do not depend on it here"
)


def specific_mass_ratio(case: dict[str, Any]) -> float:
    """rs of F105 Sec. 7.4.10: pipe mass without added mass over displaced water mass.

    The pipe mass is steel, contents and coating layers per metre (the mass
    that bears on the shoulders, assumed: F105 names the pipe mass without
    defining contents); the displaced water is that of the outer (coated) diameter.
    """
    g, m, env, load = case["geometry"], case["material"], case["environment"], case["load_case"]
    od, wt = g["od_m"], g["wt_m"]
    mass = (math.pi / 4 * (od**2 - (od - 2 * wt) ** 2) * m["steel_density_kgm3"]
            + math.pi / 4 * (od - 2 * wt) ** 2 * load["content_density_kgm3"]
            + coating_mass_kg_per_m(case))
    diameter = _outer_diameter(g)
    supplied = g.get("outer_diameter_m", diameter)
    if supplied is None or not math.isclose(supplied, diameter, rel_tol=1e-12):
        raise ValueError("geometry.outer_diameter_m differs from the coated diameter")
    return mass / (math.pi / 4 * diameter**2 * env["water_density_kgm3"])


def soil_stiffness_for_case(
    case: dict[str, Any],
    *,
    soil: str,
    drainage: str,
    soil_class: str | None = None,
    strength: float | None = None,
    sand_lateral_as_loose: bool = True,
) -> dict[str, Any]:
    """F105 Sec. 7.4.10 shoulder stiffness KV, KL (kN/m/m) for the case's pipe.

    Give exactly one of ``soil_class`` (Table 7-5 or 7-6) or ``strength``
    (friction angle in degrees for sand, su in kPa for clay; class from
    Table 7-1 or 7-2). D is the outer (coated) diameter and rs is
    :func:`specific_mass_ratio`; outside 1.2 < rs < 2.0 the stiffness is
    refused, as Sec. 7.4.10 limits its validity.
    """
    if (soil_class is None) == (strength is None):
        raise ValueError("give exactly one of soil_class or strength")
    if strength is not None:
        soil_class = soil_class_from_strength(soil, strength)
    ratio = specific_mass_ratio(case)
    diameter = _outer_diameter(case["geometry"])
    out = f105_soil_stiffness(soil, soil_class, diameter, ratio, drainage=drainage,
                              sand_lateral_as_loose=sand_lateral_as_loose)
    return {**out, "specific_mass_ratio": ratio, "outer_diameter_m": diameter,
            "drainage": drainage}


def _checked_stiffness(stiffness: Any) -> dict[str, Any]:
    """Require both directions before recording or using a stiffness pair."""
    if not isinstance(stiffness, dict):
        raise ValueError("record soil stiffness with with_soil_stiffness first")
    checked = dict(stiffness)
    for key in ("kv_kn_m_m", "kl_kn_m_m"):
        try:
            checked[key] = validate.positive(key, stiffness.get(key))
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
    return checked


def with_soil_stiffness(case: dict[str, Any], stiffness: dict[str, Any]) -> dict[str, Any]:
    """Copy of ``case`` with ``stiffness`` recorded under ``soil.dynamic_stiffness``.

    The stiffness must come from :func:`soil_stiffness_for_case` on a case of
    the same outer diameter and rs. The screens still use the caller boundary
    condition; the case stays ``incomplete``.
    """
    diameter = _outer_diameter(case["geometry"])
    stiffness = _checked_stiffness(stiffness)
    if stiffness.get("outer_diameter_m") != diameter:
        raise ValueError(f"case {case['case_id']!r}: stiffness outer diameter "
                         f"{stiffness.get('outer_diameter_m')!r} m differs from {diameter} m")
    if not math.isclose(stiffness.get("specific_mass_ratio", math.nan),
                        specific_mass_ratio(case), rel_tol=1e-12):
        raise ValueError(f"case {case['case_id']!r}: stiffness rs differs from the case")
    updated = {**case, "soil": {**case["soil"], "dynamic_stiffness": stiffness}}
    return updated


EFFECTIVE_SPAN_SOURCE = f"{STANDARD} Sec. 6.7.9, p. 33 (after Hobbs, 1986)"
#: beta range plotted in F105 (2006) Figure 6-1, p. 34; outside it Leff/L is refused.
EFFECTIVE_SPAN_BETA_RANGE = (2.0, 6.0)
_EFFECTIVE_SPAN_GAPS = (
    f"{NOT_ESTABLISHED}: Leff/L here uses the dynamic stiffness of Sec. 7.4.10; "
    f"{STANDARD} Sec. 6.7.6, Sec. 6.7.7 and Table 6-1 note 4 require the static soil "
    "stiffness for the static bending moment, the static deflection and C5, and no "
    "static stiffness is held",
    f"{NOT_ESTABLISHED}: Leff/L is reported, not applied; the natural frequency and "
    "allowable span screens still use the caller boundary condition",
)


def effective_span_ratio(
    soil_stiffness_n_per_m2: float,
    span_length_m: float,
    bending_stiffness_nm2: float,
    *,
    concrete_stiffness_factor: float = 0.0,
) -> dict[str, Any]:
    """Leff/L of a single span on the seabed, F105 (2006) Sec. 6.7.9, p. 33.

    ``beta = log10(K L^4 / ((1 + CSF) E I))`` with K the relevant soil
    stiffness per unit length (vertical or horizontal, static or dynamic) in
    N/m/m; ``Leff/L = 4.73 / (-0.066 beta^2 + 1.02 beta + 0.63)`` for
    beta >= 2.7 and ``4.73 / (0.036 beta^2 + 0.61 beta + 1.0)`` below.
    beta outside Figure 6-1 (2 to 6, p. 34) is refused: below it the lower
    branch reaches negative lengths, for example a 0.5 m span.
    """
    for name, value in (("soil_stiffness_n_per_m2", soil_stiffness_n_per_m2),
                        ("span_length_m", span_length_m),
                        ("bending_stiffness_nm2", bending_stiffness_nm2)):
        if (isinstance(value, bool) or not isinstance(value, (int, float))
                or not math.isfinite(value) or value <= 0):
            raise ValueError(f"{name} must be a finite number > 0, got {value!r}")
    csf = concrete_stiffness_factor
    if (isinstance(csf, bool) or not isinstance(csf, (int, float))
            or not math.isfinite(csf) or csf < 0):
        raise ValueError(f"concrete_stiffness_factor must be a finite number >= 0, got {csf!r}")
    beta = math.log10(soil_stiffness_n_per_m2 * span_length_m**4
                      / ((1.0 + csf) * bending_stiffness_nm2))
    low, high = EFFECTIVE_SPAN_BETA_RANGE
    if not low - 1e-9 <= beta <= high + 1e-9:
        raise ValueError(
            f"beta {beta:.6f} is outside {STANDARD} Figure 6-1 (p. 34, beta {low:g} to "
            f"{high:g}); Leff/L is {NOT_ESTABLISHED} there (the lower branch turns "
            "negative below beta -1.84 and the upper branch rises again above 7.73)")
    if beta >= 2.7:
        ratio = 4.73 / (-0.066 * beta**2 + 1.02 * beta + 0.63)
    else:
        ratio = 4.73 / (0.036 * beta**2 + 0.61 * beta + 1.0)
    return {"beta": beta, "leff_over_l": ratio, "source": EFFECTIVE_SPAN_SOURCE}


def effective_span_for_case(case: dict[str, Any]) -> dict[str, Any]:
    """Leff/L and Leff of a case from its recorded KV (cross-flow) and KL (in-line).

    The case must carry ``soil.dynamic_stiffness`` from :func:`with_soil_stiffness`.
    EI is the steel pipe's; the case CSF (:func:`case_concrete_stiffness_factor`)
    enters beta as in Sec. 6.7.9. The screens are not changed (see ``gaps``).
    """
    stiffness = _checked_stiffness(case["soil"].get("dynamic_stiffness"))
    g, m = case["geometry"], case["material"]
    od, wt, span = g["od_m"], g["wt_m"], g["span_length_m"]
    ei = m["e_modulus_pa"] * math.pi / 64.0 * (od**4 - (od - 2 * wt) ** 4)
    csf = case_concrete_stiffness_factor(case)
    out: dict[str, Any] = {"case_id": case["case_id"], "bending_stiffness_nm2": ei,
                           "concrete_stiffness_factor": csf,
                           "stiffness_basis": "dynamic (Sec. 7.4.10)"}
    for direction, key in (("cross_flow", "kv_kn_m_m"), ("in_line", "kl_kn_m_m")):
        k = stiffness[key]
        res = effective_span_ratio(k * 1e3, span, ei, concrete_stiffness_factor=csf)
        out[direction] = {"soil_stiffness_kn_m_m": k, "beta": res["beta"],
                          "leff_over_l": res["leff_over_l"],
                          "leff_m": res["leff_over_l"] * span}
    out["source"] = EFFECTIVE_SPAN_SOURCE
    out["gaps"] = list(_EFFECTIVE_SPAN_GAPS)
    return out


#: F105 (February 2006) Table 6-1, p. 33, column "single span on seabed":
#: C1 3.56, C2 4.0 and C3 0.4, in the Sec. 6.7.2 expressions on p. 32; C4 14.1
#: (L/Leff)^2 at the shoulder and 8.6 at mid-span, in Sec. 6.7.5 (p. 33).
#: Table 6-1 note 1: C3 = 0 is normally assumed in-line if the steady current
#: is not accounted for; Sec. 6.7.2 says delta is normally ignored in-line.
SEABED_SPAN_C1 = 3.56
SEABED_SPAN_C2 = 4.0
SEABED_SPAN_C3 = 0.4
SEABED_SPAN_C4_SHOULDER = 14.1
SEABED_SPAN_C4_MID_SPAN = 8.6
SEABED_SPAN_SOURCE = (
    f"{STANDARD} Sec. 6.7.2 (p. 32) and Table 6-1 (p. 33), February 2006 edition "
    f"(single span on seabed, C1 {SEABED_SPAN_C1}, C2 {SEABED_SPAN_C2}, "
    f"C3 {SEABED_SPAN_C3} cross-flow only, with "
    f"Pcr = (1 + CSF) C2 pi^2 EI / Leff^2). Leff from {EFFECTIVE_SPAN_SOURCE}"
)
_SEABED_SPAN_GAPS = (
    _EFFECTIVE_SPAN_GAPS[0],
    f"{NOT_ESTABLISHED}: the static deflection delta is the caller's sag_m; "
    f"{STANDARD} Sec. 6.7.7 estimates it with the static soil stiffness, which is not held",
    f"{NOT_ESTABLISHED}: evaluate_case and fatigue_screen_case still use the caller "
    "boundary condition and L, not Leff (seabed_span_onset_for_case, "
    "seabed_span_screen_for_case, seabed_span_allowable_for_case and "
    "seabed_span_fatigue_screen_case apply Leff to the onset screen, to the Sec. 2.3.3 "
    "and 2.3.4 criteria at the case span, to the allowable span length and to the "
    "fatigue screen)",
    f"{NOT_ESTABLISHED}: ULS check of {STANDARD} Sec. 2.5",
)


def seabed_span_frequency_for_case(case: dict[str, Any]) -> dict[str, Any]:
    """Natural frequencies of a single span on the seabed with Leff, F105 (2006).

    Sec. 6.7.2 (p. 32) with Table 6-1 (p. 33), single span on seabed, C1 = 3.56
    and C2 = 4.0, of the February 2006 edition:
    in ``f1 = C1 sqrt(1 + CSF) sqrt(EI / (me Leff^4)) sqrt(1 + Seff / Pcr)``
    with ``Pcr = (1 + CSF) C2 pi^2 EI / Leff^2``. Leff is that of
    :func:`effective_span_for_case`: from KV for cross-flow and from KL for in-line.
    me is the effective mass of :class:`SpanNaturalFrequency` (Sec. 6.9.1 added mass).
    The case boundary condition is not used. The sag term ``C3 (delta/D)^2``
    (C3 = 0.4, delta the case ``sag_m``, D the coated outer diameter) enters
    the cross-flow frequency only: Sec. 6.7.2 ignores delta in-line (Table 6-1
    note 1). A span at or beyond Pcr is refused.
    """
    try:
        s_eff = validate.finite(
            "effective_axial_force_n", case["load_case"]["effective_axial_force_n"])
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    leff = effective_span_for_case(case)
    # me does not depend on Seff; Seff 0 keeps the caller-BC stability check out.
    unloaded = {**case, "load_case": {**case["load_case"], "effective_axial_force_n": 0.0}}
    freq = SpanNaturalFrequency(_span_input(unloaded)).compute()
    ei, me = leff["bending_stiffness_nm2"], freq.m_effective_kgm
    csf = leff["concrete_stiffness_factor"]
    sag = case["geometry"]["sag_m"]
    sag_term = SEABED_SPAN_C3 * (sag / hydrodynamic_diameter(_span_input(case))) ** 2
    out: dict[str, Any] = {
        "case_id": case["case_id"], "status": "incomplete",
        "boundary_condition": "single span on seabed",
        "c1": SEABED_SPAN_C1, "c2": SEABED_SPAN_C2, "c3": SEABED_SPAN_C3,
        "concrete_stiffness_factor": csf, "bending_stiffness_nm2": ei,
        "m_effective_kgm": me, "effective_axial_force_n": s_eff, "sag_m": sag,
    }
    for direction in ("cross_flow", "in_line"):
        le = leff[direction]["leff_m"]
        p_cr = (1.0 + csf) * SEABED_SPAN_C2 * math.pi**2 * ei / le**2
        if 1.0 + s_eff / p_cr <= 0:
            raise ValueError(
                f"case {case['case_id']!r}: Seff {s_eff} N reaches Pcr {p_cr} N "
                f"({direction}, Leff {le} m); the span has buckled")
        axial = 1.0 + s_eff / p_cr + (sag_term if direction == "cross_flow" else 0.0)
        fn = (SEABED_SPAN_C1 * math.sqrt(1.0 + csf) * math.sqrt(ei / (me * le**4))
              * math.sqrt(axial))
        out[direction] = {**leff[direction], "critical_buckling_load_n": p_cr,
                          "fn_hz": fn}
    out["fn_CF_hz"] = out["cross_flow"]["fn_hz"]
    out["fn_IL_hz"] = out["in_line"]["fn_hz"]
    out["source"] = SEABED_SPAN_SOURCE
    out["gaps"] = list(_SEABED_SPAN_GAPS)
    return out


SEABED_SPAN_STRESS_SOURCE = (
    f"{STANDARD} Sec. 6.7.5 (p. 33), A = C4 (1 + CSF) D (Ds - t) E / Leff^2, with "
    f"Table 6-1 (p. 33), single span on seabed: C4 {SEABED_SPAN_C4_SHOULDER} (L/Leff)^2 "
    f"at the shoulder and {SEABED_SPAN_C4_MID_SPAN} at mid-span, February 2006 edition. "
    f"Leff from {EFFECTIVE_SPAN_SOURCE}"
)


def seabed_span_stress_for_case(case: dict[str, Any]) -> dict[str, Any]:
    """Unit diameter stress amplitude of a single span on the seabed with Leff.

    F105 (2006) Sec. 6.7.5 (p. 33): ``A = C4 (1 + CSF) D (Ds - t) E / Leff^2``
    with D the outer diameter including coating, Ds the steel diameter and t
    the wall thickness. Table 6-1 gives C4 = 14.1 (L/Leff)^2 at the shoulder
    and 8.6 at mid-span; both are returned, and the larger is
    ``unit_stress_amplitude_mpa``. Leff is that of :func:`effective_span_for_case`
    (KV for cross-flow, KL for in-line), so its refusals apply.
    :func:`seabed_span_fatigue_screen_case` uses this amplitude.
    """
    leff = effective_span_for_case(case)
    inp = _span_input(case)
    d, ds, wt = hydrodynamic_diameter(inp), case["geometry"]["od_m"], case["geometry"]["wt_m"]
    e, span, csf = case["material"]["e_modulus_pa"], case["geometry"]["span_length_m"], \
        leff["concrete_stiffness_factor"]
    out: dict[str, Any] = {"case_id": case["case_id"], "status": "incomplete",
                           "boundary_condition": "single span on seabed",
                           "span_length_m": span, "concrete_stiffness_factor": csf}
    for direction in ("cross_flow", "in_line"):
        le = leff[direction]["leff_m"]
        unit = (1.0 + csf) * d * (ds - wt) * e / le**2 / 1e6
        c4_shoulder = SEABED_SPAN_C4_SHOULDER * (span / le) ** 2
        shoulder, mid = c4_shoulder * unit, SEABED_SPAN_C4_MID_SPAN * unit
        location = "shoulder" if shoulder >= mid else "mid_span"
        out[direction] = {"leff_m": le, "c4_shoulder": c4_shoulder,
                          "c4_mid_span": SEABED_SPAN_C4_MID_SPAN,
                          "shoulder_mpa": shoulder, "mid_span_mpa": mid,
                          "unit_stress_amplitude_mpa": max(shoulder, mid),
                          "governing_location": location}
    out["source"] = SEABED_SPAN_STRESS_SOURCE
    out["gaps"] = [
        _EFFECTIVE_SPAN_GAPS[0],
        f"{NOT_ESTABLISHED}: fatigue_screen_case uses the caller boundary condition, L "
        "and its own stress; seabed_span_fatigue_screen_case uses this amplitude",
    ]
    return out


SEABED_SPAN_ONSET_SOURCE = (
    f"{STANDARD} Sec. 4.3.5 (in-line onset, p. 24) and Sec. 4.4.4 with the "
    "Sec. 4.4.6 proximity factor (cross-flow onset, p. 26), February 2006 edition; "
    "VR = (Uc + Uw) / (fn D) in both directions (Sec. 4.1.5, p. 23). Trench factor "
    "psi_trench = 1 assumed (flat seabed, Delta/D = 0, Sec. 4.4.7). "
    f"Frequencies from {SEABED_SPAN_SOURCE}"
)


def seabed_span_onset_for_case(case: dict[str, Any]) -> dict[str, Any]:
    """VIV onset screen of a single span on the seabed with the Leff frequencies.

    The onset reduced velocities are those of :class:`SpanOnsetScreening`:
    Sec. 4.3.5 (in-line, p. 24) and Sec. 4.4.4 with the Sec. 4.4.6 proximity
    factor (cross-flow, p. 26) of the February 2006 edition. The trench factor
    of Sec. 4.4.7 is assumed 1 (flat seabed), so only proximity and gamma_on_CF
    modify the cross-flow threshold. Accepted input: a case of :func:`expand_cases`
    with soil stiffness; the domain checks are those of
    :func:`seabed_span_frequency_for_case` and :class:`SpanOnsetScreening`.
    In both directions ``Ur = (Uc + Uw) / (fn D)`` uses fn,IL and
    fn,CF of :func:`seabed_span_frequency_for_case`, not the caller boundary
    condition. That function's refusals (sag, Seff at or beyond Pcr, beta
    outside Figure 6-1) apply here.
    """
    freq = seabed_span_frequency_for_case(case)
    # Axial stability was checked against the Leff Pcr above; Seff 0 keeps the
    # caller-BC check of SpanOnsetScreening out (Ks and Ur do not use Seff).
    unloaded = {**case, "load_case": {**case["load_case"], "effective_axial_force_n": 0.0}}
    flags = SpanOnsetScreening(_span_input(unloaded), freq["fn_IL_hz"], freq["fn_CF_hz"],
                               freq["m_effective_kgm"]).screening_flags()
    return {
        "case_id": case["case_id"], "status": "incomplete",
        "boundary_condition": freq["boundary_condition"],
        "fn_IL_hz": freq["fn_IL_hz"], "fn_CF_hz": freq["fn_CF_hz"],
        "leff_IL_m": freq["in_line"]["leff_m"], "leff_CF_m": freq["cross_flow"]["leff_m"],
        "m_effective_kgm": freq["m_effective_kgm"],
        "Ks": flags.Ks, "Ur_IL": flags.Ur_IL, "Ur_CF": flags.Ur_CF,
        "Ur_onset_IL": flags.Ur_onset_IL, "Ur_onset_CF": flags.Ur_onset_CF,
        "il_viv_onset": bool(flags.il_viv_onset), "cf_viv_onset": bool(flags.cf_viv_onset),
        "source": SEABED_SPAN_ONSET_SOURCE,
        "gaps": list(freq["gaps"]),
    }


SEABED_SPAN_SCREEN_SOURCE = (f"{STANDARD} Sec. 2.3.3 (in-line) and Sec. 2.3.4 "
                             f"(cross-flow) screening criteria, fn from {SEABED_SPAN_SOURCE}")


def seabed_span_screen_for_case(case: dict[str, Any]) -> dict[str, Any]:
    """F105 screening criteria at the case span with the Leff seabed frequencies.

    The criteria and onset values are those of :class:`SpanAllowableLength`
    (Sec. 2.3.3 in-line with VR_onset_IL = 1.0 / gamma_on_IL and the
    ``1 - (L/D)/250`` factor; Sec. 2.3.4 cross-flow with VR_onset_CF of
    Sec. 4.4.5), evaluated at the case span L. fn,IL and fn,CF come from
    :func:`seabed_span_frequency_for_case`, so its refusals apply. No
    allowable length is solved here: Leff/L depends on L through beta.
    """
    from .span_allowable_length import _LD_DIVISOR, _cross_flow_demand, _in_line_demand

    freq = seabed_span_frequency_for_case(case)
    inp = _span_input(case)
    velocity = inp.current_velocity_ms + (inp.wave_velocity_ms or 0.0)
    factor = 1.0 - inp.span_length_m / (_LD_DIVISOR * hydrodynamic_diameter(inp))
    demands = {
        "in_line": (_in_line_demand(inp, velocity) * factor if velocity > 0 else 0.0,
                    freq["fn_IL_hz"] / inp.gamma_IL),
        "cross_flow": (_cross_flow_demand(inp, velocity) if velocity > 0 else 0.0,
                       freq["fn_CF_hz"] / inp.gamma_CF),
    }
    out: dict[str, Any] = {"case_id": case["case_id"], "status": "incomplete",
                           "boundary_condition": freq["boundary_condition"],
                           "span_length_m": inp.span_length_m,
                           "flow_velocity_ms": velocity, "ld_factor": factor}
    for direction, (demand, factored) in demands.items():
        out[direction] = {"leff_m": freq[direction]["leff_m"],
                          "fn_hz": freq[direction]["fn_hz"],
                          "factored_frequency_hz": factored, "demand_hz": demand,
                          "meets_screen": bool(factored > demand)}
    out["span_within_screen"] = out["in_line"]["meets_screen"] and out["cross_flow"]["meets_screen"]
    out["source"] = SEABED_SPAN_SCREEN_SOURCE
    out["gaps"] = list(freq["gaps"])
    return out


def _seabed_span_range(case: dict[str, Any]) -> tuple[float, float]:
    """Span lengths [m] at which beta of KV and KL both lie inside Figure 6-1.

    ``L(beta) = ((1 + CSF) EI 10^beta / K)^(1/4)``, the inverse of the beta of
    :func:`effective_span_ratio`; the range is the overlap of the KV and KL ranges.
    """
    stiffness = _checked_stiffness(case["soil"].get("dynamic_stiffness"))
    g = case["geometry"]
    od, wt = g["od_m"], g["wt_m"]
    # The EI and CSF of effective_span_for_case, which itself refuses a case span outside the figure.
    ei = case["material"]["e_modulus_pa"] * math.pi / 64.0 * (od**4 - (od - 2 * wt) ** 4)
    csf = case_concrete_stiffness_factor(case)
    low_beta, high_beta = EFFECTIVE_SPAN_BETA_RANGE
    lows, highs = [], []
    for key in ("kv_kn_m_m", "kl_kn_m_m"):
        k = stiffness[key] * 1e3
        lows.append(((1.0 + csf) * ei * 10.0**low_beta / k) ** 0.25)
        highs.append(((1.0 + csf) * ei * 10.0**high_beta / k) ** 0.25)
    low, high = max(lows), min(highs)
    if low >= high:
        raise ValueError(f"case {case['case_id']!r}: no span length puts beta of both KV "
                         f"and KL inside {STANDARD} Figure 6-1; the allowable span is "
                         f"{NOT_ESTABLISHED}")
    return low, high


def _seabed_span_margins(case: dict[str, Any], span_m: float) -> dict[str, float]:
    """fn / gamma - demand [Hz] per direction at span ``span_m``; -inf once the span buckles."""
    trial = {**case, "geometry": {**case["geometry"], "span_length_m": span_m}}
    try:
        screen = seabed_span_screen_for_case(trial)
    except ValueError as exc:
        if "buckled" not in str(exc):
            raise
        return {"axial_buckling": -math.inf}
    return {direction: screen[direction]["factored_frequency_hz"] - screen[direction]["demand_hz"]
            for direction in ("in_line", "cross_flow")}


def seabed_span_allowable_for_case(case: dict[str, Any]) -> dict[str, Any]:
    """Allowable length of a single span on the seabed with Leff, F105 (2006).

    The allowable length is the shortest L at which the Sec. 2.3.3 (in-line) or
    Sec. 2.3.4 (cross-flow) criterion of :func:`seabed_span_screen_for_case`
    fails, with Leff/L of Sec. 6.7.9 recomputed at each trial L (beta depends on
    L). The search runs only where beta of KV and KL lies inside Figure 6-1
    (p. 34). When the screen fails at the shortest span of that range, or
    passes at the longest, the allowable length is not established and only
    the bound is returned. A trial span at or beyond Pcr counts as failing.
    The search is the march and bisection of :class:`SpanAllowableLength`.
    """
    from .span_allowable_length import _first_violation

    if case["geometry"]["sag_m"] > 0:
        raise ValueError(f"case {case['case_id']!r} has sag; delta changes with L "
                         f"({STANDARD} Sec. 6.7.7), so the sag at a trial length is "
                         f"{NOT_ESTABLISHED} here")
    low, high = _seabed_span_range(case)

    def margin(span_m: float) -> float:
        return min(_seabed_span_margins(case, span_m).values())

    span = case["geometry"]["span_length_m"]
    out: dict[str, Any] = {"case_id": case["case_id"], "status": "incomplete",
                           "boundary_condition": "single span on seabed",
                           "span_length_m": span, "span_range_m": [low, high],
                           "beta_range": list(EFFECTIVE_SPAN_BETA_RANGE),
                           "allowable_span_m": None, "allowable_span_at_least_m": None,
                           "governing_criterion": None}
    gaps = list(_SEABED_SPAN_GAPS)
    if margin(low) < 0.0:
        out["bound"] = "below_figure_6_1"
        out["span_within_screen"] = None
        gaps.append(f"{NOT_ESTABLISHED}: the screen fails at {low:.3f} m, the shortest span "
                    f"inside {STANDARD} Figure 6-1; an allowable length below it needs Leff/L "
                    "outside the figure")
    else:
        allowable = _first_violation(margin, low, high)
        if math.isinf(allowable):
            out["bound"] = "above_figure_6_1"
            out["allowable_span_at_least_m"] = high
            out["span_within_screen"] = True if low <= span <= high else None
            gaps.append(f"{NOT_ESTABLISHED}: the screen passes up to {high:.3f} m, the longest "
                        f"span inside {STANDARD} Figure 6-1; a longer allowable length needs "
                        "Leff/L outside the figure")
        else:
            out["bound"] = "solved"
            out["allowable_span_m"] = allowable
            past = _seabed_span_margins(case, min(allowable * (1.0 + 1e-6), high))
            out["governing_criterion"] = min(past, key=past.get)
            out["span_within_screen"] = None if span < low else bool(span <= allowable)
    if span < low and out["bound"] != "below_figure_6_1":
        gaps.append(f"{NOT_ESTABLISHED}: the case span {span:.3f} m is shorter than {low:.3f} m, "
                    f"the shortest span inside {STANDARD} Figure 6-1, so it was not screened; "
                    "its Leff/L lies outside the figure")
    out["source"] = SEABED_SPAN_SCREEN_SOURCE
    out["gaps"] = gaps
    return out


_COATING_GAP = (
    f"{NOT_ESTABLISHED}: concrete stiffening of the coating ({STANDARD} Sec. 6.2 assumed, CSF); "
    "bending stiffness is the steel pipe's, while the coating mass and the coated "
    "diameter enter the effective mass, added mass and onset screens"
)
_CSF_GAP = (
    f"{NOT_ESTABLISHED}: check field-joint bending stress when crediting concrete "
    f"stiffness ({STANDARD} Sec. 6.2.5 assumed pending verification)"
)


def evaluate_case(case: dict[str, Any]) -> dict[str, Any]:
    """Screen one case: natural frequencies and allowable span length.

    The status stays ``incomplete``: the shoulder soil stiffness is not
    established, so the boundary condition is assumed, and Sec. 2.3.1 also
    requires the ULS check of Sec. 2.5, which is not made here.
    """
    inp = _span_input(case)
    freq = SpanNaturalFrequency(inp).compute()
    weight = submerged_weight_n_per_m(case)
    screen = SpanAllowableLength(inp, submerged_weight_N_m=max(weight, 0.0))
    limits = screen.limits()
    return {
        "case_id": case["case_id"],
        "status": "incomplete",
        "fn_IL_hz": freq.fn_IL_hz,
        "fn_CF_hz": freq.fn_CF_hz,
        "submerged_weight_n_per_m": weight,
        "wave_velocity_ms": case["environment"]["wave_velocity_ms"],
        "concrete_stiffness_factor": inp.concrete_stiffness_factor,
        "allowable_span_m": limits.allowable_m,
        "governing_criterion": limits.criterion,
        "span_within_screen": (inp.span_length_m <= limits.allowable_m
                               and screen.meets_frequency_screens()),
        "gaps": _case_gaps(case, inp),
        "method": case["method"],
    }


def _case_gaps(case: dict[str, Any], inp: PipeSpanInput) -> list[str]:
    """Gaps shared by every screen of a case: soil, ULS and coating stiffness."""
    csf_gap = _CSF_GAP if inp.concrete_stiffness_factor > 0 else _COATING_GAP
    soil = case["soil"].get("dynamic_stiffness")
    try:
        _checked_stiffness(soil)
        soil_gap = _SOIL_APPLIED_GAP
    except ValueError:
        soil_gap = soil if isinstance(soil, str) and soil else _SOIL_GAP
    return ([soil_gap,
             f"{NOT_ESTABLISHED}: ULS check of {STANDARD} Sec. 2.5"]
            + ([csf_gap] if case["geometry"].get("coatings")
               or inp.concrete_stiffness_factor > 0 else []))


_FATIGUE_GAPS = (
    "single state: the case's current (and sea state, when given) is taken to act for the "
    f"whole exposure; the long-term integration over current and scatter of {STANDARD} "
    "Sec. 2.4.8 is not made here",
    "cross-flow cycle rate is the still-water fn,CF, not the response frequency "
    f"fn,CF-RES of {STANDARD} Sec. 4.2.4; cross-flow induced in-line motion "
    "(fv = 2 fn,CF-RES, Sec. 4.2.3) is not included",
    "structural and hydrodynamic damping ratios are the PipeSpanInput defaults, "
    "not case inputs",
)


def fatigue_screen_case(
    case: dict[str, Any],
    *,
    span_type: str,
    exposure_years: float,
    sn_curve_class: str,
    sn_environment: str,
) -> dict[str, Any]:
    """VIV fatigue screen of one case against the DNV-RP-F105 (2006) criterion.

    Reads eta (Table 2-2) and gamma_f (Table 2-3) for the case's safety class
    and ``span_type`` (one of ``SPAN_TYPES``) through
    :func:`fatigue_criteria_from_catalogue`. gamma_f divides the natural
    frequency where the response is read (Table 2-3 comments), so the IL and
    CF amplitudes come at the design reduced velocity ``V_Rd = V_R gamma_f``
    (Sec. 4.3.4 and 4.4 guidance notes); the cycle rate stays the unfactored
    ``fn`` (Sec. 2.6.2, ``f_v`` of Sec. 4.2.3). gamma_s and gamma_k are the
    case's own criteria. The damage over the exposure is
    ``T_exposure * (D_IL + D_CF)`` per year, checked against the Sec. 2.4.1
    criterion ``eta * T_life >= T_exposure``.

    ``exposure_years``, ``sn_curve_class`` (DNV-RP-C203 class) and
    ``sn_environment`` (``"in_air"`` or ``"seawater_cp"``) are caller
    inputs; none is defaulted. The status stays ``incomplete`` (see ``gaps``).
    """
    from dataclasses import replace

    from . import FreespanVIVFatigue
    from .models import EnvironmentType
    from .span_fatigue_damage import SpanFatigueDamage

    if isinstance(exposure_years, bool):
        raise ValueError("exposure_years must be a number of years")
    exposure_years = validate.positive("exposure_years", exposure_years)
    if not isinstance(sn_curve_class, str) or not sn_curve_class.strip():
        raise ValueError("sn_curve_class must be a DNV-RP-C203 class name")
    try:
        environment = EnvironmentType(sn_environment)
    except ValueError as exc:
        raise ValueError(f"sn_environment {sn_environment!r}: use 'in_air' or "
                         "'seawater_cp'") from exc
    criteria = fatigue_criteria_from_catalogue(case["criteria"]["safety_class"], span_type)
    gamma_f, eta = criteria["gamma_f"]["value"], criteria["eta"]["value"]

    inp = replace(_span_input(case), sn_curve_class=sn_curve_class, environment=environment)
    freq = SpanNaturalFrequency(inp).compute()
    env = case["environment"]
    uc, uw = env["current_velocity_ms"], env["wave_velocity_ms"]
    diameter = _outer_diameter(case["geometry"])
    alpha = uc / (uc + uw) if uc + uw > 0.0 else 1.0
    kc = uw * env.get("wave_period_tu_s", 0.0) / diameter
    design = FreespanVIVFatigue(
        inp, max(submerged_weight_n_per_m(case), 0.0), alpha=alpha, KC=kc,
        natural_frequencies=(freq.fn_IL_hz / gamma_f, freq.fn_CF_hz / gamma_f),
    ).assess()
    d_il = SpanFatigueDamage(inp, freq.fn_IL_hz, design.il_stress_mpa).damage_per_year()
    d_cf = SpanFatigueDamage(inp, freq.fn_CF_hz, design.cf_stress_mpa).damage_per_year()
    per_year = d_il + d_cf
    life = 1.0 / per_year if per_year > 0.0 else math.inf
    return {
        "case_id": case["case_id"],
        "status": "incomplete",
        "criteria": {name: dict(value) for name, value in criteria.items()},
        "span_type": span_type,
        "exposure_years": exposure_years,
        "sn_curve_class": sn_curve_class,
        "sn_environment": environment.value,
        "fn_IL_hz": freq.fn_IL_hz,
        "fn_CF_hz": freq.fn_CF_hz,
        "design_reduced_velocity_IL": design.Ur_IL,
        "design_reduced_velocity_CF": design.Ur_CF,
        "il_A_over_D": design.il_A_over_D,
        "cf_A_over_D": design.cf_A_over_D,
        "il_stress_range_mpa": design.il_stress_mpa,
        "cf_stress_range_mpa": design.cf_stress_mpa,
        "damage_per_year": per_year,
        "fatigue_life_years": life,
        "exposure_damage": per_year * exposure_years,
        "utilisation": per_year * exposure_years / eta,
        "meets_fatigue_criterion": bool(eta * life >= exposure_years),
        "gaps": [*_case_gaps(case, inp), *_FATIGUE_GAPS],
        "method": f"{STANDARD} Sec. 2.4.1 criterion, Sec. 2.6.2 damage with gamma_f on "
                  "the natural frequency (Table 2-3), Sec. 4 response models",
    }


SEABED_SPAN_FATIGUE_METHOD = (
    f"{STANDARD} Sec. 2.4.1 criterion, Sec. 2.6.2 damage with gamma_f on the natural "
    "frequency (Table 2-3), Sec. 4 response models; fn of a single span on the seabed "
    "with Leff (Sec. 6.7.2, Table 6-1) and the unit stress amplitude of Sec. 6.7.5 with "
    "Table 6-1 C4 (larger of shoulder and mid-span), S = 2 A (A/D) SCF gamma_s with "
    "psi = 1 (Sec. 4.3.3 and 4.4.3)"
)


def seabed_span_fatigue_screen_case(
    case: dict[str, Any],
    *,
    span_type: str,
    exposure_years: float,
    sn_curve_class: str,
    sn_environment: str,
) -> dict[str, Any]:
    """VIV fatigue screen of a single span on the seabed with Leff.

    The same screen as :func:`fatigue_screen_case` (eta, gamma_f, the design
    reduced velocity ``V_R gamma_f`` and the Sec. 2.4.1 criterion), with two
    changes. The natural frequencies are those of
    :func:`seabed_span_frequency_for_case` (Leff, Table 6-1 C1 to C3), not the
    caller boundary condition. The stress range per direction is
    ``2 A (A/D) SCF gamma_s`` with ``A`` the larger of the shoulder and
    mid-span unit stress amplitudes of :func:`seabed_span_stress_for_case`
    (Sec. 6.7.5, Table 6-1 C4) and psi = 1, as in the existing screen. The
    cycle rate is the unfactored seabed fn. The refusals of both functions
    apply (sag is accepted in cross-flow as there; Seff at or beyond the Leff
    Pcr and beta outside Figure 6-1 are refused). The status stays
    ``incomplete`` (see ``gaps``).
    """
    from dataclasses import replace

    from . import FreespanVIVFatigue
    from .models import EnvironmentType
    from .span_fatigue_damage import SpanFatigueDamage

    if isinstance(exposure_years, bool):
        raise ValueError("exposure_years must be a number of years")
    exposure_years = validate.positive("exposure_years", exposure_years)
    if not isinstance(sn_curve_class, str) or not sn_curve_class.strip():
        raise ValueError("sn_curve_class must be a DNV-RP-C203 class name")
    try:
        environment = EnvironmentType(sn_environment)
    except ValueError as exc:
        raise ValueError(f"sn_environment {sn_environment!r}: use 'in_air' or "
                         "'seawater_cp'") from exc
    criteria = fatigue_criteria_from_catalogue(case["criteria"]["safety_class"], span_type)
    gamma_f, eta = criteria["gamma_f"]["value"], criteria["eta"]["value"]

    freq = seabed_span_frequency_for_case(case)
    unit = seabed_span_stress_for_case(case)
    fn_il, fn_cf = freq["fn_IL_hz"], freq["fn_CF_hz"]
    # Axial stability was checked against the Leff Pcr above; Seff 0 keeps the
    # caller-BC frequency check out (the response model takes fn from here).
    unloaded = {**case, "load_case": {**case["load_case"], "effective_axial_force_n": 0.0}}
    inp = replace(_span_input(case), sn_curve_class=sn_curve_class, environment=environment)
    response_inp = replace(_span_input(unloaded), sn_curve_class=sn_curve_class,
                           environment=environment)
    env = case["environment"]
    uc, uw = env["current_velocity_ms"], env["wave_velocity_ms"]
    diameter = _outer_diameter(case["geometry"])
    alpha = uc / (uc + uw) if uc + uw > 0.0 else 1.0
    kc = uw * env.get("wave_period_tu_s", 0.0) / diameter
    design = FreespanVIVFatigue(
        response_inp, max(submerged_weight_n_per_m(case), 0.0), alpha=alpha, KC=kc,
        natural_frequencies=(fn_il / gamma_f, fn_cf / gamma_f),
    ).assess()
    factor = inp.stress_concentration_factor * inp.gamma_s
    a_il = unit["in_line"]["unit_stress_amplitude_mpa"]
    a_cf = unit["cross_flow"]["unit_stress_amplitude_mpa"]
    il_sigma = 2.0 * a_il * design.il_A_over_D * factor if design.il_A_over_D > 0.0 else 0.0
    cf_sigma = 2.0 * a_cf * design.cf_A_over_D * factor if design.cf_A_over_D > 0.0 else 0.0
    d_il = SpanFatigueDamage(inp, fn_il, il_sigma).damage_per_year()
    d_cf = SpanFatigueDamage(inp, fn_cf, cf_sigma).damage_per_year()
    per_year = d_il + d_cf
    life = 1.0 / per_year if per_year > 0.0 else math.inf
    gaps = [gap for gap in _case_gaps(case, inp) if gap != _SOIL_APPLIED_GAP]
    return {
        "case_id": case["case_id"],
        "status": "incomplete",
        "boundary_condition": freq["boundary_condition"],
        "criteria": {name: dict(value) for name, value in criteria.items()},
        "span_type": span_type,
        "exposure_years": exposure_years,
        "sn_curve_class": sn_curve_class,
        "sn_environment": environment.value,
        "fn_IL_hz": fn_il,
        "fn_CF_hz": fn_cf,
        "leff_IL_m": freq["in_line"]["leff_m"],
        "leff_CF_m": freq["cross_flow"]["leff_m"],
        "design_reduced_velocity_IL": design.Ur_IL,
        "design_reduced_velocity_CF": design.Ur_CF,
        "il_A_over_D": design.il_A_over_D,
        "cf_A_over_D": design.cf_A_over_D,
        "il_unit_stress_amplitude_mpa": a_il,
        "cf_unit_stress_amplitude_mpa": a_cf,
        "il_governing_location": unit["in_line"]["governing_location"],
        "cf_governing_location": unit["cross_flow"]["governing_location"],
        "il_stress_range_mpa": il_sigma,
        "cf_stress_range_mpa": cf_sigma,
        "damage_per_year": per_year,
        "fatigue_life_years": life,
        "exposure_damage": per_year * exposure_years,
        "utilisation": per_year * exposure_years / eta,
        "meets_fatigue_criterion": bool(eta * life >= exposure_years),
        "source": SEABED_SPAN_STRESS_SOURCE,
        "gaps": [*dict.fromkeys([*freq["gaps"][:2], *gaps, *_FATIGUE_GAPS])],
        "method": SEABED_SPAN_FATIGUE_METHOD,
    }


# Bridge inputs of ``to_modular_spec``: none is defaulted.
BRIDGE_KEYS = ("torsional_stiffness_kn_m2", "poisson_ratio", "drag_coefficient",
               "added_mass_coefficient", "segment_length_m",
               "seabed_normal_stiffness_kn_m_m2", "seabed_shear_stiffness_kn_m_m2",
               "seabed_lateral_friction", "seabed_axial_friction")

MODULAR_BRIDGE_GAPS = (
    "static equilibrium is not run (no OrcaFlex licence); the unstretched length sets "
    "the axial-strain force EA strain = S, before sag under self-weight adds tension",
    "before sag, effective tension differs from S by the external-pressure and Poisson "
    "term (1 - 2 nu) po ao on the outer coated area (no bore). Sag adds strain force.",
    f"{NOT_ESTABLISHED}: shoulder soil stiffness; the span ends are pinned anchors "
    "(pinned-pinned only) and the shoulders are not modelled",
    "contents are folded into the line mass (no bore, no internal pressure); the "
    "submerged weight equals the case's",
    "bending stiffness is the steel pipe's (concrete stiffening is not established)",
    "Datum is a placeholder vessel that the riser schema requires; no line connects to it",
)


def _bridge(bridge: Any) -> dict[str, float]:
    if not isinstance(bridge, dict):
        raise ValueError("bridge must be a mapping")
    missing = [k for k in BRIDGE_KEYS if k not in bridge]
    extra = sorted(set(bridge) - set(BRIDGE_KEYS))
    if missing or extra:
        raise ValueError(f"bridge: missing {missing}, unknown {extra}; no value is defaulted")
    for key in BRIDGE_KEYS:
        value = bridge[key]
        if isinstance(value, bool) or not isinstance(value, (int, float)) \
                or not math.isfinite(value) or value < 0:
            raise ValueError(f"{key} must be a finite non-negative number")
    validate.in_range("poisson_ratio", bridge["poisson_ratio"], 0.0, 0.5)
    if bridge["segment_length_m"] <= 0:
        raise ValueError("segment_length_m must be positive")
    return {k: float(bridge[k]) for k in BRIDGE_KEYS}


def to_modular_spec(case: dict[str, Any], *, bridge: dict[str, Any]) -> dict[str, Any]:
    """Write one free-span case as a modular-generator spec dict.

    The span is a line along global x between two anchors ``L`` apart, each at
    the centreline height ``e + D/2`` above a flat seabed (``e`` the gap, ``D``
    the outer coated diameter). Line ends are pinned (end bending stiffness
    0), so only ``pinned-pinned`` cases are written. The line type carries
    the steel ``EI`` and ``EA``, the outer coated diameter and the mass of
    steel, contents and coatings with no bore, so its submerged weight is
    :func:`submerged_weight_n_per_m`. The unstretched length is
    ``L0 = L / (1 + S / EA)``, so that the axial-strain force ``EA strain``
    equals the case effective axial force ``S`` (tension positive) before
    sag and pressure terms (see ``MODULAR_BRIDGE_GAPS``); a compression at or past the Euler load
    ``pi^2 EI / L^2`` is refused. Current is uniform, cross-flow (towards
    +y, 90 deg). A case with a sea state gets a JONSWAP train from the same
    direction, with the gamma that set its wave velocity
    (:func:`~.wave_velocity.jonswap_gamma`). See ``MODULAR_BRIDGE_GAPS``.

    Args:
        case: A case from :func:`expand_cases` with ``water_depth_m``.
        bridge: Every key of ``BRIDGE_KEYS`` (torsional stiffness kN.m2,
            Poisson ratio, drag and added-mass coefficients, segment length m,
            seabed stiffness kN/m/m2, friction coefficients).
    """
    b = _bridge(bridge)
    g, m, env, load = case["geometry"], case["material"], case["environment"], case["load_case"]
    if g["boundary_condition"] != BoundaryConditionF105.PINNED_PINNED.value:
        raise ValueError(f"{case['case_id']}: {g['boundary_condition']} ends are "
                         f"{NOT_ESTABLISHED} in the writer (pinned anchors only)")
    depth = env["water_depth_m"]
    if depth is None:
        raise ValueError(f"{case['case_id']}: water_depth_m is required for the spec")
    od, wt, span = g["od_m"], g["wt_m"], g["span_length_m"]
    d_out = _outer_diameter(g)
    _check_submerged(depth, g["seabed_gap_m"] + d_out)
    d_in = od - 2 * wt
    e = m["e_modulus_pa"]
    ea = e * math.pi / 4 * (od**2 - d_in**2)
    ei = e * math.pi / 64 * (od**4 - d_in**4)
    force = load["effective_axial_force_n"]
    euler = math.pi**2 * ei / span**2
    if force <= -euler:
        raise ValueError(f"{case['case_id']}: compression {-force:.6g} N is at or past the "
                         f"pinned-pinned Euler load {euler:.6g} N")
    rho_w = env["water_density_kgm3"]
    mass = submerged_weight_n_per_m(case) / GRAVITY_M_S2 + rho_w * math.pi / 4 * d_out**2
    length = span / (1.0 + force / ea)
    height = g["seabed_gap_m"] + d_out / 2
    line_type = f"pipe_{g['pipe']}"
    environment: dict[str, Any] = {
        "water": {"depth": depth, "density": rho_w / 1000.0},
        "seabed": {"stiffness": {"normal": b["seabed_normal_stiffness_kn_m_m2"],
                                 "shear": b["seabed_shear_stiffness_kn_m_m2"]}},
        "current": {"speed": env["current_velocity_ms"], "direction": 90.0},
        "wind": {"speed": 0, "direction": 0},
    }
    state = env.get("sea_state")
    if state is not None:
        gamma = jonswap_gamma(state["hs_m"], state["tp_s"])
        environment["waves"] = {"type": "jonswap", "height": state["hs_m"],
                                "tp": state["tp_s"], "direction": 90.0}
        # Through the raw wave-train layer, so that gamma = 1.0 is kept.
        environment["raw_properties"] = {"WaveTrains": [{
            "Name": "Wave 1", "WaveJONSWAPParameters": "Partially specified",
            "WaveTp": state["tp_s"], "WaveGamma": gamma}]}

    def end(x: float, azimuth: float) -> dict[str, Any]:
        return {"type": "anchor", "position": [x, 0.0, height], "declination": 90.0,
                "azimuth": azimuth, "bending_stiffness": 0}

    return {
        "metadata": {"name": case["case_id"],
                     "description": f"Free span, {STANDARD} screening case",
                     "structure": "riser", "operation": "in-place",
                     "project": "Pipeline free-span cases (#7298)", "version": "1.0"},
        "environment": environment,
        "riser": {
            "vessel": {"name": "Datum", "type_name": "Vessel Type1",
                       "position": [0.0, 0.0, 0.0], "orientation": [0, 0, 0]},
            "line_types": [{
                "name": line_type,
                "description": f"{g['pipe']}: steel EI and EA, outer coated diameter",
                "outer_diameter": d_out, "inner_diameter": 0,
                "mass_per_length": mass / 1000.0,
                "bending_stiffness": ei / 1000.0,
                "axial_stiffness": ea / 1000.0,
                "torsional_stiffness": b["torsional_stiffness_kn_m2"],
                "poisson_ratio": b["poisson_ratio"],
                "drag_coefficient": b["drag_coefficient"],
                "added_mass_coefficient": b["added_mass_coefficient"],
                "seabed_lateral_friction": b["seabed_lateral_friction"],
                "seabed_axial_friction": b["seabed_axial_friction"],
            }],
            "lines": [{
                "name": "Span",
                "configuration": "catenary",
                "end_a": end(0.0, 0.0),
                "end_b": end(float(span), 180.0),
                "sections": [{"line_type": line_type, "length": length,
                              "segment_length": min(b["segment_length_m"], length)}],
                "contents": {"density": 0.0},
                "statics_method": "Catenary",
                "statics_step2": "Full statics",
            }],
        },
    }


STATICS_GAPS = (
    "small-slope extensible beam-column: the axial strain force is uniform along the span "
    "and the stretch is half the integral of the squared slope; geometric stiffening "
    "beyond that is not included",
    "the effective tension is the axial-strain force plus the pressure and Poisson term "
    "(1 - 2 nu) po ao (no bore), "
    "after the OrcaFlex line theory; po is the gauge hydrostatic pressure at the "
    "centreline, uniform over the span, and ao is the line type outer diameter's area "
    "(stress diameters are not written, so the solver's defaults are assumed to be these)",
    "drag is 0.5 rho Cd D U^2 on the outer coated diameter with the full cross-flow "
    "current, uniform over the span; the drag reduction of the sagged line's slope is "
    "not included",
    "seabed contact is flagged, not solved: a span with touches_seabed true is not a "
    "free span in this solution",
)

_SERIES_TERMS = 100_000  # odd sine terms; moment truncation error ~1e-10 relative


def predicted_statics(spec: dict[str, Any]) -> dict[str, Any]:
    """Closed-form static equilibrium of a span spec from :func:`to_modular_spec`.

    The span is solved without a solver as a pinned-pinned extensible beam-column
    under a uniform load: the submerged weight (vertical, from the line type mass
    and outer diameter) and the cross-flow current drag (lateral). Both share one
    mode shape, so the sag lies along their resultant. The deflection is the sine
    series ``v = sum b_n sin(n pi x / L)`` over odd ``n`` with
    ``b_n = 4 q / (n pi) / (EI a^4 + T a^2)``, ``a = n pi / L``, the solution
    of ``EI v'''' - T v'' = q`` with ``v = v'' = 0`` at both ends. The axial-strain force is
    ``EA eps = EA (L / L0 - 1) + EA s / L0`` with the sag stretch
    ``s = 1/2 int v'^2 dx``. ``T`` in the beam-column is the effective tension
    ``Te = EA eps + (1 - 2 nu) po ao``: Orcina, OrcaFlex help, "Line theory:
    Calculation stage 1 tension forces", ``Te = Tw + (po ao - pi ai)`` and
    ``Tw = EA eps - 2 nu (po ao - pi ai)`` (torque and damping terms are zero in
    these statics), with no bore (``pi ai = 0``). See ``STATICS_GAPS``.

    Returns the loads (N/m), axial-strain force ``EA eps`` (``axial_force_n``, N),
    the pressure and Poisson term and the effective tension (N), midspan sag (m, resultant,
    vertical downward and lateral), midspan moment (N.m), seabed clearance
    (m, gap less the vertical sag) and the ``touches_seabed`` flag.
    """
    from scipy.optimize import brentq

    riser = spec["riser"]
    line, lt = riser["lines"][0], riser["line_types"][0]
    pos_a, pos_b = line["end_a"]["position"], line["end_b"]["position"]
    span = math.dist(pos_a, pos_b)
    length = sum(s["length"] for s in line["sections"])
    ei, ea = lt["bending_stiffness"] * 1e3, lt["axial_stiffness"] * 1e3
    d_out = lt["outer_diameter"]
    rho_w = spec["environment"]["water"]["density"] * 1e3
    weight = GRAVITY_M_S2 * (lt["mass_per_length"] * 1e3 - rho_w * math.pi / 4 * d_out**2)
    u = spec["environment"]["current"]["speed"]
    drag = 0.5 * rho_w * lt["drag_coefficient"] * d_out * u**2
    load = math.hypot(weight, drag)
    gap = pos_a[2] - d_out / 2
    depth = spec["environment"]["water"]["depth"]
    _check_submerged(depth, pos_a[2] + d_out / 2)
    nu = validate.in_range("poisson_ratio", lt["poisson_ratio"], 0.0, 0.5)
    p_o = rho_w * GRAVITY_M_S2 * (depth - pos_a[2])
    term = (1.0 - 2.0 * nu) * p_o * math.pi / 4 * d_out**2

    n = np.arange(1, 2 * _SERIES_TERMS, 2, dtype=float)
    a = n * math.pi / span
    q_n = 4.0 * load / (n * math.pi)
    sign = np.where((n % 4) == 1, 1.0, -1.0)  # sin(n pi / 2) for odd n
    euler = math.pi**2 * ei / span**2
    base = ea * (span / length - 1.0)

    def coefficients(force: float) -> np.ndarray:
        return q_n / (ei * a**4 + force * a**2)

    def residual(force: float) -> float:
        b = coefficients(force)
        stretch = 0.25 * span * float(np.sum(b**2 * a**2))
        return force - term - base - ea * stretch / length

    if load == 0.0:
        force = base + term
    else:
        lower = -euler * (1.0 - 1e-12)
        upper = max(base + term, 0.0) + max(euler, 1.0)
        while residual(upper) <= 0.0:
            upper *= 2.0
        force = brentq(residual, lower, upper, xtol=1e-12, rtol=1e-14, maxiter=500)
    b = coefficients(force)
    sag = float(np.sum(b * sign))
    moment = ei * float(np.sum(b * a**2 * sign))
    vertical = sag * weight / load if load else 0.0
    lateral = sag * drag / load if load else 0.0
    return {
        "span_length_m": span,
        "weight_n_per_m": weight,
        "drag_n_per_m": drag,
        "axial_force_n": float(force) - term,
        "pressure_poisson_term_n": term,
        "effective_tension_n": float(force),
        "euler_load_n": euler,
        "midspan_sag_m": sag,
        "sag_vertical_m": vertical,
        "sag_lateral_m": lateral,
        "midspan_moment_n_m": moment,
        "seabed_clearance_m": gap - vertical,
        "touches_seabed": bool(vertical >= gap),
        "method": "extensible pinned-pinned beam-column, EI v'''' - T v'' = q, "
                  "odd sine series",
        "gaps": list(STATICS_GAPS),
    }
