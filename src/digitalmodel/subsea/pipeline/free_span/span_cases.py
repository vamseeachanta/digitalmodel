# ABOUTME: Solver-neutral free-span case specs from parameter ranges (#7298).
# ABOUTME: Expands pipe x span length x gap x current; screens by DNV-RP-F105 (2006).
"""Free-span screening case generator, DNV-RP-F105 (February 2006).

``factors_from_catalogue`` reads the cited screening and safety factors of
``data/free_span`` (Table 2-1 and Table 2-2). ``expand_cases`` turns pipe
sections and parameter ranges into solver-neutral case specs (geometry,
material, environment, soil, load case, criteria). ``evaluate_case`` screens
one spec with the existing engine: natural frequencies by
:class:`SpanNaturalFrequency` (Sec. 6.8) and the allowable span by
:class:`SpanAllowableLength` (Sec. 2.3).

Pipe sections, steel and content densities, span lengths, gaps, currents and
the effective axial force are caller inputs. The catalogue holds factors only.

Not established in this slice (see #7298): dynamic soil stiffness at the span
shoulders (the F105 soil tables were not read here), so every case is
``incomplete`` and its boundary condition is a caller choice; wave-induced
velocity from a sea state (cases carry zero wave velocity); safety classes low
and high for gamma_on and gamma_k; coating and concrete weight; a solver writer.
"""

from __future__ import annotations

import itertools
import math
from pathlib import Path
from typing import Any

from digitalmodel.data_systems.engineering_databases import load_free_span

from .models import BoundaryConditionF105, PipeSpanInput
from .span_allowable_length import SpanAllowableLength
from .span_natural_frequency import SpanNaturalFrequency

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[5] / "data" / "free_span"
NOT_ESTABLISHED = "not established"
STANDARD = "DNV-RP-F105 (2006)"
GRAVITY_M_S2 = 9.80665  # standard gravity, CGPM 1901

# Top-level keys of every case spec, in order.
CASE_SCHEMA = (
    "case_id", "status", "geometry", "material", "environment", "soil",
    "load_case", "criteria", "method",
)
FACTORS = ("gamma_IL", "gamma_CF", "gamma_on_IL", "gamma_on_CF", "gamma_k", "gamma_s")
_SOIL_GAP = (
    f"{NOT_ESTABLISHED}: F105 dynamic soil stiffness at the span shoulders was not "
    "read from the standard in this slice; the boundary condition is a caller choice"
)


def factors_from_catalogue(
    safety_class: str = "normal", directory: str | Path = DEFAULT_CATALOGUE
) -> dict[str, dict[str, Any]]:
    """Return each factor's value and source for one safety class.

    A row of class ``all`` applies to every class. Raises ValueError naming the
    gap when the catalogue holds no value of a factor for the class.
    """
    rows = load_free_span(directory)
    result: dict[str, dict[str, Any]] = {}
    for row in rows:
        if row["safety_class"] not in ("all", safety_class):
            continue
        citation = row["citation"]
        source = f"{citation['catalogue_number']} ({citation['date'][:4]}) {citation['table']}"
        if row["safety_class"] != "all":
            source += f", safety class {row['safety_class']}"
        result[row["factor"]] = {"value": row["value"], "source": source}
    missing = [name for name in FACTORS if name not in result]
    if missing:
        raise ValueError(
            f"{', '.join(missing)} for safety class {safety_class!r}: {NOT_ESTABLISHED} "
            "in data/free_span (the catalogue holds safety class normal only)"
        )
    return result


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
    for key in ("name", "od_m", "wt_m"):
        if key not in pipe:
            raise ValueError(f"pipe needs {key!r}")
    od, wt = _numbers("pipe od_m and wt_m", [pipe["od_m"], pipe["wt_m"]], positive=True)
    if 2 * wt >= od:
        raise ValueError(f"pipe {pipe['name']!r}: wall must be less than half the OD")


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
) -> list[dict[str, Any]]:
    """Expand pipes and ranges into solver-neutral free-span case specs.

    Returns one dict per combination, in the order pipe, span length, gap,
    current; keys as in ``CASE_SCHEMA``. Densities are caller inputs; the
    defaults are those of :class:`PipeSpanInput`, not catalogue values.
    """
    if not pipes:
        raise ValueError("pipes must not be empty")
    for pipe in pipes:
        _check_pipe(pipe)
    spans = _numbers("span_lengths_m", span_lengths_m, positive=True)
    gaps = _numbers("gaps_m", gaps_m, positive=False)
    currents = _numbers("current_velocities_ms", current_velocities_ms, positive=False)
    _numbers("densities", [steel_density_kgm3, content_density_kgm3, water_density_kgm3],
             positive=True)
    if water_depth_m is not None:
        _numbers("water_depth_m", [water_depth_m], positive=True)
    if isinstance(effective_axial_force_n, bool) or not isinstance(
            effective_axial_force_n, (int, float)) or not math.isfinite(effective_axial_force_n):
        raise ValueError("effective_axial_force_n must be a finite number")
    BoundaryConditionF105(boundary_condition)
    factors = factors_from_catalogue(safety_class, catalogue)

    cases = []
    for pipe, span, gap, current in itertools.product(pipes, spans, gaps, currents):
        cases.append({
            "case_id": f"{pipe['name']}-l{span:g}-e{gap:g}-u{current:g}",
            "status": "incomplete",
            "geometry": {
                "pipe": pipe["name"], "od_m": float(pipe["od_m"]), "wt_m": float(pipe["wt_m"]),
                "span_length_m": span, "seabed_gap_m": gap, "sag_m": 0.0,
                "boundary_condition": boundary_condition,
            },
            "material": {"type": "steel line pipe", "e_modulus_pa": 207e9,
                         "steel_density_kgm3": float(steel_density_kgm3)},
            "environment": {"water_depth_m": water_depth_m, "current_velocity_ms": current,
                            "wave_velocity_ms": 0.0,
                            "water_density_kgm3": float(water_density_kgm3)},
            "soil": {"dynamic_stiffness": _SOIL_GAP},
            "load_case": {"type": "free_span_viv_screening",
                          "content_density_kgm3": float(content_density_kgm3),
                          "effective_axial_force_n": float(effective_axial_force_n)},
            "criteria": {"safety_class": safety_class,
                         **{name: dict(factors[name]) for name in FACTORS}},
            "method": f"{STANDARD} Sec. 2.3 screening, Sec. 6.8 natural frequency",
        })
    return cases


def _span_input(case: dict[str, Any]) -> PipeSpanInput:
    g, m, env, load = case["geometry"], case["material"], case["environment"], case["load_case"]
    crit = {name: case["criteria"][name]["value"] for name in FACTORS}
    return PipeSpanInput(
        od_m=g["od_m"], wt_m=g["wt_m"], span_length_m=g["span_length_m"],
        e_modulus_pa=m["e_modulus_pa"], steel_density_kgm3=m["steel_density_kgm3"],
        content_density_kgm3=load["content_density_kgm3"],
        water_density_kgm3=env["water_density_kgm3"],
        current_velocity_ms=env["current_velocity_ms"],
        wave_velocity_ms=env["wave_velocity_ms"],
        seabed_gap_m=g["seabed_gap_m"], bc=BoundaryConditionF105(g["boundary_condition"]),
        sag_m=g["sag_m"], effective_axial_force_N=load["effective_axial_force_n"],
        **crit,
    )


def submerged_weight_n_per_m(case: dict[str, Any]) -> float:
    """Bare steel pipe plus contents minus displaced water [N/m]; no coating."""
    g, m, env, load = case["geometry"], case["material"], case["environment"], case["load_case"]
    od, wt = g["od_m"], g["wt_m"]
    steel = math.pi / 4 * (od**2 - (od - 2 * wt) ** 2)
    bore = math.pi / 4 * (od - 2 * wt) ** 2
    outer = math.pi / 4 * od**2
    return GRAVITY_M_S2 * (steel * m["steel_density_kgm3"] + bore * load["content_density_kgm3"]
                           - outer * env["water_density_kgm3"])


def evaluate_case(case: dict[str, Any]) -> dict[str, Any]:
    """Screen one case: natural frequencies and allowable span length.

    The status stays ``incomplete``: the shoulder soil stiffness is not
    established, so the boundary condition is assumed, and Sec. 2.3.1 also
    requires the ULS check of Sec. 2.5, which is not made here.
    """
    inp = _span_input(case)
    freq = SpanNaturalFrequency(inp).compute()
    weight = submerged_weight_n_per_m(case)
    limits = SpanAllowableLength(inp, submerged_weight_N_m=max(weight, 0.0)).limits()
    return {
        "case_id": case["case_id"],
        "status": "incomplete",
        "fn_IL_hz": freq.fn_IL_hz,
        "fn_CF_hz": freq.fn_CF_hz,
        "submerged_weight_n_per_m": weight,
        "allowable_span_m": limits.allowable_m,
        "governing_criterion": limits.criterion,
        "span_within_screen": case["geometry"]["span_length_m"] <= limits.allowable_m,
        "gaps": [case["soil"]["dynamic_stiffness"],
                 f"{NOT_ESTABLISHED}: ULS check of {STANDARD} Sec. 2.5"],
        "method": case["method"],
    }
