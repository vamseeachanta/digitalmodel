# ABOUTME: Reads lateral buckling inputs from the held Orcina M01 example models (#7299).
# ABOUTME: Pipe, expansion, seabed, sleepers; feeds buckling_cases.expand_cases.
"""Lateral buckling and walking inputs from the public Orcina M01 examples.

The model library holds two M01 models in modular YAML under
``docs/domains/orcaflex/examples/modular/M01/``: a 1000 m pipeline anchored at
both ends ("lateral buckling") and a 3000 m pipeline anchored at End A and
free at End B ("walking"). :func:`read_m01_inputs` reads their numerical
inputs, converted from the OrcaFlex SI unit system (te/m^3, kPa) to kg/m^3 and
Pa. :func:`m01_pipe` and :func:`m01_cases` turn them into the pipe dicts and
case specs of :func:`buckling_cases.expand_cases`.

Method notes:

- ``sleepers.buoy_origin_x_m`` gives the global x coordinates of the sleeper
  buoy origins. Each buoy carries two supports at local offsets of ±10 m.
- The linear thermal expansion coefficient is (factor - 1) / temperature from
  the model's "Expansion table steel"; the reader refuses a table that is not
  linear through (0, 1).
- The submerged weight is (steel + coating - displaced seawater) mass per metre
  times the gravity the caller gives; the files state no gravity. Contents are
  not included: the models read them from an external ``contents.txt`` that is
  not held, so contents density, temperature and pressure are not established.
- The models' seabed sections replace the line-type lateral friction with a
  tangential resistance profile up to 1500 m arclength. The profile is reported
  as given, not interpreted, so the case friction coefficients stay caller
  inputs.

Not established here (see #7299): the contents temperature and pressure
histories, route curvature, and the DNV-RP-F110 criteria.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common import validate as _v

from .buckling_cases import expand_cases

EXAMPLES = (Path(__file__).resolve().parents[5]
            / "docs" / "domains" / "orcaflex" / "examples" / "modular" / "M01")
VARIANTS = {
    "lateral_buckling": "M01 Pipeline lateral buckling",
    "walking": "M01 Pipeline walking",
}
NOT_ESTABLISHED = "not established"
_TE = 1000.0  # te/m^3 to kg/m^3
_KPA = 1000.0  # kPa (kN/m^2) to Pa
_KN = 1000.0  # kN to N
_LINE_TYPE = "Pipeline type"
_LINE = "Pipeline"


def _part(folder: Path, name: str) -> dict[str, Any]:
    return yaml.safe_load((folder / "includes" / name).read_text(encoding="utf-8"))


def _named(items: list[dict[str, Any]], name: str) -> dict[str, Any]:
    matches = [item for item in items if item.get("Name") == name]
    if len(matches) != 1:
        raise ValueError(f"expected one object named {name!r}, found {len(matches)}")
    return matches[0]


def _expansion_coefficient(general: dict[str, Any]) -> float:
    table = _named(general["ExpansionTables"], "Expansion table steel")
    rows = table["ExpansionTableTemperature, ExpansionTablePressure, ExpansionTableExpansionFactor"]
    if not rows:
        raise ValueError("expansion table is empty; no coefficient")
    points = [(_v.non_negative("expansion table temperature", t),
               _v.positive("expansion table factor", f)) for t, _, f in rows]
    if points[0] != (0.0, 1.0):
        raise ValueError("expansion table must start at factor 1 at 0 degC")
    if any(t == 0.0 for t, _ in points[1:]):
        raise ValueError("expansion table repeats 0 degC; temperatures after the first row "
                         "must be positive")
    slopes = [(f - 1.0) / t for t, f in points[1:]]
    if not slopes or max(slopes) - min(slopes) > 1e-12:
        raise ValueError("expansion table is not linear; no single coefficient")
    return slopes[0]


def _seabed_elevation_range(env: dict[str, Any], connection: list[list[Any]]) -> float:
    """Highest minus lowest seabed point [m] between the line's two end positions.

    The seabed is the OrcaFlex profile: z against distance from the seabed
    origin along the slope direction. The range takes every tabulated point
    between the two ends and the seabed at each end, interpolated linearly
    between points and held at the first or last point beyond the profile
    (assumed: OrcaFlex interpolates by the model's spline; the M01 profile is
    tabulated every 50 m and rises smoothly, so the two differ by much less
    than the range). The line is assumed to follow the straight route between
    its end positions.
    """
    if env.get("SeabedType") != "Profile":
        raise ValueError(f"seabed type {env.get('SeabedType')!r}: elevation range "
                         f"{NOT_ESTABLISHED}; the reader handles a Profile seabed")
    x0, y0 = (_v.finite("seabed origin", v) for v in env["SeabedOrigin"])
    direction = math.radians(_v.finite("seabed slope direction", env["SeabedSlopeDirection"]))
    rows = env["SeabedProfileDistanceFromSeabedOrigin, SeabedProfileZ"]
    if len(rows) < 2:
        raise ValueError("seabed profile needs at least two points")
    distance = [_v.finite("seabed profile distance", d) for d, _ in rows]
    depth = [_v.finite("seabed profile z", z) for _, z in rows]
    if any(b <= a for a, b in zip(distance, distance[1:])):
        raise ValueError("seabed profile distances must increase")
    ends = [math.cos(direction) * (_v.finite("connection x", end[1]) - x0)
            + math.sin(direction) * (_v.finite("connection y", end[2]) - y0)
            for end in connection]
    lo, hi = min(ends), max(ends)

    def z_at(d: float) -> float:
        if d <= distance[0]:
            return depth[0]
        if d >= distance[-1]:
            return depth[-1]
        i = next(k for k in range(1, len(distance)) if distance[k] >= d)
        f = (d - distance[i - 1]) / (distance[i] - distance[i - 1])
        return depth[i - 1] + f * (depth[i] - depth[i - 1])

    zs = [z_at(lo), z_at(hi)] + [z for d, z in zip(distance, depth) if lo <= d <= hi]
    return max(zs) - min(zs)


def read_m01_inputs(variant: str, examples: str | Path = EXAMPLES) -> dict[str, Any]:
    """Return the cited numerical inputs of one M01 model (``VARIANTS`` key)."""
    folder = Path(examples) / VARIANTS[variant]
    general = _part(folder, "01_general.yml")
    if general["General"]["UnitsSystem"] != "SI":
        raise ValueError("M01 reader expects the OrcaFlex SI unit system")
    env = _part(folder, "03_environment.yml")["Environment"]
    line_type = _named(_part(folder, "05_line_types.yml")["LineTypes"], _LINE_TYPE)
    line = _named(_part(folder, "07_lines.yml")["Lines"], _LINE)
    connection = next(v for k, v in line.items() if k.startswith("Connection,"))
    profile_name = line["SeabedSections"][0]["SeabedSectionsLateralResistanceProfile"]
    var_data = _part(folder, "02_var_data.yml")["VariableData"]
    profile = _named(var_data["Seabedtangentialresistance"], profile_name)
    buoys = _part(folder, "08_buoys.yml")["6DBuoys"]
    sleepers = [b for b in buoys if b["Name"].startswith("Sleepers")]
    (friction,) = general["FrictionCoefficients"].values()
    od, id_ = float(line_type["OD"]), float(line_type["ID"])
    return {
        "source": f"{VARIANTS[variant]} (Orcina example M01, modular YAML in the model library)",
        "pipe": {
            "od_m": od, "id_m": id_, "wt_m": (od - id_) / 2.0,
            "steel_density_kg_m3": float(line_type["MaterialDensity"]) * _TE,
            "coating_thickness_m": float(line_type["CoatingThickness"]),
            "coating_density_kg_m3": float(line_type["CoatingMaterialDensity"]) * _TE,
        },
        "material": {
            "e_modulus_pa": float(line_type["E"]) * _KPA,
            "poisson_ratio": float(line_type["PoissonRatio"]),
            "thermal_expansion_per_K": _expansion_coefficient(general),
        },
        "seawater_density_kg_m3": float(env["Density"]) * _TE,
        "line_length_m": float(sum(r[1] for r in line["LineType, Length, TargetSegmentLength"])),
        "end_a": connection[0][0],
        "end_b": connection[1][0],
        "seabed_elevation_range_m": _seabed_elevation_range(env, connection),
        "as_laid_tension_n": float(line["AsLaidTension"]) * _KN,
        "soil": {
            "line_type_axial_friction": float(line_type["SeabedAxialFrictionCoefficient"]),
            "line_type_lateral_friction": float(line_type["SeabedLateralFrictionCoefficient"]),
            "profile_section_to_arclength_m": float(
                line["SeabedSections"][0]["SeabedSectionsArclengthTo"]),
            "lateral_resistance_profile": [
                [float(x), float(y)] for x, y in profile["IndependentValue, DependentValue"]],
        },
        "sleepers": {
            "buoy_origin_x_m": [float(b["InitialPosition"][0]) for b in sleepers],
            "support_lateral_friction": float(friction[0][2]),
        },
        "contents": NOT_ESTABLISHED,
    }


def m01_pipe(row: dict[str, Any], *, gravity_m_s2: float) -> dict[str, Any]:
    """Pipe dict for ``expand_cases``: empty pipe, coating included.

    Domain: ``gravity_m_s2`` and the row's ``od_m``, ``id_m`` (below ``od_m``),
    ``steel_density_kg_m3``, ``coating_density_kg_m3`` and
    ``seawater_density_kg_m3`` are finite positive real scalars, and
    ``coating_thickness_m`` is finite and non-negative (Python or NumPy
    integers and floats; booleans, NaN, None, time, complex and text values
    are refused by ``digitalmodel.common.validate``). The wall thickness is
    (od - id) / 2. A row whose pipe floats (negative submerged weight) is
    returned as is; ``expand_cases`` refuses it.
    """
    gravity = _v.positive("gravity_m_s2", gravity_m_s2)
    p = row["pipe"]
    od = _v.positive("pipe od_m", p["od_m"])
    id_ = _v.positive("pipe id_m", p["id_m"])
    if id_ >= od:
        raise ValueError(f"pipe id_m {id_!r} must be less than od_m {od!r}")
    rho_steel = _v.positive("pipe steel_density_kg_m3", p["steel_density_kg_m3"])
    rho_coating = _v.positive("pipe coating_density_kg_m3", p["coating_density_kg_m3"])
    coating_t = _v.non_negative("pipe coating_thickness_m", p["coating_thickness_m"])
    rho_sea = _v.positive("seawater_density_kg_m3", row["seawater_density_kg_m3"])
    outer = od + 2.0 * coating_t
    steel = math.pi / 4 * (od**2 - id_**2) * rho_steel
    coating = math.pi / 4 * (outer**2 - od**2) * rho_coating
    displaced = math.pi / 4 * outer**2 * rho_sea
    return {"od_m": od, "wt_m": (od - id_) / 2.0,
            "submerged_weight_n_per_m": (steel + coating - displaced) * gravity}


def m01_cases(
    *,
    gravity_m_s2: float,
    temperature_rises_K: Any,
    internal_pressures_pa: Any,
    axial_frictions: Any,
    lateral_frictions: Any,
    variants: tuple[str, ...] = ("lateral_buckling", "walking"),
    examples: str | Path = EXAMPLES,
) -> list[dict[str, Any]]:
    """Hobbs screening case specs for the M01 pipes, one ``expand_cases`` call each.

    Pipe, material, as-laid tension, line length, end conditions and the
    seabed elevation range along the line come from the models; temperature
    rise, pressure and friction are the caller's ranges. The walking line
    rises 100 m from anchored End A to free End B over a length of 3000 m.
    The lateral buckling model is anchored at both ends.

    The hot fluid density in contents.txt is not established. Both models
    use the fully restrained force for screening. The walking case retains
    the empty pipe weight for a separate W * (mu_a * L + dz) estimate that
    omits contents and sleepers. Changing submerged_weight_n_per_m to model
    liquid contents changes the critical force and leaves this estimate alone.

    Domain: ``gravity_m_s2`` as :func:`m01_pipe`. The four ranges are
    one-dimensional, non-empty iterables of finite real numbers: sequences,
    arrays or one-pass iterables such as iterators and generators, each read
    once into a tuple (a scalar or None is refused with TypeError). The
    entries are checked with ``validate.non_negative_values``: booleans,
    masked entries, NaN, None, time, complex and text entries, and nested
    (2-D) ranges are refused; temperature rises and
    frictions must also be positive, as ``expand_cases`` requires.
    ``variants`` is a tuple or list of ``VARIANTS`` keys (empty gives no
    cases). ``examples`` is a directory path (string or Path).
    """
    if not isinstance(examples, (str, Path)) or not str(examples).strip():
        raise TypeError("examples must be a non-blank directory path")
    if not isinstance(variants, (tuple, list)):
        raise TypeError(f"variants must be a tuple or list of {sorted(VARIANTS)}, got {variants!r}")
    for variant in variants:
        if not isinstance(variant, str) or variant not in VARIANTS:
            raise ValueError(f"variant {variant!r} is not one of {sorted(VARIANTS)}")
    gravity = _v.positive("gravity_m_s2", gravity_m_s2)
    ranges = {}
    for name, values in (("temperature_rises_K", temperature_rises_K),
                         ("internal_pressures_pa", internal_pressures_pa),
                         ("axial_frictions", axial_frictions),
                         ("lateral_frictions", lateral_frictions)):
        if isinstance(values, (str, bytes, bytearray)):
            raise TypeError(f"{name} must be a numeric range")
        numbers = _v.non_negative_values(name, tuple(values))
        if not numbers.size:
            raise ValueError(f"{name} must not be empty")
        if name != "internal_pressures_pa" and (numbers == 0).any():
            raise ValueError(f"{name} values must be positive")
        if numbers.ndim != 1:
            raise ValueError(f"{name} must be one-dimensional, got {numbers.ndim} dimensions")
        ranges[name] = numbers.tolist()
    cases: list[dict[str, Any]] = []
    for variant in variants:
        row = read_m01_inputs(variant, examples)
        pipe = {"name": f"m01-{variant}", **m01_pipe(row, gravity_m_s2=gravity)}
        m = row["material"]
        own = expand_cases(
            pipes=[pipe], **ranges, e_modulus_pa=m["e_modulus_pa"],
            thermal_expansion_per_K=m["thermal_expansion_per_K"],
            poisson_ratio=m["poisson_ratio"], residual_lay_tension_N=row["as_laid_tension_n"],
        )
        for case in own:
            case["geometry"].update(
                line_length_m=row["line_length_m"], end_a=row["end_a"], end_b=row["end_b"],
                seabed_elevation_range_m=row["seabed_elevation_range_m"],
                empty_pipe_weight_n_per_m=pipe["submerged_weight_n_per_m"],
            )
        cases.extend(own)
    return cases
