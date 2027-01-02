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

from digitalmodel.common import validate

from .buckling_cases import expand_cases

EXAMPLES = (Path(__file__).resolve().parents[5]
            / "docs" / "domains" / "orcaflex" / "examples" / "modular" / "M01")
VARIANTS = {
    "lateral_buckling": "M01 Pipeline lateral buckling",
    "walking": "M01 Pipeline walking",
}
NOT_ESTABLISHED = "not established"
_TE = 1000.0  # te/m^3 to kg/m^3
_KPA = 1000.0  # kPa to Pa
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
    try:
        points = [(validate.finite("temperature", t), validate.finite("factor", f))
                  for t, _, f in rows]
    except (TypeError, ValueError) as exc:
        raise ValueError("invalid expansion table row") from exc
    if len(points) < 2 or any(b[0] <= a[0] for a, b in zip(points, points[1:])):
        raise ValueError("expansion table requires at least two increasing temperatures")
    if points[0] != (0.0, 1.0):
        raise ValueError("expansion table must start at factor 1 at 0 degC")
    slopes = [(f - 1.0) / t for t, f in points[1:]]
    if max(slopes) - min(slopes) > 1e-12:
        raise ValueError("expansion table is not linear; no single coefficient")
    return slopes[0]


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
        "as_laid_tension_n": float(line["AsLaidTension"]) * _KPA,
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
    """Pipe dict for ``expand_cases``: empty pipe, coating included."""
    if isinstance(gravity_m_s2, bool) or not isinstance(gravity_m_s2, (int, float)) \
            or not math.isfinite(gravity_m_s2) or gravity_m_s2 <= 0:
        raise ValueError("gravity_m_s2 must be a positive finite number")
    p = {key: validate.positive(key, row["pipe"][key]) for key in
         ("od_m", "id_m", "wt_m", "steel_density_kg_m3", "coating_density_kg_m3")}
    if not math.isclose(p["od_m"] - 2 * p["wt_m"], p["id_m"]):
        raise ValueError("id_m must equal od_m minus twice wt_m")
    thickness = validate.non_negative("coating_thickness_m", row["pipe"]["coating_thickness_m"])
    water = validate.positive("seawater_density_kg_m3", row["seawater_density_kg_m3"])
    outer = p["od_m"] + 2.0 * thickness
    steel = math.pi / 4 * (p["od_m"] ** 2 - p["id_m"] ** 2) * p["steel_density_kg_m3"]
    coating = math.pi / 4 * (outer**2 - p["od_m"] ** 2) * p["coating_density_kg_m3"]
    displaced = math.pi / 4 * outer**2 * water
    return {"od_m": p["od_m"], "wt_m": p["wt_m"],
            "submerged_weight_n_per_m": (steel + coating - displaced) * gravity_m_s2}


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

    Pipe, material and as-laid tension come from the models; temperature rise,
    pressure and friction are the caller's ranges.
    """
    temperature_rises_K = tuple(temperature_rises_K)
    internal_pressures_pa = tuple(internal_pressures_pa)
    axial_frictions = tuple(axial_frictions)
    lateral_frictions = tuple(lateral_frictions)
    cases: list[dict[str, Any]] = []
    for variant in variants:
        row = read_m01_inputs(variant, examples)
        pipe = {"name": f"m01-{variant}", **m01_pipe(row, gravity_m_s2=gravity_m_s2)}
        m = row["material"]
        cases.extend(expand_cases(
            pipes=[pipe], temperature_rises_K=temperature_rises_K,
            internal_pressures_pa=internal_pressures_pa, axial_frictions=axial_frictions,
            lateral_frictions=lateral_frictions, e_modulus_pa=m["e_modulus_pa"],
            thermal_expansion_per_K=m["thermal_expansion_per_K"],
            poisson_ratio=m["poisson_ratio"], residual_lay_tension_N=row["as_laid_tension_n"],
        ))
    return cases
