# ABOUTME: Shared writer from solver-neutral soil cases to OrcaFlex modular-generator seabed specs (#7315).
# ABOUTME: Accepts regional soil cases and pipe-soil cases; stiffness and friction are caller inputs with a source.
"""Shared soil writer into the OrcaFlex modular-generator specs.

Two case generators produce solver-neutral soil cases:

* :func:`digitalmodel.geotechnical.regional_soil_profiles.expand_soil_cases`
  (regional profiles x lower/upper estimates x water depths, #7315);
* :func:`digitalmodel.geotechnical.pipe_soil_inputs.pipe_soil_case_matrix`
  (pipe x seabed x load case, #7322).

The elastic path writes an OrcaFlex seabed with a normal and a shear
stiffness (kN/m/m2), a slope and an optional pipeline lateral friction
coefficient (``environment.seabed``); a campaign varies it through
``campaign.soils`` (:class:`SoilVariation`). The soil cases carry strength,
unit weight and friction angle, not stiffness. No method that turns those
values into an elastic seabed stiffness or a friction coefficient is
established in this repository, so the writer takes both from the caller with
a named source and never derives them. Every record keeps the case's soil
values with their row provenance and lists what is not established.

:func:`seabed_from_soil_case` writes one record from either kind of case.
:func:`soil_variation_from_record` turns a record into a campaign soil axis
entry. :func:`apply_seabed_to_spec` puts a record into a modular-generator
spec and validates the whole spec with :class:`ProjectInputSpec`. It also
accepts a nonlinear pipe-soil record from ``nonlinear_seabed_spec_from_case``
when the spec states the same seawater density.
"""

from __future__ import annotations

import copy
import math
from typing import Any, Mapping

from digitalmodel.common import validate

from .pipe_soil_inputs import seabed_spec_from_case
from .regional_soil_profiles import NOT_ESTABLISHED

REGIONAL = "regional_soil"
PIPE_SOIL = "pipe_soil"
STIFFNESS_BASIS = (
    "caller input; not derived from the soil values: no method relating soil "
    "strength to an elastic seabed stiffness is established in this repository"
)
# SoilVariation (campaign.py) limits the slope override to +/-45 deg and needs a friction value.
CAMPAIGN_SLOPE_LIMIT_DEG = 45.0


class SoilWriterError(ValueError):
    """Invalid soil case, writer input or record."""


def case_kind(case: Any) -> str:
    """Return ``regional_soil`` or ``pipe_soil`` for a case from the two generators."""
    if not isinstance(case, Mapping) or not isinstance(case.get("soil"), Mapping):
        raise SoilWriterError(
            "case is not a case from expand_soil_cases or pipe_soil_case_matrix")
    soil = case["soil"]
    if isinstance(case.get("pipe_soil"), Mapping) and "gaps" in case:
        return PIPE_SOIL
    if ("profile_id" in soil and isinstance(soil.get("parameters"), Mapping)
            and isinstance(soil.get("not_established"), Mapping)):
        return REGIONAL
    raise SoilWriterError(
        "case is not a case from expand_soil_cases or pipe_soil_case_matrix")


def _number(name: str, value: Any, low: float, high: float, *, open_low: bool = False) -> float:
    if (isinstance(value, bool) or not isinstance(value, (int, float))
            or not math.isfinite(value) or value > high
            or (value <= low if open_low else value < low)):
        lo = "(" if open_low else "["
        raise SoilWriterError(f"{name} must be a finite number in {lo}{low:g}, {high:g}]")
    return float(value)


def _source(name: str, value: Any) -> str:
    if not isinstance(value, str) or not value.strip():
        raise SoilWriterError(f"{name} must name where the value comes from")
    return value.strip()


def _regional_gaps(soil: Mapping[str, Any]) -> set[str]:
    gaps = {f"soil:{key}" for key in soil["not_established"]}
    for key, entry in soil["parameters"].items():
        if isinstance(entry, Mapping) and entry.get("value") == NOT_ESTABLISHED:
            gaps.add(f"soil:{key}")
    return gaps


def seabed_from_soil_case(
    case: Mapping[str, Any],
    *,
    normal_stiffness_kn_per_m_per_m2: float,
    shear_stiffness_kn_per_m_per_m2: float,
    stiffness_source: str,
    slope_deg: float = 0.0,
    friction_coefficient: float | None = None,
    friction_source: str | None = None,
) -> dict[str, Any]:
    """Modular-generator ``environment.seabed`` record for a regional or pipe-soil case.

    Args:
        case: One case of ``expand_soil_cases`` or ``pipe_soil_case_matrix``.
        normal_stiffness_kn_per_m_per_m2: Seabed normal stiffness (kN/m/m2), > 0.
        shear_stiffness_kn_per_m_per_m2: Seabed shear stiffness (kN/m/m2), >= 0.
        stiffness_source: Where both stiffness values come from.
        slope_deg: Seabed slope (deg), in [-90, 90].
        friction_coefficient: Pipeline lateral friction, in [0, 1.5]; ``None``
            keeps the generator's line-type default and leaves ``lateral_friction``
            as a gap.
        friction_source: Where the friction coefficient comes from (required with it).

    Returns:
        ``case_id``, ``case_kind``, ``seabed`` (validated with the generator's
        ``Seabed`` schema), ``water_depth_m`` (from a regional case, else
        ``None``), ``provenance`` (soil values with their rows, stiffness and
        friction with their sources), ``status`` and ``gaps``.
    """
    kind = case_kind(case)
    normal = _number("normal_stiffness_kn_per_m_per_m2", normal_stiffness_kn_per_m_per_m2,
                     0.0, math.inf, open_low=True)
    shear = _number("shear_stiffness_kn_per_m_per_m2", shear_stiffness_kn_per_m_per_m2,
                    0.0, math.inf)
    stiffness_from = _source("stiffness_source", stiffness_source)
    slope = _number("slope_deg", slope_deg, -90.0, 90.0)
    mu = None
    if friction_coefficient is not None:
        mu = _number("friction_coefficient", friction_coefficient, 0.0, 1.5)
        friction_from = _source("friction_source", friction_source)

    if kind == PIPE_SOIL:
        record = seabed_spec_from_case(
            case, normal_stiffness_kn_per_m_per_m2=normal,
            shear_stiffness_kn_per_m_per_m2=shear, stiffness_source=stiffness_from,
            slope_deg=slope, friction_coefficient=mu,
            friction_source=friction_from if mu is not None else None)
        record["case_kind"] = PIPE_SOIL
        record["water_depth_m"] = None
        record["provenance"]["stiffness"]["basis"] = STIFFNESS_BASIS
        return record

    from digitalmodel.solvers.orcaflex.modular_generator.schema.environment import Seabed

    soil = case["soil"]
    seabed = Seabed(slope=slope, stiffness={"normal": normal, "shear": shear},
                    friction_coefficient=mu)
    gaps = _regional_gaps(soil)
    if mu is None:
        gaps.add("lateral_friction")
        friction = {"value": NOT_ESTABLISHED,
                    "source": "not given: the generator keeps the line-type default"}
    else:
        friction = {"value": mu, "source": friction_from}
    environment = case.get("environment") if isinstance(case.get("environment"), Mapping) else {}
    depth = _number("water_depth_m", environment.get("water_depth_m"), 0, math.inf, open_low=True)
    return {
        "case_id": case.get("case_id"),
        "case_kind": REGIONAL,
        "seabed": seabed.model_dump(),
        "water_depth_m": depth,
        "provenance": {
            "soil": copy.deepcopy(dict(soil)),
            "water_depth_source": environment.get("water_depth_source"),
            "stiffness": {"normal_kn_per_m_per_m2": normal, "shear_kn_per_m_per_m2": shear,
                          "source": stiffness_from, "basis": STIFFNESS_BASIS},
            "friction_coefficient": friction,
        },
        "status": "incomplete" if gaps else "complete",
        "gaps": sorted(gaps),
    }


def _record(record: Any) -> Mapping[str, Any]:
    if (not isinstance(record, Mapping) or not isinstance(record.get("seabed"), Mapping)
            or record.get("case_kind") not in (REGIONAL, PIPE_SOIL)):
        raise SoilWriterError("record is not a record from seabed_from_soil_case")
    return record


def soil_variation_from_record(record: Mapping[str, Any], *, name: str | None = None) -> dict[str, Any]:
    """Campaign ``soils`` entry (:class:`SoilVariation`) from a seabed record.

    A campaign soil variation needs a friction coefficient and a slope within
    +/-45 deg; a record without a given friction is refused rather than filled
    with the line-type default. The entry is validated with ``SoilVariation``.
    A campaign soil variation overrides the seabed only: the campaign's own
    ``water_depths`` axis, not the soil case, sets the water depth of each run.
    """
    from digitalmodel.solvers.orcaflex.modular_generator.schema.campaign import SoilVariation

    rec = _record(record)
    seabed = rec["seabed"]
    if seabed.get("friction_coefficient") is None:
        raise SoilWriterError(
            "a campaign soil variation needs friction_coefficient: give it with its source "
            "to seabed_from_soil_case")
    slope = _number("slope", seabed.get("slope"), -CAMPAIGN_SLOPE_LIMIT_DEG, CAMPAIGN_SLOPE_LIMIT_DEG)
    friction = _number("friction_coefficient", seabed["friction_coefficient"], 0, 1.5)
    stiffness = seabed.get("stiffness")
    if not isinstance(stiffness, Mapping):
        raise SoilWriterError("stiffness must supply normal and shear values")
    normal = _number("normal", stiffness.get("normal"), 0, math.inf, open_low=True)
    shear = _number("shear", stiffness.get("shear"), 0, math.inf)
    label = name if name is not None else rec.get("case_id")
    if not isinstance(label, str) or not label.strip():
        raise SoilWriterError("a campaign soil variation needs a name")
    variation = SoilVariation(name=label.strip(), stiffness={"normal": normal, "shear": shear},
                              friction_coefficient=friction, slope=slope)
    return variation.model_dump()


def apply_seabed_to_spec(spec: Mapping[str, Any], record: Mapping[str, Any]) -> dict[str, Any]:
    """Copy of a modular-generator spec with the record's seabed (and water depth).

    ``environment.seabed`` is replaced by the record's seabed. A regional case's
    water depth replaces ``environment.water.depth``; a pipe-soil case states
    none, so the spec keeps its own. The result is validated with
    :class:`ProjectInputSpec` and returned as a plain dict.

    A nonlinear record (``seabed.nonlinear_soil``) must carry
    ``water_density_te_m3``, a finite positive real (checked with
    ``validate.positive``; booleans, NaN, None, text, complex, masked and
    timedelta values are refused), equal to ``environment.water.density``.
    A missing or invalid density is refused, never skipped.
    """
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    rec = _record(record)
    if not isinstance(spec, Mapping) or not isinstance(spec.get("environment"), Mapping):
        raise SoilWriterError("spec has no environment block")
    out = copy.deepcopy(dict(spec))
    environment = out["environment"]
    environment["seabed"] = copy.deepcopy(dict(rec["seabed"]))
    nonlinear = isinstance(rec["seabed"].get("nonlinear_soil"), Mapping)
    if nonlinear or "water_density_te_m3" in rec:
        # A nonlinear record states the seawater density its soil buoyancy assumes;
        # without it the spec's density cannot be checked, so the record is refused.
        try:
            density = validate.positive("water_density_te_m3", rec.get("water_density_te_m3"))
        except (TypeError, ValueError) as exc:
            raise SoilWriterError(
                f"a nonlinear seabed record needs a valid water density: {exc}") from exc
        water = environment.get("water")
        if not isinstance(water, Mapping) or water.get("density") != density:
            raise SoilWriterError("spec water density must match the touchdown case")
    if rec.get("water_depth_m") is not None:
        water = environment.get("water")
        if not isinstance(water, Mapping):
            raise SoilWriterError("spec has no environment.water block for the case water depth")
        environment["water"] = {**water, "depth": rec["water_depth_m"]}
    try:
        ProjectInputSpec.model_validate(out)
    except ValueError as exc:  # pydantic ValidationError subclasses ValueError
        raise SoilWriterError(f"spec with the soil seabed does not validate: {exc}") from exc
    return out
