"""YAML entry for ``pipelay.method: S-Lay-ILS``: screen one case or run the study.

Screening compares the strain at the structure ends with the simplified laying
criteria of :mod:`criteria`, from the direct beam model, the surrogate or both.
Runs offline; no licensed solver is used.
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from pathlib import Path
from typing import Any

from digitalmodel.installation.pipelay.ils.criteria import (
    GRADE_SMYS_PA,
    SOURCE,
    SOURCE_LOCATOR,
    Check,
    overbend_check,
    sagbend_check,
    sagbend_strain_limit,
)
from digitalmodel.installation.pipelay.ils.end_strain import (
    NoEndSolutionError,
    overbend_end_strain,
    sagbend_end_strain,
)
from digitalmodel.installation.pipelay.ils.model import InLineStructure, SlayCase, SlayModel
from digitalmodel.installation.pipelay.ils.section import PipeSection
from digitalmodel.installation.pipelay.ils.study import generate
from digitalmodel.installation.pipelay.ils.surrogate import OutsideValidityError, Surrogate
from digitalmodel.installation.pipelay.ils.train import train, write_model
from digitalmodel.pipelay.validation import check_keys, finite_number, require

METHOD = "S-Lay-ILS"
G = 9.80665
PIPE_DEFAULTS = {"youngs_modulus_pa": 207e9, "hardening_exponent": 25.0}
LAY_DEFAULTS = {"firing_line_height_m": 0.0, "stinger_exit_angle_deg": None,
                "roller_spacing_m": None, "weight_in_air_n_per_m": None,
                "seabed_stiffness_n_per_m2": 2.0e5}
STRUCTURE_DEFAULTS = {"displaced_volume_m3": 0.0, "added_buoyancy_kn": 0.0,
                      "water_density_kg_per_m3": 1025.0}
CRITERIA_DEFAULTS = {"analysis": "static", "dynamic_factor": 1.0}
STUDY_DEFAULTS = {"workers": 1, "fit": True}


def _section(settings: Mapping, name: str, required: set[str], defaults: Mapping,
             applied: dict[str, Any]) -> dict[str, Any]:
    """Required and defaulted keys of one block; unknown keys are rejected."""
    values = settings.get(name, {})
    check_keys(values, required | set(defaults), name)
    require(values, required, name)
    applied.update({f"{name}.{k}": v for k, v in defaults.items() if k not in values})
    return {**defaults, **values}


def build_case(settings: Mapping, applied: dict[str, Any]) -> tuple[SlayCase, str]:
    """Validated lay case and steel grade from the YAML blocks."""
    pipe = _section(settings, "pipe", {"outer_diameter_m", "wall_thickness_m", "grade",
                                       "submerged_weight_n_per_m"}, PIPE_DEFAULTS, applied)
    lay = _section(settings, "lay", {"water_depth_m", "stinger_radius_m", "tension_kn"},
                   LAY_DEFAULTS, applied)
    ils = _section(settings, "structure",
                   {"length_m", "mass_t", "end_rotational_stiffness_mnm_per_rad"},
                   STRUCTURE_DEFAULTS, applied)
    grade = pipe["grade"]
    if grade not in GRADE_SMYS_PA:
        raise ValueError(f"pipe.grade must be one of {', '.join(GRADE_SMYS_PA)}")
    for block, values in (("pipe", pipe), ("lay", lay), ("structure", ils)):
        for key, value in values.items():
            if key == "grade" or value is None:
                continue
            values[key] = finite_number(value, f"{block}.{key}",
                                        inclusive=key != "water_density_kg_per_m3")
    weight = (G * (1000 * ils["mass_t"]
                   - ils["water_density_kg_per_m3"] * ils["displaced_volume_m3"])
              - 1000 * ils["added_buoyancy_kn"])
    if weight < 0:
        raise ValueError("structure is buoyant: a net upward load is not modelled")
    section = PipeSection(pipe["outer_diameter_m"], pipe["wall_thickness_m"],
                          GRADE_SMYS_PA[grade], pipe["youngs_modulus_pa"],
                          pipe["hardening_exponent"])
    structure = InLineStructure(ils["length_m"], weight,
                                1e6 * ils["end_rotational_stiffness_mnm_per_rad"])
    return SlayCase(
        section, pipe["submerged_weight_n_per_m"], lay["water_depth_m"],
        lay["firing_line_height_m"], lay["stinger_radius_m"], 1000 * lay["tension_kn"],
        structure, lay["stinger_exit_angle_deg"], lay["roller_spacing_m"],
        lay["weight_in_air_n_per_m"], lay["seabed_stiffness_n_per_m2"]), grade


def _checks(case: SlayCase, grade: str, criteria: Mapping, hog: float, sag: float,
            place: str) -> list[Check]:
    factor = criteria["dynamic_factor"]
    return [
        overbend_check(f"overbend strain, {place}", bending_strain=hog,
                       tension_n=case.tension_n, section=case.section, grade=grade,
                       analysis=criteria["analysis"], dynamic_factor=factor),
        # Pressure and tension at the seabed: the sagbend strain peaks near it.
        sagbend_check(f"sagbend equivalent stress, {place}", bending_strain=sag,
                      effective_tension_n=case.line().horizontal_tension_n,
                      depth_m=case.water_depth_m, section=case.section,
                      dynamic_factor=factor)]


def _verdict(checks: list[Check]) -> dict[str, Any]:
    governing = max(checks, key=lambda c: c.utilisation)
    return {"checks": [c.as_dict() for c in checks], "governing_check": governing.name,
            "maximum_utilisation": governing.utilisation,
            "status": "pass" if all(c.passes for c in checks) else "fail"}


def _direct(case: SlayCase, grade: str, criteria: Mapping) -> dict[str, Any]:
    r = SlayModel(case).sweep()
    checks = (_checks(case, grade, criteria, r.pipe_hog_strain, r.pipe_sag_strain, "pipe alone")
              + _checks(case, grade, criteria, r.ils_hog_strain, r.ils_sag_strain,
                        "structure ends"))
    return {
        **_verdict(checks),
        "pipe_overbend_bending_strain": r.pipe_hog_strain,
        "pipe_sagbend_bending_strain": r.pipe_sag_strain,
        "structure_end_overbend_bending_strain": r.ils_hog_strain,
        "structure_end_sagbend_bending_strain": r.ils_sag_strain,
        "overbend_position_m": r.hog_position_m,
        "sagbend_position_m": r.sag_position_m,
        "pipe_lift_off_angle_deg": r.pipe_lift_off_angle_deg,
        "maximum_lift_off_angle_deg": r.max_lift_off_angle_deg,
        "required_stinger_arc_length_m":
            math.radians(r.max_lift_off_angle_deg) * case.stinger_radius_m,
        "positions": [{k: getattr(p, k) for k in (
            "position_m", "centre_x_m", "centre_height_m", "hog_strain", "sag_strain",
            "lift_off_angle_deg")} for p in r.positions],
    }


def _surrogate(case: SlayCase, grade: str, criteria: Mapping) -> dict[str, Any]:
    try:
        found = Surrogate.load().predict(case)
    except OutsideValidityError as exc:
        return {"status": "refused", "reasons": list(exc.reasons)}
    hog, sag = found["hog"], found["sag"]
    checks = _checks(case, grade, criteria, hog.upper_strain, sag.upper_strain,
                     "structure ends, upper estimate")
    model = SlayModel(case)
    _, state = model.solve()
    bare = model.strains(state)
    checks += _checks(case, grade, criteria, float(-bare.min()), float(bare.max()), "pipe alone")
    return {**_verdict(checks),
            "structure_end_overbend_bending_strain": hog.strain,
            "structure_end_sagbend_bending_strain": sag.strain,
            "upper_overbend_bending_strain": hog.upper_strain,
            "upper_sagbend_bending_strain": sag.upper_strain}


def _end_equations(case: SlayCase) -> dict[str, Any]:
    try:
        return {"overbend_bending_strain": overbend_end_strain(case),
                "sagbend_bending_strain": sagbend_end_strain(case)}
    except NoEndSolutionError as exc:
        return {"status": "no solution", "reason": str(exc)}


def run_screen(settings: Mapping) -> dict[str, Any]:
    """Screen one lay case; the direct model decides when both models run."""
    applied: dict[str, Any] = {}
    check_keys(settings, {"method", "mode", "model", "case", "pipe", "lay", "structure",
                          "criteria", "outputs"}, "pipelay")
    case, grade = build_case(settings, applied)
    criteria = _section(settings, "criteria", set(), CRITERIA_DEFAULTS, applied)
    criteria["dynamic_factor"] = finite_number(criteria["dynamic_factor"],
                                               "criteria.dynamic_factor", 1.0, inclusive=True)
    if criteria["analysis"] == "static" and criteria["dynamic_factor"] != 1:
        raise ValueError("criteria.dynamic_factor applies to analysis: dynamic only")
    if criteria["analysis"] == "dynamic" and "dynamic_factor" in {
            k.split(".")[-1] for k in applied}:
        raise ValueError("criteria.dynamic_factor is required for analysis: dynamic")
    model = settings.get("model", "both")
    if model not in ("direct", "surrogate", "both"):
        raise ValueError("model must be direct, surrogate or both")
    if "model" not in settings:
        applied["model"] = model
    line = case.line()
    result: dict[str, Any] = {
        "method": METHOD, "mode": "screen", "model": model, "applied_defaults": applied,
        "pipe_outer_diameter_m": case.section.outer_diameter_m,
        "grade": grade,
        "horizontal_tension_kN": line.horizontal_tension_n / 1000,
        "structure_submerged_weight_kN": case.structure.submerged_weight_n / 1000,
        "criteria": {**criteria, "source": SOURCE, "locator": SOURCE_LOCATOR,
                     "sagbend_bending_strain_at_limit": sagbend_strain_limit(
                         effective_tension_n=line.horizontal_tension_n,
                         depth_m=case.water_depth_m, section=case.section)},
        "end_equations": _end_equations(case),
        "basis": "static analysis; screening only, not installation clearance",
    }
    if model in ("surrogate", "both"):
        result["surrogate"] = _surrogate(case, grade, criteria)
        result["screening_status"] = result["surrogate"]["status"]
    if model in ("direct", "both"):
        result["direct"] = _direct(case, grade, criteria)
        result["screening_status"] = result["direct"]["status"]
    return result


def run_study(settings: Mapping, base: Path) -> dict[str, Any]:
    """Generate the raw tables and, by default, refit the surrogate beside them."""
    check_keys(settings, {"method", "mode", "case", "study", "outputs"}, "pipelay")
    applied: dict[str, Any] = {}
    study = _section(settings, "study", {"directory", "train", "held_out"}, STUDY_DEFAULTS,
                     applied)
    sets = {}
    for name in ("train", "held_out"):
        check_keys(study[name], {"count", "seed"}, f"study.{name}")
        require(study[name], {"count", "seed"}, f"study.{name}")
        sets[name] = {k: int(finite_number(study[name][k], f"study.{name}.{k}"))
                      for k in ("count", "seed")}
    if sets["train"]["seed"] == sets["held_out"]["seed"]:
        raise ValueError("study.held_out.seed must differ from study.train.seed")
    if not isinstance(study["directory"], str) or not study["directory"].strip():
        raise ValueError("study.directory must be nonblank text")
    directory = Path(study["directory"])
    if not directory.is_absolute():
        directory = base / directory
    workers = int(finite_number(study["workers"], "study.workers"))
    manifest = generate(directory, sets, workers)
    result: dict[str, Any] = {"method": METHOD, "mode": "study", "applied_defaults": applied,
                              "manifest": manifest, "screening_status": "not applicable"}
    if study["fit"]:
        model = train(directory, workers=workers)
        write_model(model, directory / "surrogate.json")
        result["held_out"] = {t: p["held_out"] for t, p in model["targets"].items()}
    return result


def run(settings: Mapping, base: Path) -> dict[str, Any]:
    """Dispatch on ``mode``: ``screen`` (default) or ``study``."""
    mode = settings.get("mode", "screen")
    if mode == "screen":
        return run_screen(settings)
    if mode == "study":
        return run_study(settings, base)
    raise ValueError("mode must be screen or study")
