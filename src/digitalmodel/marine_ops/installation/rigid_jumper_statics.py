"""Static regressions for the two suspended rigid jumper assemblies."""

from __future__ import annotations

import math
from pathlib import Path

from digitalmodel.solvers.orcaflex.modular_generator.extractor import (
    GeneratedModelExtractor,
    MonolithicExtractor,
)
from digitalmodel.solvers.orcaflex.run_state import STATICS_COMPLETE_STATES, check_statics

from .rigid_jumper_inputs import native_rows


def payload_loads(model: dict) -> dict[str, float]:
    """Vertical equilibrium of the payload below the slings, in still water.

    Both exports start with the complete payload either dry or submerged.
    Sum (mass - displaced water mass) * g using te, m and kN. The jumper
    carries uniform contents, the two connectors are free flooding.
    """
    if model["General"]["UnitsSystem"] != "SI":
        raise ValueError("Expected OrcaFlex SI units")
    lines = {line["Name"]: line for line in model["Lines"]}
    pipe = lines["JumperLine"]
    connectors = [lines["Connector1"], lines["Connector2"]]
    if pipe["ContentsMethod"] != "Uniform" or any(
        c["ContentsMethod"] != "Free flooding" for c in connectors
    ):
        raise ValueError("Unsupported contents model")
    env = model["Environment"]
    types = {t["Name"]: t for t in model["LineTypes"]}
    coatings = {c["Name"]: native_rows(c, "LayerThickness", "LayerMaterialDensity")
                for c in model["VariableData"]["Coatingsorlinings"]}
    clumps = {c["Name"]: c for c in model["ClumpTypes"]}

    # Bound each line by its widest section, including the pipe coating.
    limits = []
    for line in [pipe, *connectors]:
        diameters = []
        for name, *_ in native_rows(line, "LineType", "Length"):
            item = types[name]
            od = item["OD"]
            if line is pipe:
                coating = item["CoatingThickness"]
                thickness = (sum(t for t, _ in coatings[coating])
                             if isinstance(coating, str) else coating)
                od += 2 * thickness
            diameters.append(od)
        radius = max(diameters) / 2
        z = [row[2] for row in native_rows(line, "StartingShapeX", "StartingShapeY", "StartingShapeZ")]
        limits.extend([min(z) - radius, max(z) + radius])
    if min(limits) <= env["WaterSurfaceZ"] <= max(limits):
        raise ValueError("Partial immersion is outside the static load check")
    rho = env["Density"] if max(limits) < env["WaterSurfaceZ"] else 0

    def area(diameter: float) -> float:
        return math.pi * diameter**2 / 4

    tube = 0.0
    for name, length, *_ in native_rows(pipe, "LineType", "Length"):
        item = types[name]
        bore, od = item["ID"], item["OD"]
        mass = (area(od) - area(bore)) * item["MaterialDensity"]
        mass += area(bore) * pipe["ContentsDensity"]
        coating = item["CoatingThickness"]
        layers = (coatings[coating] if isinstance(coating, str)
                  else [(coating, item["CoatingMaterialDensity"])])
        for thickness, density in layers:
            outer = od + 2 * thickness
            mass += (area(outer) - area(od)) * density
            od = outer
        tube += length * (mass - rho * area(od))

    hardware = 0.0
    for line in connectors:
        for name, length, *_ in native_rows(line, "LineType", "Length"):
            item = types[name]
            displacement = area(item["OD"]) - area(item["ID"])
            hardware += length * (item["MassPerUnitLength"] - rho * displacement)
    for name, *_ in native_rows(pipe, "AttachmentType"):
        hardware += clumps[name]["Mass"] - rho * clumps[name]["Volume"]

    gravity = 9.80665
    return {
        "pipe_and_contents_kn": gravity * tube,
        "connectors_and_clamps_kn": gravity * hardware,
        "vertical_support_kn": gravity * (tube + hardware),
    }


def _solve(path: Path) -> dict[str, float]:
    try:
        import OrcFxAPI as api
    except ImportError as exc:
        raise RuntimeError(
            "Native comparison requires OrcFxAPI. Use --loads-only for payload loads."
        ) from exc

    model = api.Model(str(path.resolve()))
    model.CalculateStatics()
    if check_statics(model, context=path.name) not in STATICS_COMPLETE_STATES:
        raise RuntimeError("OrcaFlex did not confirm static equilibrium")
    jumper = model["JumperLine"]
    results = {}
    for name in ("Cranewire#2", "Sling#4", "Sling#5", "Sling#6"):
        results[f"{name}_tension_kn"] = model[name].StaticResult("Effective Tension", api.oeEndA)
    for end, location in (("a", api.oeEndA), ("b", api.oeEndB)):
        results[f"jumper_{end}_z_m"] = jumper.StaticResult("Z", location)
    for field, label in (("Effective Tension", "tension_kn"), ("Bend Moment", "moment_knm")):
        profile = jumper.RangeGraph(field).Mean
        if not len(profile) or not all(math.isfinite(x) for x in profile):
            raise ValueError(f"Non-finite jumper {field}")
        results[f"jumper_peak_abs_{label}"] = max(map(abs, profile))
    return results


def compare_statics(source: Path, master: Path, *, loads_only: bool = False) -> dict:
    """Run both paths independently. Never silently substitute a load check."""
    original = MonolithicExtractor(source).raw
    generated = GeneratedModelExtractor(master).raw
    for section, key in (("General", "StageDuration"), ("Environment", "SeabedOriginDepth"),
                         ("Environment", "WaveTrains")):
        if original[section][key] != generated[section][key]:
            raise ValueError(f"Expected baseline {section}.{key}")

    before, after = payload_loads(original), payload_loads(generated)
    if not loads_only:
        before.update(_solve(source))
        after.update(_solve(master))

    comparison = {}
    for name, expected in before.items():
        actual = after[name]
        if not (math.isfinite(expected) and math.isfinite(actual)
                and math.isclose(expected, actual, rel_tol=1e-5, abs_tol=1e-5)):
            raise ValueError(f"{name}: monolithic={expected}, generated={actual}")
        comparison[name] = {
            "monolithic": expected, "generated": actual, "delta": actual - expected,
        }
    return {
        "method": "payload loads only" if loads_only else "OrcaFlex statics",
        "results": comparison,
    }
