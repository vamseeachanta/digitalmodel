"""Modular-generator writer for neutral lift-structure cases (#7305).

``to_modular_spec`` turns one case from
:func:`digitalmodel.marine_ops.installation.lift_structure_cases.expand_cases`
into a ``ProjectInputSpec`` dictionary (OrcaFlex units: te, m, kN) that the
modular generator builds into an OrcaFlex model without a licence.

The structure is written as one lumped 6D buoy held fixed at its lowering
depth: ``Connection: Fixed`` with the structure origin at z = -depth (global
z up, origin at the mean water level). The catalogue holds no rigging or
crane-tip motion, so the model gives the wave, current and weight loads on a
captive structure at that depth, not a lowering simulation.

Values written:
- buoy mass, inertia, volume, height, centres, drag areas and coefficients
  and added-mass coefficients: from the case (the catalogue row), kg to te;
- water depth, density, current and sea state: from the case;
- seabed normal and shear stiffness: from the source example's own
  ``includes/03_environment.yml`` (the case carries no soil, and the
  structure does not reach the seabed);
- JONSWAP gamma: the row's own for the ``source`` sea state; for a
  parametric sea state the caller gives it with a source, because the
  neutral case carries none and the generator default 3.3 is not a cited
  value for these examples.

Not written, and refused where they would change the result:
- spar-buoy rows: the reference volume OrcaFlex applies to a spar-buoy
  cylinder's added-mass coefficient is not held in the repository, so a
  lumped equivalent cannot be written (``ValueError``);
- user-specified wave components: the case keeps the count only
  (``ValueError``);
- slam: the slam area is in the case, but entry and exit slam coefficients
  are not established, so no slam buoy is written;
- rigging, winches and the crane vessel of the source example.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any

import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import ROOT

NOT_CARRIED = ("structure held fixed at the lowering depth (captive loads, no lowering "
               "dynamics); rigging, winch and crane-tip motion not carried; slam not "
               "written (entry and exit slam coefficients not established)")


def _source_seabed(case: dict[str, Any]) -> dict[str, float]:
    path = ROOT / case["sources"]["source_dir"] / "includes" / "03_environment.yml"
    env = yaml.safe_load(path.read_text(encoding="utf-8"))["Environment"]
    return {"normal": float(env["SeabedNormalStiffness"]),
            "shear": float(env["SeabedShearStiffness"])}


def _positive(name: str, value: Any) -> float:
    if (isinstance(value, bool) or not isinstance(value, (int, float))
            or not math.isfinite(value) or value <= 0):
        raise ValueError(f"{name} must be finite and positive")
    return float(value)


def _waves(sea: dict[str, Any], gamma: float | None, gamma_source: str | None,
           case_id: str) -> tuple[dict[str, Any], dict[str, Any], str | None]:
    """Return (spec waves, environment raw_properties, gamma note)."""
    kind = sea["type"]
    if kind == "dean_stream":
        return ({"type": "dean_stream", "height": sea["height_m"], "period": sea["period_s"],
                 "direction": sea["direction_deg"]}, {}, None)
    if kind != "jonswap":
        raise ValueError(f"{case_id}: sea state type {kind!r} cannot be written from the case "
                         "(user-specified components are not held in it)")
    if "gamma" in sea:
        gamma, note = float(sea["gamma"]), "row source environment"
        if gamma_source is not None:
            raise ValueError(f"{case_id}: the source sea state carries its own gamma")
    else:
        if gamma is None or gamma_source is None:
            raise ValueError(f"{case_id}: JONSWAP gamma is not established in the case; "
                             "pass jonswap_gamma and gamma_source")
        gamma, note = _positive("jonswap_gamma", gamma), gamma_source
        if gamma < 1.0:
            raise ValueError("jonswap_gamma must be at least 1")
    period_key, raw_key = ("tz", "WaveTz") if "tz_s" in sea else ("tp", "WaveTp")
    period = sea["tz_s"] if period_key == "tz" else sea["tp_s"]
    waves = {"type": "jonswap", "height": sea["hs_m"], period_key: period,
             "direction": sea["direction_deg"]}
    # Gamma goes through the raw wave-train layer so that gamma = 1.0 is
    # kept; the spec-level gamma field takes gamma > 1 only.
    raw = {"WaveTrains": [{"Name": "Wave 1", "WaveJONSWAPParameters": "Partially specified",
                           raw_key: period, "WaveGamma": gamma}]}
    return waves, raw, f"JONSWAP gamma {gamma:g}: {note}"


def to_modular_spec(case: dict[str, Any], *, jonswap_gamma: float | None = None,
                    gamma_source: str | None = None) -> dict[str, Any]:
    """Write a neutral lowering case as a ``ProjectInputSpec`` dictionary.

    Args:
        case: one case from ``expand_cases``.
        jonswap_gamma: gamma for a parametric JONSWAP sea state (>= 1).
        gamma_source: where that gamma comes from; required with it.

    Raises:
        ValueError: a spar-buoy row (added mass not established), a sea
            state the case cannot carry, or a missing or invalid gamma.
    """
    case_id = case["case_id"]
    hydro, materials, geometry = case["hydrodynamics"], case["materials"], case["geometry"]
    added = hydro["added_mass_coefficient"]
    if not isinstance(added, list):
        raise ValueError(f"{case_id}: lumped added mass is not established for this row "
                         f"({added})")
    env = case["environment"]
    depth = float(case["load_case"]["depth_m"])
    waves, raw, gamma_note = _waves(env["sea_state"], jonswap_gamma, gamma_source, case_id)
    current = env["current"]
    if current.get("profile") != "uniform":
        raise ValueError(f"{case_id}: only a uniform current is written")
    buoy = {
        "name": case["sources"]["buoy_name"],
        "buoy_type": "Lumped buoy",
        "connection": "Fixed",
        "initial_position": [0.0, 0.0, -depth],
        "mass": materials["mass_kg"] / 1000.0,
        "volume": materials["displaced_volume_m3"],
        "properties": {
            "InitialAttitude": list(geometry["initial_attitude_deg"]),
            "MomentsOfInertia": [v / 1000.0 for v in materials["moments_of_inertia_kg_m2"]],
            "CentreOfMass": list(geometry["centre_of_mass_m"]),
            "LumpedBuoyAddedMassMethod": "Diagonal values",
            "Height": geometry["height_m"],
            "CentreOfVolume": list(geometry["centre_of_volume_m"]),
            "DragArea": list(hydro["drag_area_m2"]),
            "DragForceCoefficient": list(hydro["drag_coefficient"]),
            "AddedMassCoefficient": list(added),
        },
    }
    notes = [NOT_CARRIED, f"seabed stiffness from {case['sources']['source_dir']}"]
    if gamma_note:
        notes.append(gamma_note)
    environment: dict[str, Any] = {
        "water": {"depth": env["water_depth_m"], "density": env["water_density_kg_m3"] / 1000.0},
        "seabed": {"stiffness": _source_seabed(case)},
        "waves": waves,
        "current": {"speed": current["speed_m_s"], "direction": current["direction_deg"],
                    "profile": [[0.0, 1.0], [env["water_depth_m"], 1.0]]},
    }
    if raw:
        environment["raw_properties"] = raw
    return {
        "metadata": {"name": case_id,
                     "description": f"{geometry['structure']} lowering case: " + "; ".join(notes),
                     "structure": "subsea", "operation": "installation/lowering"},
        "environment": environment,
        "generic": {"buoys_6d": [buoy]},
    }


def write_spec(case: dict[str, Any], path: str | Path, **kwargs: Any) -> Path:
    """Write ``to_modular_spec(case)`` as YAML and return the path."""
    path = Path(path)
    path.write_text(yaml.safe_dump(to_modular_spec(case, **kwargs), sort_keys=False),
                    encoding="utf-8")
    return path
