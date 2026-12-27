"""Modular-generator writer for neutral lift-structure cases (#7305).

``to_modular_spec`` turns one case from
:func:`digitalmodel.marine_ops.installation.lift_structure_cases.expand_cases`
into a ``ProjectInputSpec`` dictionary (OrcaFlex units: te, m, kN) that the
modular generator builds into an OrcaFlex model without a licence.

The structure is written as one lumped 6D buoy hung from a holding
constraint. The constraint's in-frame is ``Fixed`` at z = -depth (global z
up, origin at the mean water level) and all six of its degrees of freedom
are fixed; the buoy is connected to it at its origin. Connection load
results "are only available for buoys that are connected to other objects"
and give "the total force and moment applied to the buoy by the object to
which it is connected", including the buoy weight and inertia loads
(OrcaFlex help, 6D buoys: Results,
https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoys,Results.htm).
The buoy is held still, so that force balances every other load on it:
weight, buoyancy, wave and current drag and inertia. A buoy with
``Connection: Fixed`` has no parent and reports none. Orcina's own examples hang a lumped buoy from a constraint
fixed to global (C09 Fenders) and fix all six constraint degrees of freedom
(A02 Lazy S simple). The catalogue holds no rigging or crane-tip motion, so
the model gives the captive load on the structure at that depth, not a
lowering simulation.

Accepted inputs (each value is checked with ``digitalmodel.common.validate``;
booleans, NumPy booleans, masked entries, NaN, infinities, None, time
values, complex values and text are refused):
- lowering depth: finite and >= 0, and no deeper than the depth at which the
  lumped buoy reaches the seabed. OrcaFlex spreads the lumped-buoy height
  equally about the centre of volume, whatever the buoy's rotation
  (https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoys,Lumpedbuoyproperties.htm),
  so the buoy bottom is at
  z_CoV - height / 2 and must not be below -water depth. Cone: CoV 2.567 m
  above the origin, height 10 m, so depth <= 100 + 2.567 - 5 = 97.567 m;
  pile: CoV at the origin, height 3 m, so depth <= 100 - 1.5 = 98.5 m;
- mass, displaced volume, height, water depth, water density and wave
  periods: finite and > 0; wave height and current speed: finite and >= 0
  (JONSWAP Hs > 0); directions: finite;
- moments of inertia, drag areas, drag and added-mass coefficients: three
  finite values >= 0; attitude, centre of mass and centre of volume: three
  finite values;
- JONSWAP gamma: finite, 1 <= gamma <= 7 (the schema's own upper limit),
  for the row's own gamma and for a caller's; a caller's gamma is given with
  a non-empty source, and only for a parametric JONSWAP sea state;
- a JONSWAP sea state gives exactly one of ``tz_s`` and ``tp_s``.

Values written:
- buoy mass, inertia, volume, height, centres, drag areas and coefficients
  and added-mass coefficients: from the case (the catalogue row), kg to te;
- water depth, density, current and sea state: from the case;
- seabed normal and shear stiffness: from the source example's own
  ``includes/03_environment.yml`` (the case carries no soil, and the depth
  limit above keeps the buoy clear of the seabed);
- JONSWAP gamma: the row's own for the ``source`` sea state; for a
  parametric sea state the caller gives it with a source, because the
  neutral case carries none and the generator default 3.3 is not a cited
  value for these examples;
- the row's own gaps, in the spec description.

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

from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common import validate
from digitalmodel.marine_ops.installation.lift_structure_cases import ROOT, _turned_offset

NOT_CARRIED = ("structure held fixed at the lowering depth by an all-fixed constraint; the "
               "buoy's connection force and moment give the captive wave, current and weight "
               "loads (no lowering dynamics); rigging, winch and crane-tip motion not carried; "
               "slam not written (entry and exit slam coefficients not established)")
GAMMA_MAX = 7.0  # schema/environment.py WaveSpec.gamma le=7


def _text(name: str, value: Any) -> str:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{name} must be non-empty text, got {value!r}")
    return value


def _three(name: str, values: Any, *, non_negative: bool = False) -> list[float]:
    check = validate.non_negative_values if non_negative else validate.finite_values
    array = check(name, values)
    if array.shape != (3,):
        raise ValueError(f"{name} must hold three values, got shape {array.shape}")
    return array.tolist()


def _source_seabed(case: dict[str, Any]) -> dict[str, float]:
    path = ROOT / case["sources"]["source_dir"] / "includes" / "03_environment.yml"
    env = yaml.safe_load(path.read_text(encoding="utf-8"))["Environment"]
    return {"normal": validate.non_negative("SeabedNormalStiffness", env["SeabedNormalStiffness"]),
            "shear": validate.non_negative("SeabedShearStiffness", env["SeabedShearStiffness"])}


def _gamma(name: str, value: Any) -> float:
    return validate.in_range(name, value, 1.0, GAMMA_MAX)


def _waves(sea: dict[str, Any], gamma: Any, gamma_source: Any,
           case_id: str) -> tuple[dict[str, Any], dict[str, Any], str | None]:
    """Return (spec waves, environment raw_properties, gamma note)."""
    kind = sea["type"]
    caller_gamma = gamma is not None or gamma_source is not None
    if kind == "dean_stream":
        if caller_gamma:
            raise ValueError(f"{case_id}: a Dean stream sea state takes no JONSWAP gamma")
        return ({"type": "dean_stream",
                 "height": validate.non_negative("wave height_m", sea["height_m"]),
                 "period": validate.positive("wave period_s", sea["period_s"]),
                 "direction": validate.finite("wave direction_deg", sea["direction_deg"])},
                {}, None)
    if kind != "jonswap":
        raise ValueError(f"{case_id}: sea state type {kind!r} cannot be written from the case "
                         "(user-specified components are not held in it)")
    if "gamma" in sea:
        if caller_gamma:
            raise ValueError(f"{case_id}: the source sea state carries its own gamma")
        gamma, note = _gamma("sea state gamma", sea["gamma"]), "row source environment"
    else:
        if gamma is None or gamma_source is None:
            raise ValueError(f"{case_id}: JONSWAP gamma is not established in the case; "
                             "pass jonswap_gamma and gamma_source")
        gamma, note = _gamma("jonswap_gamma", gamma), _text("gamma_source", gamma_source)
    if ("tz_s" in sea) == ("tp_s" in sea):
        raise ValueError(f"{case_id}: a JONSWAP sea state gives exactly one of tz_s and tp_s")
    period_key, raw_key = ("tz", "WaveTz") if "tz_s" in sea else ("tp", "WaveTp")
    period = validate.positive(f"wave {period_key}_s", sea[f"{period_key}_s"])
    waves = {"type": "jonswap", "height": validate.positive("wave hs_m", sea["hs_m"]),
             period_key: period,
             "direction": validate.finite("wave direction_deg", sea["direction_deg"])}
    # Gamma goes through the raw wave-train layer so that gamma = 1.0 is
    # kept; the spec-level gamma field takes gamma > 1 only.
    raw = {"WaveTrains": [{"Name": "Wave 1", "WaveJONSWAPParameters": "Partially specified",
                           raw_key: period, "WaveGamma": gamma}]}
    return waves, raw, f"JONSWAP gamma {gamma:g}: {note}"


def to_modular_spec(case: dict[str, Any], *, jonswap_gamma: float | None = None,
                    gamma_source: str | None = None) -> dict[str, Any]:
    """Write a neutral lowering case as a ``ProjectInputSpec`` dictionary.

    Args:
        case: one case from ``expand_cases``; the accepted values are listed
            in the module docstring.
        jonswap_gamma: gamma for a parametric JONSWAP sea state (1 to 7).
        gamma_source: where that gamma comes from; required with it.

    Raises:
        ValueError: a spar-buoy row (added mass not established), a sea
            state the case cannot carry, a missing or invalid gamma, a value
            outside its domain, or a depth at which the buoy reaches the
            seabed.
        TypeError: a scalar that is not a real number (boolean, None, text,
            time or complex value).
        KeyError: a missing field.
    """
    case_id = _text("case_id", case["case_id"])
    hydro, materials, geometry = case["hydrodynamics"], case["materials"], case["geometry"]
    added = hydro["added_mass_coefficient"]
    if not isinstance(added, (list, tuple)):
        raise ValueError(f"{case_id}: lumped added mass is not established for this row "
                         f"({added})")
    env = case["environment"]
    water_depth = validate.positive("water_depth_m", env["water_depth_m"])
    density = validate.positive("water_density_kg_m3", env["water_density_kg_m3"])
    depth = validate.non_negative("lowering depth_m", case["load_case"]["depth_m"])
    height = validate.positive("height_m", geometry["height_m"])
    attitude = _three("initial_attitude_deg", geometry["initial_attitude_deg"])
    centre_of_volume = _three("centre_of_volume_m", geometry["centre_of_volume_m"])
    # Lumped-buoy height is equally spaced about the centre of volume and
    # independent of rotation, so the bottom is z_CoV - height / 2.
    bottom = _turned_offset([0.0, 0.0, -depth], attitude, centre_of_volume)[2] - height / 2.0
    if bottom < -water_depth:
        raise ValueError(f"{case_id}: at depth {depth:g} m the buoy bottom is at z = {bottom:g} m, "
                         f"below the seabed at z = {-water_depth:g} m")
    waves, raw, gamma_note = _waves(env["sea_state"], jonswap_gamma, gamma_source, case_id)
    current = env["current"]
    if current.get("profile") != "uniform":
        raise ValueError(f"{case_id}: only a uniform current is written")
    buoy_name = _text("buoy_name", case["sources"]["buoy_name"])
    holder = f"{buoy_name} holder"
    constraint = {
        "name": holder,
        "in_frame_connection": "Fixed",
        "constraint_type": "Calculated DOFs",
        "in_frame_initial_position": [0.0, 0.0, -depth],
        "in_frame_initial_attitude": [0.0, 0.0, 0.0],
        "free_dofs": [],
    }
    buoy = {
        "name": buoy_name,
        "buoy_type": "Lumped buoy",
        "connection": holder,
        "initial_position": [0.0, 0.0, 0.0],
        "mass": validate.positive("mass_kg", materials["mass_kg"]) / 1000.0,
        "volume": validate.positive("displaced_volume_m3", materials["displaced_volume_m3"]),
        "properties": {
            "InitialAttitude": attitude,
            "MomentsOfInertia": [v / 1000.0 for v in _three(
                "moments_of_inertia_kg_m2", materials["moments_of_inertia_kg_m2"],
                non_negative=True)],
            "CentreOfMass": _three("centre_of_mass_m", geometry["centre_of_mass_m"]),
            "LumpedBuoyAddedMassMethod": "Diagonal values",
            "Height": height,
            "CentreOfVolume": centre_of_volume,
            "DragArea": _three("drag_area_m2", hydro["drag_area_m2"], non_negative=True),
            "DragForceCoefficient": _three("drag_coefficient", hydro["drag_coefficient"],
                                           non_negative=True),
            "AddedMassCoefficient": _three("added_mass_coefficient", added, non_negative=True),
        },
    }
    source_dir = _text("source_dir", case["sources"]["source_dir"])
    notes = [NOT_CARRIED, f"seabed stiffness from {source_dir}"]
    if gamma_note:
        notes.append(gamma_note)
    gaps = case["sources"].get("gaps", [])
    if not isinstance(gaps, (list, tuple)):
        raise ValueError(f"{case_id}: sources.gaps must be a list of text")
    notes.extend(f"row gap: {_text('gap', gap)}" for gap in gaps)
    environment: dict[str, Any] = {
        "water": {"depth": water_depth, "density": density / 1000.0},
        "seabed": {"stiffness": _source_seabed(case)},
        "waves": waves,
        "current": {"speed": validate.non_negative("current speed_m_s", current["speed_m_s"]),
                    "direction": validate.finite("current direction_deg",
                                                 current["direction_deg"]),
                    "profile": [[0.0, 1.0], [water_depth, 1.0]]},
    }
    if raw:
        environment["raw_properties"] = raw
    return {
        "metadata": {"name": case_id,
                     "description": (f"{_text('structure', geometry['structure'])} lowering "
                                     "case: " + "; ".join(notes)),
                     "structure": "subsea", "operation": "installation/lowering"},
        "environment": environment,
        "generic": {"buoys_6d": [buoy], "constraints": [constraint]},
    }


def write_spec(case: dict[str, Any], path: str | Path, **kwargs: Any) -> Path:
    """Write ``to_modular_spec(case)`` as YAML and return the path."""
    path = Path(path)
    path.write_text(yaml.safe_dump(to_modular_spec(case, **kwargs), sort_keys=False),
                    encoding="utf-8")
    return path
