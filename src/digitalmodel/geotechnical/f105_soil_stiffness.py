# ABOUTME: Pipe-soil dynamic and static stiffness from soil strength, DNV-RP-F105 (2006) Sec. 7.4.10 (#7315).
# ABOUTME: Reads data/pipe_soil_dynamic_stiffness (Tables 7-1, 7-2, 7-5, 7-6); per unit pipe length, kN/m/m.
"""Pipe-soil stiffness at free-span shoulders from soil strength (#7315).

DNV-RP-F105 (February 2006) Sec. 7.4.10 gives, for non-stratified homogeneous
soil and simple topography, the simplified dynamic stiffness per unit pipe
length (kN/m/m, D in metres):

    KV = CV / (1 - nu) * (2/3 * rs + 1/3) * sqrt(D)
    KL = CL * (1 + nu) * (2/3 * rs + 1/3) * sqrt(D)

where rs is the specific mass ratio of the pipe (pipe mass without added mass
over displaced water), valid for 1.2 < rs < 2.0. The extracted PDF text drops
the root sign; the units of CV and CL (kN/m^5/2) with D in m give kN/m/m only
with sqrt(D). CV, CL and the static vertical stiffness KV,S come from Table 7-5
(sand) and Table 7-6 (clay, OCR = 1). The class is picked from the friction
angle (Table 7-1) or the undrained shear strength (Table 7-2). Sec. 7.4.10
sets nu = 0.5 for undrained conditions; drained conditions take the Table 7-1
or 7-2 value (0.35 sand, 0.45 clay). Sec. 7.4.11 recommends that KL on sand
take loose-sand properties, for soil mobility, erosion and self-burial; by
default KL on sand therefore uses the loose-sand CL whatever the class, and
``sand_lateral_as_loose=False`` gives the selected class's CL instead.

Not established here: the 7.4.6-7.4.8 shear-modulus route, layered soils, and a
per-unit-area seabed stiffness for a solver (for example OrcaFlex normal
stiffness); F105 does not give the contact width conversion for that.
"""

from __future__ import annotations

import math
from numbers import Real
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.data_systems.engineering_databases import load_pipe_soil_dynamic_stiffness

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[3] / "data" / "pipe_soil_dynamic_stiffness"
NOT_ESTABLISHED = "not established"
SOURCE = "DNV-RP-F105 (2006) Sec. 7.4.10, Tables 7-1, 7-2, 7-5, 7-6"
_STRENGTH = {
    "sand": ("friction_angle_min_deg", "friction_angle_max_deg", "deg"),
    "clay": ("undrained_shear_strength_min_kpa", "undrained_shear_strength_max_kpa", "kPa"),
}


def _positive(name: str, value: float) -> float:
    # NumPy durations are Real and can convert to a count of nanoseconds.
    if isinstance(value, Real) and not isinstance(value, (bool, np.timedelta64)):
        try:
            number = float(value)
        except OverflowError:
            raise ValueError(f"{name} exceeds the floating-point range") from None
        if math.isfinite(number) and number > 0:
            return number
    raise ValueError(f"{name} must be a finite positive number")


def soil_class_from_strength(
    soil: str, strength: float, directory: str | Path = DEFAULT_CATALOGUE
) -> str:
    """Return the Table 7-1 (friction angle, deg) or 7-2 (su, kPa) class.

    Strength must be finite and positive. A class is not established outside
    the tabulated ranges or at an edge shared by two classes.
    """
    if not isinstance(soil, str) or soil not in _STRENGTH:
        raise ValueError(f"soil {soil!r}: {NOT_ESTABLISHED}; F105 Tables 7-1 and 7-2 cover sand and clay")
    strength = _positive("strength", strength)
    low_key, high_key, unit = _STRENGTH[soil]
    matches = []
    for row in load_pipe_soil_dynamic_stiffness(directory):
        if row["soil"] != soil:
            continue
        low, high = row[low_key], row[high_key]
        if (low is None or strength >= low) and (high is None or strength <= high):
            matches.append(row["soil_class"])
    if len(matches) != 1:
        raise ValueError(
            f"{soil} class at strength {strength} {unit}: {NOT_ESTABLISHED} "
            f"({'a shared class edge' if matches else 'outside the table ranges'}, {SOURCE})"
        )
    return matches[0]


def f105_soil_stiffness(
    soil: str,
    soil_class: str,
    outer_diameter_m: float,
    specific_mass_ratio: float,
    *,
    drainage: str,
    sand_lateral_as_loose: bool = True,
    directory: str | Path = DEFAULT_CATALOGUE,
) -> dict[str, Any]:
    """Return KV, KL (kN/m/m) and the KV,S range for one soil class.

    Args:
        soil: ``"sand"`` or ``"clay"``.
        soil_class: A class of Table 7-5 or 7-6 (for example ``"medium"``, ``"firm"``).
        outer_diameter_m: Pipe outer diameter D including coating, m.
        specific_mass_ratio: rs, pipe mass (no added mass) over displaced water mass.
        drainage: ``"undrained"`` (nu = 0.5) or ``"drained"`` (table nu).
        sand_lateral_as_loose: For sand, compute KL from the loose-sand CL
            (Sec. 7.4.11, the default); False uses the selected class.

    Raises:
        ValueError: Non-finite inputs, rs outside 1.2 < rs < 2.0, non-positive D,
            an invalid option or a class the catalogue does not hold.
    """
    outer_diameter_m = _positive("outer_diameter_m", outer_diameter_m)
    specific_mass_ratio = _positive("specific_mass_ratio", specific_mass_ratio)
    if not 1.2 < specific_mass_ratio < 2.0:
        raise ValueError("specific_mass_ratio must satisfy 1.2 < rs < 2.0 (Sec. 7.4.10)")
    if not isinstance(sand_lateral_as_loose, bool):
        raise ValueError("sand_lateral_as_loose must be a boolean")
    if not isinstance(soil, str) or soil not in _STRENGTH:
        raise ValueError(f"soil: {NOT_ESTABLISHED}, expected sand or clay")
    if not isinstance(soil_class, str):
        raise ValueError("soil_class must be a string")
    if not isinstance(drainage, str) or drainage not in ("drained", "undrained"):
        raise ValueError("drainage must be 'drained' or 'undrained'")
    rows = {(r["soil"], r["soil_class"]): r for r in load_pipe_soil_dynamic_stiffness(directory)}
    row = rows.get((soil, soil_class))
    if row is None:
        raise ValueError(f"{soil} soil_class {soil_class!r}: {NOT_ESTABLISHED} in data/pipe_soil_dynamic_stiffness")
    lateral = rows[("sand", "loose")] if soil == "sand" and sand_lateral_as_loose else row
    nu = 0.5 if drainage == "undrained" else row["poisson_ratio"]
    mass_term = 2.0 / 3.0 * specific_mass_ratio + 1.0 / 3.0
    root_d = math.sqrt(outer_diameter_m)
    kv = row["cv_kn_m2_5"] / (1.0 - nu) * mass_term * root_d
    kl = lateral["cl_kn_m2_5"] * (1.0 + nu) * mass_term * root_d
    return {
        "kv_kn_m_m": _positive("vertical stiffness", kv),
        "kl_kn_m_m": _positive("lateral stiffness", kl),
        "lateral_soil_class": lateral["soil_class"],
        "static_vertical_stiffness_kn_m_m": (
            float(row["static_vertical_stiffness_min_kn_m_m"]),
            float(row["static_vertical_stiffness_max_kn_m_m"]),
        ),
        "poisson_ratio": nu,
        "soil": soil,
        "soil_class": soil_class,
        "source": SOURCE,
    }
