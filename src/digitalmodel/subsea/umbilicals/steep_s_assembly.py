# ABOUTME: Modular-generator writer for the A02 steep-S umbilical assembly from data/umbilicals (#7296).
# ABOUTME: FPSO, Arch 6D buoy, upper and lower umbilical, two chain tethers and four bridles, m/te/kN.
"""A02 steep-S umbilical assembly as one modular-generator riser (#7296).

``to_modular_spec`` reads the rows ``a02-umb-upper`` and ``a02-umb-lower`` of
``data/umbilicals`` (public Orcina example "A02 Steep S", see the catalogue's
``sources.yml``) and writes one ``ProjectInputSpec`` dictionary in the
OrcaFlex SI unit system (m, te, kN):

- the host vessel ``FPSO`` at the row's initial position and heading;
- the free 6D lumped buoy ``Arch``: initial position and attitude, mass,
  moments of inertia, centres of mass and volume, displaced volume, height,
  drag areas and force coefficients, drag area moments and moment
  coefficients, added mass coefficients, hydrodynamic inertia and added
  inertia coefficients, unit damping force and moment, slam area and slam
  force data, the seabed friction coefficient, the damping frame
  (``DampingRelativeTo``), the hydrodynamic mass, fluid acceleration force
  coefficients and total contact area (blank, ``~``, in the example) and the
  global and local applied loads (zero in the example) (kg to te, kg m^2 to
  te m^2, N to kN);
- ``Umb upper`` (FPSO to Arch) and ``Umb lower`` (Arch to an anchor) with the
  cited sections and end connections. The catalogue's ``infinite`` end
  bending stiffness is written as ``math.inf``, which the riser lines builder
  emits as OrcaFlex ``Infinity`` (a fixed end);
- the two seabed tethers, free at End A and anchored at End B, and the four
  bridles from the buoy to the tethers' End A (``type: line``, position
  0, 0, 0 relative to the tether's End A).

The chain's drag diameters differ from its OD (normal 0.05 m, axial
0.0159 m, OD 0.0945 m). The typed line type takes drag on the OD, so the
writer keeps the drag per metre: ``Cd_OD = Cd D_drag / OD``.

Caller inputs, none defaulted (``BRIDGE_KEYS``): the umbilical normal drag
coefficient (the catalogue holds none; the example uses a variable-data
table), Poisson ratio, target segment lengths, seabed stiffness and seabed
friction. Contents density is 0: both line types have ID 0, so contents add
no mass. ``MODULAR_BRIDGE_GAPS`` names what the written model does not carry.
No static analysis is run here: the cloud has no OrcaFlex licence.
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Any

from digitalmodel.subsea.umbilicals.umbilical_catalogue import (
    DEFAULT_CATALOGUE,
    load_umbilicals,
)

UPPER = "a02-umb-upper"
LOWER = "a02-umb-lower"
UMBILICAL_LINE_TYPE = "Umb"
CHAIN_LINE_TYPE = "chain_2in"
LINE_NAMES = {UPPER: "Umb upper", LOWER: "Umb lower"}

BRIDGE_KEYS = (
    "umbilical_drag_coefficient",
    "poisson_ratio",
    "umbilical_segment_length_m",
    "chain_segment_length_m",
    "seabed_normal_stiffness_kn_m_m2",
    "seabed_shear_stiffness_kn_m_m2",
    "seabed_lateral_friction",
    "seabed_axial_friction",
)
_POSITIVE = ("umbilical_segment_length_m", "chain_segment_length_m")

MODULAR_BRIDGE_GAPS = (
    "not established: static or dynamic results; no OrcaFlex statics run (no licence)",
    "not carried: the FPSO vessel type (RAOs, displacement); the generator's default "
    "vessel type is written",
    "not carried: the example's spline statics starting shape and as-laid seabed "
    "friction policy of the umbilical lines; statics step 1 is Catenary",
    "not carried: tether and bridle end orientation angles (pinned ends, zero end "
    "stiffness; the catalogue does not hold the angles)",
    "not established: tether and bridle breaking load, anchor type and holding capacity, "
    "umbilical MBR and allowable tension",
)


def _check_bridge(bridge: Any) -> dict[str, Any]:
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
            raise ValueError(f"{key} must be a finite non-negative number, got {value!r}")
    for key in _POSITIVE:
        if bridge[key] <= 0:
            raise ValueError(f"{key} must be positive")
    if bridge["poisson_ratio"] > 0.5:
        raise ValueError("poisson_ratio must be at most 0.5")
    return bridge


def _stiffness(value: float | str) -> float:
    """End bending stiffness N m/rad to kN m/rad; ``infinite`` to ``math.inf``."""
    if value == "infinite":
        return math.inf
    return float(value) / 1000.0


def _end(end: dict[str, Any]) -> dict[str, Any]:
    frame = end["position_frame"]
    kind = {"vessel": "vessel", "buoy": "buoy", "seabed": "anchor"}[frame]
    out = {"type": kind, "position": list(end["position_m"]),
           "azimuth": end["azimuth_deg"], "declination": end["declination_deg"],
           "gamma": end["gamma_deg"],
           "bending_stiffness": _stiffness(end["bending_stiffness_n_m_per_rad"])}
    if kind != "anchor":
        out["name"] = end["object"]
    return out


def _segment_length(target: float, length: float) -> float:
    segment = min(target, length)
    if segment > 50:
        raise ValueError("effective segment length exceeds the RiserSection limit of 50 m")
    return segment


def _umbilical_line(config: dict[str, Any], segment: float) -> dict[str, Any]:
    ends = {e["end"]: e for e in config["end_connections"]}
    return {
        "name": LINE_NAMES[config["id"]],
        "configuration": "steep_wave",
        "end_a": _end(ends["End A"]),
        "end_b": _end(ends["End B"]),
        "sections": [{"line_type": UMBILICAL_LINE_TYPE, "length": s["length_m"],
                      "segment_length": _segment_length(segment, s["length_m"])}
                     for s in config["sections"]],
        "contents": {"density": 0.0},
    }


def _chain_line(name: str, length: float, segment: float,
                end_a: dict[str, Any], end_b: dict[str, Any]) -> dict[str, Any]:
    return {"name": name, "end_a": end_a, "end_b": end_b,
            "sections": [{"line_type": CHAIN_LINE_TYPE, "length": length,
                          "segment_length": _segment_length(segment, length)}],
            "contents": {"density": 0.0}}


def to_modular_spec(bridge: dict[str, Any],
                    directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Write the A02 steep-S umbilical assembly as a modular-generator spec dict.

    Args:
        bridge: Every key of ``BRIDGE_KEYS``: umbilical normal drag
            coefficient (-), Poisson ratio (-), target segment lengths (m) of
            the umbilical and chain sections, seabed normal and shear
            stiffness (kN/m/m^2), seabed lateral and axial friction (-).
        directory: The ``data/umbilicals`` catalogue directory.
    """
    bridge = _check_bridge(bridge)
    catalogue = load_umbilicals(directory)
    configs = catalogue["configurations"]
    upper, lower = configs[UPPER], configs[LOWER]
    line_types = catalogue["line_types"]
    umb_ids = {s["line_type_id"] for c in (upper, lower) for s in c["sections"]}
    if len(umb_ids) != 1:
        raise ValueError(f"the A02 lines use more than one line type: {sorted(umb_ids)}")
    umb = line_types[umb_ids.pop()]
    arch = upper["arch_buoy"]
    for key in ("water_depth_m", "seawater_density_kg_m3"):
        if upper[key] != lower[key]:
            raise ValueError(f"the upper and lower A02 rows hold different {key}")
    per_end = {"line_end", "position_on_buoy_m"}
    other = lower["arch_buoy"]
    if ({k: v for k, v in arch.items() if k not in per_end}
            != {k: v for k, v in other.items() if k not in per_end}):
        raise ValueError("the upper and lower A02 rows hold different arch buoys")
    for group, expected in (("tethers", {"Tether E", "Tether W"}),
                            ("bridles", {"Bridle NE", "Bridle SE", "Bridle NW", "Bridle SW"})):
        names = [row["line"] for row in arch[group]]
        if len(names) != len(expected) or set(names) != expected:
            raise ValueError(f"A02 requires distinct {group} {sorted(expected)}")
    hydro = arch["hydrodynamics"]
    chain = arch["tether_line_type"]
    od_chain = chain["outer_diameter_m"]
    host = upper["host"]
    friction = {"seabed_lateral_friction": bridge["seabed_lateral_friction"],
                "seabed_axial_friction": bridge["seabed_axial_friction"]}

    chain_segment = float(bridge["chain_segment_length_m"])
    tethers = [
        _chain_line(t["line"], t["length_m"], chain_segment,
                    {"type": "free", "position": list(t["end_a_position_m"])},
                    {"type": "anchor", "position": list(t["anchor_position_m"])})
        for t in arch["tethers"]]
    bridles = [
        _chain_line(b["line"], b["length_m"], chain_segment,
                    {"type": "buoy", "name": arch["buoy"],
                     "position": list(b["position_on_buoy_m"])},
                    {"type": "line", "name": b["tether"], "position": [0.0, 0.0, 0.0],
                     "z_relative_to": "End A"})
        for b in arch["bridles"]]
    umb_segment = float(bridge["umbilical_segment_length_m"])

    return {
        "metadata": {"name": "a02_steep_s_umbilical",
                     "description": "A02 steep-S umbilical: FPSO, Arch buoy, tethers, bridles",
                     "structure": "riser", "operation": "in-place",
                     "project": "Umbilical inputs (#7296)", "version": "1.0"},
        "environment": {
            "water": {"depth": upper["water_depth_m"],
                      "density": upper["seawater_density_kg_m3"] / 1000.0},
            "seabed": {"type": "flat",
                       "stiffness": {"normal": bridge["seabed_normal_stiffness_kn_m_m2"],
                                     "shear": bridge["seabed_shear_stiffness_kn_m_m2"]}},
            "current": {"speed": 0, "direction": 0},
            "wind": {"speed": 0, "direction": 0},
        },
        "riser": {
            "vessel": {"name": host["vessel"], "position": list(host["initial_position_m"]),
                       "orientation": list(host["orientation_deg"])},
            "buoys": [{
                "name": arch["buoy"], "connection": "Free",
                "position": list(arch["initial_position_m"]),
                "attitude": list(arch["initial_attitude_deg"]),
                "mass": arch["mass_kg"] / 1000.0,
                "moments_of_inertia": [v / 1000.0 for v in hydro["moments_of_inertia_kg_m2"]],
                "centre_of_mass": list(hydro["centre_of_mass_m"]),
                "volume": arch["volume_m3"], "height": hydro["height_m"],
                "centre_of_volume": list(hydro["centre_of_volume_m"]),
                "drag_area": list(hydro["drag_area_m2"]),
                "drag_coefficient": list(hydro["drag_force_coefficient"]),
                "added_mass_coefficient": list(hydro["added_mass_coefficient"]),
                "drag_area_moment": list(hydro["drag_area_moment_m5"]),
                "drag_moment_coefficient": list(hydro["drag_moment_coefficient"]),
                "hydrodynamic_inertia": [v / 1000.0
                                         for v in hydro["hydrodynamic_inertia_kg_m2"]],
                "added_inertia_coefficient": list(hydro["added_inertia_coefficient"]),
                "unit_damping_force": [v / 1000.0 for v in hydro["unit_damping_force_n_s_m"]],
                "unit_damping_moment": [v / 1000.0
                                        for v in hydro["unit_damping_moment_n_m_s_rad"]],
                "slam_area": hydro["slam_area_m2"],
                "slam_force_data_entry": hydro["slam_force_data_entry"],
                "slam_force_data_exit": hydro["slam_force_data_exit"],
                "seabed_friction_coefficient": hydro["seabed_friction_coefficient"],
                "damping_relative_to": hydro["damping_relative_to"],
                "hydrodynamic_mass": [None if v is None else v / 1000.0
                                      for v in hydro["hydrodynamic_mass_kg"]],
                "fluid_acceleration_force_coefficient":
                    list(hydro["fluid_acceleration_force_coefficient"]),
                "global_applied_loads": _applied_loads(hydro["global_applied_loads"]),
                "local_applied_loads": _applied_loads(hydro["local_applied_loads"]),
                "total_contact_area": hydro["total_contact_area_m2"],
            }],
            "line_types": [
                {"name": UMBILICAL_LINE_TYPE,
                 "description": f"{umb['id']} ({umb['source_line_type']}); {umb['citation_id']}",
                 "outer_diameter": umb["outer_diameter_m"], "inner_diameter": 0,
                 "mass_per_length": umb["mass_per_length_kg_m"] / 1000.0,
                 "bending_stiffness": umb["bending_stiffness_n_m2"] / 1000.0,
                 "axial_stiffness": umb["axial_stiffness_n"] / 1000.0,
                 "torsional_stiffness": 0,
                 "poisson_ratio": bridge["poisson_ratio"],
                 "drag_coefficient": bridge["umbilical_drag_coefficient"],
                 "added_mass_coefficient": umb["normal_added_mass_coefficient"],
                 "axial_drag_coefficient": umb["axial_drag_coefficient"], **friction},
                {"name": CHAIN_LINE_TYPE,
                 "description": f"{chain['source_line_type']} tether and bridle chain",
                 "outer_diameter": od_chain, "inner_diameter": 0,
                 "mass_per_length": chain["mass_per_length_kg_m"] / 1000.0,
                 "bending_stiffness": 0,
                 "axial_stiffness": chain["axial_stiffness_n"] / 1000.0,
                 "torsional_stiffness": 0,
                 "poisson_ratio": bridge["poisson_ratio"],
                 "drag_coefficient": chain["normal_drag_coefficient"]
                 * chain["normal_drag_diameter_m"] / od_chain,
                 "added_mass_coefficient": chain["normal_added_mass_coefficient"],
                 "axial_added_mass_coefficient": chain["axial_added_mass_coefficient"],
                 # A02 Steep S, 05_line_types.yml, 2-inch chain.
                 "compression_is_limited": True, "contact_diameter": 0.18,
                 "axial_drag_coefficient": chain["axial_drag_coefficient"]
                 * chain["axial_drag_diameter_m"] / od_chain, **friction},
            ],
            "lines": [_umbilical_line(upper, umb_segment), _umbilical_line(lower, umb_segment),
                      *tethers, *bridles],
        },
    }


def _applied_loads(rows: list[dict[str, Any]]) -> list[dict[str, list[float]]]:
    """Catalogue applied-load rows (m, N, N m) in OrcaFlex SI (m, kN, kN.m)."""
    return [{"origin": list(r["origin_m"]),
             "force": [v / 1000.0 for v in r["force_n"]],
             "moment": [v / 1000.0 for v in r["moment_n_m"]]} for r in rows]
