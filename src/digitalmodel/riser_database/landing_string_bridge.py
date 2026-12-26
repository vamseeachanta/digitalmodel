"""Modular-generator bridge for a landing-string case spec (#7294).

``to_modular_spec`` writes one case of
:func:`digitalmodel.riser_database.landing_strings.base_case_spec` (or of
``expand_matrix``) as a modular-generator ``ProjectInputSpec`` dictionary in
OrcaFlex units (m, te, kN):

* one line hanging from the host at the caller's hook elevation (End A,
  vessel connection, vertical) to a free lower end (End B), of the case's
  string length; the lower end must lie above the seabed;
* a line type whose mass per metre is
  ``rho_s A_s + (rho_w - rho_o) A_o``, with ``A_s`` the steel area, ``A_o``
  the area over the OD, ``rho_o`` the annulus fluid and ``rho_w`` seawater.
  OrcaFlex adds the contents over the bore and seawater buoyancy over the OD
  of a line, so the line carries the ledger's effective weight per metre
  ``g (rho_s A_s + rho_i A_i - rho_o A_o)`` of
  :mod:`digitalmodel.drilling_riser.landing_string` although the annulus
  fluid itself is not modelled. ``EA = E A_s``, ``EI = E pi (OD^4 - ID^4) / 64``;
* the effective payload as one clump at End B of the caller's displaced volume
  ``V`` and mass ``payload / g + rho_w V``, so that its weight less seawater
  buoyancy is the effective payload of the case.

The static top effective tension that follows is ``w_e L + payload``, the
ledger's hook load less the overpull. No static analysis is run here.
Hook elevation, clump volume and height, segment length and seabed stiffness
are caller inputs (``BRIDGE_KEYS``); none is defaulted. ``MODULAR_BRIDGE_GAPS``
lists what is not carried.
"""

from __future__ import annotations

import math
from typing import Any

from digitalmodel.parametrics.case_spec import validate_case_spec

BRIDGE_KEYS = ("segment_length_m", "hook_elevation_m", "payload_volume_m3",
               "payload_height_m", "seabed_normal_stiffness_kn_m_m2",
               "seabed_shear_stiffness_kn_m_m2")

MODULAR_BRIDGE_GAPS = (
    "static equilibrium is not run (no OrcaFlex licence); the top effective tension is the "
    "closed form w_e L + payload, not a solver result",
    "the overpull is not written: it is a hook-side load, so the hook load of the ledger is "
    "the top tension plus the overpull",
    "the surface pressure is not written: the contents pressure of the line is left at zero "
    "and its pressure-area terms on wall tension and stress are not carried",
    "the marine riser around the string is not written: the annulus fluid enters only through "
    "the line mass per metre, and contact with the riser bore is not modelled",
    "the tool joints, the EDP/LRP and the surface tree are not written (not established in "
    "the catalogue row)",
    "the case wave and current are not written; only still water is written",
    "the clump drag and added-mass coefficients and the line drag are the modular-generator "
    "schema defaults, not cited values; they do not enter the static hang-off tension",
)


def _number(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    return float(value)


def to_modular_spec(case: dict[str, Any], *, bridge: dict[str, Any]) -> dict[str, Any]:
    """Write one landing-string case spec as a modular-generator ``ProjectInputSpec`` dict.

    Args:
        case: A case from ``landing_strings.base_case_spec`` or ``expand_matrix``.
        bridge: Every key of ``BRIDGE_KEYS``: segment length (m), hook (End A)
            elevation above mean water level (m), displaced volume (m3) and
            height (m) of the payload clump, seabed normal and shear stiffness
            (kN/m/m2). No value is defaulted.

    Raises:
        ValueError: A bridge key is missing, unknown or not a finite number, a
            length, volume or height is not positive, the string would reach
            the seabed, or the line or clump mass would be negative.
    """
    validate_case_spec(case)
    missing = [k for k in BRIDGE_KEYS if k not in bridge]
    unknown = sorted(set(bridge) - set(BRIDGE_KEYS))
    if missing or unknown:
        raise ValueError(f"bridge keys missing {missing}, unknown {unknown}")
    b = {k: _number(k, bridge[k]) for k in BRIDGE_KEYS}
    for key in ("segment_length_m", "payload_volume_m3", "payload_height_m"):
        if b[key] <= 0:
            raise ValueError(f"{key} must be positive")
    s, env, load = case["structure"], case["environment"], case["load_case"]
    pipe = case["line_types"][0]
    length = _number("string_length_m", s["string_length_m"])
    depth = _number("water_depth_m", env["water_depth_m"])
    g = _number("gravity_m_per_s2", env["gravity_m_per_s2"])
    hook_z = b["hook_elevation_m"]
    bottom_z = hook_z - length
    if bottom_z <= -depth:
        raise ValueError(f"string lower end {bottom_z:.3f} m is at or below the seabed "
                         f"(-{depth} m): string length {length} m from hook elevation {hook_z} m")
    od, bore = pipe["outer_diameter_m"], pipe["inner_diameter_m"]
    rho_s, e = pipe["steel_density_kg_per_m3"], pipe["youngs_modulus_pa"]
    rho_i = s["inside_fluid_density_kg_per_m3"]
    rho_o = s["outside_fluid_density_kg_per_m3"]
    rho_w = env["seawater_density_kg_per_m3"]
    a_o = math.pi / 4.0 * od**2
    a_s = a_o - math.pi / 4.0 * bore**2
    mass_kg_m = rho_s * a_s + (rho_w - rho_o) * a_o
    if mass_kg_m <= 0:
        raise ValueError(f"line mass per metre {mass_kg_m:.3f} kg/m is not positive: annulus "
                         f"fluid {rho_o} kg/m3 is too dense for the seawater-buoyancy mapping")
    clump_kg = load["payload_n"] / g + rho_w * b["payload_volume_m3"]
    ei = e * math.pi / 64.0 * (od**4 - bore**4)
    seg = min(b["segment_length_m"], length)
    name = s["line_name"]
    return {
        "metadata": {"name": case["case_id"],
                     "description": f"Landing string ({s['configuration']}), static hang-off",
                     "structure": "riser", "operation": "installation",
                     "project": "Landing-string case specs (#7294)", "version": "1.0"},
        "environment": {
            "water": {"depth": depth, "density": rho_w / 1000.0},
            "seabed": {"type": "flat",
                       "stiffness": {"normal": b["seabed_normal_stiffness_kn_m_m2"],
                                     "shear": b["seabed_shear_stiffness_kn_m_m2"]}},
            "current": {"speed": 0, "direction": 0},
            "wind": {"speed": 0, "direction": 0},
        },
        "riser": {
            "vessel": {"name": "Host", "type_name": "Vessel Type1",
                       "position": [0.0, 0.0, 0.0], "orientation": [0, 0, 0],
                       "primary_motion": "None", "superimposed_motion": "None",
                       "included_in_statics": "None"},
            "line_types": [{
                "name": "landing_string",
                "description": f"Landing string OD {od:.4f} m, annulus fluid {rho_o:g} kg/m3 "
                               "carried in the mass per metre",
                "outer_diameter": od, "inner_diameter": bore,
                "mass_per_length": mass_kg_m / 1000.0,
                "bending_stiffness": ei / 1000.0,
                "axial_stiffness": e * a_s / 1000.0,
            }],
            "clump_types": [{
                "name": "payload",
                "mass": clump_kg / 1000.0,
                "volume": b["payload_volume_m3"],
                "height": b["payload_height_m"],
            }],
            "lines": [{
                "name": name,
                "configuration": "free_hanging",
                "end_a": {"type": "vessel", "name": "Host", "position": [0.0, 0.0, hook_z],
                          "declination": 180},
                "end_b": {"type": "free", "position": [0.0, 0.0, bottom_z],
                          "declination": 180},
                "sections": [{"line_type": "landing_string", "length": length,
                              "segment_length": seg}],
                "contents": {"density": rho_i / 1000.0},
                "clump_attachments": {"clump_type": "payload", "start_arc_length": length,
                                      "end_arc_length": length, "spacing": length},
                "statics_method": "Catenary",
                "statics_step2": "Full statics",
            }],
        },
    }
