"""Modular-generator bridge for a landing-string case spec (#7294).

``to_modular_spec`` writes one case of
:func:`digitalmodel.riser_database.landing_strings.base_case_spec` (or of
``expand_matrix``) as a modular-generator ``ProjectInputSpec`` dictionary in
OrcaFlex units (m, te, kN):

* one line hanging from the host at the caller's hook elevation (End A,
  vessel connection, vertical) to a free lower end (End B), of the case's
  string length; the lower end must lie above the seabed;
* a static equivalent line carrying the ledger weight per metre
  ``g (rho_s A_s + rho_i A_i - rho_o A_o)``. For an entirely submerged
  string the annulus correction is in the line mass and the bore carries
  the fluid. For a hook above mean water level (MWL), the dry and wet
  sections include contents in their line masses, with zero separate
  contents density. Only the wet section adds ``rho_w A_o`` to offset
  seawater buoyancy. Both have the same steel EA and EI.
* the effective payload as one clump at End B of the caller's displaced volume
  ``V`` and mass ``payload / g + rho_w V``, so that its weight less seawater
  buoyancy is the effective payload of the case.

The split uses the vertical unstretched length above MWL. Static top
effective tension at this geometry equals the ledger hook load less
overpull. Changes in wetted length due to motion or stretch and the
contents pressure gradient in a split line are outside this check.
The clump type is aligned with the line
axes, and End B is vertical, so the clump is centred on End B and spans
``bottom_z +/- payload_height_m / 2`` (OrcaFlex help, Attachments: Clumps,
https://www.orcina.com/webhelp/OrcaFlex/Content/html/Attachments,Clumps.htm:
a clump aligned with line axes "is centred at the connecting node, and extends
for half its height either side"; where it pierces the surface, buoyancy is
applied in proportion to its immersed length). The bridge refuses a clump top
``bottom_z + payload_height_m / 2`` at or above MWL, so the payload is always
fully wet. No static analysis is run here.
Hook elevation, clump volume and height, segment length and seabed stiffness
are caller inputs (``BRIDGE_KEYS``); none is defaulted. ``MODULAR_BRIDGE_GAPS``
lists what is not carried.

Accepted input domain (checked with :mod:`digitalmodel.common.validate`; a
boolean, NumPy boolean, masked value, None, complex, time value or text is
refused as not a real scalar, and NaN or infinity as not finite):

* bridge: ``segment_length_m`` in (0, 50] m (the schema cap);
  ``payload_volume_m3`` and ``payload_height_m`` positive;
  ``seabed_normal_stiffness_kn_m_m2`` and ``seabed_shear_stiffness_kn_m_m2``
  non-negative; ``hook_elevation_m`` finite, with
  ``L - depth < hook_z < L - payload_height_m / 2`` (lower end above the
  seabed, top of the clump centred on the lower end below MWL);
* case: gravity fixed at 9.80665 m/s2. String length, water depth, OD, steel density, Young's
  modulus and seawater density positive; ID in (0, OD); inside and outside
  fluid densities and payload non-negative; ``line_types`` not empty.
"""

from __future__ import annotations

import math
from typing import Any

from digitalmodel.common import validate
from digitalmodel.parametrics.case_spec import validate_case_spec

BRIDGE_KEYS = ("segment_length_m", "hook_elevation_m", "payload_volume_m3",
               "payload_height_m", "seabed_normal_stiffness_kn_m_m2",
               "seabed_shear_stiffness_kn_m_m2")

MODULAR_BRIDGE_GAPS = (
    "static equilibrium is not run. At the specified geometry the top effective tension "
    "is w_e L + payload. The dry length above mean water level is fixed before stretch",
    "split lines include contents in the line masses. Internal pressure and dynamic "
    "contents effects are not represented",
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


_SEGMENT_CAP_M = 50.0  # ProjectInputSpec: segment_length le=50


def _field(section: Any, where: str, key: str) -> Any:
    if not isinstance(section, dict) or key not in section:
        raise ValueError(f"case {where}.{key} is missing")
    return section[key]


def to_modular_spec(case: dict[str, Any], *, bridge: dict[str, Any]) -> dict[str, Any]:
    """Write one landing-string case spec as a modular-generator ``ProjectInputSpec`` dict.

    Args:
        case: A case from ``landing_strings.base_case_spec`` or ``expand_matrix``.
        bridge: Every key of ``BRIDGE_KEYS``: segment length (m), hook (End A)
            elevation above mean water level (m), displaced volume (m3) and
            height (m) of the payload clump, seabed normal and shear stiffness
            (kN/m/m2). No value is defaulted. The accepted domain of each
            input is in the module docstring.

    Raises:
        TypeError: A numeric input is not a real scalar (a boolean, masked
            value, None, complex, time value or text).
        ValueError: A bridge key is missing or unknown, a case field is
            missing, a numeric input is not finite or outside its domain, the
            string would reach the seabed, the top of the clump (half its
            height above the lower end) would reach the sea surface, or the line mass would not be positive.
    """
    validate_case_spec(case)
    if not isinstance(bridge, dict):
        raise TypeError(f"bridge must be a dict, got {type(bridge).__name__}")
    missing = [k for k in BRIDGE_KEYS if k not in bridge]
    unknown = sorted(set(bridge) - set(BRIDGE_KEYS))
    if missing or unknown:
        raise ValueError(f"bridge keys missing {missing}, unknown {unknown}")
    seg_in = validate.in_range("segment_length_m", bridge["segment_length_m"], 0.0,
                               _SEGMENT_CAP_M, low_inclusive=False)
    volume = validate.positive("payload_volume_m3", bridge["payload_volume_m3"])
    height = validate.positive("payload_height_m", bridge["payload_height_m"])
    k_n = validate.non_negative("seabed_normal_stiffness_kn_m_m2",
                                bridge["seabed_normal_stiffness_kn_m_m2"])
    k_s = validate.non_negative("seabed_shear_stiffness_kn_m_m2",
                                bridge["seabed_shear_stiffness_kn_m_m2"])
    hook_z = validate.finite("hook_elevation_m", bridge["hook_elevation_m"])

    s, env, load = case["structure"], case["environment"], case["load_case"]
    if not case["line_types"]:
        raise ValueError("case line_types is empty")
    pipe = case["line_types"][0]
    length = validate.positive("string_length_m", _field(s, "structure", "string_length_m"))
    depth = validate.positive("water_depth_m", _field(env, "environment", "water_depth_m"))
    g = validate.positive("gravity_m_per_s2", _field(env, "environment", "gravity_m_per_s2"))
    if g != 9.80665:
        raise ValueError("gravity_m_per_s2 must match the solver default of 9.80665")
    rho_w = validate.positive("seawater_density_kg_per_m3",
                              _field(env, "environment", "seawater_density_kg_per_m3"))
    rho_i = validate.non_negative("inside_fluid_density_kg_per_m3",
                                  _field(s, "structure", "inside_fluid_density_kg_per_m3"))
    rho_o = validate.non_negative("outside_fluid_density_kg_per_m3",
                                  _field(s, "structure", "outside_fluid_density_kg_per_m3"))
    od = validate.positive("outer_diameter_m", _field(pipe, "line_types.0", "outer_diameter_m"))
    bore = validate.in_range("inner_diameter_m",
                             _field(pipe, "line_types.0", "inner_diameter_m"), 0.0, od,
                             low_inclusive=False, high_inclusive=False)
    rho_s = validate.positive("steel_density_kg_per_m3",
                              _field(pipe, "line_types.0", "steel_density_kg_per_m3"))
    e = validate.positive("youngs_modulus_pa", _field(pipe, "line_types.0", "youngs_modulus_pa"))
    payload = validate.non_negative("payload_n", _field(load, "load_case", "payload_n"))
    line_name = _field(s, "structure", "line_name")
    configuration = _field(s, "structure", "configuration")

    bottom_z = hook_z - length
    if bottom_z <= -depth:
        raise ValueError(f"string lower end {bottom_z:.3f} m is at or below the seabed "
                         f"(-{depth} m): string length {length} m from hook elevation {hook_z} m")
    if bottom_z + height / 2.0 >= 0.0:
        raise ValueError(f"clump centred on the string lower end {bottom_z:.3f} m with height "
                         f"{height} m reaches the sea surface (its top is half its height above "
                         "the lower end): the payload must be fully wet for the effective "
                         "payload mapping")
    a_o = math.pi / 4.0 * od**2
    a_s = a_o - math.pi / 4.0 * bore**2
    mass_kg_m = rho_s * a_s + (rho_w - rho_o) * a_o
    if mass_kg_m <= 0:
        raise ValueError(f"line mass per metre {mass_kg_m:.3f} kg/m is not positive: annulus "
                         f"fluid {rho_o} kg/m3 is too dense for the seawater-buoyancy mapping")
    clump_kg = payload / g + rho_w * volume
    ei = e * math.pi / 64.0 * (od**4 - bore**4)
    dry = max(hook_z, 0.0)
    if dry:
        # The bare dry mapping can have negative mass. Carry the contents
        # in both line types so each section has its own static weight.
        mass_kg_m += rho_i * math.pi / 4 * bore**2
        rho_i = 0.0
    wet = {
        "name": "landing_string", "outer_diameter": od, "inner_diameter": bore,
        "mass_per_length": mass_kg_m / 1000.0,
        "bending_stiffness": ei / 1000.0, "axial_stiffness": e * a_s / 1000.0,
    }
    types = [wet]
    sections = [{"line_type": wet["name"], "length": length - dry,
                 "segment_length": min(seg_in, length - dry)}]
    if dry:
        dry_mass = mass_kg_m - rho_w * a_o
        if dry_mass <= 0:
            raise ValueError("dry line mass per metre must be positive")
        types.append({**wet, "name": "landing_string_dry", "mass_per_length": dry_mass / 1000})
        sections.insert(0, {"line_type": "landing_string_dry", "length": dry,
                            "segment_length": min(seg_in, dry)})
    name = line_name
    return {
        "metadata": {"name": case["case_id"],
                     "description": f"Landing string ({configuration}), static hang-off",
                     "structure": "riser", "operation": "installation",
                     "project": "Landing-string case specs (#7294)", "version": "1.0"},
        "environment": {
            "water": {"depth": depth, "density": rho_w / 1000.0},
            "seabed": {"type": "flat",
                       "stiffness": {"normal": k_n, "shear": k_s}},
            "current": {"speed": 0, "direction": 0},
            "wind": {"speed": 0, "direction": 0},
        },
        "riser": {
            "vessel": {"name": "Host", "type_name": "Vessel Type1",
                       "position": [0.0, 0.0, 0.0], "orientation": [0, 0, 0],
                       "primary_motion": "None", "superimposed_motion": "None",
                       "included_in_statics": "None"},
            "line_types": types,
            "clump_types": [{
                "name": "payload",
                "mass": clump_kg / 1000.0,
                "volume": volume,
                "height": height,
            }],
            "lines": [{
                "name": name,
                "configuration": "free_hanging",
                "end_a": {"type": "vessel", "name": "Host", "position": [0.0, 0.0, hook_z],
                          "declination": 180},
                "end_b": {"type": "free", "position": [0.0, 0.0, bottom_z],
                          "declination": 180},
                "sections": sections,
                "contents": {"density": rho_i / 1000.0},
                "clump_attachments": {"clump_type": "payload", "start_arc_length": length,
                                      "end_arc_length": length, "spacing": length},
                "statics_method": "Catenary",
                "statics_step2": "Full statics",
            }],
        },
    }
