"""Modular-generator bridge for a drilling riser case spec (#7293).

``to_modular_spec`` writes one case of
:func:`digitalmodel.riser_database.drilling_riser_stackups.base_case_spec`
(or of ``expand_matrix``) as a modular-generator ``ProjectInputSpec``
dictionary in OrcaFlex units (m, te, kN):

* one main-tube line from a seabed anchor to a free top at the host, of
  the case's riser length; the anchor height above the seabed is
  ``water depth + top elevation - riser length``;
* a line type whose mass per metre is the main-tube steel plus the
  effective mass of each choke and kill line,
  ``rho_s A_main + n (rho_s A_ck + rho_mud A_ck,bore - rho_w A_ck,OD)``, so
  that OrcaFlex, which adds the mud over the main bore and the buoyancy over
  the main OD only, carries the catalogue's total effective mass per metre
  (:func:`~digitalmodel.riser_database.drilling_riser_stackups.effective_mass_per_length`);
  ``EA = E A_main``, ``EI = E pi (OD^4 - ID^4) / 64``, ``GJ = EI / (1 + nu)``;
* the tensioner units as spring/damper links from host points on a circle
  of the caller's plan radius, at the cited connection height, to the
  riser top (End A), each with the cited nonlinear table of tension
  against link length (OrcaFlex ``SpringLength, SpringTension``) and the
  cited linear damping. The table is written as cited, not linearised: its
  first row is 2300 kN at zero length in the B01 row, a preloaded spring
  that no linear spring of positive unstretched length represents.
  ``initial_link_tension`` gives the table tension at the link length of
  the generated geometry (no extrapolation outside the table);
* the case wave as one regular train named as in the source ('Wave 1'),
  with the case's ``stream_function_order`` (B01: 5) written as the train's
  ``WaveStreamFunctionOrder`` through ``environment.raw_properties``, so the
  generator default does not stand in for it. An order is refused unless it
  is a positive integer on a ``dean_stream`` wave;
* the case current: reference speed, reference direction and the depth
  profile of (depth, factor) rows, written as the generator's interpolated
  current. The profile needs two or more rows with increasing depth,
  non-negative factors and zero rotation, because the modular current
  carries no rotation column. A non-zero speed without a direction and a
  profile in the case is refused.

The plan radius of the tensioner points and the top elevation are caller
inputs (``BRIDGE_KEYS``); :func:`source_tensioner_geometry` reads them from
the held source example. ``MODULAR_BRIDGE_GAPS`` lists what is not carried.
"""

from __future__ import annotations

import math
from typing import Any

from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.riser_database import drilling_riser_stackups as drs

BRIDGE_KEYS = ("segment_length_m", "tensioner_radius_m", "top_elevation_m",
               "seabed_normal_stiffness_kn_m_m2", "seabed_shear_stiffness_kn_m_m2")

MODULAR_BRIDGE_GAPS = (
    "static equilibrium is not run (no OrcaFlex licence); the static tensioner tension follows "
    "the cited table at the static link length, not the generated-geometry value",
    "the tensioner ring buoy is not written: the tensioner links act on the riser top (End A)",
    "the slip joint, the drill string and the moonpool guides are not written",
    "the choke and kill lines add their effective mass only; their drag, bending and axial "
    "stiffness are not carried",
    "the flex joint and the LMRP and BOP are not written: the riser base is a pinned seabed "
    "anchor at the riser base height",
    "the case wave is written as one regular train 'Wave 1' (type, height, period, heading "
    "and, for a Dean stream wave, the stream function order); a case without an order gets "
    "the generator's default",
    "the current profile is written without its rotation column; a profile with a non-zero "
    "rotation is refused",
)


def _number(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    return float(value)


def source_tensioner_geometry(row: dict[str, Any]) -> dict[str, float]:
    """Plan radius of the tensioner points, top and base elevations (m), read from the source.

    The radius is the plan distance of every tensioner link's host point
    from the riser axis (all must agree); the top is the tensioner ring
    buoy's initial elevation and the base the flex joint buoy's.
    """
    source_dir = drs._source_dir(row)
    links = drs._read_include(source_dir, drs._LINKS)["Links"]
    conn = "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"
    radii = []
    for name in drs.TENSIONER_LINKS:
        host = next(item for item in links if item["Name"] == name)[conn][0]
        radii.append(math.hypot(float(host[1]), float(host[2])))
    if max(radii) - min(radii) > 1e-9 * max(radii):
        raise ValueError(f"tensioner plan radii differ in the source: {radii}")
    buoys = drs._read_include(source_dir, "08_buoys.yml")["6DBuoys"]

    def elevation(name: str) -> float:
        return float(next(item for item in buoys if item["Name"] == name)["InitialPosition"][2])

    return {"radius_m": radii[0], "ring_elevation_m": elevation("Tensioner Ring"),
            "riser_base_elevation_m": elevation("Flex Joint")}


def _current(current: dict[str, Any]) -> dict[str, Any]:
    speed = _number("current reference_speed_m_per_s", current["reference_speed_m_per_s"])
    if speed < 0:
        raise ValueError(f"current reference speed {speed} m/s must not be negative")
    direction = current.get("reference_direction_deg")
    profile = current.get("profile_depth_m_factor_rotation_deg")
    if direction is None or profile is None:
        if speed != 0.0:
            raise ValueError(f"current reference speed {speed} m/s is not written: the case holds "
                             "no current direction and profile")
        return {"speed": speed, "direction": 0}
    direction = _number("current reference_direction_deg", direction)
    if not isinstance(profile, (list, tuple)) or len(profile) < 2:
        raise ValueError("current profile needs two or more (depth, factor, rotation) rows")
    rows = []
    for row in profile:
        if not isinstance(row, (list, tuple)) or len(row) != 3:
            raise ValueError(f"current profile row {row!r} is not (depth, factor, rotation)")
        depth, factor, rotation = (_number("current profile value", v) for v in row)
        if depth < 0 or factor < 0:
            raise ValueError(f"current profile row {row!r}: depth and factor must not be negative")
        if rotation != 0.0:
            raise ValueError(f"current profile row {row!r}: a non-zero rotation is not written "
                             "(the modular current carries no rotation column)")
        if rows and depth <= rows[-1][0]:
            raise ValueError("current profile depths must be increasing")
        rows.append([depth, factor])
    return {"speed": speed, "direction": direction, "profile": rows}


def _stream_order_raw_train(wave: dict[str, Any]) -> list[dict[str, Any]] | None:
    """Raw ``WaveTrains`` base layer carrying the case stream function order, or ``None``."""
    if "stream_function_order" not in wave:
        return None
    order = wave["stream_function_order"]
    # The catalogue reader scales B01's integral order to a float.
    if isinstance(order, float) and order.is_integer():
        order = int(order)
    if isinstance(order, bool) or not isinstance(order, int) or order < 1:
        raise ValueError(f"wave stream function order must be a positive integer, got {order!r}")
    if wave["type"] != "dean_stream":
        raise ValueError(f"a wave stream function order applies to a dean_stream wave only, "
                         f"not {wave['type']!r}")
    # The generator's own defaults for a train without a raw layer, plus the order.
    return [{"Name": "Wave 1", "WaveOrigin": [0, 0], "WaveTimeOrigin": 0,
             "WaveStreamFunctionOrder": order}]


def initial_link_tension(table: list[list[float]], length: float) -> float:
    """Tension (kN) at ``length`` (m) in a length-tension table, linear between rows."""
    for (x0, t0), (x1, t1) in zip(table, table[1:]):
        if x0 <= length <= x1:
            return t0 + (t1 - t0) * (length - x0) / (x1 - x0)
    raise ValueError(f"link length {length:.4f} m is outside the cited tensioner table "
                     f"({table[0][0]} to {table[-1][0]} m); extrapolation is not established")


def to_modular_spec(case: dict[str, Any], *, bridge: dict[str, Any]) -> dict[str, Any]:
    """Write one drilling riser case spec as a modular-generator ``ProjectInputSpec`` dict.

    Args:
        case: A case from ``base_case_spec`` or ``expand_matrix``.
        bridge: Every key of ``BRIDGE_KEYS``: segment length (m), plan
            radius of the tensioner points about the riser axis (m), riser
            top elevation above mean water level (m), seabed normal and
            shear stiffness (kN/m/m2). No value is defaulted.

    Raises:
        ValueError: A bridge key is missing, unknown or not a finite number,
            the case has no riser length (a varied water depth), the riser
            base would lie below the seabed, or the generated link length
            is outside the cited tensioner table, or the case current has a
            non-zero speed without a direction and a profile, or a profile
            the bridge cannot write (see the module docstring).
    """
    validate_case_spec(case)
    missing = [k for k in BRIDGE_KEYS if k not in bridge]
    unknown = sorted(set(bridge) - set(BRIDGE_KEYS))
    if missing or unknown:
        raise ValueError(f"bridge keys missing {missing}, unknown {unknown}")
    b = {k: _number(k, bridge[k]) for k in BRIDGE_KEYS}
    for key in ("segment_length_m", "tensioner_radius_m"):
        if b[key] <= 0:
            raise ValueError(f"{key} must be positive")
    s, env = case["structure"], case["environment"]
    length = s["riser_length_m"]
    if length is None:
        raise ValueError("structure.riser_length_m is None (a varied water depth): the stack-up "
                         "length for this depth is not established; supply it in the case")
    length = _number("riser_length_m", length)
    depth, top_z = env["water_depth_m"], b["top_elevation_m"]
    base_height = depth + top_z - length
    if base_height < 0:
        raise ValueError(f"riser base {base_height:.3f} m is below the seabed: riser length "
                         f"{length} m exceeds water depth {depth} m + top elevation {top_z} m")
    pipe = case["line_types"][0]
    od, bore = pipe["outer_diameter_m"], pipe["inner_diameter_m"]
    rho_s, e, nu = pipe["steel_density_kg_per_m3"], pipe["youngs_modulus_pa"], pipe["poisson_ratio"]
    mud, sea = s["contents_density_kg_per_m3"], env["seawater_density_kg_per_m3"]
    ck = s["choke_and_kill"]
    if _number("choke_and_kill.length_m", ck["length_m"]) != length:
        raise ValueError("choke_and_kill length must equal the riser length for distributed mass")
    a_main = math.pi / 4.0 * (od**2 - bore**2)
    ck_eff = (rho_s * math.pi / 4.0 * (ck["outer_diameter_m"] ** 2 - ck["inner_diameter_m"] ** 2)
              + mud * math.pi / 4.0 * ck["inner_diameter_m"] ** 2
              - sea * math.pi / 4.0 * ck["outer_diameter_m"] ** 2)
    mass_kg_m = rho_s * a_main + ck["count"] * ck_eff
    ei = e * math.pi / 64.0 * (od**4 - bore**4)
    t = s["tensioners"]
    dz = t["connection_height_on_host_m"] - top_z
    if dz <= 0:
        raise ValueError(f"top elevation {top_z} m is not below the tensioner connection "
                         f"height {t['connection_height_on_host_m']} m")
    radius = b["tensioner_radius_m"]
    link = math.hypot(radius, dz)
    table = [list(map(float, row)) for row in t["link_length_tension_m_kn"]]
    initial_link_tension(table, link)  # refuses a length outside the cited table
    links = []
    for i in range(t["count"]):
        angle = 2.0 * math.pi * i / t["count"]
        links.append({
            "name": f"Tensioner_{i + 1}", "link_type": "spring_damper",
            "connections": [
                {"object_name": "Host", "x": round(radius * math.cos(angle), 12),
                 "y": round(radius * math.sin(angle), 12),
                 "z": t["connection_height_on_host_m"]},
                {"object_name": "Riser", "x": 0.0, "y": 0.0, "z": 0.0,
                 "z_relative_to": "End A"}],
            "length_tension": table, "damping": t["damping_kn_s_m"]})
    seg = min(b["segment_length_m"], length)
    wave, current = env["wave"], env["current"]
    written_current = _current(current)
    raw_trains = _stream_order_raw_train(wave)
    trains = [{"name": "Wave 1", "type": wave["type"],
               "height": _number("wave height_m", wave["height_m"]),
               "period": _number("wave period_s", wave["period_s"]),
               "direction": _number("wave heading_deg", wave["heading_deg"])}]
    return {
        "metadata": {"name": case["case_id"],
                     "description": f"Marine drilling riser on a {s['host_type']} host",
                     "structure": "riser", "operation": "drilling",
                     "project": "Drilling riser case specs (#7293)", "version": "1.0"},
        "environment": {
            "water": {"depth": depth, "density": sea / 1000.0},
            "seabed": {"type": "flat",
                       "stiffness": {"normal": b["seabed_normal_stiffness_kn_m_m2"],
                                     "shear": b["seabed_shear_stiffness_kn_m_m2"]}},
            "waves": {"trains": trains},
            "current": written_current,
            "wind": {"speed": 0, "direction": 0},
            **({"raw_properties": {"WaveTrains": raw_trains}} if raw_trains else {}),
        },
        "riser": {
            "vessel": {"name": "Host", "type_name": "Vessel Type1",
                       "position": [0.0, 0.0, 0.0], "orientation": [0, 0, 0],
                       "primary_motion": "None", "superimposed_motion": "None",
                       "included_in_statics": "None"},
            "line_types": [{
                "name": "riser_main_tube",
                "description": f"Drilling riser main tube OD {od:.4f} m with "
                               f"{ck['count']} choke and kill lines as mass",
                "outer_diameter": od, "inner_diameter": bore,
                "mass_per_length": mass_kg_m / 1000.0,
                "bending_stiffness": ei / 1000.0,
                "axial_stiffness": e * a_main / 1000.0,
                "torsional_stiffness": ei / (1.0 + nu) / 1000.0,
                "poisson_ratio": nu,
                "drag_coefficient": pipe["drag_coefficient"],
                "added_mass_coefficient": pipe["added_mass_coefficient"],
            }],
            "lines": [{
                "name": "Riser",
                "configuration": "free_hanging",
                "end_a": {"type": "free", "position": [0.0, 0.0, top_z], "declination": 180},
                "end_b": {"type": "anchor", "position": [0.0, 0.0, base_height],
                          "declination": 180},
                "sections": [{"line_type": "riser_main_tube", "length": length,
                              "segment_length": seg}],
                "contents": {"density": mud / 1000.0},
                "statics_method": "Catenary",
                "statics_step2": "Full statics",
            }],
            "links": links,
        },
    }

