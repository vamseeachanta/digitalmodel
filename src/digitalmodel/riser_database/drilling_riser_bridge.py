"""Modular-generator bridge for a drilling riser case spec (#7293).

``to_modular_spec`` writes one case of
:func:`digitalmodel.riser_database.drilling_riser_stackups.base_case_spec`
(or of ``expand_matrix``) as a modular-generator ``ProjectInputSpec``
dictionary in OrcaFlex units (m, te, kN):

* one main-tube line from a seabed anchor to a free tensioner ring at the host, of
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
  ring origin shared with riser End A, each with the cited nonlinear table of tension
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
  profile in the case is refused;
* the flex joint as the riser End B connection bending stiffness: the case's
  ``flex_joint.lower_end_bending_stiffness_kn_m_per_deg`` (B01: 120, read from
  the lower end of the example's 0.25 m "Flex Joint Rigid Piece"; kN.m/deg
  assumed), converted to the modular schema's kN.m/rad. The rigid piece and
  the Flex Joint buoy are lumped into the riser base: the spring acts at the
  riser base, 0.25 m above the source's fixed point. A missing flex joint, or
  a stiffness that is not a finite positive real (gap text included), is refused.

The plan radius of the tensioner points and the top elevation are caller
inputs (``BRIDGE_KEYS``); :func:`source_tensioner_geometry` reads them from
the held source example. ``MODULAR_BRIDGE_GAPS`` lists what is not carried.
"""

from __future__ import annotations

import math
from typing import Any

from digitalmodel.common import validate
from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.riser_database import drilling_riser_stackups as drs

_RING_NAME = "Tensioner Ring"

BRIDGE_KEYS = ("segment_length_m", "tensioner_radius_m", "top_elevation_m",
               "seabed_normal_stiffness_kn_m_m2", "seabed_shear_stiffness_kn_m_m2")

MODULAR_BRIDGE_GAPS = (
    "static equilibrium is not run (no OrcaFlex licence); the static tensioner tension follows "
    "the cited table at the static link length, not the generated-geometry value",
    "B01 ring mass and height are model inputs. Hardware properties are not established. "
    "End A carries the example's fixed bending connection. Torsion is omitted (assumed)",
    "the slip joint, the drill string and the moonpool guides are not written",
    "the choke and kill lines add their effective mass only; their drag, bending and axial "
    "stiffness are not carried",
    "the LMRP and BOP are not written. The riser base is a seabed anchor at the riser base "
    "height, with the flex joint stiffness as its bending stiffness. The source's 0.25 m "
    "flex joint rigid piece and its Flex Joint buoy are lumped into that anchor",
    "the case wave is written as one regular train 'Wave 1' (type, height, period, heading "
    "and, for a Dean stream wave, the stream function order); a case without an order gets "
    "the generator's default",
    "the current profile is written without its rotation column; a profile with a non-zero "
    "rotation is refused",
)


def _number(name: str, value: Any, check=validate.finite) -> float:
    """Apply a shared finite-real check and report invalid types as ValueError."""
    try:
        return check(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from None


def _diameters(name: str, pipe: dict[str, Any]) -> tuple[float, float]:
    """Return finite positive diameters in metres with the bore below the OD."""
    od = _number(f"{name}.outer_diameter_m", pipe["outer_diameter_m"], validate.positive)
    bore = _number(f"{name}.inner_diameter_m", pipe["inner_diameter_m"], validate.positive)
    if bore >= od:
        raise ValueError(f"{name} inner diameter must be below outer diameter")
    return od, bore


def _tensioner_ring(ring: Any, top_z: float) -> dict[str, Any]:
    """Orcina B01, 11.5e, 08_buoys.yml, 6DBuoys / Tensioner Ring.

    Mass and height must be positive, volume zero and elevation finite.
    The source connector has no displacement, inertia or hydrodynamic loads.
    Its position is global. The line and all links attach at its local origin.
    """
    if not isinstance(ring, dict) or set(ring) != {"mass_kg", "volume_m3", "height_m"}:
        raise ValueError("tensioner_ring requires mass_kg, volume_m3 and height_m")
    mass = _number("tensioner_ring.mass_kg", ring["mass_kg"], validate.positive) / drs.TE
    if mass == 0:
        raise ValueError("tensioner_ring.mass_kg underflows in tonnes")
    if _number("tensioner_ring.volume_m3", ring["volume_m3"]) != 0:
        raise ValueError("tensioner_ring.volume_m3 must be zero for the B01 connector")
    zero_vectors = (
        "moments_of_inertia", "drag_area", "drag_coefficient", "added_mass_coefficient",
        "unit_damping_force", "unit_damping_moment", "drag_area_moment",
        "drag_moment_coefficient", "hydrodynamic_mass", "hydrodynamic_inertia",
        "added_inertia_coefficient", "fluid_acceleration_force_coefficient",
    )
    return {
        "name": _RING_NAME, "connection": "Free", "position": [0.0, 0.0, top_z],
        "mass": mass, "non_displacing": True, "volume": 0.0,
        "height": _number("tensioner_ring.height_m", ring["height_m"], validate.positive),
        "damping_relative_to": "Earth",
        **{key: [0.0, 0.0, 0.0] for key in zero_vectors},
        "slam_area": 0.0, "slam_force_data_entry": 0.0, "slam_force_data_exit": 0.0,
        "seabed_friction_coefficient": 0.0, "total_contact_area": 0.0,
    }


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
        radii.append(math.hypot(_number("host x", host[1]), _number("host y", host[2])))
    if max(radii) - min(radii) > 1e-9 * max(radii):
        raise ValueError(f"tensioner plan radii differ in the source: {radii}")
    buoys = drs._read_include(source_dir, "08_buoys.yml")["6DBuoys"]

    def elevation(name: str) -> float:
        position = next(item for item in buoys if item["Name"] == name)["InitialPosition"]
        return _number(f"{name} elevation", position[2])

    return {"radius_m": radii[0], "ring_elevation_m": elevation(_RING_NAME),
            "riser_base_elevation_m": elevation("Flex Joint")}


def _current(current: dict[str, Any]) -> dict[str, Any]:
    speed = _number("current reference_speed_m_per_s", current["reference_speed_m_per_s"])
    if speed < 0:
        raise ValueError(f"current reference speed {speed} m/s must not be negative")
    direction = current.get("reference_direction_deg")
    profile = current.get("profile_depth_m_factor_rotation_deg")
    if speed == 0 and not {"reference_direction_deg", "profile_depth_m_factor_rotation_deg"} & current.keys():
        return {"speed": speed, "direction": 0}
    if direction is None or profile is None:
        raise ValueError("current direction and profile must both be supplied")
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
    """Interpolate tension (kN) at a finite length (m) inside the table.

    Supply at least two finite real pairs with increasing non-negative
    lengths and positive tensions. Both the table and rows are lists or tuples.
    """
    length = _number("link length", length)
    if not isinstance(table, (list, tuple)) or len(table) < 2:
        raise ValueError("tensioner table requires at least two rows")
    points = []
    for row in table:
        if not isinstance(row, (list, tuple)) or len(row) != 2:
            raise ValueError("tensioner table requires length and tension pairs")
        x = _number("tensioner table length", row[0])
        tension = _number("tensioner table tension", row[1], validate.positive)
        if x < 0 or (points and x <= points[-1][0]):
            raise ValueError("tensioner table lengths must be non-negative and increasing")
        points.append((x, tension))
    for (x0, t0), (x1, t1) in zip(points, points[1:]):
        if x0 <= length <= x1:
            fraction = (length - x0) / (x1 - x0)
            return (1 - fraction) * t0 + fraction * t1
    raise ValueError(f"link length {length:.4f} m is outside the cited tensioner table "
                     f"({table[0][0]} to {table[-1][0]} m); extrapolation is not established")


def to_modular_spec(case: dict[str, Any], *, bridge: dict[str, Any]) -> dict[str, Any]:
    """Write one drilling riser case spec as a modular-generator ``ProjectInputSpec`` dict.

    Args:
        case: A case from ``base_case_spec`` or ``expand_matrix``. Dimensions,
            water depth, seawater density and wave period must be positive.
            Contents density and wave height must be non-negative. Counts
            must be finite whole numbers (including 2.0), non-negative for
            choke and kill lines and positive for tensioners. The B01 ring
            has zero volume. The flex joint stiffness
            (kN.m/deg) must be a finite positive real.
        bridge: Every key of ``BRIDGE_KEYS``: segment length (m), plan
            radius of the tensioner points about the riser axis (m), riser
            top elevation above mean water level (m), seabed normal and
            shear stiffness (kN/m/m2). Length and radius must be positive,
            stiffnesses non-negative and elevation below the host connections.
            Physical scalars must be finite reals (Python or NumPy numbers,
            Decimal, Fraction or zero-dimensional numeric arrays).

    Raises:
        ValueError: A bridge key is missing, unknown or not a finite number,
            the case has no riser length (a varied water depth), the riser
            base would lie below the seabed, or the generated link length
            is outside the cited tensioner table, or the case current has a
            non-zero speed without a direction and a profile, or a profile
            the bridge cannot write (see the module docstring), or the
            flex joint stiffness is missing or not a finite positive real.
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
    for key in ("seabed_normal_stiffness_kn_m_m2", "seabed_shear_stiffness_kn_m_m2"):
        if b[key] < 0:
            raise ValueError(f"{key} must be non-negative")
    s, env = case["structure"], case["environment"]
    length = s["riser_length_m"]
    if length is None:
        raise ValueError("structure.riser_length_m is None (a varied water depth): the stack-up "
                         "length for this depth is not established; supply it in the case")
    length = _number("riser_length_m", length, validate.positive)
    depth = _number("water_depth_m", env["water_depth_m"], validate.positive)
    top_z = b["top_elevation_m"]
    ring = _tensioner_ring(s.get("tensioner_ring"), top_z)
    flex = s.get("flex_joint")
    if not isinstance(flex, dict) or "lower_end_bending_stiffness_kn_m_per_deg" not in flex:
        raise ValueError("structure.flex_joint.lower_end_bending_stiffness_kn_m_per_deg "
                         "is required")
    flex_key = "flex_joint.lower_end_bending_stiffness_kn_m_per_deg"
    flex_kn_m_deg = _number(flex_key, flex["lower_end_bending_stiffness_kn_m_per_deg"],
                            validate.positive)
    # The modular schema holds kN.m/rad; its line builder writes kN.m/deg.
    flex_kn_m_rad = flex_kn_m_deg / (math.pi / 180.0)
    if not math.isfinite(flex_kn_m_rad):
        raise ValueError(f"{flex_key} {flex_kn_m_deg} exceeds the numeric range")
    base_height = _number("riser base height", depth + top_z - length)
    if base_height < 0:
        raise ValueError(f"riser base {base_height:.3f} m is below the seabed: riser length "
                         f"{length} m exceeds water depth {depth} m + top elevation {top_z} m")
    pipe = case["line_types"][0]
    od, bore = _diameters("riser", pipe)
    rho_s = _number("steel_density_kg_per_m3", pipe["steel_density_kg_per_m3"], validate.positive)
    e = _number("youngs_modulus_pa", pipe["youngs_modulus_pa"], validate.positive)
    nu = _number("poisson_ratio", pipe["poisson_ratio"], validate.positive)
    if nu > 0.5:
        raise ValueError("poisson_ratio exceeds 0.5")
    for key in ("drag_coefficient", "added_mass_coefficient"):
        _number(key, pipe[key], validate.non_negative)
    mud = _number("contents_density_kg_per_m3", s.get("contents_density_kg_per_m3"),
                  validate.non_negative)
    sea = _number("seawater_density_kg_per_m3", env["seawater_density_kg_per_m3"], validate.positive)
    ck = s["choke_and_kill"]
    ck_od, ck_bore = _diameters("choke_and_kill", ck)
    _number("choke_and_kill count", ck.get("count"), validate.non_negative)
    # Compare with the original value so float rounding cannot hide a fraction.
    ck_count = int(ck["count"])
    if ck_count != ck["count"]:
        raise ValueError("choke_and_kill count must be a non-negative integer")
    try:
        a_main = math.pi / 4.0 * (od**2 - bore**2)
        ck_eff = drs._tube(ck_od, ck_bore, rho_s, mud, sea)["effective_kg_m"]
        mass_kg_m = _number("line mass", rho_s * a_main + ck_count * ck_eff, validate.positive)
        ei = _number("bending stiffness", e * math.pi / 64.0 * (od**4 - bore**4), validate.positive)
        ea = _number("axial stiffness", e * a_main, validate.positive)
    except OverflowError as exc:
        raise ValueError("riser properties exceed the numeric range") from exc
    t = s["tensioners"]
    _number("tensioner count", t.get("count"), validate.positive)
    count = int(t["count"])
    if count != t["count"]:
        raise ValueError("tensioner count must be a positive integer")
    damping = _number("damping_kn_s_m", t.get("damping_kn_s_m"), validate.non_negative)
    host_z = _number("connection_height_on_host_m", t.get("connection_height_on_host_m"))
    dz = host_z - top_z
    if dz <= 0:
        raise ValueError(f"top elevation {top_z} m is not below the tensioner connection "
                         f"height {t['connection_height_on_host_m']} m")
    radius = b["tensioner_radius_m"]
    link = math.hypot(radius, dz)
    table = t.get("link_length_tension_m_kn")
    initial_link_tension(table, link)  # refuses a length outside the cited table
    links = []
    for i in range(count):
        angle = 2.0 * math.pi * i / count
        links.append({
            "name": f"Tensioner_{i + 1}", "link_type": "spring_damper",
            "connections": [
                {"object_name": "Host", "x": round(radius * math.cos(angle), 12),
                 "y": round(radius * math.sin(angle), 12),
                 "z": host_z},
                {"object_name": _RING_NAME, "x": 0.0, "y": 0.0, "z": 0.0}],
            "length_tension": [list(pair) for pair in table], "damping": damping})
    seg = min(b["segment_length_m"], length)
    wave, current = env["wave"], env["current"]
    written_current = _current(current)
    raw_trains = _stream_order_raw_train(wave)
    height = _number("wave height_m", wave["height_m"], validate.non_negative)
    trains = [{"name": "Wave 1", "type": wave["type"],
               "height": height,
               "period": _number("wave period_s", wave["period_s"], validate.positive),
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
                               f"{ck_count} choke and kill lines as mass",
                "outer_diameter": od, "inner_diameter": bore,
                "mass_per_length": mass_kg_m / 1000.0,
                "bending_stiffness": ei / 1000.0,
                "axial_stiffness": ea / 1000.0,
                "torsional_stiffness": ei / (1.0 + nu) / 1000.0,
                "poisson_ratio": nu,
                "drag_coefficient": pipe["drag_coefficient"],
                "added_mass_coefficient": pipe["added_mass_coefficient"],
            }],
            "buoys": [ring],
            "lines": [{
                "name": "Riser",
                "configuration": "free_hanging",
                "end_a": {"type": "buoy", "name": _RING_NAME, "position": [0.0, 0.0, 0.0],
                          "declination": 180, "gamma": 180, "bending_stiffness": "Infinity"},
                "end_b": {"type": "anchor", "position": [0.0, 0.0, base_height],
                          "declination": 180, "bending_stiffness": flex_kn_m_rad},
                "sections": [{"line_type": "riser_main_tube", "length": length,
                              "segment_length": seg}],
                "contents": {"density": mud / 1000.0},
                "statics_method": "Catenary",
                "statics_step2": "Full statics",
            }],
            "links": links,
        },
    }

