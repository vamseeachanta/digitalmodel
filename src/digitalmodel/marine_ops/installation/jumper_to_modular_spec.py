"""Convert GoM tieback jumper domain specs into generator-ready ProjectInputSpec data.

Bridges the jumper calculation layer (jumper_lift) to the OrcaFlex modular
model generator (issue #602, parent #471/#478):

    domain spec.yml -> run_jumper_analysis() -> build_modular_spec()
        -> ProjectInputSpec(**data) -> ModularModelGenerator -> master.yml

Line-type property shapes mirror the real GoM tieback SZ model as extracted in
``docs/domains/orcaflex/jumper/plet_to_plem/spec.yml`` (Homogeneous pipe with
coating for the jumper pipe; General with explicit mass for the OCS 200-V
connector). Where the real model uses arc-length VariableData for the
buoyancy/strake coating, this layer substitutes uniform smeared-equivalent
coating layers computed from the jumper_lift module properties, so the
generated model is self-contained (no VariableData sources required).

Geometry: the 27-section chain runs along an M-profile reconstructed from the
GA segment lengths by a turtle walk (A up, B across, C down, D bottom span,
E up, F across, G down, 90-degree bends of the pipe bend radius between
straights, connectors vertical at the ends). The A-G orientation mapping is
an engineering assumption pending GA-drawing verification (#480/#481); end
coordinates and the spline starting shape derive from that walk.

No OrcFxAPI or license required.
"""
from __future__ import annotations

import math
from typing import Any, Dict, List, Tuple

from digitalmodel.common import validate

from digitalmodel.marine_ops.installation.jumper_lift import (
    BarePipeProperties,
    BuoyancyModuleProperties,
    StrakeProperties,
    compute_bare_pipe,
    compute_buoyancy,
    compute_strake,
)
from digitalmodel.marine_ops.installation.jumper_installation import (
    parse_jumper_config,
    stage_1_load_spec,
)
from digitalmodel.marine_ops.installation.jumper_lift import run_jumper_analysis

# Line-type names must match compute_orcaflex_sections() output and the real
# SZ model naming (asserted by test_jumper_plet_to_plem_semantic.py).
LT_COATED = '10.75"Jumper_wCoat'
LT_STRAKE = '10.75"Jumper_wCoat_wStrake'
LT_BUOY = '10.75"Jumper_wCoat_wBuoy'
LT_CONNECTOR = "OCS 200-V"

# Hydrodynamic coefficients mirrored from the extracted real model
# (docs/domains/orcaflex/jumper/plet_to_plem/spec.yml LineTypes).
_CDN_COATED = 2.4
_CDN_KITTED = 3.6  # strake / buoyancy sections
_CDZ = 0.008
_CAN = 1.0
_POISSON = 0.293

# Hub elevation above seabed at End A (manifold side). Not present in the
# domain spec; assumption recorded in the generated metadata description.
_HUB_CLEARANCE_M = 5.0


def _annulus_area(od: float, ident: float) -> float:
    return math.pi / 4.0 * (od * od - ident * ident)


def _smeared_coating(
    pipe: BarePipeProperties,
    od_hydro_m: float,
    kit_mass_kg_per_m: float,
) -> Tuple[float, float]:
    """Equivalent single-layer coating replacing insulation + kit.

    Returns (thickness_m, density_te_m3) for a uniform coating annulus from
    pipe steel OD out to the kit hydrodynamic OD whose mass per length equals
    insulation + kit hardware. Displacement matches by construction (the
    annulus spans the same hydro OD the kit calculations use).
    """
    insulation_mass = (
        _annulus_area(pipe.insulation_od_m, pipe.od_m)
        * pipe.insulation_density_te_m3 * 1000.0
    )
    area = _annulus_area(od_hydro_m, pipe.od_m)
    thickness = (od_hydro_m - pipe.od_m) / 2.0
    density_te_m3 = (insulation_mass + kit_mass_kg_per_m) / area / 1000.0
    return thickness, density_te_m3


def build_line_types(
    pipe: BarePipeProperties | None = None,
    connector_weight_kg: float = 1678.5,
    connector_length_m: float = 1.3,
    buoy=None,
    strake=None,
) -> List[Dict[str, Any]]:
    """Build the four generic line-type definitions for the jumper model.

    ``buoy`` / ``strake`` accept the (possibly spec-overridden) module
    properties from ``run_jumper_analysis`` results; ``None`` falls back to
    the workbook defaults.
    """
    for name, value in (("connector_weight_kg", connector_weight_kg),
                        ("connector_length_m", connector_length_m)):
        if not (math.isfinite(value) and value > 0):
            raise ValueError(f"{name} must be finite and > 0, got {value}")
    if pipe is None:
        pipe = compute_bare_pipe()
    if buoy is None:
        buoy = compute_buoyancy(BuoyancyModuleProperties(id_m=pipe.insulation_od_m))
    if strake is None:
        strake = compute_strake(StrakeProperties(id_m=pipe.insulation_od_m))

    def _homogeneous(name: str, coating_t: float, coating_rho: float,
                     cdn: float, drag_od: float) -> Dict[str, Any]:
        return {
            "name": name,
            "category": "Homogeneous pipe",
            "outer_diameter": pipe.od_m,
            "inner_diameter": pipe.id_m,
            "properties": {
                "MaterialDensity": 7.85,
                "E": 212e6,  # kPa, carbon steel (matches real-model modulus)
                "PoissonRatio": _POISSON,
                "CoatingThickness": round(coating_t, 6),
                "CoatingMaterialDensity": round(coating_rho, 6),
                "LiningThickness": 0,
                "Can": _CAN,
                "Caz": 0,
                "Cdn": cdn,
                "Cdz": _CDZ,
                "NormalDragLiftDiameter": round(drag_od, 6),
                "RayleighDampingCoefficients": "(no damping)",
            },
        }

    buoy_t, buoy_rho = _smeared_coating(
        pipe, buoy.od_hydro_m, buoy.dry_weight_kg / buoy.length_m
    )
    strake_t, strake_rho = _smeared_coating(
        pipe, strake.od_hydro_m, strake.dry_weight_kg / strake.length_m
    )

    connector_mass_te_m = connector_weight_kg / connector_length_m / 1000.0

    return [
        _homogeneous(
            LT_COATED, pipe.insulation_thickness_m,
            pipe.insulation_density_te_m3, _CDN_COATED, pipe.insulation_od_m,
        ),
        _homogeneous(LT_STRAKE, strake_t, strake_rho, _CDN_KITTED, strake.od_drag_m),
        _homogeneous(LT_BUOY, buoy_t, buoy_rho, _CDN_KITTED, buoy.od_drag_m),
        {
            "name": LT_CONNECTOR,
            "category": "General",
            "outer_diameter": 1.8,
            "inner_diameter": 1.5,
            "mass_per_length": round(connector_mass_te_m, 6),
            "bending_stiffness": [100e3, None],
            "axial_stiffness": 1e6,
            "properties": {
                "GJ": 80.0,
                "PoissonRatio": _POISSON,
                "Ca": [_CAN, None, 0],
                "Cd": [1.2, None, _CDZ],
                "RayleighDampingCoefficients": "(no damping)",
            },
        },
    ]


def walk_m_profile(
    pipe_geom: Dict[str, Any],
    bend_radius_m: float,
    connector_length_m: float,
    end_a_z: float,
) -> List[Tuple[float, float, float]]:
    """Corner coordinates of the assumed M-profile centerline.

    Turtle walk in the X-Z plane from End A (manifold hub): connector up,
    A up, 90-deg bend, B across, bend, C down, bend, D across (bottom span),
    bend, E up, bend, F across, bend, G down, connector down to End B.
    Each 90-degree bend advances ``bend_radius_m`` in both the leaving and
    entering directions; corner points are the tangent intersections.
    """
    s = pipe_geom["straight_lengths_m"]
    r = bend_radius_m
    pts: List[Tuple[float, float, float]] = []
    x, z = 0.0, end_a_z

    def p() -> None:
        pts.append((round(x, 4), 0.0, round(z, 4)))

    p()                                  # End A (connector base)
    z += connector_length_m + s[0] + r   # connector + A up to bend-1 corner
    p()
    x += r + s[1] + r                    # B across to bend-2 corner
    p()
    z -= r + s[2] + r                    # C down to bend-3 corner
    p()
    x += r + s[3] + r                    # D bottom span to bend-4 corner
    p()
    z += r + s[4] + r                    # E up to bend-5 corner
    p()
    x += r + s[5] + r                    # F across to bend-6 corner
    p()
    z -= r + s[6] + connector_length_m   # G down + connector to End B
    p()
    return pts


def _lift_geometry(lift: dict, corners: list[tuple[float, float, float]]):
    """Place the M-profile on two rigid vessel pick points for a lift snapshot.

    End positions are local to the vessel. Spline points are global, so apply
    the initial heading and translation once. See the installation README.
    """
    def finite(value):
        try:
            return type(value) in (int, float) and math.isfinite(value)
        except OverflowError:
            return False

    def xyz(values, field):
        if not isinstance(values, list) or len(values) != 3 or not all(
            finite(x) for x in values
        ):
            raise ValueError(f"lift {field} requires three finite coordinates")
        return values

    if not isinstance(lift, dict) or set(lift) != {"vessel", "vessel_type", "end_a_m"}:
        raise ValueError("lift requires vessel, vessel_type and end_a_m")
    vessel, kind = lift["vessel"], lift["vessel_type"]
    for item in (vessel, kind):
        if (not isinstance(item, dict) or not isinstance(item.get("name"), str)
                or not item["name"].strip()):
            raise ValueError("lift vessel and vessel_type require names")
        properties = item.get("properties", {})
        if not isinstance(properties, dict):
            raise ValueError("lift properties must be a mapping")
        for fields, key in ((item, "length"), (properties, "Length")):
            if key in fields and (not finite(fields[key]) or fields[key] <= 0):
                raise ValueError("lift vessel length must be finite and positive")
        if "Name" in properties:
            raise ValueError("lift names must use the typed name field")
    if vessel["name"].strip().casefold() in {"fixed", "free", "anchored"}:
        raise ValueError("lift vessel name conflicts with a connection keyword")
    if vessel.get("vessel_type") != kind["name"]:
        raise ValueError("lift vessel_type reference does not match its definition")
    x0, y0, z0 = xyz(vessel.get("initial_position"), "initial_position")
    props = vessel.get("properties")
    if not isinstance(props, dict):
        raise ValueError("lift vessel properties must specify Orientation")
    roll, pitch, heading = xyz(props.get("Orientation"), "Orientation")
    if roll or pitch:
        raise ValueError("lift requires a level vessel at the initial position")
    ax, ay, az = xyz(lift["end_a_m"], "end_a_m")
    local = [(ax + x, ay + y, az + z) for x, y, z in corners]
    c, s = math.cos(math.radians(heading)), math.sin(math.radians(heading))
    world = [(x0 + c * x - s * y, y0 + s * x + c * y, z0 + z) for x, y, z in local]
    for points in (local, world):
        if not all(finite(v) for point in points for v in point):
            raise ValueError("lift coordinates must remain finite after translation")
        if any(a == b for a, b in zip(points, points[1:])):
            raise ValueError("lift coordinates collapse adjacent spline points")
    return local[0], local[-1], world


def build_modular_spec(spec_path: str) -> Dict[str, Any]:
    """Convert a GoM tieback jumper domain spec.yml into ProjectInputSpec data.

    Returns a dict accepted by ``ProjectInputSpec(**data)`` (generic track)
    containing the full 27-section jumper line, the four jumper line types,
    and the environment/simulation data carried over from the domain spec.
    A supplied ``lift`` defines vessel-relative ends instead of fixed hubs.
    Explicit ``simulation`` fields override the legacy conversion defaults;
    validation remains the responsibility of ``ProjectInputSpec``.
    """
    spec = stage_1_load_spec(spec_path)
    config = parse_jumper_config(spec)
    results = run_jumper_analysis(config)

    sections = results["orcaflex_sections"]
    pipe = results["pipe_properties"]
    pipe_geom = results["pipe_geometry"]

    env_in = spec.get("environment", {})
    water = env_in.get("water", {})
    metocean = env_in.get("metocean", {})
    wave = metocean.get("wave", {})
    wind = metocean.get("wind", {})
    seabed = env_in.get("seabed", {})

    water_depth = float(water.get("depth", 1400))
    end_a_z = 0.0 if "lift" in spec else -(water_depth - _HUB_CLEARANCE_M)

    corners = walk_m_profile(
        pipe_geom, pipe.bend_radius_m, config.connector_length_m, end_a_z
    )
    end_a = corners[0]
    end_b = corners[-1]

    connection = "Fixed"
    objects = {}
    if "lift" in spec:
        lift = spec["lift"]
        end_a, end_b, corners = _lift_geometry(lift, corners)
        connection = lift["vessel"]["name"]
        objects = {"vessels": [lift["vessel"]], "vessel_types": [lift["vessel_type"]]}

    # About local y, +90 degrees takes +Z to +X in the assumed M-profile.
    # OrcaFlex line data, Pre-bend: curvature is defined by section.
    turns = iter((1, 1, -1, -1, 1, 1))
    target_seg = 0.5
    section_rows = [
        [sec["line_type"], round(sec["length_m"], 6), target_seg, 0,
         next(turns) / pipe.bend_radius_m if sec["name"].endswith(" bend") else 0]
        for sec in sections
    ]

    line_properties: Dict[str, Any] = {
        "IncludeTorsion": True,
        "PreBendSpecifiedBy": "Curvature",
        "TopEnd": "End A",
        "LengthAndEndOrientations": "Explicit",
        "Representation": "Finite element",
        "DragFormulation": "Standard",
        "StaticsVIV": "None",
        "DynamicsVIV": "None",
        "WaveCalculationMethod": "Specified by environment",
        (
            "Connection, ConnectionX, ConnectionY, ConnectionZ, "
            "ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, "
            "ConnectionReleaseStage, ConnectionzRelativeTo"
        ): [
            [connection, *end_a, 0, 0, 0, None, None],
            [connection, *end_b, 0, 180, 0, None, None],
        ],
        "ConnectionxBendingStiffness, ConnectionyBendingStiffness": [
            ["Infinity", None],
            ["Infinity", None],
        ],
        "LineType, Length, TargetSegmentLength, PreBendCurvaturex, PreBendCurvaturey": section_rows,
        "ContentsMethod": "Uniform",
        "IncludeAxialContentsInertia": True,
        "ContentsDensity": 0.0,  # air-filled during installation lift
        "ContentsPressure": 0,
        "ContentsFlowRate": 0,
        "IncludedInStatics": True,
        "StaticsStep1": "Spline",
        "StaticsStep2": "Full statics",
        "StaticsSeabedFrictionPolicy": "None",
        "AsLaidTension": 0,
        "SplineOrder": 3,
        "SplineControlPointX, SplineControlPointY, SplineControlPointZ": [
            list(c) for c in corners
        ],
    }

    # Incoming clockwise bearing from north to propagation angle from +X.
    # JumperInstallationSpec.to_dict writes None for an omitted block or field.
    simulation = spec.get("simulation") or {}
    north = simulation.get("north_direction")
    north = 0.0 if north is None else validate.finite("simulation.north_direction", north)
    incoming = wave.get("direction")
    direction = (0.0 if incoming is None else
                 (north + 180 - validate.finite("wave.direction", incoming)) % 360)
    meta_in = spec.get("metadata", {})
    name = meta_in.get("name", config.name)

    return {
        "metadata": {
            "name": name,
            "description": (
                f"{meta_in.get('description', config.description)} "
                "(generated by jumper_to_modular_spec; M-profile orientation "
                + ("and rigid lift support are assumptions, see #2001)"
                   if objects else
                   "and hub clearance are assumptions pending GA verification, see #602/#480)")
            ),
            "structure": "jumper",
            "operation": "generic",
            "project": meta_in.get("project", "gom_tieback"),
        },
        "environment": {
            "water": {
                "depth": water_depth,
                "density": float(water.get("density", 1.025)),
            },
            "seabed": {
                "slope": 0,
                "stiffness": {
                    "normal": float(
                        seabed.get("stiffness", {}).get("normal", 100)
                    ),
                    "shear": float(
                        seabed.get("stiffness", {}).get(
                            "shear",
                            seabed.get("stiffness", {}).get("normal", 100),
                        )
                    ),
                },
            },
            "waves": {
                "type": "airy",
                "height": float(wave.get("significant", 0)),
                "period": float(wave.get("period", 8)),
                "direction": direction,
            },
            "current": {"direction": 0},
            "wind": {
                "speed": float(wind.get("design_speed", 0)),
                "direction": 0,
            },
        },
        "generic": {
            **objects,
            "line_types": build_line_types(
                pipe,
                connector_weight_kg=config.connector_weight_kg,
                connector_length_m=config.connector_length_m,
                buoy=results["buoyancy_module"],
                strake=results["strake_module"],
            ),
            "lines": [
                {
                    "name": f"{name}_jumper",
                    "line_type_refs": sorted(
                        {sec["line_type"] for sec in sections}
                    ),
                    "properties": line_properties,
                }
            ],
        },
        "simulation": {
            "time_step": 0.1,
            "stages": [10.0, 60.0],
            # Field contract: modular_generator/schema/simulation.py, Simulation.
            **{k: v for k, v in simulation.items() if v is not None},
        },
    }
