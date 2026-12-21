"""
Update Baltic CALM Buoy Moorings for 10m Water Depth with Proper Catenary Geometry

Anchor coordinates require a closed geometry with touchdown on the bottom
chain. The shipped pretension cannot support the suspended top chain and clump.

Configuration:
- Water depth: 10m
- Fairlead depth: -1.5m below waterline
- Top chain: 15m length (from fairlead to clump weight)
- Clump weight: 5m length segment (5 mT total mass = 1 mT/m × 5m)
- Bottom chain: 25m length (from clump weight to anchor)
- Total line length: 45m (15 + 5 + 25)

The closed-form calculation covers uniform chain. A finite clump needs a load
model before its projection and the anchor reach can be calculated.
"""

import os
import math
from pathlib import Path

# Base directory
baltic_dir = Path(__file__).parent.parent / "projects" / "modules" / "calm" / "baltic_039m" / "TEST_OPERABILITY" / "orcaflex" / "base_files"

# Mooring configuration
WATER_DEPTH = 10.0  # meters
FAIRLEAD_DEPTH = -1.5  # meters below waterline
FAIRLEAD_RADIUS = 6.0  # meters from buoy center
TOP_CHAIN_LENGTH = 15.0  # meters
CLUMP_WEIGHT_LENGTH = 5.0  # meters (5 mT total mass)
BOTTOM_CHAIN_LENGTH = 25.0  # meters
TOTAL_LINE_LENGTH = TOP_CHAIN_LENGTH + CLUMP_WEIGHT_LENGTH + BOTTOM_CHAIN_LENGTH  # 45m

# Chain properties (2.5" R4 studless chain)
CHAIN_MASS_DRY = 88.3  # kg/m in air
CHAIN_OD = 0.076  # meters (76mm)
STEEL_DENSITY = 7850  # kg/m³
WATER_DENSITY = 1025  # kg/m³

# Calculate submerged weight
chain_volume_per_meter = math.pi * (CHAIN_OD/2)**2  # Simplified as solid cylinder
submerged_weight_factor = 1 - (WATER_DENSITY / STEEL_DENSITY)
CHAIN_MASS_SUBMERGED = CHAIN_MASS_DRY * submerged_weight_factor  # kg/m in water
CHAIN_WEIGHT_SUBMERGED = CHAIN_MASS_SUBMERGED * 9.81 / 1000  # kN/m

# Clump weight properties
CLUMP_MASS = 5000  # kg (5 mT)
CLUMP_WEIGHT_SUBMERGED = CLUMP_MASS * submerged_weight_factor * 9.81 / 1000  # kN

# Mooring line azimuths (degrees)
MOORING_AZIMUTHS = [0, 60, 120, 180, 240, 300]

# Seabed elevation (small clearance)
SEABED_Z = 0.1143  # meters above seabed reference

def calculate_catenary_anchor_position(
    fairlead_depth,
    water_depth,
    top_chain_length,
    clump_length,
    bottom_chain_length,
    chain_weight_per_meter,
    clump_weight_total,
    pretension=10.0  # kN, initial tension at fairlead
):
    """Return reach, touchdown projection and straight seabed layback, in metres.

    Pretension is the total fairlead tension in kN. Only the bottom chain may
    rest on the bed. Uniform chain admits a closed-form touchdown solution.
    The finite clump is described as both a concentrated load and a weighted
    line section, so its suspended geometry requires a specified load model.
    """
    if not all(math.isfinite(value) for value in (
        fairlead_depth, water_depth, top_chain_length, clump_length,
        bottom_chain_length, chain_weight_per_meter, clump_weight_total, pretension,
    )):
        raise ValueError("Catenary inputs must be finite")
    drop = water_depth + fairlead_depth
    if drop <= 0 or chain_weight_per_meter <= 0 or pretension <= 0:
        raise ValueError("Drop, chain weight per metre and pretension must be positive")
    if min(top_chain_length, clump_length, bottom_chain_length, clump_weight_total) < 0:
        raise ValueError("Segment lengths and clump weight must be nonnegative")

    minimum_vertical_load = top_chain_length * chain_weight_per_meter + clump_weight_total
    if pretension < minimum_vertical_load:
        raise ValueError(
            f"Fairlead pretension {pretension:g} kN cannot support the suspended "
            f"top chain and clump ({minimum_vertical_load:g} kN)"
        )
    if clump_length or clump_weight_total:
        raise ValueError("A clump load model is required for segmented closure")

    # At horizontal touchdown T_fairlead - H = w * drop and S² = drop * (drop + 2H/w).
    horizontal_tension = pretension - chain_weight_per_meter * drop
    if horizontal_tension <= 0:
        # At H = 0 the chain hangs vertically and the grounded part carries no tension.
        raise ValueError("Fairlead pretension is insufficient for the vertical drop")
    a = horizontal_tension / chain_weight_per_meter
    suspended = math.sqrt(drop * (drop + 2 * a))
    suspended_bottom = suspended - top_chain_length
    roundoff = 1e-9 * max(suspended, top_chain_length, bottom_chain_length)
    if not -roundoff <= suspended_bottom <= bottom_chain_length + roundoff:
        raise ValueError("Touchdown lies outside the available bottom chain")
    suspended_bottom = min(max(suspended_bottom, 0.0), bottom_chain_length)
    touchdown = a * math.asinh(suspended / a)
    layback = bottom_chain_length - suspended_bottom
    return touchdown + layback, touchdown, layback


def generate_mooring_line_yaml(line_number, azimuth_deg, horizontal_offset):
    """Generate YAML configuration for a single mooring line."""

    # Calculate fairlead position on buoy
    azimuth_rad = math.radians(azimuth_deg)
    fairlead_x = FAIRLEAD_RADIUS * math.cos(azimuth_rad)
    fairlead_y = FAIRLEAD_RADIUS * math.sin(azimuth_rad)

    # Calculate anchor position
    anchor_x = fairlead_x + horizontal_offset * math.cos(azimuth_rad)
    anchor_y = fairlead_y + horizontal_offset * math.sin(azimuth_rad)

    # Lay azimuth (opposite direction for catenary laying)
    lay_azimuth = (azimuth_deg + 180) % 360

    yaml_content = f"""New: Mooring{line_number}
Mooring{line_number}:
    IncludeTorsion: No
    TopEnd: End A
    LengthAndEndOrientations: Explicit
    Representation: Finite element
    PyModel: (none)
    PreBendSpecifiedBy: Curvature
    DragFormulation: Standard
    StaticsVIV: None
    DynamicsVIV: None
    WaveCalculationMethod: Specified by environment
    # End connections
    Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo:
      - [CALMBase, {fairlead_x:.6f}, {fairlead_y:.6f}, {FAIRLEAD_DEPTH}, {azimuth_deg}, 180, 0, ~]
      - [Anchored, {anchor_x:.6f}, {anchor_y:.6f}, {SEABED_Z}, {azimuth_deg}, 90, 0, ~]
    # End connection stiffness
    ConnectionxBendingStiffness, ConnectionyBendingStiffness:
      - [0, ~]
      - [0, ~]
    # Feeding
    ConnectionInitialArclength, ConnectionPayoutRate, ConnectionShortestViableSegmentFactor, ConnectionApplyRamp, ConnectionUseSmoothGrowth:
      - [~, 0, 0.001]
      - [~, 0, 0.001]
    # Sections - Top chain, Clump weight, Bottom chain
    LineType, Length, TargetSegmentLength:
      - [2p5inChain, {TOP_CHAIN_LENGTH}, 5]
      - [ClumpWeight, {CLUMP_WEIGHT_LENGTH}, 5]
      - [2p5inChain, {BOTTOM_CHAIN_LENGTH}, 5]
    # Seabed
    DecoupleLateralAndAxialSeabedFriction: No
    CoveredSectionsWarnIfLineLeavesCover: Yes
    # Contents
    ContentsMethod: Uniform
    IncludeAxialContentsInertia: Yes
    ContentsDensity: 0
    ContentsTemperature: ~
    ContentsPressureRefZ: ~
    ContentsPressure: 0
    ContentsFlowRate: 0
    # Statics
    IncludedInStatics: Yes
    StaticsStep1: Catenary
    StaticsStep2: None
    StaticsSeabedFrictionPolicy: As laid
    LayAzimuth: {lay_azimuth}
    AsLaidTension: 0
    # Drawing
    DrawNodesAsDiscs: No
    DrawShadedNodesAsSpheres: Yes
    ContactPen: [5, Solid, White]
"""
    return yaml_content


def update_mooring_lines():
    """Update mooring line configurations with proper catenary anchor positions."""

    print("=" * 80)
    print("Baltic CALM Buoy - 10m Water Depth Catenary Configuration")
    print("=" * 80)
    print(f"Water depth: {WATER_DEPTH}m")
    print(f"Fairlead depth: {FAIRLEAD_DEPTH}m below waterline")
    vertical_drop = WATER_DEPTH + FAIRLEAD_DEPTH
    print(f"Vertical drop: {vertical_drop:.1f}m")
    print(f"Top chain length: {TOP_CHAIN_LENGTH}m")
    print(f"Clump weight segment: {CLUMP_WEIGHT_LENGTH}m (5 mT total)")
    print(f"Bottom chain length: {BOTTOM_CHAIN_LENGTH}m")
    print(f"Total line length: {TOTAL_LINE_LENGTH}m")
    print("-" * 80)
    print(f"Chain submerged weight: {CHAIN_WEIGHT_SUBMERGED:.4f} kN/m")
    print(f"Clump submerged weight: {CLUMP_WEIGHT_SUBMERGED:.2f} kN")
    print("=" * 80)

    # Calculate anchor position using catenary equations
    horizontal_offset, touchdown_pt, seabed_layback = calculate_catenary_anchor_position(
        FAIRLEAD_DEPTH,
        WATER_DEPTH,
        TOP_CHAIN_LENGTH,
        CLUMP_WEIGHT_LENGTH,
        BOTTOM_CHAIN_LENGTH,
        CHAIN_WEIGHT_SUBMERGED,
        CLUMP_WEIGHT_SUBMERGED,
        pretension=10.0
    )

    print(f"\nCatenary Analysis Results:")
    print(f"  Scope ratio: {TOTAL_LINE_LENGTH / vertical_drop:.2f}:1")
    print(f"  Horizontal offset (fairlead to anchor): {horizontal_offset:.2f}m")
    print(f"  Touchdown point (fairlead to touchdown): {touchdown_pt:.2f}m")
    print(f"  Seabed layback: {seabed_layback:.2f}m")
    print(f"  Anchor radius from buoy center: {FAIRLEAD_RADIUS + horizontal_offset:.2f}m")
    print("=" * 80)

    # Generate YAML for all 6 mooring lines
    all_moorings_yaml = []

    for i, azimuth in enumerate(MOORING_AZIMUTHS, start=1):
        mooring_yaml = generate_mooring_line_yaml(i, azimuth, horizontal_offset)
        all_moorings_yaml.append(mooring_yaml)

        # Calculate anchor position for display
        azimuth_rad = math.radians(azimuth)
        fairlead_x = FAIRLEAD_RADIUS * math.cos(azimuth_rad)
        fairlead_y = FAIRLEAD_RADIUS * math.sin(azimuth_rad)
        anchor_x = fairlead_x + horizontal_offset * math.cos(azimuth_rad)
        anchor_y = fairlead_y + horizontal_offset * math.sin(azimuth_rad)
        anchor_radius = math.sqrt(anchor_x**2 + anchor_y**2)

        print(f"Mooring{i} ({azimuth:3d}°): Anchor at ({anchor_x:7.2f}, {anchor_y:7.2f}) - Radius: {anchor_radius:.2f}m")

    # Add load hose, hawser, and pivot lines (unchanged)
    loadhose_hawser_yaml = """New: Loadhose
Loadhose:
    IncludeTorsion: No
    TopEnd: End A
    LengthAndEndOrientations: Explicit
    Representation: Finite element
    PyModel: (none)
    PreBendSpecifiedBy: Curvature
    DragFormulation: Standard
    StaticsVIV: None
    DynamicsVIV: None
    WaveCalculationMethod: Specified by environment
    # End connections
    Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo:
      - [Vessel1, 45, 5, 7, 30, 165, 0, ~]
      - [CALMTop, -3.201296069889044, 4.320710529453033, 0.5, 315, 30.00000000000001, 0, ~]
    # End connection stiffness
    ConnectionxBendingStiffness, ConnectionyBendingStiffness:
      - [Infinity, ~]
      - [Infinity, ~]
    # Feeding
    ConnectionInitialArclength, ConnectionPayoutRate, ConnectionShortestViableSegmentFactor, ConnectionApplyRamp, ConnectionUseSmoothGrowth:
      - [~, 0, 0.001]
      - [~, 0, 0.001]
    # Sections
    LineType, Length, TargetSegmentLength:
      - [Hose, 40, 0.5]
      - [Hose, 60, 2]
      - [Hose, 20, 0.5]
    # Seabed
    DecoupleLateralAndAxialSeabedFriction: No
    CoveredSectionsWarnIfLineLeavesCover: Yes
    # Contents
    ContentsMethod: Uniform
    IncludeAxialContentsInertia: Yes
    ContentsDensity: 1
    ContentsTemperature: ~
    ContentsPressureRefZ: ~
    ContentsPressure: 0
    ContentsFlowRate: 0
    # Statics
    IncludedInStatics: Yes
    StaticsStep1: Catenary
    StaticsStep2: None
    StaticsSeabedFrictionPolicy: None
    # Drawing
    DrawNodesAsDiscs: No
    DrawShadedNodesAsSpheres: Yes
    ContactPen: [5, Solid, White]
New: Hawser
Hawser:
    IncludeTorsion: No
    TopEnd: End A
    LengthAndEndOrientations: Explicit
    Representation: Finite element
    PyModel: (none)
    PreBendSpecifiedBy: Curvature
    DragFormulation: Standard
    StaticsVIV: None
    DynamicsVIV: None
    WaveCalculationMethod: Specified by environment
    # End connections
    Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo:
      - [CALMTop, -4.507972599671972, 3.120780440136267, 1.1928223140903764, 125.00000000000001, 90, 0, ~]
      - [Vessel1, 50, 0, 7, 180, 90, 0, ~]
    # End connection stiffness
    ConnectionxBendingStiffness, ConnectionyBendingStiffness:
      - [0, ~]
      - [0, ~]
    # Feeding
    ConnectionInitialArclength, ConnectionPayoutRate, ConnectionShortestViableSegmentFactor, ConnectionApplyRamp, ConnectionUseSmoothGrowth:
      - [~, 0, 0.001]
      - [~, 0, 0.001]
    # Sections
    LineType, Length, TargetSegmentLength:
      - [HawserLine, 90, 5]
    # Seabed
    DecoupleLateralAndAxialSeabedFriction: No
    CoveredSectionsWarnIfLineLeavesCover: Yes
    # Contents
    ContentsMethod: Uniform
    IncludeAxialContentsInertia: Yes
    ContentsDensity: 0
    ContentsTemperature: ~
    ContentsPressureRefZ: ~
    ContentsPressure: 0
    ContentsFlowRate: 0
    # Statics
    IncludedInStatics: Yes
    StaticsStep1: Catenary
    StaticsStep2: Full statics
    StaticsSeabedFrictionPolicy: None
    # Drawing
    DrawNodesAsDiscs: No
    DrawShadedNodesAsSpheres: Yes
    ContactPen: [5, Solid, White]
New: Pivot1
Pivot1:
    IncludeTorsion: No
    TopEnd: End A
    LengthAndEndOrientations: Explicit
    Representation: Finite element
    PyModel: (none)
    PreBendSpecifiedBy: Curvature
    DragFormulation: Standard
    StaticsVIV: None
    DynamicsVIV: None
    WaveCalculationMethod: Specified by environment
    # End connections
    Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo:
      - [CALMTop, 0, 0, 0, 0, 180, 0, ~]
      - [CALMBase, 0, 0, 0.7946049904251593, 0, 180, 0, ~]
    # End connection stiffness
    ConnectionxBendingStiffness, ConnectionyBendingStiffness:
      - [Infinity, ~]
      - [Infinity, ~]
    # Feeding
    ConnectionInitialArclength, ConnectionPayoutRate, ConnectionShortestViableSegmentFactor, ConnectionApplyRamp, ConnectionUseSmoothGrowth:
      - [~, 0, 0.001]
      - [~, 0, 0.001]
    # Sections
    Sections:
      - LineType: Pivot
        Length: 0.99
        NumberOfSegments: 1
        DisturbanceVessel: (none)
    # Seabed
    DecoupleLateralAndAxialSeabedFriction: No
    CoveredSectionsWarnIfLineLeavesCover: Yes
    # Contents
    ContentsMethod: Uniform
    IncludeAxialContentsInertia: Yes
    ContentsDensity: 0
    ContentsTemperature: ~
    ContentsPressureRefZ: ~
    ContentsPressure: 0
    ContentsFlowRate: 0
    # Statics
    IncludedInStatics: Yes
    StaticsStep1: Catenary
    StaticsStep2: Full statics
    StaticsSeabedFrictionPolicy: None
    # Drawing
    Hidden: Yes
    DrawNodesAsDiscs: No
    DrawShadedNodesAsSpheres: Yes
New: Pivot2
Pivot2:
    IncludeTorsion: No
    TopEnd: End A
    LengthAndEndOrientations: Explicit
    Representation: Finite element
    PyModel: (none)
    PreBendSpecifiedBy: Curvature
    DragFormulation: Standard
    StaticsVIV: None
    DynamicsVIV: None
    WaveCalculationMethod: Specified by environment
    # End connections
    Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo:
      - [CALMBase, 0, 0, 3.7946049904251593, 0, 180, 0, ~]
      - [CALMTop, 0, 0, 1, 0, 180, 0, ~]
    # End connection stiffness
    ConnectionxBendingStiffness, ConnectionyBendingStiffness:
      - [Infinity, ~]
      - [Infinity, ~]
    # Feeding
    ConnectionInitialArclength, ConnectionPayoutRate, ConnectionShortestViableSegmentFactor, ConnectionApplyRamp, ConnectionUseSmoothGrowth:
      - [~, 0, 0.001]
      - [~, 0, 0.001]
    # Sections
    Sections:
      - LineType: Pivot
        Length: 0.99
        NumberOfSegments: 1
        DisturbanceVessel: (none)
    # Seabed
    DecoupleLateralAndAxialSeabedFriction: No
    CoveredSectionsWarnIfLineLeavesCover: Yes
    # Contents
    ContentsMethod: Uniform
    IncludeAxialContentsInertia: Yes
    ContentsDensity: 0
    ContentsTemperature: ~
    ContentsPressureRefZ: ~
    ContentsPressure: 0
    ContentsFlowRate: 0
    # Statics
    IncludedInStatics: Yes
    StaticsStep1: Catenary
    StaticsStep2: Full statics
    StaticsSeabedFrictionPolicy: None
    # Drawing
    Hidden: Yes
    DrawNodesAsDiscs: No
    DrawShadedNodesAsSpheres: Yes
"""

    # Combine all content
    full_yaml_content = "\n".join(all_moorings_yaml) + loadhose_hawser_yaml

    # Write to _07_lines*.yml files only (not 05_lines*.yml)
    files_updated = []

    for filename in ["_07_lines.yml", "_07_lines_discretised.yml"]:
        filepath = baltic_dir / filename
        with open(filepath, 'w') as f:
            f.write(full_yaml_content)
        files_updated.append(filename)
        print(f"\n[OK] Updated: {filename}")

    print("\n" + "=" * 80)
    print("Summary:")
    print(f"  Files updated: {len(files_updated)} (_07_lines*.yml only)")
    print(f"  Mooring lines: 6 radial lines")
    print(f"  Anchor radius: {FAIRLEAD_RADIUS + horizontal_offset:.2f}m from buoy center")
    print(f"  Horizontal offset: {horizontal_offset:.2f}m from fairlead")
    print(f"  Seabed layback: {seabed_layback:.2f}m per line")
    print(f"  Configuration: Proper catenary geometry for 10m water depth")
    print(f"  Note: 05_lines*.yml files are NOT modified (remain unchanged)")
    print("=" * 80)

if __name__ == "__main__":
    update_mooring_lines()
