"""Box barge shell model for CalculiX and MYSTRAN from the slice 1 inputs (#9477, slice 2).

The hull is a closed rectangular box of S4 shells on the plate midlines:
deck at ``depth_m``, bottom at the keel, two sides and two end bulkheads.
Deck and bottom longitudinals can be given as flat bars
(``FlatBarLongitudinal``). Each is a line of two-node beams (CalculiX B31 with
a RECT section, MYSTRAN CBAR with a PBAR) along one ring node of its plate,
from x = 0 to x = L. The bar is concentric with the plate midline: its centroid
is at the plate's height, not half its web height off it. The hull girder
section in ``model.section`` adds the bars the same way, so the finite-element
model and the slice 1 section carry the same area and inertia. Side
longitudinals (``SideFlatBarLongitudinal``) run along a side ring node at
height ``z_m`` with the web horizontal, normal to the side plate: the beam
orientation is global y, and the section adds the web as a horizontal element
(own inertia h t^3 / 12). Transverse frames (``FlatBarTransverseFrame``) are
closed rings of two-node beams on the ring nodes of one station, one beam per
ring segment, web normal to its plate: vertical on deck and bottom (beam
orientation global z, set ``FRAMEn_DB``), horizontal on the sides (global y,
set ``FRAMEn_SIDES``). Frames are not continuous along the length, so the hull
girder section leaves them out. By default every member is concentric with
the plate midline.

With ``offset_longitudinals`` the longitudinals sit against the plate face,
web pointing inward: the bar axis is half the plate thickness plus half the
web height from the plate midline, and the nodes stay on the midline. The
CalculiX deck carries this as OFFSET1 on each bar's *BEAM SECTION (CalculiX
2.22 manual, 7.3: 0.5 puts the reference line on the positive surface of the
beam), in web heights: 0.5 + t_plate / (2 h), positive on deck and starboard,
negative on bottom and port, where the 1-direction points from the web to the
plate or away from it. The hull girder section moves each deck and bottom bar
centroid the same way; a side bar moves across, so its height stays.

With ``offset_frames`` the frame webs sit against the plate face in the same
way. Each ring is then split into four sets by plate, ``FRAMEn_DECK``,
``FRAMEn_BOTTOM``, ``FRAMEn_STBD`` and ``FRAMEn_PORT``, because OFFSET1 is one
value per *BEAM SECTION and its sign follows the plate: 0.5 + t_plate / (2 h)
on deck and starboard, the negative on bottom and port. At the four hull
corners the offset deck or bottom web and the offset side web overlap by
about half a web height; the model does not trim them. A model with both
longitudinals and frames takes one convention: both offset or neither, and
a mix is refused. The MYSTRAN deck refuses any offset member because MYSTRAN
does not support CBAR offsets (MYSTRAN ``dev_docs/bdf_card_compatibility.md``,
CBAR row; MYSTRAN issue 42).

Loads are the net weight minus buoyancy of the ``LoadStrip`` list used by
``still_water_from_strips`` (Barrass and Derrett, 6th ed., ch. 51). Each
interval between stations lies inside one strip, so its uniform net load is
lumped half to each end station. The lumped loads then give, at every
station, the same cut moment as the strip integration (hogging positive).
Each station's load is spread over its bottom nodes by the trapezoid rule.

Supports are six single degrees of freedom on unloaded deck nodes (3-2-1):
the loads balance, so the reactions should be near zero. ``SUP_A`` and
``SUP_B`` sit at the deck corners at x = 0 and ``SUP_C`` at the port deck
corner at x = L, so vertical deflection is relative to the ends.

``write_box_barge_inp`` writes the CalculiX input and ``write_box_barge_bdf``
the same model as a MYSTRAN deck (CQUAD4 shells, one PSHELL per plate).

This module writes the input and reads back one result:
``side_shell_deflection_m`` gives the midship hull girder deflection from the
solved nodal displacements. ``scripts/reusable/run_box_barge_calculix.py``
runs CalculiX and compares that deflection and the support reactions with
slice 1. The moment, shear and deck stress comparison and the MYSTRAN runs
are not established by this module.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from math import isfinite
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import finite_values
from digitalmodel.solvers.calculix.inp_writer import INPWriter
from digitalmodel.solvers.mystran.bdf_writer import BDFWriter

from .hull_girder_screening import (
    G_M_S2,
    LoadStrip,
    SectionElement,
    section_properties,
    still_water_from_strips,
)

PLATES = ("DECK", "BOTTOM", "SIDES", "ENDS")
LONGITUDINAL_PLATES = ("DECK", "BOTTOM")
SIDE_LONGITUDINAL_SIDES = ("PORT", "STARBOARD")


def flat_bar_torsion_constant(height_m: float, thickness_m: float) -> float:
    """Saint-Venant torsion constant K (m^4) of a solid rectangle.

    K = a b^3 [16/3 - 3.36 (b/a)(1 - b^4 / (12 a^4))] with a >= b the half
    sides (Roark's Formulas for Stress and Strain, 7th ed., Table 20, case 4).
    The same K is written to the MYSTRAN PBAR; CalculiX derives its own RECT
    section constants.
    """
    a, b = max(height_m, thickness_m) / 2, min(height_m, thickness_m) / 2
    return a * b**3 * (16 / 3 - 3.36 * (b / a) * (1 - b**4 / (12 * a**4)))


def flat_bar_stress_points(height_m: float, thickness_m: float) -> tuple[tuple[float, float], ...]:
    """PBAR stress recovery points C, D, E, F at the four corners, element (y, z) in m.

    Element y lies along the web height and element z across the web
    thickness: with orientation (0, 0, 1) for deck and bottom bars element z is
    global -y; with (0, 1, 0) for side bars it is global z.
    """
    y, z = height_m / 2, thickness_m / 2
    return ((y, z), (y, -z), (-y, -z), (-y, z))


@dataclass(frozen=True)
class FlatBarLongitudinal:
    """A flat-bar longitudinal on the deck or bottom at ``y_m`` (m, centreline 0).

    ``height_m`` is the web height (vertical), ``thickness_m`` the web
    thickness. The position must fall on a ring node of the mesh.
    """

    plate: str
    y_m: float
    height_m: float
    thickness_m: float

    orientation = (0.0, 0.0, 1.0)  # beam 1-direction / CBAR v: global z, the web height

    def check(self, breadth_m: float, depth_m: float) -> None:
        if self.plate not in LONGITUDINAL_PLATES:
            raise ValueError(f"longitudinal plate must be one of {LONGITUDINAL_PLATES}")
        if not all(isfinite(v) for v in (self.y_m, self.height_m, self.thickness_m)):
            raise ValueError("longitudinal position and size must be finite")
        if not (self.height_m > 0 and self.thickness_m > 0):
            raise ValueError("longitudinal height and thickness must be positive")
        if not abs(self.y_m) < breadth_m / 2:
            raise ValueError("a longitudinal must lie inside the breadth, off the side shell")


@dataclass(frozen=True)
class SideFlatBarLongitudinal:
    """A flat-bar longitudinal on the port or starboard side at ``z_m`` (m above the keel).

    ``height_m`` is the web height, horizontal and normal to the side plate;
    ``thickness_m`` the web thickness. The position must fall on a side ring
    node of the mesh, off the deck and bottom corners.
    """

    side: str
    z_m: float
    height_m: float
    thickness_m: float

    orientation = (0.0, 1.0, 0.0)  # beam 1-direction / CBAR v: global y, the web height

    def check(self, breadth_m: float, depth_m: float) -> None:
        if self.side not in SIDE_LONGITUDINAL_SIDES:
            raise ValueError(f"side longitudinal side must be one of {SIDE_LONGITUDINAL_SIDES}")
        if not all(isfinite(v) for v in (self.z_m, self.height_m, self.thickness_m)):
            raise ValueError("side longitudinal position and size must be finite")
        if not (self.height_m > 0 and self.thickness_m > 0):
            raise ValueError("side longitudinal height and thickness must be positive")
        if not 0 < self.z_m < depth_m:
            raise ValueError("a side longitudinal must lie between the bottom and the deck")
        if not self.height_m < breadth_m / 2:
            raise ValueError("a side longitudinal web must be shorter than half the breadth")


@dataclass(frozen=True)
class FlatBarTransverseFrame:
    """A flat-bar ring frame at ``x_m`` (m from the aft end) round deck, sides and bottom.

    ``height_m`` is the web height, normal to each plate and inward;
    ``thickness_m`` the web thickness. The position must be a station of the
    mesh, between the end bulkheads.
    """

    x_m: float
    height_m: float
    thickness_m: float

    def check(self, length_m: float, breadth_m: float, depth_m: float) -> None:
        if not all(isfinite(v) for v in (self.x_m, self.height_m, self.thickness_m)):
            raise ValueError("frame position and size must be finite")
        if not (self.height_m > 0 and self.thickness_m > 0):
            raise ValueError("frame height and thickness must be positive")
        if not 0 < self.x_m < length_m:
            raise ValueError("a frame must lie between the end bulkheads")
        if not self.height_m < min(breadth_m, depth_m) / 2:
            raise ValueError("a frame web must be shorter than half the breadth and half the depth")


@dataclass(frozen=True)
class BoxBargeShellInput:
    """Box dimensions (m), plate thicknesses (m), steel and net load strips (t/m)."""

    length_m: float
    breadth_m: float
    depth_m: float
    deck_thickness_m: float
    bottom_thickness_m: float
    side_thickness_m: float
    end_bulkhead_thickness_m: float
    youngs_modulus_pa: float
    poissons_ratio: float
    strips: tuple[LoadStrip, ...]
    longitudinals: tuple[FlatBarLongitudinal | SideFlatBarLongitudinal, ...] = ()
    frames: tuple[FlatBarTransverseFrame, ...] = ()
    offset_longitudinals: bool = False
    offset_frames: bool = False

    def __post_init__(self) -> None:
        positive = (
            self.length_m, self.breadth_m, self.depth_m, self.deck_thickness_m,
            self.bottom_thickness_m, self.side_thickness_m,
            self.end_bulkhead_thickness_m, self.youngs_modulus_pa,
        )
        if not all(isfinite(v) and v > 0 for v in positive):
            raise ValueError("dimensions, thicknesses and E must be finite and positive")
        if not (isfinite(self.poissons_ratio) and 0 <= self.poissons_ratio < 0.5):
            raise ValueError("Poisson's ratio must be in [0, 0.5)")
        if not self.strips:
            raise ValueError("at least one load strip is required")
        if not np.isclose(self.strips[-1].x_end_m, self.length_m, rtol=0, atol=1e-9):
            raise ValueError("the last strip must end at the barge length")
        for bar in self.longitudinals:
            bar.check(self.breadth_m, self.depth_m)
        for frame in self.frames:
            frame.check(self.length_m, self.breadth_m, self.depth_m)
        if type(self.offset_longitudinals) is not bool:
            raise ValueError("offset_longitudinals must be True or False")
        if type(self.offset_frames) is not bool:
            raise ValueError("offset_frames must be True or False")
        if self.offset_frames and not self.frames:
            raise ValueError("offset_frames needs at least one frame")
        if self.longitudinals and self.frames and (
                self.offset_longitudinals != self.offset_frames):
            raise ValueError(
                "a mix of offset and concentric members is refused: set offset_longitudinals "
                "and offset_frames alike when the model has longitudinals and frames"
            )


@dataclass
class BoxBargeShellModel:
    """Mesh, sets, nodal loads and pre-solve checks of one box barge model."""

    barge: BoxBargeShellInput
    nodes: np.ndarray                      # (n, 3) x, y, z in m
    connectivity: np.ndarray               # (m, 4) 0-based S4 rows
    element_sets: dict[str, list[int]]     # plate name -> 0-based element ids
    station_x_m: np.ndarray
    station_moment_t_m: np.ndarray         # cut moment of the nodal loads
    nodal_force_z_n: np.ndarray            # vertical load per node, N (up +)
    supports: list[tuple[str, int, tuple[int, ...]]]
    section: dict
    load_balance: dict = field(default_factory=dict)
    beam_connectivity: np.ndarray = field(
        default_factory=lambda: np.zeros((0, 2), dtype=int))   # (k, 2) 0-based
    beam_sets: dict[str, list[int]] = field(default_factory=dict)  # set name -> beam rows
    # set name -> (web height m, web thickness m, beam 1-direction), in writing order
    beam_sections: dict[str, tuple[float, float, tuple[float, float, float]]] = field(
        default_factory=dict)
    # set name -> CalculiX OFFSET1 in web heights; empty for a concentric model
    beam_offsets: dict[str, float] = field(default_factory=dict)


def longitudinal_offset(barge: BoxBargeShellInput,
                        bar: FlatBarLongitudinal | SideFlatBarLongitudinal) -> float:
    """OFFSET1 of a bar against its plate face: the plate midline from the bar axis, in web heights.

    Signed along the bar's 1-direction (global z for deck and bottom bars,
    global y for side bars): the web points away from the plate, inward.
    """
    if isinstance(bar, SideFlatBarLongitudinal):
        t_plate, sign = barge.side_thickness_m, 1.0 if bar.side == "STARBOARD" else -1.0
    elif bar.plate == "DECK":
        t_plate, sign = barge.deck_thickness_m, 1.0
    else:
        t_plate, sign = barge.bottom_thickness_m, -1.0
    return sign * (0.5 + t_plate / (2.0 * bar.height_m))


def frame_offset(barge: BoxBargeShellInput, frame: FlatBarTransverseFrame,
                 part: str) -> float:
    """OFFSET1 of a frame web against the plate ``part`` (DECK, BOTTOM, STBD or PORT).

    Same convention as ``longitudinal_offset``: the plate midline from the web
    axis in web heights, along global z on deck and bottom and global y on the
    sides; positive on deck and starboard, negative on bottom and port.
    """
    t_plate, sign = {
        "DECK": (barge.deck_thickness_m, 1.0),
        "BOTTOM": (barge.bottom_thickness_m, -1.0),
        "STBD": (barge.side_thickness_m, 1.0),
        "PORT": (barge.side_thickness_m, -1.0),
    }[part]
    return sign * (0.5 + t_plate / (2.0 * frame.height_m))


def _stations(length: float, strips, n_x: int) -> np.ndarray:
    grid = np.linspace(0.0, length, n_x + 1)
    ends = np.array([0.0] + [s.x_end_m for s in strips])
    x = np.unique(np.concatenate([grid, ends]))
    keep = np.concatenate([[True], np.diff(x) > 1e-9 * length])
    return x[keep]


def _ring(breadth: float, depth: float, n_y: int, n_z: int):
    """Section points anticlockwise from the port bottom corner, with plate tags."""
    half = breadth / 2
    points, tags = [], []
    for k in range(n_y):  # bottom, port to starboard
        points.append((-half + breadth * k / n_y, 0.0))
        tags.append("BOTTOM")
    for k in range(n_z):  # starboard side, up
        points.append((half, depth * k / n_z))
        tags.append("SIDES")
    for k in range(n_y):  # deck, starboard to port
        points.append((half - breadth * k / n_y, depth))
        tags.append("DECK")
    for k in range(n_z):  # port side, down
        points.append((-half, depth - depth * k / n_z))
        tags.append("SIDES")
    return np.array(points), tags  # tag i is the segment from point i to i + 1


def build_box_barge_shell_model(
    barge: BoxBargeShellInput, n_x: int, n_y: int, n_z: int
) -> BoxBargeShellModel:
    """Mesh the box with about ``n_x`` lengthwise, ``n_y`` across, ``n_z`` up.

    Strip ends are always stations, so the station count can exceed n_x + 1.
    """
    for n in (n_x, n_y, n_z):
        if type(n) is not int or n < 1:
            raise ValueError("mesh divisions must be positive integers")
    if n_y < 2:
        raise ValueError("n_y must be at least 2 so the bottom has interior nodes")
    sw = still_water_from_strips(barge.strips)  # refuses unbalanced strips

    length, breadth, depth = barge.length_m, barge.breadth_m, barge.depth_m
    x = _stations(length, barge.strips, n_x)
    ring, tags = _ring(breadth, depth, n_y, n_z)
    n_ring, n_st = len(ring), len(x)

    nodes = [(xi, y, z) for xi in x for y, z in ring]
    conn, sets = [], {p: [] for p in PLATES}

    def rid(i: int, j: int) -> int:
        return i * n_ring + j % n_ring

    for i in range(n_st - 1):
        for j in range(n_ring):
            sets[tags[j]].append(len(conn))
            conn.append((rid(i, j), rid(i + 1, j), rid(i + 1, j + 1), rid(i, j + 1)))

    # End bulkheads: a (n_y + 1) x (n_z + 1) grid whose edge nodes are ring nodes.
    def ring_index(a: int, b: int) -> int | None:
        if b == 0:
            return a                                  # bottom
        if a == n_y:
            return n_y + b                            # starboard side
        if b == n_z:
            return n_y + n_z + (n_y - a)              # deck
        if a == 0:
            return (2 * n_y + n_z + (n_z - b)) % n_ring  # port side
        return None

    for i, sign in ((0, -1.0), (n_st - 1, 1.0)):
        grid = {}
        for a in range(n_y + 1):
            for b in range(n_z + 1):
                r = ring_index(a, b)
                if r is None:
                    grid[a, b] = len(nodes)
                    nodes.append((x[i], -breadth / 2 + breadth * a / n_y, depth * b / n_z))
                else:
                    grid[a, b] = rid(i, r)
        for a in range(n_y):
            for b in range(n_z):
                quad = (grid[a, b], grid[a + 1, b], grid[a + 1, b + 1], grid[a, b + 1])
                # Outward normal: -x at the aft end, +x at the fore end.
                sets["ENDS"].append(len(conn))
                conn.append(quad if sign < 0 else quad[::-1])

    nodes_arr = np.array(nodes, dtype=float)

    # Longitudinals: one beam per station interval along the bar's ring node.
    beams, beam_sets, beam_sections, beam_offsets = [], {}, {}, {}
    for k, bar in enumerate(barge.longitudinals):
        if isinstance(bar, SideFlatBarLongitudinal):
            b = bar.z_m * n_z / depth
            if abs(b - round(b)) > 1e-9 * n_z:
                raise ValueError(
                    f"longitudinal {k + 1} at z = {bar.z_m} m is not on a ring node: "
                    f"the side nodes are {depth / n_z} m apart"
                )
            r = ring_index(n_y if bar.side == "STARBOARD" else 0, int(round(b)))
        else:
            a = (bar.y_m + breadth / 2) * n_y / breadth
            if abs(a - round(a)) > 1e-9 * n_y:
                raise ValueError(
                    f"longitudinal {k + 1} at y = {bar.y_m} m is not on a ring node: "
                    f"the {bar.plate.lower()} nodes are {breadth / n_y} m apart"
                )
            a = int(round(a))
            r = a if bar.plate == "BOTTOM" else n_y + n_z + (n_y - a)
        beam_sets[f"LONG{k + 1}"] = list(range(len(beams), len(beams) + n_st - 1))
        beam_sections[f"LONG{k + 1}"] = (bar.height_m, bar.thickness_m, bar.orientation)
        if barge.offset_longitudinals:
            beam_offsets[f"LONG{k + 1}"] = longitudinal_offset(barge, bar)
        beams.extend((rid(i, r), rid(i + 1, r)) for i in range(n_st - 1))

    # Transverse frames: one beam per ring segment at the frame's station.
    for k, frame in enumerate(barge.frames):
        at = np.flatnonzero(np.abs(x - frame.x_m) <= 1e-9 * length)
        if len(at) != 1:
            raise ValueError(
                f"frame {k + 1} at x = {frame.x_m} m is not on a station: the stations "
                f"are at {', '.join(f'{v:g}' for v in x)} m"
            )
        i = int(at[0])
        if barge.offset_frames:  # one set per plate: OFFSET1 changes sign round the ring
            parts = (("BOTTOM", range(0, n_y), (0.0, 0.0, 1.0)),
                     ("STBD", range(n_y, n_y + n_z), (0.0, 1.0, 0.0)),
                     ("DECK", range(n_y + n_z, 2 * n_y + n_z), (0.0, 0.0, 1.0)),
                     ("PORT", range(2 * n_y + n_z, n_ring), (0.0, 1.0, 0.0)))
        else:
            parts = (("DB", [j for j in range(n_ring) if tags[j] != "SIDES"], (0.0, 0.0, 1.0)),
                     ("SIDES", [j for j in range(n_ring) if tags[j] == "SIDES"],
                      (0.0, 1.0, 0.0)))
        for part, segs, orientation in parts:
            name = f"FRAME{k + 1}_{part}"
            segs = list(segs)
            beam_sets[name] = list(range(len(beams), len(beams) + len(segs)))
            beam_sections[name] = (frame.height_m, frame.thickness_m, orientation)
            if barge.offset_frames:
                beam_offsets[name] = frame_offset(barge, frame, part)
            beams.extend((rid(i, j), rid(i, j + 1)) for j in segs)

    # Net load per station (t), half of each interval to each end station.
    net = np.zeros(n_st)
    k = 0
    for i in range(n_st - 1):
        mid = 0.5 * (x[i] + x[i + 1])
        while barge.strips[k].x_end_m < mid:
            k += 1
        strip = barge.strips[k]
        lump = 0.5 * (strip.weight_t_per_m - strip.buoyancy_t_per_m) * (x[i + 1] - x[i])
        net[i] += lump
        net[i + 1] += lump
    moment = np.array([np.sum(net[:i] * (x[i] - x[:i])) for i in range(n_st)])

    force = np.zeros(len(nodes_arr))
    share = np.full(n_y + 1, 1.0 / n_y)
    share[[0, -1]] = 0.5 / n_y
    for i in range(n_st):
        for a in range(n_y + 1):
            force[rid(i, a)] -= net[i] * share[a] * 1000.0 * G_M_S2

    displacement_n = sw.displacement_t * 1000.0 * G_M_S2
    balance = {
        "force_fraction": abs(force.sum()) / displacement_n,
        "moment_fraction": abs((force * nodes_arr[:, 0]).sum()) / (displacement_n * length),
    }

    deck_port_0 = rid(0, n_y + n_z + n_y)
    deck_stbd_0 = rid(0, n_y + n_z)
    deck_port_l = rid(n_st - 1, n_y + n_z + n_y)
    supports = [
        ("SUP_A", deck_port_0, (1, 2, 3)),
        ("SUP_B", deck_stbd_0, (1, 3)),
        ("SUP_C", deck_port_l, (3,)),
    ]

    thickness = {"DECK": barge.deck_thickness_m, "BOTTOM": barge.bottom_thickness_m,
                 "SIDES": barge.side_thickness_m}
    elements = []
    for j in range(n_ring):
        (y0, z0), (y1, z1) = ring[j], ring[(j + 1) % n_ring]
        t = thickness[tags[j]]
        if tags[j] == "SIDES":
            elements.append(SectionElement.vertical(f"seg{j}", abs(z1 - z0), t, 0.5 * (z0 + z1)))
        else:
            elements.append(SectionElement.horizontal(f"seg{j}", abs(y1 - y0), t, z0))
    for k, bar in enumerate(barge.longitudinals):
        if isinstance(bar, SideFlatBarLongitudinal):
            elements.append(SectionElement.horizontal(
                f"long{k + 1}", bar.height_m, bar.thickness_m, bar.z_m))
            continue
        z = depth if bar.plate == "DECK" else 0.0
        if barge.offset_longitudinals:  # centroid off the midline, toward the inside
            z += -longitudinal_offset(barge, bar) * bar.height_m
        elements.append(SectionElement.vertical(f"long{k + 1}", bar.height_m, bar.thickness_m, z))
    section = section_properties(elements, depth_m=depth)

    return BoxBargeShellModel(
        barge=barge, nodes=nodes_arr, connectivity=np.array(conn, dtype=int),
        element_sets=sets, station_x_m=x, station_moment_t_m=moment,
        nodal_force_z_n=force, supports=supports, section=section,
        load_balance=balance,
        beam_connectivity=np.array(beams, dtype=int).reshape(-1, 2), beam_sets=beam_sets,
        beam_sections=beam_sections, beam_offsets=beam_offsets,
    )


def write_box_barge_inp(model: BoxBargeShellModel, path: Path) -> Path:
    """Write the CalculiX input: S4 shells, four plate sections, B31 longitudinals, 3-2-1 supports.

    Offset longitudinals and frames carry OFFSET1 on their *BEAM SECTION.
    """
    barge = model.barge
    elements = {"Quadrilateral 4": {"connectivity": model.connectivity}}
    if len(model.beam_connectivity):
        elements["Line 2"] = {"connectivity": model.beam_connectivity}
    writer = INPWriter(model.nodes, elements)
    writer.add_material("STEEL", barge.youngs_modulus_pa, barge.poissons_ratio)
    n_shell = len(model.connectivity)
    for name, (h, t, orientation) in model.beam_sections.items():
        writer.add_element_set(name, [n_shell + e for e in model.beam_sets[name]])
        # RECT: first dimension (the web height) along the 1-direction: global z
        # for webs on deck and bottom, global y for webs on the sides.
        writer.add_beam_section(name, "STEEL", "RECT", (h, t), orientation,
                                offset1=model.beam_offsets.get(name, 0.0))
    thickness = {"DECK": barge.deck_thickness_m, "BOTTOM": barge.bottom_thickness_m,
                 "SIDES": barge.side_thickness_m, "ENDS": barge.end_bulkhead_thickness_m}
    for plate in PLATES:
        writer.add_element_set(plate, model.element_sets[plate])
        writer.add_shell_section(plate, "STEEL", thickness[plate])
    for name, node, _ in model.supports:
        writer.add_node_set(name, [node])
    # OUTPUT=2D: the FRD holds the midline shell nodes of model.nodes, not the
    # expanded 3D nodes (CalculiX 2.22 manual, *NODE FILE).
    writer.add_step("static", "box barge still water", output_2d=True,
                    dat_force_sets=tuple(name for name, _, _ in model.supports))
    for name, _, dofs in model.supports:
        for dof in dofs:
            writer.add_boundary_condition(name, dof)
    for node in np.flatnonzero(model.nodal_force_z_n):
        name = f"N{node + 1}"
        writer.add_node_set(name, [int(node)])
        writer.add_load(name, "cload", float(model.nodal_force_z_n[node]), (0, 0, 1))
    return writer.write(Path(path))


def side_shell_deflection_m(model: BoxBargeShellModel, uz_m) -> float:
    """Midship hull girder deflection of a solved shell model, hogging positive (m).

    ``uz_m`` is the vertical displacement of each node of ``model.nodes`` in
    model order (m, up positive; real, finite values, NumPy integer types
    accepted). At each station the side-shell nodes (|y| = B/2, corners
    included) are averaged; the result is the midship mean minus the mean of
    the two end stations, i.e. measured from the chord through the ends, as
    ``hull_girder_deflection`` measures it. The deck and bottom plating is
    left out because its local plate bending between the sides is not hull
    girder deflection. The mesh needs a station at L/2 (an even ``n_x``).
    """
    uz = finite_values("uz_m", uz_m).ravel()
    if uz.shape != (len(model.nodes),):
        raise ValueError(f"uz_m needs one value per node ({len(model.nodes)}), got {uz.size}")
    length, half = model.barge.length_m, 0.5 * model.barge.breadth_m
    x, y = model.nodes[:, 0], model.nodes[:, 1]
    side = np.abs(np.abs(y) - half) <= 1e-9 * half

    def mean_at(x_m: float) -> float:
        at = side & (np.abs(x - x_m) <= 1e-9 * length)
        if not at.any():
            raise ValueError(f"no station at x = {x_m:g} m (midship needs an even n_x)")
        return float(uz[at].mean())

    return mean_at(0.5 * length) - 0.5 * (mean_at(0.0) + mean_at(length))


QUAD4_TYPES = ("MITC4", "MITC4+", "MIN4", "MIN4T")


def write_box_barge_bdf(
    model: BoxBargeShellModel, path: Path, quad4_type: str = "MITC4"
) -> Path:
    """Write the same model as a MYSTRAN SOL 101 deck (CQUAD4, one PSHELL per plate).

    Grids, elements (ids and node order, so the shell normals), plate
    thicknesses, the six support freedoms and the nodal loads are those of
    ``write_box_barge_inp``: element i of the .inp is CQUAD4 i here, and the
    longitudinal beams follow the shells as CBAR with the same ids. Values
    are written to 8 significant figures; the tests hold the written loads to
    a balance below 1e-7 of the displacement in force and moment. ``quad4_type`` is recorded as PARAM QUAD4TYP;
    MITC4 is the default because the Scordelis-Lo benchmark in
    ``solvers.mystran.scordelis_lo`` met its 2 % band with it (issue #6790).
    No MYSTRAN run is made here.
    """
    if any(model.beam_offsets.values()):
        raise ValueError(
            "the MYSTRAN deck refuses offset longitudinals and frames: MYSTRAN does not support "
            "CBAR offsets (dev_docs/bdf_card_compatibility.md, MYSTRAN issue 42)"
        )
    if quad4_type not in QUAD4_TYPES:
        raise ValueError(f"quad4_type must be one of {QUAD4_TYPES}, got {quad4_type!r}")
    barge = model.barge
    thickness = {"DECK": barge.deck_thickness_m, "BOTTOM": barge.bottom_thickness_m,
                 "SIDES": barge.side_thickness_m, "ENDS": barge.end_bulkhead_thickness_m}
    blocks = {
        f"Quadrilateral 4:{plate}": {
            "connectivity": model.connectivity[model.element_sets[plate]],
            "element_ids": list(model.element_sets[plate]),
        }
        for plate in PLATES
    }
    n_shell = len(model.connectivity)
    for name in model.beam_sections:
        ids = model.beam_sets[name]
        blocks[f"Line 2:{name}"] = {
            "connectivity": model.beam_connectivity[ids],
            "element_ids": [n_shell + e for e in ids],
        }
    writer = BDFWriter(model.nodes, blocks, title="box barge still water (#9477)")
    writer.add_param("QUAD4TYP", quad4_type)
    writer.add_material("STEEL", barge.youngs_modulus_pa, barge.poissons_ratio)
    for plate in PLATES:
        writer.add_shell_section(f"Quadrilateral 4:{plate}", "STEEL", thickness[plate])
    for name, (h, t, orientation) in model.beam_sections.items():
        # Element y lies along the web height: I1 = t h^3 / 12 bends in the web's
        # plane (vertical for webs on deck and bottom, horizontal for side webs).
        writer.add_bar_section(f"Line 2:{name}", "STEEL", h * t, t * h**3 / 12,
                               h * t**3 / 12, flat_bar_torsion_constant(h, t), orientation,
                               stress_points=flat_bar_stress_points(h, t))
    for _, node, dofs in model.supports:
        writer.add_spc([node], "".join(str(d) for d in dofs))
    for node in np.flatnonzero(model.nodal_force_z_n):
        writer.add_force([int(node)], float(model.nodal_force_z_n[node]), (0.0, 0.0, 1.0))
    return writer.write(Path(path))
