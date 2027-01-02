"""Read a SACS structural input file (sacinp) for checks and open analysis.

This is digitalmodel's own reader, written independently of third-party
converters so that a converted model can be checked against the sacinp.
It reads the cards needed for a tubular frame, its weight and its loads.
Columns below are Bentley's one-based inclusive columns (SACS v26 input
reference); the code slices them 0-based.

=========  =========================================================  ==========
Card       Fields read (one-based columns)                            Units
=========  =========================================================  ==========
OPTIONS    units 14-15, must be ``MN`` (metric, kN)
LDOPT      vertical axis 15-16 (+Z only); water density 17-24;        t/m3, m
           steel density 25-32; mudline 33-40; water depth 41-48;
           GLOB 49-52; units 53-54, must be ``MN``
JOINT      id 7-10; X, Y, Z 12-18, 19-25, 26-32; extra X, Y, Z        m, cm
           33-39, 40-46, 47-53; fixity 55-60
GRUP       id 6-8; taper 9; section 10-16; OD 18-23; WT 24-29;         cm
           gap 30; E 31-35; G 36-40; density 71-76; segment 77-80    1000 kN/cm2, t/m3
MEMBER     offsets 7; joints 8-11, 12-15; MEMB2 flag 16; group 17-19;
           gap 22; end releases 23-28 and 29-34; roll 36-41 (flag 2      deg
           only, blank or zero); density 65-70
MEMBER     OFFSETS: end A X, Y, Z 36-53, end B X, Y, Z 54-71          cm
SECT       WF only: name 6-12; type 16-18; A 19-24; J 25-32;            cm2, cm4,
           Iy 33-40; Iz 41-48; flange width 50-55, flange thickness     cm
           56-60, depth 61-66, web thickness 67-71, fillet radius 72-76.
           Explicit A, J, Iy and Iz take precedence. Three rectangles
           require a blank or zero radius (#6154).
PGRUP      id 7-9; thickness 11-16; density 73-80. Refused: z offset   cm, t/m3
           generation 10, group z offset 36-41, stiffeners 42-48, 58-64
PLATE      id 7-10; joints 12-15 .. 24-27; group 28-30; thickness
           33-38; offsets 43; density 70-74
LOADCN     load case 7-10. With LDOPT (Seastate): overall factor 12-18,
           user LOAD factor 33-39, both default 1, applied to every LOAD
           card of the case; 47-80 blank. Without LDOPT (SACS IV): 11-80
           blank. LOADLB: case 7-10, label 11-
LOAD JOIN  joint 8-11; FX FY FZ 17-23, 24-30, 31-37; MX MY MZ        kN, kN m
           38-44, 46-52, 53-59; axes 61-64; type 66-69; label 73-80;
           unassigned columns 45, 60, 65, 70-72 must be blank
LOAD UNIF  direction 6; joints 8-11, 12-15; start 17-23; w1 24-30;   m, kN/m
           loaded length 31-37; w2 38-44; axes 61-64; type 66-69
LOAD CONC  direction 6; joints 8-11, 12-15; distance 17-23 (from    m, kN
           the first joint, required); force 24-30; 31-45 blank;
           axes 61-64; type 66-69 (#6154)
=========  =========================================================  ==========

Each card section may start with a header line that holds only its keyword
(``GRUP``, ``PGRUP``, ``JOINT``, ``MEMBER``, ``PLATE``, ``LOAD``).

UNIF: a blank loaded length runs the load to the member end; a blank
intensity is zero, so one blank intensity gives a ramp (Bentley LOAD UNIF).
CONC: the distance runs along the offset member from the card's first
joint, as SACS2OrcaFlex 1.0.0 ``_parse_load`` reads it; Bentley agreement
is assumed. A blank distance is refused (that converter assumes midspan).
Supports: ``FIXED`` = ``111111``, ``PINNED`` = ``111000``, or six 0/1 digits.

MEMBER offsets: flag 1 gives global X, Y, Z. Flag 2 gives member local
axes (#6154): x from joint A to joint B, y = Z_global x x normalised (horizontal),
z = x x y, as SACS2OrcaFlex 1.0.0 ``decode_offsets`` takes them for a
non-vertical member with zero roll. Agreement with Bentley's local-axis
convention is assumed, not established. Flag 2 on a vertical member
(|x_z| >= 0.999, where that converter switches convention) or with a roll
angle is refused.

Limits: metric kN files with +Z vertical only; tubular groups given by OD and
WT on the GRUP card; MEMBER local offsets only as above; no member
releases; loads in global axes; no LCFAC case factors. Anything else, and any card the reader does
not know, raises ``SacsInputError`` so that a check never passes on a card it
did not read. Weights use g = 9.80665 m/s2.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field, replace
from pathlib import Path

from digitalmodel.common.validate import non_negative
from digitalmodel.structural.mass_properties import (
    MassItem,
    centre_of_gravity_m,
    combine_mass_items,
)
from digitalmodel.structural.parachute.frame_model import tube_section_properties

GRAVITY = 9.80665  # m/s2
CM = 0.01
SACS_MODULUS_TO_KPA = 1.0e7  # 1000 kN/cm2 -> kN/m2
METRIC_KN = "MN"
SUPPORT_KEYWORDS = {"FIXED": "111111", "PINNED": "111000"}
HEADERS = ("GRUP", "PGRUP", "JOINT", "MEMBER", "PLATE", "LOAD", "SECT")
# Cards that change nothing the reader reports: options and print control,
# load combinations. SECT is read (WF only); a GRUP may name a SECT section.
# LCFAC is not here: it factors load cases (Bentley LCFAC), so it is refused.
IGNORED_CARDS = ("LCSEL", "UCPART", "LCOMB", "END", "PCODE", "SLVOPT")
SPAN_TOL_M = 1.0e-6
# |x_z| at or above this is vertical for flag-2 offsets (SACS2OrcaFlex 1.0.0).
VERTICAL_AXIS_Z = 0.999

Point = tuple[float, float, float]


class SacsInputError(ValueError):
    """A card the reader does not support, or an inconsistent model."""


@dataclass(frozen=True)
class Group:
    name: str
    od_m: float
    wt_m: float
    young_kpa: float
    shear_kpa: float
    density_t_m3: float
    named_section: dict[str, float] | None = None

    @property
    def section(self) -> dict[str, float]:
        """Tube: area A [m2], second moment I [m4] and polar J = 2I [m4].

        A named WF section gives A [m2] and Iy, Iz, J [m4] instead, with no
        single ``I``: a reader of a tube-only key fails rather than guessing.
        """
        if self.named_section is not None:
            return dict(self.named_section)
        props = tube_section_properties(self.od_m, self.wt_m)
        return {"A": props["A"], "I": props["I"], "J": 2.0 * props["I"]}

    @property
    def mass_per_m_t(self) -> float:
        return self.section["A"] * self.density_t_m3


@dataclass(frozen=True)
class Member:
    joint_a: str
    joint_b: str
    group: str
    offset_a_m: Point = (0.0, 0.0, 0.0)
    offset_b_m: Point = (0.0, 0.0, 0.0)

    @property
    def name(self) -> str:
        return f"{self.joint_a}-{self.joint_b}"

    @property
    def has_offsets(self) -> bool:
        return any(self.offset_a_m) or any(self.offset_b_m)


@dataclass(frozen=True)
class PlateGroup:
    name: str
    thickness_m: float
    density_t_m3: float


@dataclass(frozen=True)
class Plate:
    name: str
    joints: tuple[str, ...]
    group: str


@dataclass(frozen=True)
class Load:
    """One LOAD card. Joint loads carry force and moment; UNIF loads w1, w2."""

    case: str
    label: str
    kind: str  # "JOIN", "UNIF" or "CONC"
    joints: tuple[str, ...]
    force_kn: Point = (0.0, 0.0, 0.0)
    moment_knm: Point = (0.0, 0.0, 0.0)
    direction: str = ""
    start_m: float = 0.0
    span_length_m: float | None = None  # None: to the member end
    w1_kn_m: float = 0.0
    w2_kn_m: float = 0.0
    p_kn: float = 0.0  # CONC force at start_m


@dataclass(frozen=True)
class UnifSpan:
    """A UNIF load on its member, measured from the member's own end A.

    ``start_m``/``end_m`` lie along the offset member; ``w_start``/``w_end``
    are the intensities [kN/m] at those points; ``a``/``b`` are the offset
    member ends.
    """

    member: Member
    length_m: float
    start_m: float
    end_m: float
    w_start: float
    w_end: float
    a: Point
    b: Point

    @property
    def total_kn(self) -> float:
        return 0.5 * (self.w_start + self.w_end) * (self.end_m - self.start_m)

    @property
    def first_moment_kn(self) -> float:
        """Integral of (s - start) q(s) ds over the span [kN m]."""
        span = self.end_m - self.start_m
        return span * span * (self.w_start + 2.0 * self.w_end) / 6.0

    @property
    def centroid_m(self) -> float:
        """Distance of the resultant from member end A [m]."""
        span = self.end_m - self.start_m
        total = self.w_start + self.w_end
        if total == 0.0:
            raise SacsInputError("UNIF centroid is undefined for zero resultant force")
        return self.start_m + span * (self.w_start + 2.0 * self.w_end) / (3.0 * total)


def _cross(r: Point, f: Point) -> Point:
    return (r[1] * f[2] - r[2] * f[1], r[2] * f[0] - r[0] * f[2], r[0] * f[1] - r[1] * f[0])


@dataclass
class SacsModel:
    joints: dict[str, Point] = field(default_factory=dict)
    fixity: dict[str, str] = field(default_factory=dict)  # "" free, else six 0/1 digits
    groups: dict[str, Group] = field(default_factory=dict)
    members: list[Member] = field(default_factory=list)
    plate_groups: dict[str, PlateGroup] = field(default_factory=dict)
    plates: list[Plate] = field(default_factory=list)
    loads: list[Load] = field(default_factory=list)
    case_labels: dict[str, str] = field(default_factory=dict)
    steel_density_t_m3: float | None = None
    units: str = ""
    mudline_z_m: float | None = None
    water_depth_m: float | None = None

    # ---- geometry -------------------------------------------------------
    @property
    def supports(self) -> list[str]:
        return [j for j, code in self.fixity.items() if "1" in code]

    def member_ends(self, member: Member) -> tuple[Point, Point]:
        """Member end points after global offsets [m]."""
        a, b = self.joints[member.joint_a], self.joints[member.joint_b]
        end_a = tuple(a[i] + member.offset_a_m[i] for i in range(3))
        end_b = tuple(b[i] + member.offset_b_m[i] for i in range(3))
        return end_a, end_b  # type: ignore[return-value]

    def member_length(self, member: Member) -> float:
        return math.dist(*self.member_ends(member))

    def member_mass_t(self, member: Member) -> float:
        return self.groups[member.group].mass_per_m_t * self.member_length(member)

    def _fan(self, plate: Plate) -> list[tuple[tuple[str, str, str], float]]:
        """Triangle fan from the first corner: (corner ids, area [m2]) per triangle."""
        ids = plate.joints
        out = []
        previous = None
        for p, q in zip(ids[1:-1], ids[2:]):
            o, u, v = self.joints[ids[0]], self.joints[p], self.joints[q]
            d1 = [u[i] - o[i] for i in range(3)]
            d2 = [v[i] - o[i] for i in range(3)]
            normal = _cross(d1, d2)  # type: ignore[arg-type]
            if previous is not None and sum(x * y for x, y in zip(previous, normal)) <= 0:
                raise SacsInputError(f"plate {plate.name}: inconsistent triangle orientation")
            previous = normal
            out.append(((ids[0], p, q), 0.5 * math.hypot(*normal)))
        return out

    def plate_area_m2(self, plate: Plate) -> float:
        """Area of a planar plate from its triangle fan [m2]."""
        return sum(area for _, area in self._fan(plate))

    def plate_centroid(self, plate: Plate) -> Point:
        """Area-weighted centroid of the triangle fan [m]."""
        acc, total = [0.0, 0.0, 0.0], 0.0
        for corners, area in self._fan(plate):
            for i in range(3):
                acc[i] += area * sum(self.joints[j][i] for j in corners) / 3.0
            total += area
        return tuple(c / total for c in acc)  # type: ignore[return-value]

    def plate_mass_t(self, plate: Plate) -> float:
        group = self.plate_groups[plate.group]
        return self.plate_area_m2(plate) * group.thickness_m * group.density_t_m3

    def plate_corner_weights_kn(self, plate: Plate) -> dict[str, float]:
        """Plate weight [kN] lumped at its corners, area-weighted.

        Each fan triangle puts one third of its weight on each of its three
        corners; one third at each corner of a triangle acts at its
        centroid, so the corner loads have the plate's resultant and moment.
        """
        group = self.plate_groups[plate.group]
        per_m2 = group.thickness_m * group.density_t_m3 * GRAVITY
        shares: dict[str, float] = {j: 0.0 for j in plate.joints}
        for corners, area in self._fan(plate):
            for j in corners:
                shares[j] += area * per_m2 / 3.0
        return shares

    def bounding_box(self) -> tuple[Point, Point]:
        """Extents of the offset member ends, matching the converted lines."""
        pts = [point for m in self.members for point in self.member_ends(m)]
        lo = tuple(min(p[i] for p in pts) for i in range(3))
        hi = tuple(max(p[i] for p in pts) for i in range(3))
        return lo, hi  # type: ignore[return-value]

    # ---- weight ---------------------------------------------------------
    def mass_items(self) -> list[MassItem]:
        items = []
        for m in self.members:
            a, b = self.member_ends(m)
            mid = tuple(0.5 * (a[i] + b[i]) for i in range(3))
            items.append(MassItem(self.member_mass_t(m) * 1000.0, *mid))
        for p in self.plates:
            items.append(MassItem(self.plate_mass_t(p) * 1000.0, *self.plate_centroid(p)))
        return items

    def self_weight(self) -> dict[str, float | Point]:
        """Structural mass [t] of members plus plates and its centre [m]."""
        totals = combine_mass_items(self.mass_items(), mass_factor_1=1.0)
        return {
            "member_mass_t": sum(self.member_mass_t(m) for m in self.members),
            "plate_mass_t": sum(self.plate_mass_t(p) for p in self.plates),
            "mass_t": totals.mass_kg / 1000.0,
            "cog_m": centre_of_gravity_m(totals),
        }

    # ---- loads ----------------------------------------------------------
    def cases(self) -> list[str]:
        return list(dict.fromkeys(ld.case for ld in self.loads))

    def unif_span(self, load: Load) -> UnifSpan:
        """Span and intensities of a UNIF load on its offset member.

        Shared by the resultant and by the frame analysis. The card measures
        from its first joint; a card given from the member's end B is turned
        round so that the span is measured from end A.
        """
        member = self.find_member(*load.joints)
        a, b = self.member_ends(member)
        length = math.dist(a, b)
        start = load.start_m
        end = length if load.span_length_m is None else start + load.span_length_m
        w1, w2 = load.w1_kn_m, load.w2_kn_m
        if not (0.0 <= start < length and start < end <= length + SPAN_TOL_M):
            raise SacsInputError(f"UNIF {load.joints[0]}-{load.joints[1]} case {load.case}: span "
                                 f"{start:g}..{end:g} m is outside the member length {length:.6f} m")
        end = min(end, length)
        if (member.joint_a, member.joint_b) != load.joints:
            start, end, w1, w2 = length - end, length - start, w2, w1
        return UnifSpan(member, length, start, end, w1, w2, a, b)

    def conc_point(self, load: Load) -> tuple[Member, float, Point]:
        """Member, distance from its end A [m] and global point of a CONC load.

        Accepted domain: 0 <= distance <= offset member length; a distance
        within ``SPAN_TOL_M`` past the end counts as on it.
        """
        member = self.find_member(*load.joints)
        a, b = self.member_ends(member)
        length = math.dist(a, b)
        d = load.start_m
        if d > length + SPAN_TOL_M:
            raise SacsInputError(f"CONC {load.joints[0]}-{load.joints[1]} case {load.case}: distance "
                                 f"{d:g} m is outside the member length {length:.6f} m")
        d = min(d, length)
        if (member.joint_a, member.joint_b) != load.joints:
            d = length - d
        t = d / length
        return member, d, tuple(a[i] + t * (b[i] - a[i]) for i in range(3))  # type: ignore[return-value]

    def load_parts(self, load: Load) -> list[tuple[Point, Point]]:
        """(force [kN], point of action [m]) of one load card."""
        if load.kind == "JOIN":
            return [(load.force_kn, self.joints[load.joints[0]])]
        if load.kind == "CONC":
            point = self.conc_point(load)[2]
            if load.p_kn == 0.0:
                return []
            force = [0.0, 0.0, 0.0]
            force["XYZ".index(load.direction)] = load.p_kn
            return [(tuple(force), point)]  # type: ignore[list-item]
        span = self.unif_span(load)
        total = span.total_kn
        if total == 0.0:
            return []
        t = span.centroid_m / span.length_m
        point = tuple(span.a[i] + t * (span.b[i] - span.a[i]) for i in range(3))
        force = [0.0, 0.0, 0.0]
        force["XYZ".index(load.direction)] = total
        return [(tuple(force), point)]  # type: ignore[list-item]

    def load_couple(self, load: Load) -> Point:
        """Moment of one load card not carried by ``load_parts`` [kN m].

        Joint moments, and the couple of a UNIF load whose net force is zero
        (intensities of opposite sign that cancel): its first moment times
        (member direction x load direction). A UNIF load with a net force is
        exact as that force at its centroid, so its couple is zero.
        """
        if load.kind == "JOIN":
            return load.moment_knm
        if load.kind == "CONC":
            return (0.0, 0.0, 0.0)
        span = self.unif_span(load)
        if span.total_kn != 0.0:
            return (0.0, 0.0, 0.0)
        u = tuple((span.b[i] - span.a[i]) / span.length_m for i in range(3))
        e = [0.0, 0.0, 0.0]
        e["XYZ".index(load.direction)] = 1.0
        c = _cross(u, tuple(e))  # type: ignore[arg-type]
        return tuple(span.first_moment_kn * c[i] for i in range(3))  # type: ignore[return-value]

    def load_resultant(self, case: str) -> tuple[Point, Point]:
        """Resultant force [kN] of one case and its moment about the origin [kN m].

        Force and moment together are exact for any set of loads; a single
        point of action exists only for parallel forces, so none is returned.
        """
        if case not in self.cases():
            raise SacsInputError(f"unknown load case {case!r}")
        force, moment = [0.0, 0.0, 0.0], [0.0, 0.0, 0.0]
        for ld in (ld for ld in self.loads if ld.case == case):
            for f, x in self.load_parts(ld):
                r_x_f = _cross(x, f)
                for i in range(3):
                    force[i] += f[i]
                    moment[i] += r_x_f[i]
            couple = self.load_couple(ld)
            for i in range(3):
                moment[i] += couple[i]
        if not all(math.isfinite(v) for v in force + moment):
            raise SacsInputError(f"load case {case}: non-finite force or moment")
        return tuple(force), tuple(moment)  # type: ignore[return-value]

    def find_member(self, joint_a: str, joint_b: str) -> Member:
        for m in self.members:
            if {m.joint_a, m.joint_b} == {joint_a, joint_b}:
                return m
        raise SacsInputError(f"member {joint_a}-{joint_b} not found")


# ---- reading --------------------------------------------------------------
def _num(text: str, where: str = "", default: float | None = None) -> float | None:
    text = text.strip()
    if not text:
        return default
    try:
        if "_" in text:
            raise ValueError
        value = float(text)
    except ValueError as exc:
        raise SacsInputError(f"{where}: {text!r} is not a number") from exc
    if not math.isfinite(value):
        raise SacsInputError(f"{where}: {text!r} is not a finite number")
    return value


def _req(text: str, where: str) -> float:
    value = _num(text, where)
    if value is None:
        raise SacsInputError(f"{where}: blank field")
    return value


def _cols(line: str, first: int, last: int) -> str:
    """One-based inclusive columns first..last."""
    return line[first - 1:last]


def _support_code(text: str, where: str) -> str:
    code = text.strip()
    code = SUPPORT_KEYWORDS.get(code, code)
    if code and (len(code) != 6 or set(code) - {"0", "1"}):
        raise SacsInputError(f"{where}: joint fixity {text.strip()!r} is not supported "
                             "(FIXED, PINNED or six 0/1 digits)")
    return code if "1" in code else ""


def _blank(line: str, first: int, last: int, what: str, where: str) -> None:
    if _cols(line, first, last).strip():
        raise SacsInputError(f"{where}: {what} (columns {first}-{last}) is not supported")


def _local_axes(a: Point, b: Point, name: str, where: str) -> tuple[Point, Point, Point]:
    """Unit local x, y, z of a non-vertical member with zero roll (flag 2)."""
    d = tuple(b[i] - a[i] for i in range(3))
    length = math.sqrt(sum(c * c for c in d))
    if length == 0.0:
        raise SacsInputError(f"{where}: member {name} has zero length")
    ex = tuple(c / length for c in d)
    if abs(ex[2]) >= VERTICAL_AXIS_Z:
        raise SacsInputError(f"{where}: MEMBER offset flag '2' (local axes) on vertical member {name}; "
                             "the local y axis of a vertical member is not established")
    h = math.hypot(ex[0], ex[1])
    ey = (-ex[1] / h, ex[0] / h, 0.0)  # Z_global x ex, normalised
    ez = (ex[1] * ey[2] - ex[2] * ey[1], ex[2] * ey[0] - ex[0] * ey[2], ex[0] * ey[1] - ex[1] * ey[0])
    return ex, ey, ez  # type: ignore[return-value]


def _wf_section(line: str, where: str) -> dict[str, float]:
    """One SECT WF card: explicit A, J, Iy, Iz, else three rectangles (cm -> m)."""
    explicit = [_num(_cols(line, a, b), where) for a, b in ((19, 24), (25, 32), (33, 40), (41, 48))]
    if all(v is not None for v in explicit):
        area, j, iy, iz = explicit  # type: ignore[misc]
    elif any(v is not None for v in explicit):
        raise SacsInputError(f"{where}: SECT WF gives some of A, J, Iy, Iz (columns 19-48); all or none")
    else:
        radius = _num(_cols(line, 72, 76), f"{where}: SECT WF fillet radius", default=0.0)
        if radius != 0:
            raise SacsInputError(f"{where}: nonzero WF fillet radius requires explicit A, J, Iy, Iz")
        bf, tf, d, tw = (_req(_cols(line, a, b), where) for a, b in ((50, 55), (56, 60), (61, 66), (67, 71)))
        if not (bf > 0 and tf > 0 and tw > 0 and d > 2 * tf):
            raise SacsInputError(f"{where}: SECT WF dimensions must give a positive web height")
        hw = d - 2 * tf
        arm = (d - tf) / 2
        area = 2 * bf * tf + hw * tw
        iy = 2 * (bf * tf**3 / 12 + bf * tf * arm**2) + tw * hw**3 / 12
        iz = (2 * tf * bf**3 + hw * tw**3) / 12
        j = (2 * bf * tf**3 + hw * tw**3) / 3  # thin-strip approximation
    return {"A": area * CM**2, "J": j * CM**4, "Iy": iy * CM**4, "Iz": iz * CM**4}


def parse_sacinp(source: str | Path) -> SacsModel:
    """Parse a sacinp file path, or its text when ``source`` has newlines."""
    if not isinstance(source, (str, Path)) or not str(source).strip():
        raise SacsInputError("source must be a non-empty sacinp path or deck")
    text = source if isinstance(source, str) and "\n" in source else Path(source).read_text(encoding="latin-1")
    model = SacsModel()
    case = ""
    factor = 1.0
    seastate = False
    last_member: Member | None = None
    local_offsets = False
    raw_groups: dict[str, tuple[float, float, float, float, float | None]] = {}
    sections: dict[str, dict[str, float]] = {}
    named: dict[str, str] = {}
    raw_pgroups: dict[str, tuple[float, float | None]] = {}
    for number, raw in enumerate(text.splitlines(), start=1):
        stripped = raw.strip()
        if not stripped or stripped.startswith("*"):
            continue
        line = raw.rstrip("\r\n").ljust(80)
        where = f"line {number}"
        if "\t" in raw:
            raise SacsInputError(f"{where}: tab in a fixed-column card")
        if last_member and not line.startswith("MEMBER OFFSETS"):
            raise SacsInputError(f"{where}: missing MEMBER OFFSETS for {last_member.name}")
        if stripped in HEADERS:
            continue
        if line.startswith("OPTIONS"):
            model.units = _cols(line, 14, 15).strip()
            if model.units != METRIC_KN:
                raise SacsInputError(f"{where}: OPTIONS units {model.units or 'blank (English)'!r} in columns "
                                     f"14-15; only {METRIC_KN!r} (metric, kN) is supported")
        elif line.startswith("LDOPT"):
            axis = _cols(line, 15, 16)
            if axis != "+Z":
                raise SacsInputError(f"{where}: vertical axis {axis!r} is not supported (+Z only)")
            units = _cols(line, 53, 54).strip()
            if units != METRIC_KN:
                raise SacsInputError(f"{where}: LDOPT units {units or 'blank (English)'!r} in columns 53-54; "
                                     f"only {METRIC_KN!r} is supported")
            if _cols(line, 49, 52).strip() not in ("", "GLOB"):
                raise SacsInputError(f"{where}: LDOPT {_cols(line, 49, 52)!r} axes; GLOB only")
            seastate = True
            water_density = _num(_cols(line, 17, 24), where)
            if water_density is not None and water_density <= 0:
                raise SacsInputError(f"{where}: water density must be positive")
            model.steel_density_t_m3 = _num(_cols(line, 25, 32), where)
            model.mudline_z_m = _num(_cols(line, 33, 40), where)
            model.water_depth_m = _num(_cols(line, 41, 48), where)
        elif line.startswith("JOINT "):
            jid = _cols(line, 7, 10).strip()
            if not jid:
                raise SacsInputError(f"{where}: blank JOINT id")
            if jid in model.joints:
                raise SacsInputError(f"{where}: second JOINT card for {jid} is not supported")
            xyz = tuple(_req(_cols(line, s, s + 6), where) + (_num(_cols(line, s + 21, s + 27), where, 0.0) or 0.0) * CM
                        for s in (12, 19, 26))
            model.joints[jid] = xyz  # type: ignore[assignment]
            model.fixity[jid] = _support_code(_cols(line, 55, 60), where)
        elif line.startswith("SECT "):
            sid = _cols(line, 6, 12).strip()
            # The synthetic wf_local deck shifts WF one column left.
            if _cols(line, 16, 18).strip() != "WF" and _cols(line, 15, 18) != "WF  ":
                raise SacsInputError(f"{where}: SECT {sid} type {_cols(line, 15, 18).strip()!r}; WF only")
            if not sid or sid in sections:
                raise SacsInputError(f"{where}: blank or duplicate SECT {sid}")
            try:
                sections[sid] = _wf_section(line, where)
            except OverflowError as exc:
                raise SacsInputError(f"{where}: SECT WF {sid} dimensions out of range") from exc
        elif line.startswith("GRUP "):
            gid = _cols(line, 6, 8).strip()
            _blank(line, 9, 9, "tapered GRUP", where)
            sid = _cols(line, 10, 16).strip()
            if sid and sid not in sections:
                raise SacsInputError(f"{where}: GRUP {gid} uses named section {sid!r}, which no SECT WF card "
                                     "defines (library sections are not read)")
            _blank(line, 30, 30, "gap element", where)
            _blank(line, 77, 80, "GRUP segment length", where)
            if gid in raw_groups:
                raise SacsInputError(f"{where}: segmented GRUP {gid} is not supported")
            if sid:
                _blank(line, 18, 29, "OD and WT of a named-section GRUP", where)
                named[gid] = sid
                od_wt = (0.0, 0.0)
            else:
                od_wt = (_req(_cols(line, 18, 23), where), _req(_cols(line, 24, 29), where))
            raw_groups[gid] = (*od_wt, _req(_cols(line, 31, 35), where), _req(_cols(line, 36, 40), where),
                               _num(_cols(line, 71, 76), where))
        elif line.startswith("MEMBER OFFSETS"):
            if last_member is None:
                raise SacsInputError(f"{where}: MEMBER OFFSETS without a MEMBER that selects offsets")
            vals = [(_num(_cols(line, 36 + 6 * k, 41 + 6 * k), where, 0.0) or 0.0) * CM for k in range(6)]
            first, second = tuple(vals[:3]), tuple(vals[3:])
            if local_offsets:
                ends = [model.joints.get(j) for j in (last_member.joint_a, last_member.joint_b)]
                if None in ends:
                    raise SacsInputError(f"{where}: local offsets of {last_member.name} need both JOINT cards first")
                axes = _local_axes(ends[0], ends[1], last_member.name, where)  # type: ignore[arg-type]
                first, second = (tuple(sum(v[k] * axes[k][i] for k in range(3)) for i in range(3))
                                 for v in (first, second))
            model.members[-1] = Member(last_member.joint_a, last_member.joint_b, last_member.group,
                                       first, second)  # type: ignore[arg-type]
            last_member = None
        elif line.startswith("MEMBER") and line[6] in " 12":
            flag = line[6].strip()
            local_offsets = flag == "2"
            if local_offsets and (_num(_cols(line, 36, 41), where, 0.0) or 0.0) != 0.0:
                raise SacsInputError(f"{where}: MEMBER offset flag '2' with a roll angle (columns 36-41) "
                                     "is not supported")
            _blank(line, 16, 16, "MEMB2 continuation", where)
            _blank(line, 22, 22, "gap element", where)
            for first in (23, 29):
                code = _cols(line, first, first + 5).strip()
                if code and set(code) != {"0"}:
                    raise SacsInputError(f"{where}: member end release {code!r} (columns {first}-{first + 5}) "
                                         "is not supported")
            _blank(line, 65, 70, "member density override", where)
            last_member = Member(_cols(line, 8, 11).strip(), _cols(line, 12, 15).strip(), _cols(line, 17, 19).strip())
            model.members.append(last_member)
            if not flag:
                last_member = None
        elif line.startswith("PGRUP "):
            _blank(line, 10, 10, "PGRUP local z offset generation", where)
            _blank(line, 36, 41, "PGRUP plate group z offset", where)
            _blank(line, 42, 48, "PGRUP stiffener", where)
            _blank(line, 58, 64, "PGRUP stiffener", where)
            pid = _cols(line, 7, 9).strip()
            if not pid or pid in raw_pgroups:
                raise SacsInputError(f"{where}: blank or duplicate PGRUP {pid}")
            raw_pgroups[pid] = (_req(_cols(line, 11, 16), where), _num(_cols(line, 73, 80), where))
        elif line.startswith("PLATE ") and not line.startswith("PLATE  OFFSETS"):
            joints = tuple(j for j in (_cols(line, s, s + 3).strip() for s in (12, 16, 20, 24)) if j)
            if len(joints) < 3:
                raise SacsInputError(f"{where}: PLATE needs three or four joints")
            if not _cols(line, 28, 30).strip():
                raise SacsInputError(f"{where}: PLATE without a plate group is not supported")
            _blank(line, 33, 38, "PLATE thickness override", where)
            _blank(line, 43, 43, "PLATE offsets", where)
            _blank(line, 70, 74, "PLATE density override", where)
            model.plates.append(Plate(_cols(line, 7, 10).strip(), joints, _cols(line, 28, 30).strip()))
        elif line.startswith("LOADCN"):
            case = _cols(line, 7, 10).strip()
            factor = _case_factor(line, seastate, where)
        elif line.startswith("LOADLB"):
            model.case_labels[_cols(line, 7, 10).strip()] = line[10:].strip()
        elif line.startswith("LOAD") and line[4] in " XYZxyz":
            if not case:
                raise SacsInputError(f"{where}: LOAD before any LOADCN card")
            model.loads.append(_scaled(_parse_load(line, case, where), factor))
        elif not any(line.startswith(k) for k in IGNORED_CARDS):
            raise SacsInputError(f"{where}: card {stripped.split()[0]!r} is not read by this reader")
    if model.units != METRIC_KN:
        raise SacsInputError("no OPTIONS line with metric kN units (columns 14-15 'MN')")
    if last_member:
        raise SacsInputError(f"missing MEMBER OFFSETS for {last_member.name}")
    if model.water_depth_m is not None and model.water_depth_m <= 0:
        raise SacsInputError("LDOPT water depth must be positive")
    density = 7.85 if model.steel_density_t_m3 is None else model.steel_density_t_m3
    if density <= 0:
        raise SacsInputError("LDOPT steel density must be positive")
    for gid, (od, wt, e, g, rho) in raw_groups.items():
        model.groups[gid] = Group(gid, od * CM, wt * CM, e * SACS_MODULUS_TO_KPA, g * SACS_MODULUS_TO_KPA,
                                  density if rho is None else rho,
                                  sections[named[gid]] if gid in named else None)
    for pid, (t, rho) in raw_pgroups.items():
        model.plate_groups[pid] = PlateGroup(pid, t * CM, density if rho is None else rho)
    _validate(model)
    return model


def _case_factor(line: str, seastate: bool, where: str) -> float:
    """Factor on the case's LOAD cards: Seastate overall x user LOAD factor."""
    if not seastate:
        _blank(line, 11, 80, "SACS IV LOADCN field", where)
        return 1.0
    _blank(line, 11, 11, "LOADCN column", where)
    _blank(line, 47, 80, "LOADCN field", where)
    overall = _num(_cols(line, 12, 18), where, 1.0)
    user = _num(_cols(line, 33, 39), where, 1.0)
    return overall * user  # type: ignore[operator]


def _scaled(load: Load, factor: float) -> Load:
    if factor == 1.0:
        return load
    return replace(load, force_kn=tuple(factor * v for v in load.force_kn),
                   moment_knm=tuple(factor * v for v in load.moment_knm),
                   w1_kn_m=factor * load.w1_kn_m, w2_kn_m=factor * load.w2_kn_m, p_kn=factor * load.p_kn)


def _parse_load(line: str, case: str, where: str) -> Load:
    axes, kind, label = _cols(line, 61, 64).strip(), _cols(line, 66, 69).strip(), _cols(line, 73, 80).strip()
    if axes != "GLOB":
        raise SacsInputError(f"{where}: LOAD in {axes or 'unstated'!r} axes is not supported (GLOB only)")
    if kind == "JOIN":
        for first, last in ((45, 45), (60, 60), (65, 65), (70, 72)):
            _blank(line, first, last, "unassigned LOAD JOIN column", where)
        vals = [_num(_cols(line, s, s + 6), where, 0.0) or 0.0 for s in (17, 24, 31, 38, 46, 53)]
        return Load(case, label, kind, (_cols(line, 8, 11).strip(),), force_kn=tuple(vals[:3]),  # type: ignore[arg-type]
                    moment_knm=tuple(vals[3:]))  # type: ignore[arg-type]
    if kind == "UNIF":
        _blank(line, 45, 45, "data beyond LOAD UNIF final intensity", where)
        direction = line[5].strip().upper() or "Z"
        if direction not in "XYZ":
            raise SacsInputError(f"{where}: UNIF direction {direction!r}; X, Y or Z only")
        return Load(case, label, kind, (_cols(line, 8, 11).strip(), _cols(line, 12, 15).strip()),
                    direction=direction, start_m=_num(_cols(line, 17, 23), where, 0.0) or 0.0,
                    span_length_m=_num(_cols(line, 31, 37), where),
                    w1_kn_m=_num(_cols(line, 24, 30), where, 0.0) or 0.0,
                    w2_kn_m=_num(_cols(line, 38, 44), where, 0.0) or 0.0)
    if kind == "CONC":
        _blank(line, 31, 45, "LOAD CONC second distance and force", where)
        direction = line[5].strip().upper() or "Z"
        if direction not in "XYZ":
            raise SacsInputError(f"{where}: CONC direction {direction!r}; X, Y or Z only")
        try:
            distance = non_negative("CONC distance (columns 17-23)", _req(_cols(line, 17, 23), where))
        except ValueError as exc:
            if isinstance(exc, SacsInputError):
                raise
            raise SacsInputError(f"{where}: {exc}") from exc
        return Load(case, label, kind, (_cols(line, 8, 11).strip(), _cols(line, 12, 15).strip()),
                    direction=direction, start_m=distance, p_kn=_num(_cols(line, 24, 30), where, 0.0) or 0.0)
    raise SacsInputError(f"{where}: LOAD type {kind!r} is not supported")


def _validate(model: SacsModel) -> None:
    if not model.members:
        raise SacsInputError("frame has no members")
    for g in model.groups.values():
        tube_ok = g.named_section is not None or 0 < g.wt_m < g.od_m / 2
        if not g.name or not tube_ok or not all(
            math.isfinite(x) and x > 0 for x in (g.young_kpa, g.shear_kpa, g.density_t_m3)
        ):
            raise SacsInputError(f"invalid GRUP {g.name}: check tube dimensions, moduli and density")
        try:
            section = g.section
        except (ArithmeticError, ValueError) as exc:
            raise SacsInputError(f"invalid GRUP {g.name} section") from exc
        if not all(math.isfinite(x) and x > 0 for x in section.values()):
            raise SacsInputError(f"invalid GRUP {g.name} section")
    for pg in model.plate_groups.values():
        if pg.thickness_m <= 0 or pg.density_t_m3 <= 0:
            raise SacsInputError(f"PGRUP {pg.name}: thickness and density must be positive")
    pairs = set()
    for m in model.members:
        pair = frozenset((m.joint_a, m.joint_b))
        if pair in pairs or len(pair) != 2:
            raise SacsInputError(f"duplicate or coincident member {m.name}")
        pairs.add(pair)
        for j in (m.joint_a, m.joint_b):
            if j not in model.joints:
                raise SacsInputError(f"member {m.name}: joint {j} not defined")
        if m.group not in model.groups:
            raise SacsInputError(f"member {m.name}: group {m.group} not defined")
        mass = model.member_mass_t(m)
        if not math.isfinite(mass) or mass <= 0:
            raise SacsInputError(f"member {m.name}: invalid length or mass")
    plates = set()
    for p in model.plates:
        if not p.name or p.name in plates or len(set(p.joints)) != len(p.joints):
            raise SacsInputError(f"plate {p.name}: blank or duplicate id or repeated corner")
        plates.add(p.name)
        if p.group not in model.plate_groups or any(j not in model.joints for j in p.joints):
            raise SacsInputError(f"plate {p.name}: group or joint not defined")
        mass = model.plate_mass_t(p)
        if not math.isfinite(mass) or mass <= 0:
            raise SacsInputError(f"plate {p.name}: invalid area or mass")
    for ld in model.loads:
        if any(j not in model.joints for j in ld.joints):
            raise SacsInputError(f"load case {ld.case}: joint {ld.joints} not defined")
    for case in model.cases():
        model.load_resultant(case)  # also validates spans and factored loads
