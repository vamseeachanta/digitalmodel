"""Read a SACS structural input file (sacinp) for checks and open analysis.

This is digitalmodel's own reader, written independently of third-party
converters so that a converted model can be checked against the sacinp.
It reads the cards needed for a tubular frame and its weight:

========  ======================================================  ==========
Card      Fields read (0-based column slices)                     Units
========  ======================================================  ==========
LDOPT     vertical axis [14:16], steel density [24:32]            t/m3
JOINT     id [6:10]; X, Y, Z [11:18], [18:25], [25:32];           m
          extra X, Y, Z [32:39], [39:46], [46:53]; fixity [54:60] cm
GRUP      id [5:8]; section [9:16]; OD [17:23]; WT [23:29];       cm
          E [30:35]; G [35:40]; density [70:76]                   1000 kN/cm2, t/m3
MEMBER    offset flag [6]; joints [7:11], [11:15]; group [16:19]
MEMBER    OFFSETS: end A x, y, z then end B x, y, z,              cm
          six fields of six columns from [35:41]
PGRUP     id [6:9]; thickness [10:16]; density [72:78]            cm, t/m3
PLATE     id [6:10]; joints [11:15] .. [23:27]; group [27:30]
LOADCN    load case [6:10]; LOADLB: case [6:10], label [10:]
LOAD      JOIN: joint [7:11]; FX, FY, FZ [16:23], [23:30], [30:37]  kN
          UNIF: direction [5]; joints [7:11], [11:15];            kN/m, m
          d1 [16:23], w1 [23:30], d2 [30:37], w2 [37:44]
          The keywords after column 56: axes (GLOB), type, label.
========  ======================================================  ==========

Limits: metric files with +Z vertical only; tubular groups given by OD and
WT on the GRUP card; MEMBER offsets in global axes only (flag 1); member
loads in global axes. Anything else raises ``SacsInputError`` so that a
check never passes on a card it did not read. Weights use g = 9.80665 m/s2.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from pathlib import Path

from digitalmodel.structural.mass_properties import (
    MassItem,
    centre_of_gravity_m,
    combine_mass_items,
)
from digitalmodel.structural.parachute.frame_model import tube_section_properties

GRAVITY = 9.80665  # m/s2
CM = 0.01
SACS_MODULUS_TO_KPA = 1.0e7  # 1000 kN/cm2 -> kN/m2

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

    @property
    def section(self) -> dict[str, float]:
        """Tube area A [m2], second moment I [m4] and polar J = 2I [m4]."""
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
    """One LOAD card. Joint loads carry a force; member loads w1 and w2."""

    case: str
    label: str
    kind: str  # "JOIN" or "UNIF"
    joints: tuple[str, ...]
    force_kn: Point = (0.0, 0.0, 0.0)
    direction: str = ""
    d1_m: float | None = None
    d2_m: float | None = None
    w1_kn_m: float = 0.0
    w2_kn_m: float = 0.0


@dataclass
class SacsModel:
    joints: dict[str, Point] = field(default_factory=dict)
    fixity: dict[str, str] = field(default_factory=dict)
    groups: dict[str, Group] = field(default_factory=dict)
    members: list[Member] = field(default_factory=list)
    plate_groups: dict[str, PlateGroup] = field(default_factory=dict)
    plates: list[Plate] = field(default_factory=list)
    loads: list[Load] = field(default_factory=list)
    case_labels: dict[str, str] = field(default_factory=dict)
    steel_density_t_m3: float | None = None

    # ---- geometry -------------------------------------------------------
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

    def plate_area_m2(self, plate: Plate) -> float:
        """Area of a planar polygon from the cross-product fan [m2]."""
        pts = [self.joints[j] for j in plate.joints]
        total = [0.0, 0.0, 0.0]
        for p, q in zip(pts[1:-1], pts[2:]):
            u = [p[i] - pts[0][i] for i in range(3)]
            v = [q[i] - pts[0][i] for i in range(3)]
            cross = (u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2], u[0] * v[1] - u[1] * v[0])
            total = [total[i] + 0.5 * cross[i] for i in range(3)]
        return math.sqrt(sum(c * c for c in total))

    def plate_centroid(self, plate: Plate) -> Point:
        """Area-weighted centroid of the triangle fan [m]."""
        pts = [self.joints[j] for j in plate.joints]
        acc, area = [0.0, 0.0, 0.0], 0.0
        for p, q in zip(pts[1:-1], pts[2:]):
            sub = SacsModel(joints={"a": pts[0], "b": p, "c": q})
            a_t = sub.plate_area_m2(Plate("fan", ("a", "b", "c"), plate.group))
            for i in range(3):
                acc[i] += a_t * (pts[0][i] + p[i] + q[i]) / 3.0
            area += a_t
        return tuple(c / area for c in acc)  # type: ignore[return-value]

    def plate_mass_t(self, plate: Plate) -> float:
        group = self.plate_groups[plate.group]
        return self.plate_area_m2(plate) * group.thickness_m * group.density_t_m3

    def bounding_box(self) -> tuple[Point, Point]:
        used = {m.joint_a for m in self.members} | {m.joint_b for m in self.members}
        pts = [self.joints[j] for j in used]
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

    def load_resultant(self, case: str) -> tuple[Point, Point | None]:
        """Resultant force [kN] of one case and its point of action [m].

        Member loads act along the offset member; a blank d2 means the load
        runs to the far end. The point is None when the resultant is zero.
        """
        parts = [p for ld in self.loads if ld.case == case for p in self._load_points(ld)]
        force = [sum(f[i] for f, _ in parts) for i in range(3)]
        mag = math.sqrt(sum(f * f for f in force))
        if mag == 0.0:
            return tuple(force), None  # type: ignore[return-value]
        # centroid of the loads weighted by their component along the resultant
        unit = [f / mag for f in force]
        weights = [sum(f[i] * unit[i] for i in range(3)) for f, _ in parts]
        point = tuple(sum(w * x[i] for w, (_, x) in zip(weights, parts)) / mag for i in range(3))
        return tuple(force), point  # type: ignore[return-value]

    def _load_points(self, load: Load) -> list[tuple[Point, Point]]:
        if load.kind == "JOIN":
            return [(load.force_kn, self.joints[load.joints[0]])]
        member = self.find_member(*load.joints)
        a, b = self.member_ends(member)
        if (member.joint_a, member.joint_b) != load.joints:
            a, b = b, a
        length = math.dist(a, b)
        start = load.d1_m or 0.0
        end = load.d2_m if load.d2_m else length
        span = end - start
        total = 0.5 * (load.w1_kn_m + load.w2_kn_m) * span
        if total == 0.0:
            return []
        arm = start + span * (load.w1_kn_m + 2.0 * load.w2_kn_m) / (3.0 * (load.w1_kn_m + load.w2_kn_m))
        point = tuple(a[i] + arm / length * (b[i] - a[i]) for i in range(3))
        axis = "XYZ".index(load.direction)
        force = [0.0, 0.0, 0.0]
        force[axis] = total
        return [(tuple(force), point)]  # type: ignore[list-item]

    def find_member(self, joint_a: str, joint_b: str) -> Member:
        for m in self.members:
            if {m.joint_a, m.joint_b} == {joint_a, joint_b}:
                return m
        raise SacsInputError(f"member {joint_a}-{joint_b} not found")


# ---- reading --------------------------------------------------------------
def _num(text: str, default: float | None = None) -> float | None:
    text = text.strip()
    if not text:
        return default
    return float(text)


def _req(text: str, what: str) -> float:
    value = _num(text)
    if value is None:
        raise SacsInputError(f"{what}: blank field")
    return value


def parse_sacinp(source: str | Path) -> SacsModel:
    """Parse a sacinp file path, or its text when ``source`` has newlines."""
    text = source if isinstance(source, str) and "\n" in source else Path(source).read_text(encoding="latin-1")
    model = SacsModel()
    case = ""
    last_member: Member | None = None
    raw_groups: dict[str, tuple[float, float, float, float, float | None]] = {}
    raw_pgroups: dict[str, tuple[float, float | None]] = {}
    for number, raw in enumerate(text.splitlines(), start=1):
        line = raw.rstrip("\r\n").ljust(80)
        key = line[:6]
        where = f"line {number}"
        if key.startswith("LDOPT"):
            axis = line[14:16]
            if axis != "+Z":
                raise SacsInputError(f"{where}: vertical axis {axis!r} is not supported (+Z only)")
            model.steel_density_t_m3 = _num(line[24:32])
        elif key == "JOINT ":
            jid = line[6:10].strip()
            if jid in model.joints:
                raise SacsInputError(f"{where}: second JOINT card for {jid} is not supported")
            xyz = tuple(_req(line[s:s + 7], where) + (_num(line[s + 21:s + 28], 0.0) or 0.0) * CM
                        for s in (11, 18, 25))
            model.joints[jid] = xyz  # type: ignore[assignment]
            model.fixity[jid] = line[54:60].strip()
        elif key.startswith("GRUP"):
            gid = line[5:8].strip()
            if line[9:16].strip():
                raise SacsInputError(f"{where}: GRUP {gid} uses a named section; OD and WT only")
            if gid in raw_groups:
                raise SacsInputError(f"{where}: segmented GRUP {gid} is not supported")
            raw_groups[gid] = (_req(line[17:23], where), _req(line[23:29], where), _req(line[30:35], where),
                               _req(line[35:40], where), _num(line[70:76]))
        elif line.startswith("MEMBER OFFSETS"):
            if last_member is None:
                raise SacsInputError(f"{where}: MEMBER OFFSETS without a MEMBER")
            vals = [(_num(line[35 + 6 * k:41 + 6 * k], 0.0) or 0.0) * CM for k in range(6)]
            model.members[-1] = Member(last_member.joint_a, last_member.joint_b, last_member.group,
                                       tuple(vals[:3]), tuple(vals[3:]))  # type: ignore[arg-type]
            last_member = None
        elif key.startswith("MEMBER"):
            flag = line[6].strip()
            if flag not in ("", "1"):
                raise SacsInputError(f"{where}: MEMBER offset flag {flag!r} (local axes) is not supported")
            last_member = Member(line[7:11].strip(), line[11:15].strip(), line[16:19].strip())
            model.members.append(last_member)
            if not flag:
                last_member = None
        elif key == "PGRUP ":
            raw_pgroups[line[6:9].strip()] = (_req(line[10:16], where), _num(line[72:78]))
        elif key == "PLATE ":
            joints = tuple(j for j in (line[s:s + 4].strip() for s in (11, 15, 19, 23)) if j)
            model.plates.append(Plate(line[6:10].strip(), joints, line[27:30].strip()))
        elif key == "LOADCN":
            case = line[6:10].strip()
        elif key == "LOADLB":
            model.case_labels[line[6:10].strip()] = line[10:].strip()
        elif key.startswith("LOAD") and len(raw.rstrip()) > 16:
            model.loads.append(_parse_load(line, case, where))
    density = model.steel_density_t_m3 or 7.85
    for gid, (od, wt, e, g, rho) in raw_groups.items():
        model.groups[gid] = Group(gid, od * CM, wt * CM, e * SACS_MODULUS_TO_KPA, g * SACS_MODULUS_TO_KPA,
                                  rho or density)
    for pid, (t, rho) in raw_pgroups.items():
        model.plate_groups[pid] = PlateGroup(pid, t * CM, rho or density)
    _validate(model)
    return model


def _parse_load(line: str, case: str, where: str) -> Load:
    words = line[56:].split()
    if len(words) < 2 or words[0] != "GLOB":
        raise SacsInputError(f"{where}: LOAD in {words[:1] or 'unstated'} axes is not supported (GLOB only)")
    kind, label = words[1], (words[2] if len(words) > 2 else "")
    if kind == "JOIN":
        force = tuple(_num(line[s:s + 7], 0.0) or 0.0 for s in (16, 23, 30))
        return Load(case, label, kind, (line[7:11].strip(),), force_kn=force)  # type: ignore[arg-type]
    if kind == "UNIF":
        w1 = _num(line[23:30])
        w2 = _num(line[37:44])
        return Load(case, label, kind, (line[7:11].strip(), line[11:15].strip()), direction=line[5].upper(),
                    d1_m=_num(line[16:23]), d2_m=_num(line[30:37]),
                    w1_kn_m=w1 if w1 is not None else (w2 or 0.0), w2_kn_m=w2 if w2 is not None else (w1 or 0.0))
    raise SacsInputError(f"{where}: LOAD type {kind!r} is not supported")


def _validate(model: SacsModel) -> None:
    for m in model.members:
        for j in (m.joint_a, m.joint_b):
            if j not in model.joints:
                raise SacsInputError(f"member {m.name}: joint {j} not defined")
        if m.group not in model.groups:
            raise SacsInputError(f"member {m.name}: group {m.group} not defined")
    for p in model.plates:
        if p.group not in model.plate_groups or any(j not in model.joints for j in p.joints):
            raise SacsInputError(f"plate {p.name}: group or joint not defined")
