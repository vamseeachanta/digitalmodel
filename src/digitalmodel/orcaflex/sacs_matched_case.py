"""Check an OrcaFlex text model converted from SACS against its sacinp.

The sacinp is read by digitalmodel's own reader (``sacs_input``); the
OrcaFlex .yml is read as plain YAML. No OrcaFlex licence or OrcFxAPI is used.
Written for models from SACS2OrcaFlex (github.com/Maurina98/SACS2OrcaFlex),
which writes one Line per MEMBER, one 6D buoy per PLATE and one 6D buoy per
vertical applied load, all connected to a reference buoy named COG.

Positions are compared in global axes. OrcaFlex places a connected object
relative to its parent (Orcina, "Object connections"), so every line end and
buoy is resolved through its parent chain. Parents must have zero attitude;
the check does not rotate.

Each check returns expected value, actual value, tolerance and a status:

* ``passed``: the converted value agrees within the tolerance;
* ``failed``: it does not;
* ``unsupported``: the sacinp holds something the converted model does not
  carry (for example horizontal loads). Not a pass: ``all_passed`` is False
  while any check is unsupported. ``tally`` counts the three separately.
"""

from __future__ import annotations

import math
import numbers
from collections import deque
from dataclasses import dataclass
from pathlib import Path

import yaml

from digitalmodel.orcaflex.sacs_input import GRAVITY, SacsModel, parse_sacinp

K_CONNECTION = (
    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
    "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo"
)
K_LINE_TYPE = "LineType, Length, TargetSegmentLength"
COG_BUOY = "COG"
GLOBAL_CONNECTIONS = ("Fixed", "Free", "None")

TOL_POSITION_M = 1.0e-3  # converter writes 5 decimals; sacinp joints have 2
TOL_LENGTH_M = 1.0e-4
TOL_REL = 1.0e-6  # masses, section properties
TOL_MASS_ROUNDING_T = 1.0e-6  # buoy masses are written to 8 decimals
TOL_DIAMETER_ROUNDING_M = 5.0e-7  # pipe-mode OD and ID are written to 6 decimals

PASSED, FAILED, UNSUPPORTED = "passed", "failed", "unsupported"
STATUSES = (PASSED, FAILED, UNSUPPORTED)

Point = tuple[float, float, float]


@dataclass(frozen=True)
class Check:
    name: str
    expected: float | str
    actual: float | str
    tolerance: str
    status: str
    note: str = ""

    @property
    def passed(self) -> bool:
        return self.status == PASSED


def _status(ok: bool) -> str:
    return PASSED if ok else FAILED


def _close(a: float, b: float, rel: float = TOL_REL, abs_: float = 0.0) -> bool:
    # Compare endpoints directly: subtracting two nearby values can put
    # an inclusive endpoint just outside the tolerance.
    if _real(a) is None or _real(b) is None:
        return False
    if abs(a) < abs(b):
        a, b = b, a
    tolerance = max(abs_, rel * abs(a))
    return a - tolerance <= b <= a + tolerance


def _within(actual: float, expected: float, tolerance: float) -> bool:
    return math.isfinite(actual) and expected - tolerance <= actual <= expected + tolerance


def _position_error(a: Point, b: Point) -> float:
    """Euclidean distance, keeping an inclusive single-axis limit after subtraction."""
    distance = math.dist(a, b)
    if distance > TOL_POSITION_M:
        # For example, (6.5 + 0.001) - 6.5 is slightly greater than 0.001.
        if sum(x != y for x, y in zip(a, b)) == 1 and all(
            _within(x, y, TOL_POSITION_M) for x, y in zip(a, b)
        ):
            return TOL_POSITION_M
    return distance


def _node_count(points: set[Point]) -> int:
    """Count global positions within the same tolerance as the member ends."""
    # Only representatives within one tolerance along X can match.
    nearby: deque[Point] = deque()
    count = 0
    for point in sorted(points):
        while nearby and point[0] > nearby[0][0] + TOL_POSITION_M:
            nearby.popleft()
        if not any(_position_error(point, node) <= TOL_POSITION_M for node in nearby):
            nearby.append(point)
            count += 1
    return count


def _real(value) -> float | None:
    """A finite real number (NumPy scalars included), else None."""
    if isinstance(value, bool) or not isinstance(value, numbers.Real):
        return None
    try:
        value = float(value)
    except OverflowError:
        return None
    return value if math.isfinite(value) else None


def _vec(value) -> Point | None:
    if isinstance(value, dict):
        return None
    try:
        vals = [_real(v) for v in value]
    except TypeError:
        return None
    if len(vals) != 3 or any(v is None for v in vals):
        return None
    return tuple(vals)  # type: ignore[return-value]


def load_orcaflex_yml(path: str | Path) -> dict:
    text = Path(path).read_text(encoding="utf-8")
    return yaml.safe_load(text)


def _positive(value) -> float:
    number = _real(value)
    return number if number is not None and number > 0 else math.nan


def _pipe_area(line_type: dict) -> float:
    od, inner = _positive(line_type.get("OD")), _positive(line_type.get("ID"))
    if line_type.get("Category") != "Homogeneous pipe" or not od > inner:
        return math.nan
    return math.pi / 4 * (od - inner) * (od + inner)


def _line_type_mass_per_m(line_type: dict) -> float:
    if line_type.get("Category") == "General":
        return _positive(line_type.get("MassPerUnitLength"))
    if any(_real(line_type.get(k, 0)) != 0 for k in ("CoatingThickness", "LiningThickness")):
        return math.nan  # rho*A accounts for bare pipe only
    return _positive(line_type.get("MaterialDensity")) * _pipe_area(line_type)


def _sections(line: dict) -> list[tuple[str, float]]:
    """Invalid rows invalidate both length and mass, even when totals agree."""
    rows = line.get(K_LINE_TYPE)
    invalid = [("", math.nan)]
    if not isinstance(rows, list) or not rows:
        return invalid
    sections = []
    for row in rows:
        if not isinstance(row, (tuple, list)) or len(row) != 3 or not isinstance(row[0], str):
            return invalid
        if not math.isfinite(_positive(row[2])):
            return invalid
        sections.append((row[0], _positive(row[1])))
    return sections


def _named_rows(rows) -> bool:
    return isinstance(rows, list) and all(
        isinstance(row, dict) and isinstance(row.get("Name"), str) and row["Name"].strip()
        for row in rows
    )


def converted_line_mass_t(doc: dict) -> float:
    """Sum rho*A*L [t]. Reject missing or ambiguous tables, return NaN for invalid sections."""
    if not isinstance(doc, dict):
        raise ValueError("OrcaFlex model must be a mapping")
    for key in ("Lines", "LineTypes"):
        rows = doc.get(key)
        if not _named_rows(rows) or not rows or len({row["Name"] for row in rows}) != len(rows):
            raise ValueError(f"{key} must contain uniquely named objects")
    return _line_mass_t(doc["Lines"], {t["Name"]: t for t in doc["LineTypes"]})


def _line_mass_t(lines, types: dict) -> float:
    return sum(_line_type_mass_per_m(types.get(name, {})) * length
               for line in lines for name, length in _sections(line))


# ---- placement through parents ---------------------------------------------------
class _Placement:
    """Global positions of buoys and line ends, with the problems found."""

    def __init__(self, buoys: dict[str, dict]):
        self.buoys = buoys
        self.problems: list[str] = []
        self._cache: dict[str, Point | None] = {}

    def _problem(self, text: str) -> None:
        if text not in self.problems:
            self.problems.append(text)

    def origin(self, parent: str, child: str, chain: tuple[str, ...] = ()) -> Point | None:
        """Global origin of ``parent``'s frame for a connected child."""
        if parent in GLOBAL_CONNECTIONS:
            return (0.0, 0.0, 0.0)
        if parent not in self.buoys:
            self._problem(f"{child}: parent {parent!r} is not a 6D buoy or Fixed")
            return None
        if _vec(self.buoys[parent].get("InitialAttitude", [0, 0, 0])) != (0.0, 0.0, 0.0):
            self._problem(f"{child}: parent {parent} has a non-zero attitude (rotation not checked)")
            return None
        return self.buoy(parent, chain)

    def buoy(self, name: str, chain: tuple[str, ...] = ()) -> Point | None:
        """Global position of a 6D buoy's origin [m]."""
        if name in self._cache:
            return self._cache[name]
        if name in chain:
            self._problem(f"{name}: connection loop {' -> '.join(chain + (name,))}")
            return None
        b = self.buoys[name]
        local = _vec(b.get("InitialPosition"))
        if local is None:
            self._problem(f"{name}: InitialPosition is not three finite numbers")
            self._cache[name] = None
            return None
        parent = str(b.get("Connection", "Fixed"))
        origin = self.origin(parent, name, chain + (name,))
        point = None if origin is None else tuple(origin[i] + local[i] for i in range(3))
        self._cache[name] = point  # type: ignore[assignment]
        return point  # type: ignore[return-value]

    def reaches(self, name: str, target: str) -> bool:
        """True when ``name``'s connection chain passes through ``target``.

        A buoy that is Free, Fixed or None is independent (Orcina, "Object
        connections") and transfers no load to the structure.
        """
        seen: set[str] = set()
        while name in self.buoys and name not in seen:
            seen.add(name)
            name = str(self.buoys[name].get("Connection", "Fixed"))
            if name == target:
                return True
        return False

    def mass_point(self, name: str) -> Point | None:
        """Global centre of mass of a 6D buoy [m]."""
        pos = self.buoy(name)
        b = self.buoys[name]
        com = _vec(b.get("CentreOfMass", [0, 0, 0]))
        att = _vec(b.get("InitialAttitude", [0, 0, 0]))
        if pos is None or com is None:
            return None
        if any(com) and att != (0.0, 0.0, 0.0):
            self._problem(f"{name}: offset centre of mass on a rotated buoy (rotation not checked)")
            return None
        return tuple(pos[i] + com[i] for i in range(3))  # type: ignore[return-value]

    def line_ends(self, line: dict) -> tuple[Point | None, Point | None]:
        rows = line.get(K_CONNECTION) or []
        ends: list[Point | None] = []
        for k in range(2):
            name = f"line {line.get('Name')} end {'AB'[k]}"
            if (not isinstance(rows, list) or len(rows) != 2 or not isinstance(rows[k], (list, tuple))
                    or len(rows[k]) < 4):
                self._problem(f"{name}: connection table missing")
                ends.append(None)
                continue
            row = rows[k]
            local = _vec(row[1:4])
            if len(row) > 8 and row[8] is not None:
                self._problem(f"{name}: z relative to {row[8]!r} is not checked")
                ends.append(None)
                continue
            parent = str(row[0])
            if parent == "Anchored":
                self._problem(f"{name}: Anchored ends (z from seabed) are not checked")
                ends.append(None)
                continue
            if parent != COG_BUOY and not self.reaches(parent, COG_BUOY):
                self._problem(f"{name}: not connected to {COG_BUOY}")
            origin = self.origin(parent, name)
            if local is None:
                self._problem(f"{name}: coordinates are not three finite numbers")
            ends.append(None if origin is None or local is None
                        else tuple(origin[i] + local[i] for i in range(3)))  # type: ignore[arg-type]
        return ends[0], ends[1]


def check_converted_model(sacinp: str | Path, yml: str | Path) -> list[Check]:
    model = parse_sacinp(sacinp)
    doc = load_orcaflex_yml(yml)
    return check_model(model, doc)


def check_model(model: SacsModel, doc: dict) -> list[Check]:
    checks: list[Check] = []
    add = checks.append
    if not isinstance(doc, dict):
        return [Check("OrcaFlex model", "mapping", "missing or malformed", "exact", FAILED)]

    def index(key):
        rows = doc.get(key, [])
        if not _named_rows(rows):
            add(Check(key, "named objects", "malformed", "exact", FAILED))
            return {}
        objects = {row["Name"]: row for row in rows}
        if len(objects) != len(rows):
            add(Check(f"{key} unique names", len(rows), len(objects), "exact", FAILED))
        return objects

    lines, types, buoys = index("Lines"), index("LineTypes"), index("6DBuoys")
    place = _Placement(buoys)

    # units and reference frame ------------------------------------------------------
    general = doc.get("General")
    units = general.get("UnitsSystem", "missing") if isinstance(general, dict) else "missing"
    add(Check("units: OrcaFlex UnitsSystem vs sacinp metric kN (OPTIONS MN)", "SI", units, "exact",
              _status(units == "SI" and model.units == "MN"), "SI here means m, t, kN, s"))
    cog = buoys.get(COG_BUOY, {})
    cog_att = _vec(cog.get("InitialAttitude", [0, 0, 0])) if cog else None
    ref_ok = bool(cog) and cog.get("Connection") == "Fixed" and cog_att == (0.0, 0.0, 0.0)
    add(Check("reference buoy COG: Connection Fixed, attitude zero", "Fixed, (0.0, 0.0, 0.0)",
              f"{cog.get('Connection', 'missing')}, {cog_att}" if cog else "missing", "exact", _status(ref_ok),
              f"position {cog.get('InitialPosition')} is applied to every child" if cog else ""))

    ends = {name: place.line_ends(ln) for name, ln in lines.items()}
    for name in buoys:
        place.buoy(name)
    add(Check("parent connections resolve (lines and buoys)", 0, len(place.problems), "exact",
              _status(not place.problems), "; ".join(place.problems[:3])))

    # counts ---------------------------------------------------------------
    add(Check("member count = line count", len(model.members), len(lines), "exact",
              _status(len(model.members) == len(lines))))
    names_match = sorted(m.name for m in model.members) == sorted(lines)
    add(Check("line names = SACS member labels", "all", "all" if names_match else "differ", "exact",
              _status(names_match)))
    expected_nodes = _node_count({p for m in model.members for p in model.member_ends(m)})
    actual_nodes = _node_count({p for pair in ends.values() for p in pair if p is not None})
    add(Check("node count (joints and offset ends, global)", expected_nodes, actual_nodes, "exact",
              _status(expected_nodes == actual_nodes), f"{len(model.joints)} joints in the sacinp"))

    # geometry, offsets and lengths (global) ----------------------------------------
    sections = {name: _sections(line) for name, line in lines.items()}
    lengths = {name: sum(length for _, length in rows) for name, rows in sections.items()}
    worst_pos, worst_len = 0.0, 0.0
    lengths_ok = True
    for m in model.members:
        if m.name not in lines:
            lengths_ok = False
            worst_pos = worst_len = math.inf
            continue
        exp_a, exp_b = model.member_ends(m)
        act_a, act_b = ends[m.name]
        if act_a is None or act_b is None:
            worst_pos = math.inf
        else:
            worst_pos = max(worst_pos, _position_error(act_a, exp_a), _position_error(act_b, exp_b))
        length = lengths[m.name]
        if not math.isfinite(length):
            length = math.inf
        expected_length = model.member_length(m)
        lengths_ok &= _within(length, expected_length, TOL_LENGTH_M)
        worst_len = max(worst_len, abs(length - expected_length))
    add(Check("line end positions vs joints + offsets (max error, m)", 0.0, round(worst_pos, 6),
              f"<= {TOL_POSITION_M} m", _status(worst_pos <= TOL_POSITION_M)))
    add(Check("line length vs member length (max error, m)", 0.0, round(worst_len, 6),
              f"<= {TOL_LENGTH_M} m", _status(lengths_ok)))
    for m in (m for m in model.members if m.has_offsets):
        joint_len = math.dist(model.joints[m.joint_a], model.joints[m.joint_b])
        act = lengths.get(m.name, math.nan)
        add(Check(f"offset member {m.name} length (m)", round(model.member_length(m), 5), act,
                  f"<= {TOL_LENGTH_M} m", _status(_within(act, model.member_length(m), TOL_LENGTH_M)),
                  f"joint-to-joint {joint_len:.3f} m"))
    lo, hi = model.bounding_box()
    pts = [p for pair in ends.values() for p in pair if p is not None]
    if pts:
        act_lo = tuple(min(p[i] for p in pts) for i in range(3))
        act_hi = tuple(max(p[i] for p in pts) for i in range(3))
        bbox_ok = all(_within(b, a, TOL_POSITION_M) for a, b in zip(lo + hi, act_lo + act_hi))
        actual_box = str([act_lo, act_hi])
    else:
        bbox_ok, actual_box = False, "no line ends"
    add(Check("bounding box (m)", str([lo, hi]), actual_box, f"<= {TOL_POSITION_M} m", _status(bbox_ok)))

    # section properties ---------------------------------------------------------
    mass_rel = TOL_REL  # widened only by the written diameters of pipe-mode WF groups
    for gid, g in model.groups.items():
        lt = types.get(gid)
        if lt is None:
            add(Check(f"GRUP {gid} line type", gid, "missing", "exact", FAILED))
            continue
        if g.named_section is not None and lt.get("Category") == "General":
            _general_wf_checks(gid, g, lt, add)
            continue
        if g.named_section is not None:
            mass_rel = max(mass_rel, _pipe_wf_checks(gid, g, lt, add))
            continue
        # The pinned converter rounds isotropic Poisson ratios to four decimals.
        expected = (g.od_m, g.od_m - 2 * g.wt_m, g.density_t_m3, g.young_kpa)
        actual = tuple(_positive(lt.get(k)) for k in ("OD", "ID", "MaterialDensity", "E"))
        nu = g.young_kpa / (2 * g.shear_kpa) - 1
        actual_nu = _real(lt.get("PoissonRatio"))
        area = _pipe_area(lt)
        for key in ("AdditionalEI", "CoatingThickness", "LiningThickness"):
            if _real(lt.get(key, 0)) != 0:
                add(Check(f"GRUP {gid} bare pipe {key}", 0, str(lt[key]), "exact", FAILED))
        ok = (math.isfinite(area) and all(_close(x, y) for x, y in zip(actual, expected))
              and actual_nu is not None and _within(actual_nu, nu, 5e-5))
        add(Check(f"GRUP {gid} pipe OD, ID, density, E, Poisson ratio",
                  str((*expected, nu)), str((*actual, actual_nu)), f"rel {TOL_REL}, nu abs 5e-5", _status(ok)))
        add(Check(f"GRUP {gid} area (m2)", round(g.section["A"], 8), round(area, 8), f"rel {TOL_REL}",
                  _status(_close(area, g.section["A"]))))

    # each line's sections use its member's GRUP, so that swapped sections cannot pass
    wrong_type = [m.name for m in model.members if m.name not in sections
                  or any(name != m.group for name, _ in sections[m.name])]
    add(Check("line types = member GRUP, every section (lines that differ)", 0, len(wrong_type), "exact",
              _status(not wrong_type), ", ".join(wrong_type[:3])))

    # masses -------------------------------------------------------------------
    sw = model.self_weight()
    line_mass = _line_mass_t(lines.values(), types)
    add(Check("member mass vs converted line mass (t)", round(sw["member_mass_t"], 4), round(line_mass, 4),
              f"rel {mass_rel:.3g}", _status(_close(line_mass, sw["member_mass_t"], rel=mass_rel)),
              "" if mass_rel == TOL_REL else "includes the pipe-mode OD and ID rounding of WF groups"))
    plate_buoys = {n: b for n, b in buoys.items() if n.startswith("PLATE_")}
    plate_masses = {n: _positive(b.get("Mass")) for n, b in plate_buoys.items()}
    plate_mass = sum(plate_masses.values())
    plates_ok = len(plate_buoys) == len(model.plates) and all(
        _within(plate_masses.get(f"PLATE_{p.name}", math.nan), model.plate_mass_t(p), TOL_MASS_ROUNDING_T)
        for p in model.plates
    )
    add(Check("plate mass vs plate buoys (t)", round(sw["plate_mass_t"], 4), round(plate_mass, 4),
              f"<= {TOL_MASS_ROUNDING_T} t per buoy",
              _status(plates_ok)))
    for p in model.plates:
        name = f"PLATE_{p.name}"
        at = place.mass_point(name) if name in plate_buoys else None
        err = _position_error(at, model.plate_centroid(p)) if at else math.inf
        carried = name in plate_buoys and place.reaches(name, COG_BUOY)
        add(Check(f"plate {p.name} centroid, global (error, m)", 0.0, round(err, 6),
                  f"<= {TOL_POSITION_M} m, connected to {COG_BUOY}", _status(err <= TOL_POSITION_M and carried),
                  "" if carried or name not in plate_buoys else f"{name} is not connected to {COG_BUOY}"))
    cog_mass = _real(cog.get("Mass")) if cog else None
    add(Check("COG reference buoy mass (t)", "<= 0.001", cog.get("Mass", "missing") if cog else "missing",
              "converter default", _status(cog_mass is not None and 0.0 <= cog_mass <= 0.001)))

    # environment --------------------------------------------------------------
    if model.water_depth_m is not None:
        env = doc.get("Environment")
        if not isinstance(env, dict):
            add(Check("Environment", "mapping", "missing or malformed", "exact", FAILED))
            env = {}
        depth = _real(env.get("WaterDepth"))
        surface = _real(env.get("WaterSurfaceZ", 0.0))
        exp_surface = (model.mudline_z_m or 0.0) + model.water_depth_m
        ok = depth is not None and surface is not None and _within(depth, model.water_depth_m, TOL_POSITION_M) \
            and _within(surface, exp_surface, TOL_POSITION_M)
        add(Check("water depth (m): LDOPT vs OrcaFlex Environment", model.water_depth_m,
                  depth if depth is not None else "missing", f"<= {TOL_POSITION_M} m",
                  PASSED if ok else UNSUPPORTED,
                  "" if ok else "the converter writes its template WaterDepth and does not read LDOPT"))

    # applied loads ----------------------------------------------------------------
    _load_checks(model, buoys, plate_buoys, place, add)
    return checks


def _pipe_wf_checks(gid: str, g, lt: dict, add) -> float:
    """A SECT WF group converted to an equivalent homogeneous pipe (#6154).

    The pinned converter keeps the area A and the inertia I = sqrt(Iy Iz):
    OD^2 - ID^2 = 4 A / pi and (OD^2 + ID^2) / 16 = I / A, and writes OD and
    ID to six decimals (wf_local README, "Sections by hand"). OD and ID are
    compared within half a final digit; area and mass may then differ from
    the section by pi / 2 (OD + ID) x half a digit, relative to A. Returns
    that relative bound for the member-mass check.
    """
    s = g.section
    inertia = math.sqrt(s["Iy"] * s["Iz"])
    total, diff = 16.0 * inertia / s["A"], 4.0 * s["A"] / math.pi
    id_squared = (total - diff) / 2.0
    if id_squared < 0.0:
        add(Check(f"GRUP {gid} equivalent pipe ID squared (m2)", ">= 0", id_squared,
                  "exact", FAILED, "No real ID satisfies the section area and inertia"))
        return TOL_REL
    exp_od, exp_id = math.sqrt((total + diff) / 2.0), math.sqrt(id_squared)
    actual = tuple(_positive(lt.get(k)) for k in ("OD", "ID", "MaterialDensity", "E"))
    nu = g.young_kpa / (2 * g.shear_kpa) - 1
    actual_nu = _real(lt.get("PoissonRatio"))
    area = _pipe_area(lt)
    ok = (math.isfinite(area)
          and _within(actual[0], exp_od, TOL_DIAMETER_ROUNDING_M)
          and _within(actual[1], exp_id, TOL_DIAMETER_ROUNDING_M)
          and _close(actual[2], g.density_t_m3) and _close(actual[3], g.young_kpa)
          and actual_nu is not None and _within(actual_nu, nu, 5e-5))
    add(Check(f"GRUP {gid} equivalent pipe OD, ID (A, sqrt(Iy Iz)), density, E, Poisson ratio",
              str((round(exp_od, 9), round(exp_id, 9), g.density_t_m3, g.young_kpa, nu)),
              str((*actual, actual_nu)), f"OD, ID abs {TOL_DIAMETER_ROUNDING_M} m; rel {TOL_REL}; nu abs 5e-5",
              _status(ok), "wide flange as the annulus of equal A and sqrt(Iy Iz)"))
    rel = max(TOL_REL, math.pi / 2.0 * (exp_od + exp_id) * TOL_DIAMETER_ROUNDING_M / s["A"])
    add(Check(f"GRUP {gid} area (m2)", round(s["A"], 8), round(area, 8), f"rel {rel:.3g}",
              _status(_close(area, s["A"], rel=rel)), "OD and ID rounding to six decimals"))
    return rel


def _general_wf_checks(gid: str, g, lt: dict, add) -> None:
    """A SECT WF group converted to a General line type (#6154).

    EA = E A, mass per metre = rho A and GJ = G J are compared one to one.
    The two bending stiffnesses are compared as a sorted pair with E Iy and
    E Iz: which OrcaFlex axis takes which SACS inertia is not established
    against Bentley's convention, so a swap is not detected here.
    """
    s = g.section
    # General mode writes a solid equal-area circle to six decimals.
    diameter = math.sqrt(4 * s["A"] / math.pi)
    if _real(lt.get("ID")) != 0 or not _within(_positive(lt.get("OD")), diameter, 5e-7):
        add(Check(f"GRUP {gid} General OD, ID (m)", str((diameter, 0)),
                  str((lt.get("OD"), lt.get("ID"))), "OD abs 5e-7 m, ID exact", FAILED))
    nu = g.young_kpa / (2 * g.shear_kpa) - 1
    expected = (g.young_kpa * s["A"], g.density_t_m3 * s["A"], g.shear_kpa * s["J"])
    actual = tuple(_positive(lt.get(k)) for k in ("EA", "MassPerUnitLength", "GJ"))
    actual_nu = _real(lt.get("PoissonRatio"))
    ok = (all(_close(x, y) for x, y in zip(actual, expected))
          and actual_nu is not None and _within(actual_nu, nu, 5e-5))
    add(Check(f"GRUP {gid} General EA, mass per m, GJ, Poisson ratio",
              str((*expected, nu)), str((*actual, actual_nu)), f"rel {TOL_REL}, nu abs 5e-5", _status(ok)))
    pair = tuple(sorted(g.young_kpa * s[k] for k in ("Iy", "Iz")))
    given = tuple(_positive(lt.get(k)) for k in ("EIx", "EIy"))
    ok = all(math.isfinite(x) for x in given) and all(_close(x, y) for x, y in zip(sorted(given), pair))
    add(Check(f"GRUP {gid} General bending stiffnesses EIx, EIy (as a pair)", str(pair), str(given),
              f"rel {TOL_REL}", _status(ok),
              "sorted pair vs E Iy, E Iz; the axis assignment is not established"))


def _load_checks(model: SacsModel, buoys: dict, plate_buoys: dict, place: _Placement, add) -> None:
    load_buoys = {n: b for n, b in buoys.items() if n != COG_BUOY and n not in plate_buoys}
    expected = []  # (name, mass t, global point)
    for ld in model.loads:
        for force, point in model.load_parts(ld):
            if force[2] != 0.0:
                where = ld.joints[0] if ld.kind == "JOIN" else "-".join(ld.joints)
                expected.append((f"load buoy: case {ld.case} {ld.label} {ld.kind} at {where}",
                                 -force[2] / GRAVITY, point))
    masses = {n: _real(b.get("Mass")) for n, b in load_buoys.items()}
    total_v = sum(m * GRAVITY for _, m, _ in expected)
    actual_v = math.nan if None in masses.values() else sum(masses.values()) * GRAVITY  # type: ignore[misc]
    add(Check("vertical applied loads vs load-buoy weight (kN)", round(total_v, 4), round(actual_v, 4),
              f"<= {TOL_MASS_ROUNDING_T * GRAVITY:.1e} kN per buoy",
              _status(abs(actual_v - total_v) <= TOL_MASS_ROUNDING_T * GRAVITY * max(1, len(load_buoys)))))

    unused = dict.fromkeys(load_buoys)
    for name, mass, point in expected:
        best, best_d = None, math.inf
        for cand in unused:
            at = place.mass_point(cand)
            d = _position_error(at, point) if at is not None else math.inf
            # Several cases may put different loads at the same joint.
            if (d <= TOL_POSITION_M and masses[cand] is not None
                    and _within(masses[cand], mass, TOL_MASS_ROUNDING_T) and place.reaches(cand, COG_BUOY)):
                best, best_d = cand, d
                break
            if d < best_d:
                best, best_d = cand, d
        if best is not None:
            del unused[best]
        act_mass = masses.get(best) if best else None
        carried = best is not None and place.reaches(best, COG_BUOY)
        ok = (best is not None and best_d <= TOL_POSITION_M and act_mass is not None and act_mass > 0 and mass > 0
              and _within(act_mass, mass, TOL_MASS_ROUNDING_T) and carried)
        note = f"position error {best_d:.6f} m" if best else ""
        if best is not None and not carried:
            note += f"; {best} is not connected to {COG_BUOY}, so its weight does not load the structure"
        add(Check(f"{name}: mass (t) and global position", round(mass, 8),
                  "no buoy" if best is None else f"{best}: {act_mass}",
                  f"<= {TOL_MASS_ROUNDING_T} t, <= {TOL_POSITION_M} m, connected to {COG_BUOY}", _status(ok), note))
    add(Check("load buoys without a sacinp load", 0, len(unused), "exact", _status(not unused),
              ", ".join(unused)))

    # Per load, before any summing, so that opposing loads cannot cancel.
    horizontal = 0.0
    for ld in model.loads:
        if ld.kind == "JOIN":
            horizontal += math.hypot(*ld.force_kn[:2])
        elif ld.direction in ("X", "Y"):
            span = model.unif_span(ld)
            a, b = span.w_start, span.w_end
            if a < 0 < b or b < 0 < a:
                # Integrate |w| as two triangles split at the zero crossing.
                fraction = abs(a) / (abs(a) + abs(b))
                horizontal += (span.end_m - span.start_m) * (abs(a) * fraction + abs(b) * (1 - fraction)) / 2
            else:
                horizontal += abs(span.total_kn)
        else:
            span = model.unif_span(ld)
            if span.total_kn == 0 and span.w_start and span.a[:2] == span.b[:2]:
                # Axial triangles on a vertical member also have zero couple.
                missing = abs(span.w_start) * (span.end_m - span.start_m) / 2
                add(Check(f"case {ld.case} {span.member.name} vertical axial load (integral of |w|, kN)",
                          missing, 0.0, "exact", UNSUPPORTED))
    couples = sum(math.hypot(*model.load_couple(ld)) for ld in model.loads)
    if horizontal > 0.0:
        add(Check("horizontal applied loads carried (sum of |F| per load, kN)", round(horizontal, 4) or horizontal, 0.0,
                  "exact", UNSUPPORTED,
                  "the converted model has no applied-force objects; horizontal loads are not converted"))
    if couples > 0.0:
        add(Check("load couples carried (sum of |M| per load, kN m)", round(couples, 4) or couples, 0.0, "exact",
                  UNSUPPORTED, "joint moments and zero-net UNIF couples; the converter writes weights only"))


def tally(checks: list[Check]) -> dict[str, int]:
    """Number of passed, failed and unsupported checks."""
    return {s: sum(c.status == s for c in checks) for s in STATUSES}


def all_passed(checks: list[Check]) -> bool:
    """True only when every check passed; an unsupported check is not a pass."""
    return bool(checks) and all(c.status == PASSED for c in checks)
