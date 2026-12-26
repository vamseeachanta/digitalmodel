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
    return math.isclose(a, b, rel_tol=rel, abs_tol=abs_)


def _real(value) -> float | None:
    """A finite real number (NumPy scalars included), else None."""
    if isinstance(value, bool) or not isinstance(value, numbers.Real):
        return None
    value = float(value)
    return value if math.isfinite(value) else None


def _vec(value) -> Point | None:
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


def _line_type_mass_per_m(line_type: dict) -> float:
    if line_type.get("Category") == "General":
        return float(line_type["MassPerUnitLength"])
    od, id_ = float(line_type["OD"]), float(line_type["ID"])
    return float(line_type["MaterialDensity"]) * math.pi / 4.0 * (od * od - id_ * id_)


def converted_line_mass_t(doc: dict) -> float:
    """Total line mass [t] of the converted model: sum of rho*A*L per section."""
    types = {t["Name"]: t for t in doc.get("LineTypes") or []}
    return sum(_line_type_mass_per_m(types[name]) * length if name in types else math.nan
               for line in doc.get("Lines") or [] for name, length, _ in line.get(K_LINE_TYPE) or [])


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
            if len(rows) < 2:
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
    lines = {ln["Name"]: ln for ln in doc.get("Lines") or []}
    types = {t["Name"]: t for t in doc.get("LineTypes") or []}
    buoys = {b["Name"]: b for b in doc.get("6DBuoys") or []}
    place = _Placement(buoys)

    # units and reference frame ------------------------------------------------------
    units = (doc.get("General") or {}).get("UnitsSystem", "missing")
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
    expected_nodes = {tuple(round(c, 3) for c in p) for m in model.members for p in model.member_ends(m)}
    actual_nodes = {tuple(round(c, 3) for c in p) for pair in ends.values() for p in pair if p is not None}
    add(Check("node count (joints and offset ends, global)", len(expected_nodes), len(actual_nodes), "exact",
              _status(expected_nodes == actual_nodes), f"{len(model.joints)} joints in the sacinp"))

    # geometry, offsets and lengths (global) ----------------------------------------
    worst_pos, worst_len = 0.0, 0.0
    for m in model.members:
        if m.name not in lines:
            worst_pos = worst_len = math.inf
            continue
        exp_a, exp_b = model.member_ends(m)
        act_a, act_b = ends[m.name]
        if act_a is None or act_b is None:
            worst_pos = math.inf
        else:
            worst_pos = max(worst_pos, math.dist(exp_a, act_a), math.dist(exp_b, act_b))
        length = sum(float(s[1]) for s in lines[m.name].get(K_LINE_TYPE) or [])
        worst_len = max(worst_len, abs(length - model.member_length(m)))
    add(Check("line end positions vs joints + offsets (max error, m)", 0.0, round(worst_pos, 6),
              f"<= {TOL_POSITION_M} m", _status(worst_pos <= TOL_POSITION_M)))
    add(Check("line length vs member length (max error, m)", 0.0, round(worst_len, 6),
              f"<= {TOL_LENGTH_M} m", _status(worst_len <= TOL_LENGTH_M)))
    for m in (m for m in model.members if m.has_offsets):
        joint_len = math.dist(model.joints[m.joint_a], model.joints[m.joint_b])
        act = sum(float(s[1]) for s in lines[m.name].get(K_LINE_TYPE) or []) if m.name in lines else math.nan
        add(Check(f"offset member {m.name} length (m)", round(model.member_length(m), 5), act,
                  f"<= {TOL_LENGTH_M} m", _status(abs(act - model.member_length(m)) <= TOL_LENGTH_M),
                  f"joint-to-joint {joint_len:.3f} m"))
    lo, hi = model.bounding_box()
    pts = [p for pair in ends.values() for p in pair if p is not None]
    if pts:
        act_lo = tuple(min(p[i] for p in pts) for i in range(3))
        act_hi = tuple(max(p[i] for p in pts) for i in range(3))
        bbox_ok = all(abs(a - b) <= TOL_POSITION_M for a, b in zip(lo + hi, act_lo + act_hi))
        actual_box = str([act_lo, act_hi])
    else:
        bbox_ok, actual_box = False, "no line ends"
    add(Check("bounding box (m)", str([lo, hi]), actual_box, f"<= {TOL_POSITION_M} m", _status(bbox_ok)))

    # section properties ---------------------------------------------------------
    for gid, g in model.groups.items():
        lt = types.get(gid)
        if lt is None:
            add(Check(f"GRUP {gid} line type", gid, "missing", "exact", FAILED))
            continue
        ok = (_close(float(lt["OD"]), g.od_m) and _close(float(lt["ID"]), g.od_m - 2 * g.wt_m)
              and _close(float(lt["MaterialDensity"]), g.density_t_m3) and _close(float(lt["E"]), g.young_kpa))
        add(Check(f"GRUP {gid} OD, ID, density, E", f"{g.od_m:.4f}, {g.od_m - 2 * g.wt_m:.4f}, "
                  f"{g.density_t_m3}, {g.young_kpa:.4g}",
                  f"{lt['OD']}, {lt['ID']}, {lt['MaterialDensity']}, {float(lt['E']):.4g}", f"rel {TOL_REL}",
                  _status(ok)))
        area = math.pi / 4.0 * (float(lt["OD"]) ** 2 - float(lt["ID"]) ** 2)
        add(Check(f"GRUP {gid} area (m2)", round(g.section["A"], 8), round(area, 8), f"rel {TOL_REL}",
                  _status(_close(area, g.section["A"]))))

    # each line's sections use its member's GRUP, so that swapped sections cannot pass
    wrong_type = [m.name for m in model.members if m.name in lines
                  and any(str(s[0]) != m.group for s in lines[m.name].get(K_LINE_TYPE) or [[None]])]
    add(Check("line types = member GRUP, every section (lines that differ)", 0, len(wrong_type), "exact",
              _status(not wrong_type), ", ".join(wrong_type[:3])))

    # masses -------------------------------------------------------------------
    sw = model.self_weight()
    line_mass = converted_line_mass_t(doc)
    add(Check("member mass vs converted line mass (t)", round(sw["member_mass_t"], 4), round(line_mass, 4),
              f"rel {TOL_REL}", _status(_close(line_mass, sw["member_mass_t"]))))
    plate_buoys = {n: b for n, b in buoys.items() if n.startswith("PLATE_")}
    plate_masses = [_real(b.get("Mass")) for b in plate_buoys.values()]
    plate_mass = math.nan if None in plate_masses else sum(plate_masses)  # type: ignore[arg-type]
    add(Check("plate mass vs plate buoys (t)", round(sw["plate_mass_t"], 4), round(plate_mass, 4),
              f"<= {TOL_MASS_ROUNDING_T} t per buoy",
              _status(abs(plate_mass - sw["plate_mass_t"]) <= TOL_MASS_ROUNDING_T * max(1, len(model.plates)))))
    for p in model.plates:
        name = f"PLATE_{p.name}"
        at = place.mass_point(name) if name in plate_buoys else None
        err = math.dist(model.plate_centroid(p), at) if at else math.inf
        carried = name in plate_buoys and place.reaches(name, COG_BUOY)
        add(Check(f"plate {p.name} centroid, global (error, m)", 0.0, round(err, 6),
                  f"<= {TOL_POSITION_M} m, connected to {COG_BUOY}", _status(err <= TOL_POSITION_M and carried),
                  "" if carried or name not in plate_buoys else f"{name} is not connected to {COG_BUOY}"))
    cog_mass = _real(cog.get("Mass")) if cog else None
    add(Check("COG reference buoy mass (t)", "<= 0.001", cog.get("Mass", "missing") if cog else "missing",
              "converter default", _status(cog_mass is not None and 0.0 <= cog_mass <= 0.001)))

    # environment --------------------------------------------------------------
    if model.water_depth_m is not None:
        env = doc.get("Environment") or {}
        depth = _real(env.get("WaterDepth"))
        surface = _real(env.get("WaterSurfaceZ", 0.0))
        exp_surface = (model.mudline_z_m or 0.0) + model.water_depth_m
        ok = depth is not None and surface is not None and abs(depth - model.water_depth_m) <= TOL_POSITION_M \
            and abs(surface - exp_surface) <= TOL_POSITION_M
        add(Check("water depth (m): LDOPT vs OrcaFlex Environment", model.water_depth_m,
                  depth if depth is not None else "missing", f"<= {TOL_POSITION_M} m",
                  PASSED if ok else UNSUPPORTED,
                  "" if ok else "the converter writes its template WaterDepth and does not read LDOPT"))

    # applied loads ----------------------------------------------------------------
    _load_checks(model, buoys, plate_buoys, place, add)
    return checks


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
            d = math.dist(point, at) if at is not None else math.inf
            if d < best_d:
                best, best_d = cand, d
        if best is not None:
            del unused[best]
        act_mass = masses.get(best) if best else None
        carried = best is not None and place.reaches(best, COG_BUOY)
        ok = (best is not None and best_d <= TOL_POSITION_M and act_mass is not None
              and abs(act_mass - mass) <= TOL_MASS_ROUNDING_T and carried)
        note = f"position error {best_d:.6f} m" if best else ""
        if best is not None and not carried:
            note += f"; {best} is not connected to {COG_BUOY}, so its weight does not load the structure"
        add(Check(f"{name}: mass (t) and global position", round(mass, 8),
                  "no buoy" if best is None else f"{best}: {act_mass}",
                  f"<= {TOL_MASS_ROUNDING_T} t, <= {TOL_POSITION_M} m, connected to {COG_BUOY}", _status(ok), note))
    add(Check("load buoys without a sacinp load", 0, len(unused), "exact", _status(not unused),
              ", ".join(unused)))

    # Per load, before any summing, so that opposing loads cannot cancel.
    horizontal = sum(math.hypot(f[0], f[1]) for ld in model.loads for f, _ in model.load_parts(ld))
    couples = sum(math.sqrt(sum(c * c for c in model.load_couple(ld))) for ld in model.loads)
    if horizontal > 0.0:
        add(Check("horizontal applied loads carried (sum of |F| per load, kN)", round(horizontal, 4), 0.0,
                  "exact", UNSUPPORTED,
                  "the converted model has no applied-force objects; horizontal loads are not converted"))
    if couples > 0.0:
        add(Check("load couples carried (sum of |M| per load, kN m)", round(couples, 4), 0.0, "exact",
                  UNSUPPORTED, "joint moments and zero-net UNIF couples; the converter writes weights only"))


def tally(checks: list[Check]) -> dict[str, int]:
    """Number of passed, failed and unsupported checks."""
    return {s: sum(c.status == s for c in checks) for s in STATUSES}


def all_passed(checks: list[Check]) -> bool:
    """True only when every check passed; an unsupported check is not a pass."""
    return all(c.status == PASSED for c in checks)
