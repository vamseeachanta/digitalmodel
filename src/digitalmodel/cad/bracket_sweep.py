"""Scripted design sweep: L-bracket concepts -> gmsh -> CalculiX -> ranked table (#5906).

Deterministic chain, no judgement in the loop:

1. ``l_bracket_profile`` (``cad.generators.families``) gives each concept's outline.
2. gmsh (built-in geometry kernel, no OpenCascade needed) extrudes the outline and meshes
   it with quadratic tetrahedra (gmsh "Tetrahedron 10" -> CalculiX C3D10).
3. ``solvers.calculix.FEMChain`` writes the deck, runs ``ccx`` and reads the FRD file.
4. The concepts are ranked and written as CSV and HTML.

Load case and basis (one for the whole sweep, stated in every output):

- Fixed (all three translations) on the flange back face x = -flange_thickness.
- Tip load ``load_n`` in -z, split equally over the nodes of the arm tip face x = length.
- Steel S355: E = 210 000 MPa, nu = 0.3, density 7850 kg/m^3, fy = 355 MPa
  (EN 10025-2, nominal thickness <= 16 mm).
- Allowable von Mises stress = fy / 1.5 = 236.7 MPa. The factor 1.5 is a screening factor
  chosen for this sweep, not a code clause; utilisation = peak von Mises / allowable.
- Peak von Mises is the largest nodal (extrapolated, averaged) value outside two stated
  exclusion zones: within one arm thickness of the loaded tip face (equal nodal forces are
  not a consistent traction) and the nodes on the fixed face itself (clamp singularity).
  The fillet and the arm root are inside the evaluated region.

Units: mm, N, MPa; mass in kg.
"""

from __future__ import annotations

import csv
import html
import math
import numbers
import os
import time
from concurrent.futures import ProcessPoolExecutor
from dataclasses import dataclass
from fractions import Fraction
from pathlib import Path

import numpy as np

from digitalmodel.cad.generators.families import l_bracket_profile, l_bracket_volume

PARAMS = ("length", "width", "thickness", "flange_height", "flange_thickness", "fillet_r")

E_MPA = 210_000.0
NU = 0.3
DENSITY_KG_MM3 = 7850e-9
FY_MPA = 355.0
MAX_THICKNESS_MM = 16.0  # fy = 355 MPa holds for nominal thickness <= 16 mm only (EN 10025-2)
GAMMA = 1.5
ALLOWABLE_MPA = FY_MPA / GAMMA
DEFAULT_LOAD_N = 500.0
BASIS = (f"S355 steel, E = {E_MPA:.0f} MPa, nu = {NU}, density 7850 kg/m^3; fy = {FY_MPA:.0f} MPa "
         f"(EN 10025-2, t <= 16 mm); allowable von Mises = fy / {GAMMA} = {ALLOWABLE_MPA:.1f} MPa "
         "(screening factor chosen for this sweep, not a code clause). Fixed flange back face; "
         "tip load in -z split equally over the tip-face nodes.")


@dataclass(frozen=True)
class Concept:
    concept_id: str
    length: float
    width: float
    thickness: float
    flange_height: float
    flange_thickness: float
    fillet_r: float

    def __post_init__(self):
        # The basis uses fy = 355 MPa, which S355 only has up to 16 mm (345 MPa over 16 to
        # 40 mm). Refuse thicker plate rather than over-rate it. NaN is left to l_bracket_volume.
        for name in ("thickness", "flange_thickness"):
            v = getattr(self, name)
            if v > MAX_THICKNESS_MM:
                raise ValueError(f"{self.concept_id}: {name} = {v:g} mm exceeds {MAX_THICKNESS_MM:g} mm, "
                                 f"the thickness range of fy = {FY_MPA:g} MPa in this basis")

    def params(self) -> dict:
        return {p: getattr(self, p) for p in PARAMS}


def read_concepts(path) -> list[Concept]:
    """Read the parameter table (CSV with ``concept_id`` and the six parameters, mm)."""
    with open(path, newline="", encoding="utf-8") as fh:
        rows = list(csv.DictReader(fh))
    if not rows:
        raise ValueError(f"parameter table {path} has no rows")
    out = []
    for row in rows:
        missing = [p for p in ("concept_id", *PARAMS) if p not in row]
        if missing:
            raise ValueError(f"parameter table lacks columns {missing}")
        c = Concept(row["concept_id"], *(float(row[p]) for p in PARAMS))
        l_bracket_volume(**c.params())  # refuses an unbuildable concept before any meshing
        out.append(c)
    ids = [c.concept_id for c in out]
    if len(set(ids)) != len(ids):
        raise ValueError("concept_id values must be unique")
    return out


# ---------------------------------------------------------------- mesh


def default_element_size(c: Concept) -> float:
    """Global size: two quadratic elements through the arm thickness."""
    return c.thickness / 2.0


def mesh_bracket(c: Concept, element_size: float | None = None, fillet_size: float | None = None):
    """Mesh one concept with quadratic tetrahedra. Returns (nodes, elements, node_sets).

    ``nodes`` is an (n, 3) array; ``elements`` maps the gmsh type name to a dict with
    zero-based ``connectivity``; node sets are FIX (flange back face) and LOAD (tip face).
    """
    import gmsh  # noqa: PLC0415 - optional native dependency

    h = element_size or default_element_size(c)
    if fillet_size is None:
        fillet_size = min(h, c.fillet_r / 3.0) if c.fillet_r > 0 else h
    hf = fillet_size
    segs = l_bracket_profile(**c.params())
    gmsh.initialize(interruptible=False)
    try:
        gmsh.option.setNumber("General.Terminal", 0)
        gmsh.model.add(c.concept_id)
        geo = gmsh.model.geo
        pts = {}

        def pt(xz, lc):
            if xz not in pts:
                pts[xz] = geo.addPoint(xz[0], 0.0, xz[1], lc)
            return pts[xz]

        curves = []
        for seg in segs:
            if seg[0] == "line":
                lc0 = hf if seg[1] in _fillet_ends(c) else h
                lc1 = hf if seg[2] in _fillet_ends(c) else h
                curves.append(geo.addLine(pt(seg[1], lc0), pt(seg[2], lc1)))
            else:
                centre = geo.addPoint(seg[2][0], 0.0, seg[2][1], hf)
                curves.append(geo.addCircleArc(pt(seg[1], hf), centre, pt(seg[3], hf)))
        loop = geo.addCurveLoop(curves)
        surf = geo.addPlaneSurface([loop])
        geo.extrude([(2, surf)], 0.0, c.width, 0.0)
        geo.synchronize()
        gmsh.option.setNumber("Mesh.ElementOrder", 2)
        gmsh.option.setNumber("Mesh.SecondOrderLinear", 0)
        gmsh.option.setNumber("Mesh.MeshSizeExtendFromBoundary", 1)
        gmsh.model.mesh.generate(3)
        gmsh.model.mesh.removeDuplicateNodes()

        tags, coords, _ = gmsh.model.mesh.getNodes()
        order = np.argsort(tags)
        tags = tags[order]
        nodes = coords.reshape(-1, 3)[order]
        index = {int(t): i for i, t in enumerate(tags)}
        elements = {}
        for etype in gmsh.model.mesh.getElementTypes(dim=3):
            _, enodes = gmsh.model.mesh.getElementsByType(etype)
            name, _, _, npn = gmsh.model.mesh.getElementProperties(etype)[:4]
            conn = np.array([index[int(t)] for t in enodes], dtype=np.int64).reshape(-1, npn)
            if name == "Tetrahedron 10":
                # gmsh orders the last two mid-edge nodes (3-4), (2-4) in one-based numbering
                # (gmsh reference manual, "Node ordering", Tetrahedron10 figure; p. 408 of the
                # 5.0.0 edition). CalculiX C3D10 wants (2-4), (3-4) (CalculiX 2.24 manual,
                # section 6.2.7, p. 99, and Fig. 63, p. 101; shape functions 9 = 4*xi*ze and
                # 10 = 4*et*ze in src/shape10tet.f). INPWriter copies connectivity unchanged,
                # so swap here.
                conn = conn[:, [0, 1, 2, 3, 4, 5, 6, 7, 9, 8]]
            elements[name] = {"connectivity": conn, "dimension": 3}
    finally:
        gmsh.finalize()

    # keep only nodes used by volume elements (drops the arc-centre construction point)
    used = np.unique(np.concatenate([e["connectivity"].ravel() for e in elements.values()]))
    remap = -np.ones(len(nodes), dtype=np.int64)
    remap[used] = np.arange(len(used))
    nodes = nodes[used]
    for e in elements.values():
        e["connectivity"] = remap[e["connectivity"]]
    tol = 1e-6 * max(c.length, c.flange_height)
    node_sets = {
        "FIX": np.flatnonzero(np.abs(nodes[:, 0] + c.flange_thickness) < tol).tolist(),
        "LOAD": np.flatnonzero(np.abs(nodes[:, 0] - c.length) < tol).tolist(),
    }
    if not node_sets["FIX"] or not node_sets["LOAD"]:
        raise ValueError(f"{c.concept_id}: fixed or loaded face has no nodes")
    return nodes, elements, node_sets


def _fillet_ends(c: Concept):
    r, t = c.fillet_r, c.thickness
    return {(r, t), (0.0, t + r)} if r > 0 else {(0.0, t)}


def mesh_volume(nodes, elements) -> float:
    """Volume of the straight-sided tetrahedra on the corner nodes (geometry check)."""
    vol = 0.0
    for e in elements.values():
        conn = e["connectivity"][:, :4]
        a, b, cc, d = (nodes[conn[:, k]] for k in range(4))
        vol += np.abs(np.einsum("ij,ij->i", b - a, np.cross(cc - a, d - a))).sum() / 6.0
    return float(vol)


# ---------------------------------------------------------------- solve


def solve_concept(c: Concept, work_dir, *, load_n: float = DEFAULT_LOAD_N,
                  element_size: float | None = None, keep_fields: bool = False) -> dict:
    """Mesh, solve and post-process one concept. Returns a flat result dict."""
    from digitalmodel.solvers.calculix.fem_chain import FEMChain  # noqa: PLC0415

    t0 = time.perf_counter()
    nodes, elements, sets = mesh_bracket(c, element_size)
    t_mesh = time.perf_counter() - t0
    chain = FEMChain(Path(work_dir))
    chain.set_mesh(nodes, elements, node_sets=sets)
    per_node = load_n / len(sets["LOAD"])
    chain.setup_analysis(
        material={"name": "S355", "E": E_MPA, "nu": NU},
        loads=[{"type": "cload", "node_set": "LOAD", "magnitude": per_node, "direction": (0, 0, -1)}],
        boundary_conditions=[{"node_set": "FIX", "dof_start": 1, "dof_end": 3}],
    )
    status = chain.solve(n_threads=1)
    if not status["success"]:
        raise RuntimeError(f"{c.concept_id}: ccx failed: {status['stderr'] or status['message']}")
    res = chain.extract_results()
    t_total = time.perf_counter() - t0

    peak, peak_xyz = peak_von_mises(nodes, res["fields"]["stresses"], c)
    disp = res["fields"]["displacements"]
    max_defl = max(math.sqrt(d["dx"] ** 2 + d["dy"] ** 2 + d["dz"] ** 2) for d in disp.values())
    volume = l_bracket_volume(**c.params())
    out = {
        "concept_id": c.concept_id, **c.params(),
        "mass_kg": volume * DENSITY_KG_MM3,
        "mesh_volume_ratio": mesh_volume(nodes, elements) / volume,
        "n_nodes": len(nodes),
        "n_elements": sum(len(e["connectivity"]) for e in elements.values()),
        "element_size_mm": element_size or default_element_size(c),
        "max_von_mises_mpa": peak,
        "peak_at_mm": "({:.1f}, {:.1f}, {:.1f})".format(*peak_xyz),
        "max_deflection_mm": max_defl,
        "utilisation": peak / ALLOWABLE_MPA,
        "mesh_s": t_mesh,
        "wall_s": t_total,
    }
    if keep_fields:
        out["_nodes"], out["_fields"] = nodes, res["fields"]
    return out


def von_mises(s: dict) -> float:
    xx, yy, zz, xy, yz, zx = (float(s[k]) for k in ("sxx", "syy", "szz", "sxy", "syz", "szx"))
    if not all(map(math.isfinite, (xx, yy, zz, xy, yz, zx))):
        raise ValueError("stress components must be finite")
    return math.sqrt(0.5 * ((xx - yy) ** 2 + (yy - zz) ** 2 + (zz - xx) ** 2)
                     + 3.0 * (xy ** 2 + yz ** 2 + zx ** 2))


def _stress_nodes(nodes, stresses):
    for node_id, s in stresses.items():
        if (not isinstance(node_id, numbers.Integral)
                or isinstance(node_id, (bool, np.timedelta64))
                or not 1 <= int(node_id) <= len(nodes)):
            raise ValueError("stress node ID must be an integer from 1 to the node count")
        yield nodes[int(node_id) - 1], s


def peak_von_mises(nodes, stresses: dict, c: Concept):
    """Largest nodal von Mises outside the stated exclusion zones (see module docstring)."""
    best, where = -1.0, (math.nan,) * 3
    tol = 1e-6 * max(c.length, c.flange_height)
    for (x, y, z), s in _stress_nodes(nodes, stresses):
        if x > c.length - c.thickness or abs(x + c.flange_thickness) < tol:
            continue
        vm = von_mises(s)
        if vm > best:
            best, where = vm, (x, y, z)
    if best < 0:
        raise ValueError(f"{c.concept_id}: no stress node in the evaluated region")
    return best, where


# ---------------------------------------------------------------- closed-form check


def beam_bending_stress(load_n, length, x, width, thickness) -> float:
    """Euler-Bernoulli cantilever, tip load: sigma_xx at the outer fibre at distance x
    from the root, sigma = M c / I = 6 F (L - x) / (b t^2) (e.g. Roark's Formulas for
    Stress and Strain, 8th ed., table 8.1 case 1a with sigma = M c / I)."""
    for name, v in dict(load_n=load_n, length=length, width=width, thickness=thickness).items():
        if not (math.isfinite(v) and v > 0):
            raise ValueError(f"{name} must be finite and > 0, got {v!r}")
    if not 0 <= x <= length:
        raise ValueError("x must lie on the arm, 0 <= x <= length")
    return 6.0 * load_n * (length - x) / (width * thickness ** 2)


def fe_top_fibre_stress(nodes, stresses: dict, c: Concept, x: float, half_band: float | None = None):
    """sigma_xx on the arm top surface (z = thickness) at station x: a straight-line fit of
    the top-surface nodal values within +-half_band of x, over the full width."""
    band = half_band if half_band is not None else 0.1 * c.length
    tol = 1e-6 * max(c.length, c.flange_height)
    xs, sx = [], []
    for (px, _, pz), s in _stress_nodes(nodes, stresses):
        if abs(pz - c.thickness) < tol and abs(px - x) <= band:
            xs.append(px)
            sx.append(s["sxx"])
    if len(xs) < 3:
        raise ValueError("too few top-surface nodes near the station")
    if len(set(xs)) < 2 or not np.isfinite(sx).all():
        raise ValueError("need finite stresses at distinct longitudinal stations")
    (slope, icpt), _, fit_rank, _, _ = np.polyfit(xs, sx, 1, full=True)
    if fit_rank != 2:
        raise ValueError("top-surface stress fit is rank deficient")
    return float(slope * x + icpt), len(xs)


def closed_form_check(fe_value: float, reference: float, tolerance: float = 0.05) -> dict:
    """Pass/fail record: |FE - reference| <= tolerance * |reference| (both ends inclusive).

    The gate is evaluated exactly on the decimal values the floats print as (their shortest
    repr), so its decision does not depend on units: 0.95 and 1.05 against 1.00 pass just
    as 95 and 105 against 100 do. Binary64 forms fail some exact endpoints: |1.05 - 1.0| and
    105 / 100 - 1 are both 0.050000000000000044, and 3e-06 - 0.05 * 3e-06 is
    2.8500000000000002e-06, above 2.85e-06. The reported error is still fe / reference - 1."""
    if any(isinstance(v, (bool, np.bool_)) for v in (fe_value, reference, tolerance)):
        raise ValueError("comparison values and tolerance must be real numbers")
    fe_value, reference, tolerance = float(fe_value), float(reference), float(tolerance)
    if not (math.isfinite(fe_value) and math.isfinite(reference)) or reference == 0:
        raise ValueError("finite values and a non-zero reference are required")
    if not (math.isfinite(tolerance) and tolerance >= 0):
        raise ValueError(f"tolerance must be finite and >= 0, got {tolerance!r}")
    fe_q, ref_q, tol_q = (Fraction(repr(v)) for v in (fe_value, reference, tolerance))
    err = fe_value / reference - 1.0
    return {"fe": fe_value, "reference": reference, "error": err, "tolerance": tolerance,
            "status": "PASS" if abs(fe_q - ref_q) <= tol_q * abs(ref_q) else "FAIL"}


def convergence_check(coarse: float, fine: float, tolerance: float = 0.05) -> dict:
    """Two-mesh check: |coarse - fine| <= tolerance * |fine| (the fine mesh is the comparator)."""
    return closed_form_check(coarse, fine, tolerance)


# ---------------------------------------------------------------- rank and report


def _is_real(v) -> bool:
    """A real number, including NumPy scalars such as np.int32 and np.float32; not bool."""
    return isinstance(v, numbers.Real) and not isinstance(v, (bool, np.bool_))


def rank(results: list[dict], allowable: float = ALLOWABLE_MPA) -> list[dict]:
    """Rank concepts: those with utilisation <= 1 first, lightest first (deflection breaks
    ties); then the rest by utilisation, lowest first. Adds ``rank`` and ``status``."""
    if not (_is_real(allowable) and math.isfinite(allowable) and allowable > 0):
        raise ValueError(f"allowable must be finite and > 0 MPa, got {allowable!r}")
    for r in results:
        for k in ("mass_kg", "max_von_mises_mpa", "max_deflection_mm"):
            v = r[k]
            if not (_is_real(v) and math.isfinite(v) and v >= 0):
                raise ValueError(f"{r.get('concept_id')}: {k} must be finite and >= 0, got {v!r}")
    out = []
    for r in results:
        u = r["max_von_mises_mpa"] / allowable
        out.append({**r, "utilisation": u, "status": "OK" if u <= 1.0 else "OVER"})
    ok = sorted((r for r in out if r["status"] == "OK"), key=lambda r: (r["mass_kg"], r["max_deflection_mm"]))
    over = sorted((r for r in out if r["status"] == "OVER"), key=lambda r: (r["utilisation"], r["mass_kg"]))
    ranked = ok + over
    for i, r in enumerate(ranked, 1):
        r["rank"] = i
    return ranked


COLUMNS = ("rank", "concept_id", *PARAMS, "mass_kg", "max_von_mises_mpa", "max_deflection_mm",
           "utilisation", "status", "peak_at_mm", "n_nodes", "n_elements", "element_size_mm",
           "mesh_volume_ratio", "mesh_s", "wall_s")
FMT = {"mass_kg": "{:.4f}", "max_von_mises_mpa": "{:.1f}", "max_deflection_mm": "{:.4f}",
       "utilisation": "{:.3f}", "mesh_volume_ratio": "{:.5f}", "mesh_s": "{:.2f}", "wall_s": "{:.2f}",
       "element_size_mm": "{:.2f}"}


def _fmt(k, v):
    return FMT[k].format(v) if k in FMT and isinstance(v, float) else (
        f"{v:g}" if isinstance(v, float) else str(v))


def write_csv(ranked, path, notes: list[str]):
    with open(path, "w", newline="", encoding="utf-8") as fh:
        for n in notes:
            fh.write(f"# {n}\n")
        w = csv.writer(fh)
        w.writerow(COLUMNS)
        for r in ranked:
            w.writerow([_fmt(k, r[k]) for k in COLUMNS])


def write_html(ranked, path, notes: list[str], title="L-bracket design sweep"):
    head = "".join(f"<th>{html.escape(k)}</th>" for k in COLUMNS)
    body = "\n".join(
        "<tr class='{}'>{}</tr>".format(r["status"].lower(),
                                       "".join(f"<td>{html.escape(_fmt(k, r[k]))}</td>" for k in COLUMNS))
        for r in ranked)
    note_html = "\n".join(f"<li>{html.escape(n)}</li>" for n in notes)
    Path(path).write_text(f"""<!doctype html>
<html><head><meta charset="utf-8"><title>{html.escape(title)}</title>
<style>body{{font-family:sans-serif;margin:1.5em}}table{{border-collapse:collapse;font-size:12px}}
td,th{{border:1px solid #bbb;padding:2px 6px;text-align:right}}tr.over{{background:#fde2e2}}
th{{background:#eee}}</style></head><body>
<h1>{html.escape(title)}</h1>
<table><thead><tr>{head}</tr></thead><tbody>
{body}
</tbody></table>
<p>Table 1. Concepts ranked: utilisation &le; 1 first by mass, then the rest by utilisation.</p>
<h2>Notes</h2><ul>
{note_html}
</ul></body></html>
""", encoding="utf-8")


# ---------------------------------------------------------------- sweep


def _solve_one(args):
    c, work_dir, load_n = args
    return solve_concept(c, Path(work_dir), load_n=load_n)


def _write_dir_index(root: Path, rows: list[tuple[str, str, str]]):
    """Record which concept each generated solve directory holds (``index.csv`` in ``root``)."""
    root.mkdir(parents=True, exist_ok=True)
    with open(root / "index.csv", "w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh)
        w.writerow(("directory", "concept_id", "solve"))
        w.writerows(rows)


def sweep_dirs(concepts: list[Concept], work_root) -> list[Path]:
    """One generated directory per concept, ``<work_root>/sweep/<n>``. The names never use the
    concept ID, so no ID can collide with another solve's directory or leave ``work_root``."""
    width = max(3, len(str(len(concepts))))
    return [Path(work_root) / "sweep" / f"{i:0{width}d}" for i in range(1, len(concepts) + 1)]


def run_sweep(concepts: list[Concept], work_root, *, load_n=DEFAULT_LOAD_N, jobs: int = 1) -> tuple[list[dict], float]:
    """Solve every concept (``jobs`` processes, one ccx thread each). Returns (results, wall s).

    Each concept is solved in its own generated directory (``sweep_dirs``); the mapping from
    directory to concept ID is written to ``<work_root>/sweep/index.csv``."""
    t0 = time.perf_counter()
    dirs = sweep_dirs(concepts, work_root)
    _write_dir_index(Path(work_root) / "sweep", [(d.name, c.concept_id, "sweep") for c, d in zip(concepts, dirs)])
    tasks = [(c, str(d), load_n) for c, d in zip(concepts, dirs)]
    if jobs > 1:
        with ProcessPoolExecutor(max_workers=jobs) as pool:
            results = list(pool.map(_solve_one, tasks))
    else:
        results = [_solve_one(t) for t in tasks]
    return results, time.perf_counter() - t0


def check_concept(c: Concept, work_root, *, load_n=DEFAULT_LOAD_N) -> tuple[list[str], dict]:
    """Closed-form beam check and two-mesh convergence check on one concept.

    Returns (note lines, check records). The closed-form check uses the finer mesh. The two
    solves use ``<work_root>/check/h`` and ``<work_root>/check/h2``, apart from the sweep's
    directories; ``<work_root>/check/index.csv`` records the concept ID."""
    root = Path(work_root) / "check"
    _write_dir_index(root, [("h", c.concept_id, "check, mesh h"), ("h2", c.concept_id, "check, mesh h / 2")])
    base = solve_concept(c, root / "h", load_n=load_n, keep_fields=True)
    h = base["element_size_mm"]
    fine = solve_concept(c, root / "h2", load_n=load_n, element_size=h / 2, keep_fields=True)
    x = c.length / 2
    ref = beam_bending_stress(load_n, c.length, x, c.width, c.thickness)
    fe, n = fe_top_fibre_stress(fine["_nodes"], fine["_fields"]["stresses"], c, x)
    cf = closed_form_check(fe, ref)
    conv_s = convergence_check(base["max_von_mises_mpa"], fine["max_von_mises_mpa"])
    conv_d = convergence_check(base["max_deflection_mm"], fine["max_deflection_mm"])
    eb = load_n * c.length ** 3 / (3 * E_MPA * c.width * c.thickness ** 3 / 12)
    return [
        f"Closed-form beam check, concept {c.concept_id}: top-fibre sigma_xx at mid-arm x = {x:g} mm, "
        f"FE {fe:.2f} MPa (line fit of {n} top-surface nodes, mesh h = {h / 2:g} mm) vs "
        f"6FL'/(bt^2) = {ref:.2f} MPa, error {cf['error'] * 100:+.4f} % (criterion |error| <= 5 %): {cf['status']}.",
        f"Two-mesh convergence, concept {c.concept_id}: h = {h:g} mm vs h = {h / 2:g} mm "
        f"({base['n_elements']} vs {fine['n_elements']} C3D10). Peak von Mises {base['max_von_mises_mpa']:.1f} vs "
        f"{fine['max_von_mises_mpa']:.1f} MPa, change {conv_s['error'] * 100:+.2f} %: {conv_s['status']}; "
        f"max deflection {base['max_deflection_mm']:.4f} vs {fine['max_deflection_mm']:.4f} mm, "
        f"change {conv_d['error'] * 100:+.2f} %: {conv_d['status']} (criterion |change| <= 5 %).",
        f"Information only, concept {c.concept_id}: FE max deflection {fine['max_deflection_mm']:.4f} mm vs "
        f"Euler-Bernoulli fixed-root tip deflection FL^3/(3EI) = {eb:.4f} mm "
        f"({(fine['max_deflection_mm'] / eb - 1) * 100:+.2f} %); flange, fillet and shear compliance are not in "
        "the beam formula, so no criterion is applied.",
    ], {"closed_form": cf, "conv_stress": conv_s, "conv_deflection": conv_d}


def cpu_count() -> int:
    return len(os.sched_getaffinity(0)) if hasattr(os, "sched_getaffinity") else (os.cpu_count() or 1)
