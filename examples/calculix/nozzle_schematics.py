"""Generate report schematics from model inputs and saved wrapped C3D20R decks.

No mesher or solver is invoked. Run from the repository root:
python examples/calculix/nozzle_schematics.py --mesh-decks <four vessel.inp paths>
Supply decks in coarse-to-fine order from the n=4 corner study.
"""

import argparse
import ast
from collections import Counter
from html import escape
from math import isfinite
from pathlib import Path

HERE = Path(__file__).resolve().parent
DOCS = HERE.parents[1] / "docs/domains/asset-integrity"


def model_inputs():
    """Read literal defaults without importing the solver or its dependencies."""
    tree = ast.parse((HERE / "nozzle_vessel.py").read_text(encoding="utf-8"))
    vessel = next(n for n in tree.body if isinstance(n, ast.ClassDef) and n.name == "Vessel")
    values = {n.target.id: ast.literal_eval(n.value) for n in vessel.body
              if isinstance(n, ast.AnnAssign)}
    main = next(n for n in tree.body if isinstance(n, ast.FunctionDef) and n.name == "main")
    for n in main.body:
        if isinstance(n, ast.Assign) and isinstance(n.targets[0], ast.Name):
            if n.targets[0].id in {"pressure", "torque"}:
                values[n.targets[0].id] = ast.literal_eval(n.value)
    return values


def start(title, width, height):
    return [f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {width} {height}" role="img">',
            f'<title>{escape(title)}</title>',
            '<defs><marker id="arrow" markerWidth="7" markerHeight="7" refX="6" refY="3" orient="auto-start-reverse"><path d="M0 0L6 3L0 6" fill="none" stroke="#ae481b"/></marker></defs>',
            f'<rect width="{width}" height="{height}" fill="white"/>',
            '<g font-family="Arial, sans-serif" font-size="13" fill="#344863">']


def label(parts, x, y, text, size=13):
    parts.append(f'<text x="{x:g}" y="{y:g}" font-size="{size}">{escape(text)}</text>')


def line(parts, x1, y1, x2, y2, color="#225b9c", arrows=False):
    marker = ' marker-start="url(#arrow)" marker-end="url(#arrow)"' if arrows else ''
    parts.append(f'<path d="M{x1:g} {y1:g}L{x2:g} {y2:g}" fill="none" stroke="{color}"{marker}/>')


def component_svg(v=None):
    v = model_inputs() if v is None else v
    a, b = v["diameter"] / 2, v["nozzle_diameter"] / 2
    ro, rn = a + v["t"], b + v["tn"]
    L, tip = v["half_length"], ro + v["projection"]
    parts = start("Shell, radial nozzle and separate load cases", 840, 320)
    label(parts, 12, 20, "SECTION · y = 0; x →, z ↑")
    label(parts, 455, 20, "PLAN · view from +z; x →, y ↑")
    # True coordinate proportions; thin walls remain thin at this overview scale.
    scale = 0.145
    X = lambda x: 215 + x * scale
    Z = lambda z: 165 - z * scale
    for sign in (-1, 1):
        for r in (a, ro):
            if sign == 1:
                line(parts, X(-L), Z(r), X(-rn if r == ro else -b), Z(r))
                line(parts, X(rn if r == ro else b), Z(r), X(L), Z(r))
            else:
                line(parts, X(-L), Z(-r), X(L), Z(-r))
        for r in (b, rn):
            line(parts, X(sign*r), Z(a if r == b else ro), X(sign*r), Z(tip))
        line(parts, X(sign*b), Z(tip), X(sign*rn), Z(tip))
    line(parts, X(-L), 260, X(L), 260, arrows=True)
    label(parts, 133, 278, f"Shell length {2*L:g} mm")
    line(parts, 25, Z(-a), 25, Z(a), arrows=True)
    label(parts, 40, 180, f"Bore Ø{2*a:g} mm")
    line(parts, 280, Z(tip), 280, Z(ro), arrows=True)
    label(parts, 290, 70, f"{v['projection']:g} mm")
    label(parts, 12, 42, f"Shell wall {v['t']:.3f} mm")
    label(parts, 12, 58, f"Neck wall {v['tn']:.3f} mm")
    parts.append(f'<path d="M{X(400):g} {Z(200):g}L{X(400):g} {Z(a):g}" stroke="#ae481b" marker-end="url(#arrow)"/>')
    label(parts, 250, 140, f"p = {v['pressure']:g} MPa")
    label(parts, 40, 206, "Pressure on both bores; caps replaced")
    label(parts, 40, 222, "by tensile end tractions (see Appendix A).")
    # Plan uses its own explicitly stated enlarged nozzle inset below.
    cx, cy, s = 635, 155, 0.14
    for y in (-ro, ro):
        line(parts, cx-L*s, cy-y*s, cx+L*s, cy-y*s)
    for x in (-L, L):
        line(parts, cx+x*s, cy-ro*s, cx+x*s, cy+ro*s)
    for r in (b, rn):
        parts.append(f'<circle cx="{cx}" cy="{cy}" r="{r*s}" fill="none" stroke="#225b9c"/>')
    line(parts, cx, 90, cx, 224, "#a9b8c8")
    line(parts, 470, cy, 800, cy, "#a9b8c8")
    label(parts, 478, 245, f"Centred nozzle: bore Ø{2*b:g}; OD Ø{2*rn:g} mm")
    parts.append(f'<path d="M{cx+22} {cy+19} A30 30 0 1 0 {cx-25} {cy+15}" fill="none" stroke="#ae481b" marker-end="url(#arrow)"/>')
    label(parts, 480, 59, f"Separate torque MT = {v['torque']/1e6:g} kN·m about +z")
    label(parts, 480, 76, "Positive torque: counterclockwise in this view")
    label(parts, 12, 305, "Dimensions in mm · full component shown; FE model is one quarter · no pad or weld fillet", 12)
    return "\n".join([*parts, "</g></svg>", ""])


# Abaqus/CalculiX C3D20R face corners, then midsides in cyclic order.
FACES = ((0,1,2,3,8,9,10,11), (4,5,6,7,12,13,14,15),
         (0,1,5,4,8,17,12,16), (1,2,6,5,9,18,13,17),
         (2,3,7,6,10,19,14,18), (3,0,4,7,11,16,15,19))


def read_deck(path):
    """Read wrapped node coordinates and continued C3D20R element records."""
    nodes, cells, pending = {}, {}, []
    mode = None
    for raw in path.read_text(encoding="utf-8").splitlines():
        row = raw.strip()
        if not row or row.startswith("**"):
            continue
        if row.startswith("*"):
            if pending:
                raise ValueError("Incomplete C3D20R record")
            card = row.upper().replace(" ", "")
            mode = "node" if card.split(",")[0] == "*NODE" else None
            if card.split(",")[0] == "*ELEMENT":
                if "TYPE=C3D20R" not in card.split(","):
                    raise ValueError("Expected C3D20R elements")
                mode = "element"
            continue
        fields = [s.strip() for s in row.split(",") if s.strip()]
        if mode == "node":
            ident = int(fields[0])
            xyz = tuple(float(s) for s in fields[1:])
            if ident in nodes or len(xyz) != 3 or not all(map(isfinite, xyz)):
                raise ValueError("Invalid or duplicate node")
            nodes[ident] = xyz
        elif mode == "element":
            pending.extend(map(int, fields))
            if len(pending) >= 21:
                if len(pending) != 21 or pending[0] in cells:
                    raise ValueError("Invalid or duplicate C3D20R element")
                cells[pending[0]] = tuple(pending[1:])
                pending = []
    if pending or not nodes or not cells:
        raise ValueError("Missing nodes or complete C3D20R elements")
    if any(len(set(c)) != 20 or any(n not in nodes for n in c) for c in cells.values()):
        raise ValueError("Invalid element connectivity")
    return nodes, cells


def boundary_edges(cells):
    """Remove internal faces; retain shared boundary edges once, with midsides."""
    faces = [tuple(c[i] for i in f) for c in cells.values() for f in FACES]
    counts = Counter(tuple(sorted(f[:4])) for f in faces)
    if max(counts.values()) > 2:
        raise ValueError("Nonmanifold mesh")
    edges = set()
    for f in faces:
        if counts[tuple(sorted(f[:4]))] == 1:
            for i in range(4):
                a, b = sorted((f[i], f[(i+1)%4]))
                edges.add((a, f[4+i], b))
    return sorted(edges)


def mesh_svg(decks):
    """Plot saved topology, with no synthetic replacement for missing decks."""
    try:
        from .nozzle_figures import table
    except ImportError:  # Direct script execution
        from nozzle_figures import table
    rows = table((DOCS / "calculix-nozzle-vessel.md").read_text(encoding="utf-8"), "Edge maximum")
    if len(decks) != len(rows):
        raise ValueError("Supply all four saved corner-study decks, coarse to fine")
    loaded = [read_deck(p) for p in decks]
    v = model_inputs()
    a, r = v['diameter']/2, v['nozzle_diameter']/2+v['tn']
    corner = (r, 0, a+v['t'])
    parts = start("Saved wrapped quarter mesh and junction refinement", 840, 670)
    label(parts, 12, 22, "C3D20R · undeformed saved mesh · boundary edges through midside nodes")
    for (nodes, cells), row in zip(loaded, rows, strict=True):
        if len(cells) != int(row['Bricks']):
            raise ValueError("Deck element count differs from saved convergence study")
        edges = boundary_edges(cells)
        lengths = []
        for i, _, j in edges:
            for c, other in ((nodes[i], nodes[j]), (nodes[j], nodes[i])):
                if all(abs(c[k]-corner[k]) < 1e-5 for k in range(3)):
                    lengths.append(sum((c[k]-other[k])**2 for k in range(3))**0.5)
        if not lengths or abs(min(lengths)-row['h (mm)']) > 1e-5:
            raise ValueError("Deck junction spacing differs from saved convergence study")
    nodes, cells = loaded[0]
    edges = boundary_edges(cells)
    projected = {i: (x-0.6*y, -z+0.3*y) for i,(x,y,z) in nodes.items()}
    xmin, xmax = min(p[0] for p in projected.values()), max(p[0] for p in projected.values())
    ymin, ymax = min(p[1] for p in projected.values()), max(p[1] for p in projected.values())
    scale = min(780/(xmax-xmin), 260/(ymax-ymin))
    coords = {i: (30+(p[0]-xmin)*scale, 48+(p[1]-ymin)*scale) for i,p in projected.items()}
    def draw(edges, coords):
        for edge in edges:
            points = " ".join(f"{coords[i][0]:.3f},{coords[i][1]:.3f}" for i in edge)
            parts.append(f'<polyline points="{points}" fill="none" stroke="#225b9c" stroke-width="0.45"/>')
    draw(edges, coords)
    label(parts, 12, 340, "Overview: coarsest quarter; oblique projection, all boundary edges (no hidden-line removal).", 12)
    label(parts, 12, 365, f"Junction zooms · y = 0 section · identical scale; x →, z ↑ · box: x = {r-v['tn']:g}–{r+v['t']:g}, z = {a:g}–{a+2*v['t']:g} mm", 12)
    for index, ((nodes, cells), row) in enumerate(zip(loaded, rows, strict=True)):
        left, top = 15+index*207, 405
        selected = []
        for edge in boundary_edges(cells):
            if all(abs(nodes[i][1]) < 1e-6 and r-v['tn']-1e-6 <= nodes[i][0] <= r+v['t']+1e-6
                   and a-1e-6 <= nodes[i][2] <= a+2*v['t']+1e-6 for i in edge):
                selected.append(edge)
        coords = {i:(left+(x-(r-v['tn']))*9, top+(a+2*v['t']-z)*9) for i,(x,y,z) in nodes.items()}
        draw(selected, coords)
        label(parts, left, 390, f"h = {row['h (mm)']:g} mm")
        label(parts, left, 609, f"{len(cells):,} bricks; split {index}")
    label(parts, 12, 640, "Radial and vertical corner intervals halve; angular and remote in-plane divisions remain fixed.", 12)
    label(parts, 12, 658, "Mesh plots establish representation only; stress convergence and physical validation are separate checks.", 12)
    return "\n".join([*parts, "</g></svg>", ""])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--mesh-decks", nargs=4, type=Path)
    args = parser.parse_args()
    (DOCS / "nozzle-component.svg").write_text(component_svg(), encoding="utf-8")
    if args.mesh_decks:
        (DOCS / "nozzle-mesh.svg").write_text(mesh_svg(args.mesh_decks), encoding="utf-8")
        report = DOCS / "calculix-nozzle-report.html"
        text = report.read_text(encoding="utf-8")
        begin, end = "<!-- saved-mesh:start -->", "<!-- saved-mesh:end -->"
        before, rest = text.split(begin)
        _, after = rest.split(end)
        figure = '''
<figure>
<img src="nozzle-mesh.svg" alt="Saved wrapped quarter C3D20R mesh with four junction section zooms at equal scale, from 2.5 to 0.3125 mm corner spacing.">
<figcaption>Figure A1. Saved mesh topology; overview uses the coarsest mesh.
The four zooms retain actual corner and midside nodes. Boundary edges are shown
without hidden-line removal. Refined directions are radial and vertical only.</figcaption>
</figure>
'''
        report.write_text(before + begin + figure + end + after, encoding="utf-8")
    else:
        print("Component generated. Mesh omitted: supply four saved wrapped decks with --mesh-decks.")


if __name__ == "__main__":
    main()
